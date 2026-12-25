;;; magit-dash-chain.el --- Merge chains of dependent PR branches via hitl-plan -*- lexical-binding: t -*-

;; Author: tycho garen
;; Maintainer: tychoish
;; Version: 0.1
;; Keywords: vc, tools, magit, github
;; URL: https://github.com/tychoish/dot-emacs

;; This file is not part of GNU Emacs

;;; Commentary:

;; Discover a chain (or tree) of dependent pull requests -- a PR whose
;; base branch is another PR's head branch -- validate it, render it, and
;; propose a sequence of merges as a `hitl-plan' in the `magit-dash-chain'
;; domain.
;;
;; Each node, in topological order, gets an `update' step: the parent
;; branch (or the base branch for the root) is merged INTO the node's
;; branch in the node's worktree with `git merge --no-ff'.  History is
;; never rewritten: this module never invokes rebase, pull or a forced
;; push (`magit-dash-chain--git' refuses those arguments outright).
;;
;; Nothing is pushed by default.  With the `land' option the plan also
;; contains separate `land' steps (push the branch, merge the PR with
;; `gh', fetch the base).  They are ordinary plan steps, so hitl-plan's
;; approval gating covers them, and they additionally refuse to run for
;; an unapproved MCP-origin plan.
;;
;; A conflicting merge halts the plan with the worktree left in its
;; merge state and the conflicted files recorded in the plan.  The plan
;; is resumed with `magit-dash-chain-resume': a step interrupted by a
;; conflict is retried, notices the in-progress merge, and -- once the
;; conflicts are resolved -- finishes the merge commit and continues.
;; `magit-dash-chain-conflict-strategy' can instead hand the conflict to
;; an agent (agent-shell or gptel); the agent paths are soft
;; dependencies and fall back to halting.
;;
;; The plan's `.eld' file (and a sibling `.org' record) is rewritten as
;; each step runs, so it is a live record that survives an Emacs
;; restart: load the plan and call `magit-dash-chain-resume'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'logx)
(require 'hitl-plan)
(require 'hitl-plan-collect)
(require 'hitl-plan-decide)
(require 'magit-dash-collect)
(require 'magit-dash-gh)
(require 'magit-dash-pr-status)
(require 'magit-dash-worktree)

(declare-function agent-shell-insert "agent-shell")
(declare-function gptel-request "gptel")

(defgroup magit-dash-chain nil
  "Merge chains of dependent pull request branches."
  :group 'magit-dash
  :prefix "magit-dash-chain-")

(defcustom magit-dash-chain-conflict-strategy 'halt
  "What to do when a chain merge conflicts.
`halt' leaves the worktree in its merge state and stops the plan.
`agent-shell' and `gptel' first hand the conflict to that agent (when it
is available; otherwise they behave like `halt').  In every case the
step stays blocked until `magit-dash-chain-resume' verifies that the
merge is fully resolved."
  :type '(choice (const :tag "Halt for manual resolution" halt)
                 (const :tag "Hand off to agent-shell" agent-shell)
                 (const :tag "Hand off to gptel" gptel))
  :group 'magit-dash-chain)

(defcustom magit-dash-chain-plan-directory nil
  "Directory holding chain plans.\nWhen nil, a subdirectory of `hitl-plan-directory'."
  :type '(choice (const nil) directory)
  :group 'magit-dash-chain)

(defcustom magit-dash-chain-worktree-directory ".wt"
  "Directory in which missing chain worktrees are created.
A relative name (the default, \".wt\") is resolved against the main
worktree directory of the repository (`magit-dash-worktree-main-dir'),
so worktrees land in <repo>/.wt/.  An absolute directory is used as is.
When nil, a sibling of the repository named REPO.chain-worktrees."
  :type '(choice (const :tag "Sibling REPO.chain-worktrees" nil) directory)
  :group 'magit-dash-chain)

(defcustom magit-dash-chain-verify-command nil
  "Shell command run in a worktree after its merge, or nil for none.
A non-zero exit status fails (halts) the step."
  :type '(choice (const nil) string)
  :group 'magit-dash-chain)

(defcustom magit-dash-chain-pr-limit 500
  "Maximum number of PRs of each state requested when discovering a chain.
Reaching the limit for open PRs is an error, since a PR may then be
missing from the graph; for merged or closed PRs it only warns, because
the PRs left out are the oldest.  Raise it for a busier repository."
  :type 'natnum
  :group 'magit-dash-chain)

(defcustom magit-dash-chain-run-in-background t
  "Whether chain steps run their git and `gh' work off the main Emacs.
Non-nil runs each step in `magit-dash-collect-sprite' or a throwaway child
Emacs and executes the plan asynchronously, so the UI never waits on a
merge, push or landing.  Nil runs everything in this Emacs, blocking it.
Applies to plans created afterwards."
  :type 'boolean
  :group 'magit-dash-chain)

(defun magit-dash-chain--async-metadata ()
  "Return the plan metadata that makes a chain plan run asynchronously.
Later steps depend on earlier ones, so a failed step pauses the run."
  (and magit-dash-chain-run-in-background
       (list :async t :pause-on-error t)))

(defvar magit-dash-chain-land-function #'magit-dash-chain--land-default
  "Function called with a `land' target plist to push and merge its PR.")

(defvar magit-dash-chain-push-function #'magit-dash-chain--push-default
  "Function called with a `push' target plist to push its branch.")

(defvar magit-dash-chain--allow-push nil
  "Non-nil only while a `land' or `push' step may run `git push'.")

;;;; Git helpers

(defconst magit-dash-chain--forbidden-git-args
  '("-f" "--force" "--force-with-lease" "--force-if-includes")
  "Git arguments that are never passed.")

(defconst magit-dash-chain--forbidden-git-verb-re "\\`\\(rebase\\|pull\\)\\'"
  "Git subcommands that are never run.")

(defun magit-dash-chain--git (dir &rest args)
  "Run git with ARGS in DIR and return (EXIT-CODE . OUTPUT).
This is the only place git is invoked.  It refuses history rewriting
\(subcommands and flags that rewrite or fetch-and-integrate), and refuses
`push' outside of a `land' or `push' step."
  (dolist (a args)
    (when (or (member a magit-dash-chain--forbidden-git-args)
              (string-match-p magit-dash-chain--forbidden-git-verb-re a)
              (string-match-p "\\`--\\(rebase\\|autostash\\)" a)
              (and (equal a "push") (not magit-dash-chain--allow-push)))
      (error "Refusing to run git with forbidden argument: %s" a)))
  (let ((default-directory (file-name-as-directory (expand-file-name dir)))
        (process-environment (append '("GIT_EDITOR=true" "GIT_TERMINAL_PROMPT=0"
                                       "LC_ALL=C")
                                     process-environment)))
    (with-temp-buffer
      (let ((code (apply #'process-file "git" nil t nil args)))
        (cons code (string-trim-right (buffer-string)))))))

(defun magit-dash-chain--git-ok (dir &rest args)
  "Run git ARGS in DIR; return its output, or signal an error on failure."
  (let ((res (apply #'magit-dash-chain--git dir args)))
    (unless (zerop (car res))
      (error "git %s failed in %s: %s" (string-join args " ") dir (cdr res)))
    (cdr res)))

(defun magit-dash-chain--git-p (dir &rest args)
  "Return non-nil when git ARGS succeed in DIR."
  (zerop (car (apply #'magit-dash-chain--git dir args))))

(defun magit-dash-chain--now ()
  "Return the current time as an ISO-8601 string."
  (format-time-string "%Y-%m-%dT%H:%M:%S%z"))

(defun magit-dash-chain--local-ref (dir branch)
  "Return the full ref of local BRANCH in DIR, or nil."
  (let ((ref (concat "refs/heads/" branch)))
    (and (magit-dash-chain--git-p dir "rev-parse" "--verify" "-q" (concat ref "^{commit}"))
         ref)))

(defun magit-dash-chain--remote-ref (dir branch)
  "Return the full ref of BRANCH on origin in DIR, or nil."
  (let ((ref (concat "refs/remotes/origin/" branch)))
    (and (magit-dash-chain--git-p dir "rev-parse" "--verify" "-q" (concat ref "^{commit}"))
         ref)))

(defun magit-dash-chain--default-base (dir)
  "Return the default base branch name of the repository in DIR."
  (or (let ((r (magit-dash-chain--git dir "symbolic-ref" "--short" "-q"
                                      "refs/remotes/origin/HEAD")))
        (and (zerop (car r)) (string-remove-prefix "origin/" (cdr r))))
      (seq-find (lambda (b) (magit-dash-chain--local-ref dir b)) '("main" "master"))
      "main"))

(defun magit-dash-chain--current-branch (dir)
  "Return the branch checked out in DIR, or nil when detached."
  (let ((r (magit-dash-chain--git dir "symbolic-ref" "--short" "-q" "HEAD")))
    (and (zerop (car r)) (cdr r))))

(defun magit-dash-chain--merge-in-progress-p (dir)
  "Return non-nil when a merge is in progress in the worktree DIR."
  (magit-dash-chain--git-p dir "rev-parse" "-q" "--verify" "MERGE_HEAD"))

(defconst magit-dash-chain--unmerged-kinds
  '(((1 2 3) . "both-modified") ((2 3) . "both-added") ((1 3) . "deleted-by-us")
    ((1 2) . "deleted-by-them") ((2) . "added-by-us") ((3) . "added-by-them")
    ((1) . "both-deleted"))
  "Conflict kinds by the index stages present for a path.")

(defun magit-dash-chain--unmerged (dir)
  "Return an alist (PATH . KIND) of the unmerged paths in DIR.
Reads only the index (`git ls-files -u'), so it is much cheaper than `status'."
  (let (stages order)
    (dolist (line (split-string
                   (cdr (magit-dash-chain--git dir "-c" "core.quotePath=false" "ls-files" "-u"))
                   "\n" t))
      (when (string-match "\\`[0-7]+ [0-9a-f]+ \\([123]\\)\t\\(.*\\)\\'" line)
        (let ((path (match-string 2 line))
              (stage (string-to-number (match-string 1 line))))
          (unless (assoc path stages) (push path order))
          (push stage (alist-get path stages nil nil #'equal)))))
    (mapcar (lambda (path)
              (cons path (or (cdr (assoc (sort (copy-sequence (cdr (assoc path stages))) #'<)
                                         magit-dash-chain--unmerged-kinds))
                             "unmerged")))
            (nreverse order))))

(defun magit-dash-chain--unmerged-files (dir)
  "Return the list of unmerged paths in DIR."
  (mapcar #'car (magit-dash-chain--unmerged dir)))

(defun magit-dash-chain--conflict-marker-files (dir &optional files)
  "Return tracked files in DIR containing conflict markers.
With FILES, only those paths are scanned, which is far cheaper than the
whole tree when the caller knows what changed."
  (let ((r (apply #'magit-dash-chain--git dir "-c" "core.quotePath=false"
                  "grep" "-l" "-I" "-E" "^(<{7}|>{7})( |$)"
                  (and files (cons "--" files)))))
    (and (zerop (car r)) (split-string (cdr r) "\n" t))))

(defun magit-dash-chain--dirty-p (dir)
  "Return non-nil when DIR has uncommitted changes, untracked files included.
Forces `status.showUntrackedFiles=all' and `status.ignoreSubmodules=none' so
a local config cannot hide changes."
  (let ((r (magit-dash-chain--git dir "-c" "status.showUntrackedFiles=all"
                                  "-c" "status.ignoreSubmodules=none"
                                  "status" "--porcelain")))
    (or (not (zerop (car r))) (not (string-empty-p (cdr r))))))

(defun magit-dash-chain--head (dir)
  "Return the full SHA of HEAD in DIR."
  (magit-dash-chain--git-ok dir "rev-parse" "HEAD"))

(defun magit-dash-chain--git-dir (dir)
  "Return the absolute git directory of the worktree DIR without running git.
A linked worktree has a `.git' file holding `gitdir: PATH'."
  (let* ((dir (file-name-as-directory (expand-file-name dir)))
         (dot (expand-file-name ".git" dir)))
    (cond
     ((file-directory-p dot) dot)
     ((file-regular-p dot)
      (with-temp-buffer
        (insert-file-contents dot nil 0 4096)
        (when (looking-at "gitdir: *\\(.+\\)$")
          (expand-file-name (match-string 1) dir)))))))

(defun magit-dash-chain--state (dir)
  "Return the state of the worktree DIR from a single git subprocess.
The plist has :branch (nil when detached), :head (full SHA, nil on an
unborn branch), :dirty (tracked files changed), :unmerged (paths with
conflicts) and :merging (a merge is in progress).  Untracked files are
ignored."
  (let ((res (magit-dash-chain--git dir "-c" "core.quotePath=false"
                                    "status" "--porcelain=v2" "--branch" "-uno")))
    (unless (zerop (car res))
      (error "git status failed in %s: %s" dir (cdr res)))
    (let (branch head dirty unmerged)
      (dolist (line (split-string (cdr res) "\n" t))
        (cond
         ((string-prefix-p "# branch.oid " line)
          (let ((oid (substring line 13)))
            (setq head (and (not (equal oid "(initial)")) oid))))
         ((string-prefix-p "# branch.head " line)
          (let ((name (substring line 14)))
            (setq branch (and (not (equal name "(detached)")) name))))
         ((string-prefix-p "u " line)
          ;; u XY sub m1 m2 m3 mW h1 h2 h3 PATH: ten fields precede the path.
          (setq dirty t)
          (push (replace-regexp-in-string "\\`\\(?:[^ ]+ \\)\\{10\\}" "" line)
                unmerged))
         ((string-match-p "\\`[12] " line) (setq dirty t))))
      (let ((gd (magit-dash-chain--git-dir dir)))
        (list :branch branch :head head :dirty dirty
              :unmerged (nreverse unmerged)
              :merging (and gd (file-exists-p (expand-file-name "MERGE_HEAD" gd))))))))

(defun magit-dash-chain--normalize-dir (dir)
  "Return DIR as a canonical directory name without trailing slash."
  (directory-file-name (file-truename (expand-file-name dir))))

(defalias 'magit-dash-chain--worktree-for-branch #'magit-dash-worktree-for-branch
  "Return the worktree of REPO-DIR on BRANCH, or nil.")

(defun magit-dash-chain--worktree-path (repo-dir branch)
  "Return the path where a worktree for BRANCH of REPO-DIR would be created."
  (let* ((main (directory-file-name (expand-file-name (magit-dash-worktree-main-dir repo-dir))))
         (root (if magit-dash-chain-worktree-directory
                   (expand-file-name magit-dash-chain-worktree-directory main)
                 (concat main ".chain-worktrees"))))
    (expand-file-name (replace-regexp-in-string "[^A-Za-z0-9._-]" "-" branch) root)))

;;;; Discovery

(defconst magit-dash-chain--pr-json-fields
  "number,title,url,state,isDraft,headRefName,baseRefName,isCrossRepository"
  "The `gh pr list --json' fields read for the PR graph.")

(defun magit-dash-chain--pr-plist (row slug)
  "Return the PR plist for the parsed `gh pr list' ROW of repository SLUG."
  (list :number (plist-get row :number) :title (plist-get row :title)
        :url (plist-get row :url) :state (plist-get row :state)
        :draft (plist-get row :isDraft) :branch (plist-get row :headRefName)
        :base (plist-get row :baseRefName) :repo slug))

(defun magit-dash-chain--list-prs (slug dir state)
  "Return the PRs of SLUG in STATE (\"open\", \"merged\" or \"closed\"), from DIR.
Cross-repository (fork) PRs are left out.  Reaching
`magit-dash-chain-pr-limit' is an error for open PRs and a warning
otherwise, as the list may then be missing PRs."
  (let* ((limit magit-dash-chain-pr-limit)
         (res (magit-dash-gh--call-process
               (list "pr" "list" "-R" slug "--state" state
                     "--limit" (number-to-string limit)
                     "--json" magit-dash-chain--pr-json-fields)
               dir))
         (rows (and (zerop (car res))
                    (ignore-errors
                      (json-parse-string (cdr res) :object-type 'plist
                                         :array-type 'list :null-object nil
                                         :false-object nil)))))
    (unless (and (zerop (car res)) (listp rows))
      (user-error "gh pr list (%s) failed: %s" state (string-trim (cdr res))))
    (when (>= (length rows) limit)
      (let ((msg (format "%s has at least %d %s PRs: the list may be incomplete (see `magit-dash-chain-pr-limit')"
                         slug limit state)))
        (if (equal state "open")
            (user-error "%s" msg)
          (logx-warn :cat 'magit-dash.chain :msg msg))))
    (seq-map (lambda (row) (magit-dash-chain--pr-plist row slug))
             (seq-remove (lambda (row) (plist-get row :isCrossRepository)) rows))))

(defun magit-dash-chain--fetch-prs (slug dir)
  "Return PR plists of every state for repository SLUG (run from DIR).
Nil without a SLUG.  Each PR has :number :title :url :state :draft
:branch :base and :repo; fork PRs are excluded.  This is the seam tests
stub; it performs the `gh' queries."
  (when slug
    (magit-dash-pr-status--check-slug slug)
    (seq-mapcat (lambda (state) (magit-dash-chain--list-prs slug dir state))
                '("open" "merged" "closed"))))

(defun magit-dash-chain--parse-root (root)
  "Return (number . N) or (branch . NAME) for the ROOT argument."
  (cond ((integerp root) (cons 'number root))
        ((and (stringp root) (string-match "\\`#?\\([0-9]+\\)\\'" root))
         (cons 'number (string-to-number (match-string 1 root))))
        ((and (stringp root) (not (string-empty-p (string-trim root))))
         (cons 'branch (string-trim root)))
        (t (user-error "A root PR number or branch is required"))))

(defun magit-dash-chain--pr-state (pr)
  "Return the upcased state of PR, OPEN when it has none."
  (upcase (or (plist-get pr :state) "OPEN")))

(defun magit-dash-chain--graph-prs (prs)
  "Return PRS as the PR graph: no fork PRs, one state per head branch.
A PR with a non-nil `:cross-repo' is dropped.  When a head branch has an
open PR, its merged or closed PRs are dropped; otherwise only the newest
survives.  Several open PRs on one branch are all kept, so discovery can
report them."
  (let (out)
    (dolist (group (seq-group-by (lambda (p) (plist-get p :branch))
                                 (seq-remove (lambda (p) (plist-get p :cross-repo)) prs)))
      (let ((open (seq-filter (lambda (p) (equal (magit-dash-chain--pr-state p) "OPEN"))
                              (cdr group))))
        (setq out (append out (or open
                                  (list (car (sort (copy-sequence (cdr group))
                                                   (lambda (a b) (> (or (plist-get a :number) 0)
                                                                    (or (plist-get b :number) 0)))))))))))
    out))

(defun magit-dash-chain-discover (repo-dir root &optional base prs)
  "Discover the PR chain/tree under ROOT in REPO-DIR.
ROOT is a PR number or a branch name.  BASE is the branch the chain
lands on (default: the root PR's base, else the repository default).
PRS is the list of PR plists of any state (see `magit-dash-chain-fetch-prs');
edges are PR `:base' -> `:branch'.  Fork PRs (`:cross-repo') are ignored.

A MERGED PR is skipped: its changes are in the branch below, so the PRs
above it hang from the nearest surviving branch (the base for the
bottom).  A CLOSED PR other than ROOT stops its subtree, which is left
unplanned.  Both are reported in :notes.  Signal `user-error' on a cycle.
Return a plist (:repo-dir :base :root :nodes :problems :notes); :nodes
are in topological (parents first, depth-first) order."
  (let* ((spec (magit-dash-chain--parse-root root))
         (all (seq-remove (lambda (p) (plist-get p :cross-repo)) prs))
         (prs (magit-dash-chain--graph-prs prs))
         (root-pr (pcase spec
                    (`(number . ,n)
                     (or (seq-find (lambda (p) (eql (plist-get p :number) n)) all)
                         (user-error "PR #%d not found among the repository's PRs" n)))
                    (`(branch . ,b)
                     (seq-find (lambda (p) (equal (plist-get p :branch) b)) prs))))
         (root-branch (if root-pr (plist-get root-pr :branch) (cdr spec)))
         (base (or base (and root-pr (plist-get root-pr :base))
                   (magit-dash-chain--default-base repo-dir)))
         (nodes nil)
         (notes nil)
         (problems nil))
    (cl-labels
        ((label (pr) (format "#%s %s" (plist-get pr :number) (plist-get pr :branch)))
         (walk (pr branch parent path)
           (when (member branch path)
             (user-error "Cycle detected in PR chain: %s"
                         (string-join (reverse (cons branch path)) " -> ")))
           (let* ((state (and pr (magit-dash-chain--pr-state pr)))
                  (merged (equal state "MERGED"))
                  (stop (and path (equal state "CLOSED"))))
             (cond
              (merged (push (format "Skipped %s: already merged" (label pr)) notes))
              (stop (push (format "Stopped at %s: closed without merging; the PRs above it are not planned"
                                  (label pr))
                          notes))
              (t (push (list :branch branch :parent parent
                             :number (plist-get pr :number) :url (plist-get pr :url)
                             :title (plist-get pr :title) :state (plist-get pr :state)
                             :draft (plist-get pr :draft) :pr-base (plist-get pr :base))
                       nodes)))
             (unless stop
               (walk-kids branch (if merged parent branch) path))))
         (walk-kids (branch parent path)
           (let ((kids (sort (seq-filter (lambda (p) (equal (plist-get p :base) branch))
                                         prs)
                             (lambda (a b) (< (or (plist-get a :number) 0)
                                              (or (plist-get b :number) 0)))))
                 (seen nil))
             (dolist (kid kids)
               (let ((kb (plist-get kid :branch)))
                 (if (member kb seen)
                     (push (format "Several open PRs share head branch %s" kb) problems)
                   (push kb seen)
                   (walk kid kb parent (cons branch path))))))))
      (walk root-pr root-branch nil nil))
    (list :repo-dir (expand-file-name repo-dir) :base base :root root-branch
          :nodes (nreverse nodes) :problems (nreverse problems)
          :notes (nreverse notes))))

(defalias 'magit-dash-chain-fetch-prs #'magit-dash-chain--fetch-prs
  "Return PR plists for repository SLUG (run from DIR); the public PR-data seam.
Callers outside this module (the stack visualizer) use this name.")

;;;; Validation

(defun magit-dash-chain--stale-problem (dir branch)
  "Return a problem string when local BRANCH in DIR lags origin's copy, or nil.
Only a branch that exists both locally and on origin is checked; being
ahead of origin is fine, being behind or diverged is not."
  (when-let* ((local (magit-dash-chain--local-ref dir branch))
              (remote (magit-dash-chain--remote-ref dir branch))
              (res (magit-dash-chain--git dir "rev-list" "--left-right" "--count"
                                          (concat local "..." remote)))
              ((zerop (car res)))
              (counts (mapcar #'string-to-number (split-string (cdr res))))
              (ahead (nth 0 counts))
              (behind (nth 1 counts))
              ((> behind 0)))
    (if (> ahead 0)
        (format "Branch %s has diverged from origin/%s (%d ahead, %d behind)"
                branch branch ahead behind)
      (format "Branch %s is %d commit%s behind origin/%s; update it first"
              branch behind (if (= behind 1) "" "s") branch))))

(defun magit-dash-chain--branch-problems (dir branch wt)
  "Return the problems with merging into BRANCH of the repository DIR.
WT is BRANCH's worktree or nil.  Nothing is modified."
  (let (problems)
    (unless (or (magit-dash-chain--local-ref dir branch)
                (magit-dash-chain--remote-ref dir branch))
      (push (format "Branch %s does not exist locally or on origin" branch) problems))
    (when wt
      (cond ((magit-dash-chain--merge-in-progress-p wt)
             (push (format "Worktree %s has a merge in progress" wt) problems))
            ((magit-dash-chain--dirty-p wt)
             (push (format "Worktree %s (%s) has uncommitted changes" wt branch) problems))))
    (when-let* ((stale (magit-dash-chain--stale-problem dir branch)))
      (push stale problems))
    (nreverse problems)))

(defun magit-dash-chain-validate (chain)
  "Validate CHAIN; return it with :nodes annotated and :errors/:warnings set.
Each node gains :worktree (the existing or planned path) and
:worktree-exists.  The chain's :notes become leading warnings.  Nothing
in the repository is modified."
  (let* ((dir (plist-get chain :repo-dir))
         (base (plist-get chain :base))
         (errors (reverse (plist-get chain :problems)))
         (warnings (reverse (plist-get chain :notes)))
         (nodes (plist-get chain :nodes)))
    (cl-flet ((err (fmt &rest a) (push (apply #'format fmt a) errors))
              (warn* (fmt &rest a) (push (apply #'format fmt a) warnings)))
      (unless (or (magit-dash-chain--local-ref dir base)
                  (magit-dash-chain--remote-ref dir base))
        (err "Base branch %s does not resolve locally or on origin" base))
      (when (and (null (plist-get (car nodes) :number)) (null (cdr nodes)))
        (err "Nothing to merge: %s has no PR and no dependent PRs" (plist-get chain :root)))
      (setq nodes
            (mapcar
             (lambda (node)
               (let* ((b (plist-get node :branch))
                      (n (plist-get node :number))
                      (state (plist-get node :state))
                      (wt (magit-dash-chain--worktree-for-branch dir b)))
                 (when (equal b base)
                   (err "Branch %s is both a chain node and the base" b))
                 (when (and n (not (equal (and state (upcase state)) "OPEN")))
                   (err "PR #%s is %s, not OPEN" n (or state "in an unknown state")))
                 (when (plist-get node :draft)
                   (warn* "PR #%s is a draft" n))
                 (dolist (problem (magit-dash-chain--branch-problems dir b wt))
                   (push problem errors))
                 (append (list :worktree (or wt (magit-dash-chain--worktree-path dir b))
                               :worktree-exists (and wt t))
                         node)))
             nodes)))
    (append (list :errors (nreverse errors) :warnings (nreverse warnings)
                  :nodes nodes)
            (cl-loop for (k v) on chain by #'cddr
                     unless (memq k '(:nodes :errors :warnings))
                     append (list k v)))))

;;;; Rendering

(defun magit-dash-chain--node-label (node)
  "Return a one-line description of NODE."
  (format "%s%s%s"
          (if (plist-get node :number) (format "#%s " (plist-get node :number)) "")
          (plist-get node :branch)
          (if (plist-get node :state) (format " [%s]" (plist-get node :state)) "")))

(defun magit-dash-chain--render-children (chain parent prefix)
  "Return ASCII lines for the children of PARENT in CHAIN under PREFIX."
  (let* ((kids (seq-filter (lambda (n) (equal (plist-get n :parent) parent))
                           (plist-get chain :nodes)))
         lines)
    (cl-loop for (kid . rest) on kids
             for last = (null rest)
             do (push (concat prefix (if last "`-- " "|-- ")
                              (magit-dash-chain--node-label kid))
                      lines)
             (setq lines (append (reverse (magit-dash-chain--render-children
                                           chain (plist-get kid :branch)
                                           (concat prefix (if last "    " "|   "))))
                                 lines)))
    (nreverse lines)))

(defun magit-dash-chain-render-ascii (chain)
  "Return CHAIN as an ASCII tree rooted at the base branch.
Nodes without a parent hang from the base; there is more than one when
a merged PR at the bottom was skipped."
  (concat (string-join
           (cons (format "%s (base)" (plist-get chain :base))
                 (magit-dash-chain--render-children chain nil ""))
           "\n")
          "\n"))

(defun magit-dash-chain--step-label (target)
  "Return a short label for plan step TARGET."
  (pcase (plist-get target :kind)
    ((guard (plist-get target :collect))
     (or (plist-get target :label) "collect"))
    ('update (format "update %s <- %s" (plist-get target :branch) (plist-get target :source)))
    ('batch-update
     (let ((items (plist-get target :targets)))
       (format "batch merge %d branch(es): %s"
               (length items)
               (mapconcat (lambda (tg) (plist-get tg :branch)) items ", "))))
    ('push (format "push %s%s -> origin/%s"
                   (if (plist-get target :number) (format "#%s " (plist-get target :number)) "")
                   (plist-get target :branch)
                   (plist-get target :branch)))
    ('land (format "land %s%s -> %s"
                   (if (plist-get target :number) (format "#%s " (plist-get target :number)) "")
                   (plist-get target :branch) (plist-get target :base)))
    (_ (format "%S" target))))

(defun magit-dash-chain-render-org (chain &optional plan)
  "Return CHAIN as an org document; include PLAN's step table when given."
  (concat
   (format "* PR chain: %s onto %s\n" (plist-get chain :root) (plist-get chain :base))
   "#+begin_example\n" (magit-dash-chain-render-ascii chain) "#+end_example\n"
   (when (plist-get chain :errors)
     (concat "\n** Errors\n"
             (mapconcat (lambda (e) (format "- %s\n" e)) (plist-get chain :errors) "")))
   (when (plist-get chain :warnings)
     (concat "\n** Warnings\n"
             (mapconcat (lambda (e) (format "- %s\n" e)) (plist-get chain :warnings) "")))
   (when plan
     (concat "\n** Steps\n"
             (format "Plan =%s=, status =%s=, updated %s\n\n"
                     (hitl-plan-id plan) (hitl-plan-status plan) (magit-dash-chain--now))
             "| id | step | status | merge commit | conflicts | finished |\n|-\n"
             (mapconcat
              (lambda (step)
                (let ((res (magit-dash-chain--result plan (hitl-plan-step-id step))))
                  (format "| %s | %s | %s | %s | %s | %s |\n"
                          (hitl-plan-step-id step)
                          (magit-dash-chain--step-label (hitl-plan-step-target step))
                          (hitl-plan-step-status step)
                          (let ((sha (plist-get res :sha))) (if sha (substring sha 0 (min 10 (length sha))) ""))
                          (string-join (plist-get res :conflicts) ", ")
                          (or (plist-get res :finished) ""))))
              (hitl-plan-steps plan) "")))))

;;;; Plan results (the live record in plan metadata)

(defun magit-dash-chain--meta (plan)
  "Return PLAN's chain metadata plist."
  (plist-get (hitl-plan-metadata plan) :chain))

(defun magit-dash-chain--result (plan id)
  "Return the recorded result plist of step ID in PLAN."
  (cdr (assq id (plist-get (magit-dash-chain--meta plan) :results))))

(defun magit-dash-chain--set-result (plan id &rest props)
  "Merge PROPS into the recorded result of step ID in PLAN and save PLAN."
  (let* ((meta (magit-dash-chain--meta plan))
         (results (plist-get meta :results))
         (new (copy-sequence (cdr (assq id results)))))
    (while props (setq new (plist-put new (pop props) (pop props))))
    (setq results (cons (cons id new) (assq-delete-all id results)))
    (setf (hitl-plan-metadata plan)
          (plist-put (hitl-plan-metadata plan) :chain (plist-put meta :results results)))
    (hitl-plan-save plan)
    (magit-dash-chain--write-record plan)))

(defun magit-dash-chain-record-file (plan)
  "Return the path of PLAN's org record file."
  (concat (file-name-sans-extension (hitl-plan-file (hitl-plan-id plan)
                                                    (hitl-plan-directory plan)))
          ".org"))

(defun magit-dash-chain--write-record (plan)
  "Rewrite PLAN's org record file from its stored chain and results."
  (let ((chain (plist-get (magit-dash-chain--meta plan) :chain-data)))
    (when chain
      (let ((file (magit-dash-chain-record-file plan)))
        (make-directory (file-name-directory file) t)
        (write-region (magit-dash-chain-render-org chain plan) nil file nil 'silent)))))

;;;; Conflict hand-off

(defun magit-dash-chain--conflict-prompt (target files source)
  "Return the agent prompt for conflicts in FILES merging SOURCE per TARGET."
  (format "A git merge is in progress and has conflicts.
Worktree: %s
Branch being updated: %s
Merging in: %s
Conflicted files:
%s

Resolve every conflict in that worktree, preserving the intent of both sides,
and `git add' the resolved files.  Then complete the merge as a merge commit
with `git commit --no-edit'.  Do NOT rebase, do NOT squash, do NOT abort the
merge, do NOT push, and do NOT force anything.  Leave no conflict markers.
Stop once the merge commit exists."
          (plist-get target :worktree) (plist-get target :branch) source
          (mapconcat (lambda (f) (concat "- " f)) files "\n")))

(defun magit-dash-chain--dispatch-agent (strategy dir prompt on-done)
  "Hand PROMPT to the agent named by STRATEGY, working in DIR.
Return non-nil when the prompt was dispatched.  ON-DONE is called with no
arguments once the agent reports it finished, when that is observable.
Return nil (without signalling) if the agent is unavailable."
  (condition-case nil
      (pcase strategy
        ('agent-shell
         (when (fboundp 'agent-shell-insert)
           (let ((default-directory (file-name-as-directory dir)))
             (agent-shell-insert :text prompt :submit t)
             t)))
        ('gptel
         (when (fboundp 'gptel-request)
           (let ((default-directory (file-name-as-directory dir)))
             (gptel-request prompt
               :callback (lambda (resp _info)
                           (when (stringp resp) (funcall on-done))))
             t))))
    (error nil)))

(defun magit-dash-chain--handle-conflict (plan step target files source)
  "Apply the conflict strategy for a fresh conflict; return the strategy used."
  (let ((strategy magit-dash-chain-conflict-strategy)
        (dir (plist-get target :worktree)))
    (if (and (memq strategy '(agent-shell gptel))
             (magit-dash-chain--dispatch-agent
              strategy dir (magit-dash-chain--conflict-prompt target files source)
              (lambda ()
                (condition-case err (magit-dash-chain-resume plan)
                  (error (logx-error :cat 'magit-dash.chain
                                     :msg (format "magit-dash-chain: post-agent resume failed: %s"
                                                  (error-message-string err))
                                     :error (error-message-string err)))))))
        (progn (magit-dash-chain--set-result plan (hitl-plan-step-id step)
                                             :handoff (symbol-name strategy))
               strategy)
      'halt)))

;;;; Step application

(defun magit-dash-chain--ensure-worktree (target)
  "Return the worktree path for TARGET's branch, creating it if needed."
  (let* ((repo (plist-get target :repo-dir))
         (branch (plist-get target :branch))
         (existing (magit-dash-chain--worktree-for-branch repo branch)))
    (or existing
        (let ((path (plist-get target :worktree)))
          (when (file-exists-p path)
            (error "Cannot create worktree for %s: %s exists" branch path))
          (make-directory (file-name-directory path) t)
          (if (magit-dash-chain--local-ref repo branch)
              (magit-dash-chain--git-ok repo "worktree" "add" path branch)
            (magit-dash-chain--git-ok repo "worktree" "add" "-b" branch path
                                      (concat "origin/" branch)))
          path))))

(defun magit-dash-chain--resolve-source (target)
  "Return (REF . LABEL) for the commit TARGET merges in.
A base source prefers origin's copy (fetching first when :fetch); a
parent-branch source prefers the local branch, which carries the parent's
own updates."
  (let* ((repo (plist-get target :repo-dir))
         (name (plist-get target :source))
         (local (magit-dash-chain--local-ref repo name))
         (remote (progn
                   (when (plist-get target :fetch)
                     (magit-dash-chain--git-ok repo "fetch" "origin" name))
                   (magit-dash-chain--remote-ref repo name)))
         (ref (if (eq (plist-get target :source-kind) 'base)
                  (or remote local)
                (or local remote))))
    (unless ref (error "Source branch %s does not resolve" name))
    (cons ref (if (equal ref remote) (concat "origin/" name) name))))

(defun magit-dash-chain--finish-merge (dir src-sha)
  "Complete the in-progress merge of SRC-SHA in DIR if it is fully resolved.
Return a result plist: :outcome `resumed' with :sha, or `conflict' with
:conflicts."
  (let ((mh (magit-dash-chain--git-ok dir "rev-parse" "MERGE_HEAD")))
    (unless (equal mh src-sha)
      (error "Worktree %s has a different merge in progress (MERGE_HEAD %s)" dir mh))
    (if-let* ((files (magit-dash-chain--unmerged-files dir)))
        (list :outcome 'conflict :conflicts files)
      (if-let* ((marked (magit-dash-chain--conflict-marker-files dir)))
          (list :outcome 'conflict :conflicts marked :markers t)
        (magit-dash-chain--git-ok dir "commit" "--no-edit")
        (list :outcome 'resumed :sha (magit-dash-chain--head dir))))))

(defun magit-dash-chain--update-worktree (dir branch source-ref source-label &optional state)
  "Merge SOURCE-REF (shown as SOURCE-LABEL) into BRANCH checked out in DIR.
Return a result plist with :outcome one of `merged', `up-to-date',
`resumed' or `conflict' (with :conflicts, and :fresh when this call
started the conflicting merge).  Resumes an in-progress merge of the same
source instead of starting a new one.  STATE is DIR's
`magit-dash-chain--state' when the caller already has it.

The common path costs three git processes: one `status' for the worktree
state, the merge, and a `rev-parse' for the new HEAD.  Git itself reports
\"Already up to date\", so no separate ancestry probe is needed."
  (let* ((state (or state (magit-dash-chain--state dir)))
         (cur (plist-get state :branch)))
    (unless (equal cur branch)
      (error "Worktree %s is on %s, expected %s" dir (or cur "a detached HEAD") branch))
    (cond
     ((plist-get state :merging)
      (magit-dash-chain--finish-merge
       dir (magit-dash-chain--git-ok dir "rev-parse" "--verify"
                                     (concat source-ref "^{commit}"))))
     ((plist-get state :dirty)
      (error "Worktree %s has uncommitted changes" dir))
     (t
      (let ((r (magit-dash-chain--git dir "merge" "--no-ff" "-m"
                                      (format "Merge %s into %s" source-label branch)
                                      source-ref)))
        (cond
         ((zerop (car r))
          (if (string-match-p "\\`Already up[ -]to[ -]date" (cdr r))
              (list :outcome 'up-to-date :sha (plist-get state :head))
            (list :outcome 'merged :sha (magit-dash-chain--head dir))))
         ((magit-dash-chain--merge-in-progress-p dir)
          (list :outcome 'conflict :fresh t
                :conflicts (magit-dash-chain--unmerged-files dir)))
         (t (error "git merge failed in %s: %s" dir (cdr r)))))))))

(defun magit-dash-chain--merging-p (dir)
  "Return non-nil when a merge is in progress in DIR, without running git."
  (let ((gd (magit-dash-chain--git-dir dir)))
    (and gd (file-exists-p (expand-file-name "MERGE_HEAD" gd)))))

(defun magit-dash-chain--merge-head (dir)
  "Return the MERGE_HEAD commit SHA in DIR, or nil if no merge is active."
  (when-let* ((gd (magit-dash-chain--git-dir dir))
              (file (expand-file-name "MERGE_HEAD" gd))
              ((file-readable-p file)))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((sha (string-trim (buffer-string))))
        (and (not (string-empty-p sha)) sha)))))

(defun magit-dash-chain-classify-conflict (file)
  "Classify conflicted FILE as generated, schema, or source.
Return a plist (:file FILE :class CLASS :regenerate CMD)."
  (let* ((path (or file ""))
         (base (file-name-nondirectory path)))
    (cond
     ((string-suffix-p "_mock.gen.go" base)
      (list :file path :class 'generated :regenerate "mockgen"))
     ((or (and (string-match-p "/gen/" path)
               (member base '("models.go" "querier.go")))
          (string-suffix-p ".sql.go" base))
      (list :file path :class 'generated :regenerate "sqlc generate"))
     ((or (string-suffix-p ".gen.go" base)
          (string-suffix-p ".pb.go" base))
      (list :file path :class 'generated :regenerate "go generate"))
     ((or (string-match-p "\\`db/schema/.*\\.sql\\'" path)
          (string-match-p "/schema/.*\\.sql\\'" path)
          (equal base "schema.sql"))
      (list :file path :class 'schema :regenerate nil))
     (t
      (list :file path :class 'source :regenerate nil)))))

(defun magit-dash-chain--parse-conflict-hunks (text)
  "Split TEXT into alternating plain strings and conflict hunk plists.
Each hunk plist has `:ours', `:base', `:theirs', `:diff3-p'.
Returns nil when TEXT has malformed conflict markers."
  (let ((lines (split-string text "\n" nil))
        (parts nil)
        (plain nil)
        (state 'plain)
        (ours nil)
        (base nil)
        (theirs nil)
        (diff3 nil))
    (catch 'bad
      (dolist (line lines)
        (cond
         ((and (eq state 'plain) (string-prefix-p "<<<<<<<" line))
          (when plain
            (push (string-join (nreverse plain) "\n") parts)
            (setq plain nil))
          (setq state 'ours ours nil base nil theirs nil diff3 nil))
         ((and (eq state 'ours) (string-prefix-p "|||||||" line))
          (setq state 'base diff3 t))
         ((and (memq state '(ours base)) (string-prefix-p "=======" line))
          (setq state 'theirs))
         ((and (eq state 'theirs) (string-prefix-p ">>>>>>>" line))
          (push (list :ours (nreverse ours)
                      :base (nreverse base)
                      :theirs (nreverse theirs)
                      :diff3-p diff3)
                parts)
          (setq state 'plain ours nil base nil theirs nil diff3 nil))
         ((eq state 'plain) (push line plain))
         ((eq state 'ours) (push line ours))
         ((eq state 'base) (push line base))
         ((eq state 'theirs) (push line theirs))))
      (unless (eq state 'plain)
        (throw 'bad nil))
      (when plain
        (push (string-join (nreverse plain) "\n") parts))
      (nreverse parts))))

(defun magit-dash-chain--merge-additive-hunk (hunk)
  "Merge a pure both-sides-addition conflict HUNK, or return nil to refuse.
Requires diff3 markers with an empty base and non-empty ours and theirs."
  (let ((ours (plist-get hunk :ours))
        (base (plist-get hunk :base))
        (theirs (plist-get hunk :theirs)))
    (when (and (plist-get hunk :diff3-p)
               (null base)
               ours
               theirs)
      (let* ((combined (seq-uniq (append theirs ours) #'equal))
             (sorted (sort (copy-sequence combined) #'string<)))
        (string-join sorted "\n")))))

(defun magit-dash-chain-auto-resolve-file (file &optional regenerate-fn)
  "Auto-resolve pure additive conflicts in generated FILE.
Refuses non-generated files and any hunk that is not a pure both-sides
addition (diff3 with empty base).  When resolved, writes FILE and calls
optional REGENERATE-FN with FILE.  Returns a plist with `:resolved'."
  (let ((info (magit-dash-chain-classify-conflict file)))
    (cond
     ((not (eq (plist-get info :class) 'generated))
      (list :resolved nil :file file :reason "not a generated file"))
     ((not (file-readable-p file))
      (list :resolved nil :file file :reason "file is not readable"))
     (t
      (let* ((orig (with-temp-buffer
                     (insert-file-contents file)
                     (buffer-string)))
             (parts (magit-dash-chain--parse-conflict-hunks orig)))
        (if (null parts)
            (list :resolved nil :file file :reason "malformed conflict markers")
          (let ((out nil)
                (hunk-count 0)
                (refused nil))
            (dolist (part parts)
              (if (stringp part)
                  (push part out)
                (cl-incf hunk-count)
                (if-let* ((merged (magit-dash-chain--merge-additive-hunk part)))
                    (push merged out)
                  (setq refused "non-additive or non-diff3 conflict hunk"))))
            (cond
             (refused
              (list :resolved nil :file file :reason refused))
             ((zerop hunk-count)
              (list :resolved nil :file file :reason "no conflict hunks found"))
             (t
              (with-temp-file file
                (insert (string-join (nreverse out) "\n")))
              (let ((regen-err nil))
                (when regenerate-fn
                  (condition-case err
                      (funcall regenerate-fn file)
                    (error (setq regen-err (error-message-string err)))))
                (if regen-err
                    (list :resolved nil :file file :reason regen-err)
                  (list :resolved t :file file :hunks hunk-count
                        :regenerate (plist-get info :regenerate)))))))))))))

(defun magit-dash-chain-dry-run (chain-or-plan)
  "Check every edge in CHAIN-OR-PLAN with `git merge-tree' without mutating git.
Returns (:ok BOOL :conflicts LIST), where each conflict entry holds
`:branch', `:source', `:files', and `:details'."
  (let* ((is-plan (hitl-plan-p chain-or-plan))
         (repo (if is-plan
                   (plist-get (magit-dash-chain--meta chain-or-plan) :repo-dir)
                 (plist-get chain-or-plan :repo-dir)))
         (edges (if is-plan
                    (seq-keep
                     (lambda (s)
                       (let ((tg (hitl-plan-step-target s)))
                         (when (eq (plist-get tg :kind) 'update)
                           (cons (plist-get tg :branch) (plist-get tg :source)))))
                     (hitl-plan-steps chain-or-plan))
                  (let ((base (plist-get chain-or-plan :base)))
                    (mapcar (lambda (n)
                              (cons (plist-get n :branch)
                                    (or (plist-get n :parent) base)))
                            (plist-get chain-or-plan :nodes)))))
         (conflicts nil))
    (dolist (edge edges)
      (let* ((branch (car edge))
             (source (cdr edge))
             (res (magit-dash-chain--git
                   repo "merge-tree" "--write-tree" "--name-only" branch source)))
        (unless (zerop (car res))
          (let* ((raw-lines (split-string (cdr res) "\n" t))
                 (files (seq-filter (lambda (l) (not (string-match-p "\\`[0-9a-f]\\{40\\}\\'" l)))
                                    raw-lines))
                 (details (mapcar #'magit-dash-chain-classify-conflict files)))
            (push (list :branch branch :source source
                        :files files :details details)
                  conflicts)))))
    (setq conflicts (nreverse conflicts))
    (list :ok (null conflicts) :conflicts conflicts)))

(defun magit-dash-chain--verify (dir branch src-sha &optional verify-cmd)
  "Verify that DIR on BRANCH is a clean, fully merged state containing SRC-SHA.
Four cheap git processes: the branch, the index's unmerged paths, a marker
scan and an ancestry check (`status' costs more on a large tree).
Optional VERIFY-CMD overrides `magit-dash-chain-verify-command'."
  (cond
   ((not (equal (magit-dash-chain--current-branch dir) branch))
    (error "Verification failed: %s is not on %s" dir branch))
   ((magit-dash-chain--merging-p dir)
    (error "Verification failed: merge still in progress in %s" dir))
   ((magit-dash-chain--unmerged-files dir)
    (error "Verification failed: unmerged paths remain in %s" dir))
   ((magit-dash-chain--conflict-marker-files dir)
    (error "Verification failed: conflict markers remain in %s" dir))
   ((not (magit-dash-chain--git-p dir "merge-base" "--is-ancestor" src-sha "HEAD"))
    (error "Verification failed: %s does not contain %s" branch src-sha)))
  (let ((cmd (or verify-cmd magit-dash-chain-verify-command)))
    (when cmd
      (let ((default-directory (file-name-as-directory dir)))
        (with-temp-buffer
          (let ((exit (call-process-shell-command cmd nil t)))
            (unless (zerop exit)
              (let ((out (string-trim (buffer-string))))
                (error "Verification command failed in %s (exit %d)%s"
                       dir exit
                       (if (string-empty-p out)
                           ""
                         (concat ": " (truncate-string-to-width out 400))))))))))))

(defun magit-dash-chain--started-p (plan)
  "Return non-nil when any step of PLAN has started to run."
  (seq-some (lambda (res) (plist-get (cdr res) :started))
            (plist-get (magit-dash-chain--meta plan) :results)))

(defun magit-dash-chain--preflight (targets)
  "Return every problem that would stop the `update' TARGETS, touching nothing.
For each target: the branch exists locally or on origin and is not behind
origin, its worktree (when there is one) is clean with no merge in
progress, a missing worktree can be created, and a base source exists."
  (let (problems bases)
    (dolist (target (seq-filter (lambda (tg) (eq (plist-get tg :kind) 'update)) targets))
      (let* ((repo (plist-get target :repo-dir))
             (branch (plist-get target :branch))
             (source (plist-get target :source))
             (wt (magit-dash-chain--worktree-for-branch repo branch)))
        (dolist (problem (magit-dash-chain--branch-problems repo branch wt))
          (push problem problems))
        (when (and (null wt) (plist-get target :worktree)
                   (file-exists-p (plist-get target :worktree)))
          (push (format "Cannot create worktree for %s: %s exists"
                        branch (plist-get target :worktree))
                problems))
        (when (and (eq (plist-get target :source-kind) 'base)
                   (not (member source bases)))
          (push source bases)
          (unless (or (magit-dash-chain--local-ref repo source)
                      (magit-dash-chain--remote-ref repo source))
            (push (format "Base branch %s does not resolve locally or on origin" source)
                  problems)))))
    (nreverse problems)))

(defvar magit-dash-chain--inline nil
  "Non-nil while a synchronous driver runs chain steps in this Emacs.
Otherwise a step's git and `gh' work runs off the main Emacs (see
`magit-dash-collect-run-background') and completes the step when done.")

(defun magit-dash-chain--preflight-error (targets)
  "Return one message listing every problem of TARGETS, or nil when none."
  (when-let* ((problems (magit-dash-chain--preflight targets)))
    (format "Preflight found %d problem%s; nothing was changed:\n%s"
            (length problems) (if (cdr problems) "s" "")
            (mapconcat (lambda (p) (concat "  - " p)) problems "\n"))))

(defun magit-dash-chain-exec-update (target before preflight-targets)
  "Do the git work of an `update' step for TARGET; return a result plist.
BEFORE is the branch tip recorded by an earlier attempt.  PREFLIGHT-TARGETS,
when non-nil, are checked first and nothing is touched if they have
problems.  Plan state is neither read nor written, so this runs in a
background Emacs.  It never signals: the result is a plist of `:outcome'
\(`merged', `up-to-date', `resumed' or `conflict'), `:sha', `:source',
`:worktree', `:conflicts', `:fresh' and `:before' (a tip to record), or
`:error' with a message."
  (if-let* ((msg (and preflight-targets
                      (magit-dash-chain--preflight-error preflight-targets))))
      (list :error msg :preflight t)
    (let ((new-before nil))
      (condition-case err
          (let* ((branch (plist-get target :branch))
                 (wt (magit-dash-chain--ensure-worktree target))
                 (head (magit-dash-chain--head wt)))
            ;; Keep the original tip while resuming a merge; otherwise
            ;; re-record unless it is still an ancestor.
            (unless (or (magit-dash-chain--merge-in-progress-p wt)
                        (equal before head)
                        (and before (magit-dash-chain--git-p
                                     wt "merge-base" "--is-ancestor" before head)))
              (setq new-before head))
            (let* ((source (magit-dash-chain--resolve-source target))
                   (src-sha (magit-dash-chain--git-ok wt "rev-parse" "--verify"
                                                      (concat (car source) "^{commit}")))
                   (res (magit-dash-chain--update-worktree wt branch (car source) (cdr source))))
              (unless (eq (plist-get res :outcome) 'conflict)
                (magit-dash-chain--verify wt branch src-sha (plist-get target :verify-command)))
              (let* ((files (plist-get res :conflicts))
                     (is-conflict (eq (plist-get res :outcome) 'conflict))
                     (merge-head (and is-conflict (magit-dash-chain--merge-head wt)))
                     (details (and is-conflict
                                   (mapcar #'magit-dash-chain-classify-conflict files))))
                (list :outcome (plist-get res :outcome) :sha (plist-get res :sha)
                      :conflicts files :conflict-details details
                      :merge-head merge-head :fresh (plist-get res :fresh)
                      :source (cdr source) :worktree wt :before new-before))))
        (error (list :error (error-message-string err) :before new-before))))))

(defun magit-dash-chain-exec-batch-update (targets before-alist)
  "Execute update TARGETS in order inside one background pass.
BEFORE-ALIST maps branch name to previously recorded tip SHA.
Stops at the first conflict or error, leaving earlier merges done and
the conflicting worktree ready for resolution."
  (if-let* ((msg (and (null before-alist)
                      (magit-dash-chain--preflight-error targets))))
      (list :error msg :preflight t)
    (let ((completed nil)
          (failure nil))
      (catch 'halt
        (dolist (tg targets)
          (let* ((branch (plist-get tg :branch))
                 (before (cdr (assoc branch before-alist)))
                 (res (magit-dash-chain-exec-update tg before nil)))
            (if (or (plist-get res :error)
                    (eq (plist-get res :outcome) 'conflict))
                (progn
                  (setq failure (append (list :branch branch) res))
                  (throw 'halt nil))
              (push (append (list :branch branch) res) completed)))))
      (if failure
          (append failure (list :completed (nreverse completed)))
        (list :outcome 'batch-done :completed (nreverse completed))))))

(defun magit-dash-chain--finish-update (plan step target res)
  "Record RES of `magit-dash-chain-exec-update' for STEP of PLAN.
Signal an error when the step failed or hit a conflict."
  (let ((id (hitl-plan-step-id step))
        (branch (plist-get target :branch)))
    (when-let* ((before (plist-get res :before)))
      (magit-dash-chain--set-result plan id :before before))
    (cond
     ((plist-get res :error)
      ;; A failed preflight changed nothing, so the plan has not started.
      (if (plist-get res :preflight)
          (magit-dash-chain--set-result plan id :status 'failed :started nil
                                        :error (plist-get res :error))
        (magit-dash-chain--set-result plan id :status 'failed :error (plist-get res :error)))
      (error "%s" (plist-get res :error)))
     ((eq (plist-get res :outcome) 'conflict)
      (let* ((wt (plist-get res :worktree))
             (files (plist-get res :conflicts))
             (merge-head (plist-get res :merge-head))
             (details (or (plist-get res :conflict-details)
                          (mapcar #'magit-dash-chain-classify-conflict files)))
             (source (plist-get res :source))
             (handoff (and (plist-get res :fresh)
                           (magit-dash-chain--handle-conflict
                            plan step (plist-put (copy-sequence target) :worktree wt)
                            files source)))
             (msg (format "Merge conflict merging %s into %s in %s (%d file(s): %s)%s; resolve and run chain resume"
                          source branch wt (length files)
                          (string-join files ", ")
                          (if (memq handoff '(agent-shell gptel))
                              (format ", handed off to %s" handoff) ""))))
        (magit-dash-chain--set-result plan id :status 'blocked :conflicts files
                                      :conflict-details details
                                      :merge-head merge-head
                                      :worktree-path wt :error msg)
        (error "%s" msg)))
     (t
      (let ((sha (plist-get res :sha)))
        (magit-dash-chain--set-result
         plan id :status 'done :outcome (symbol-name (plist-get res :outcome))
         :sha sha :source (plist-get res :source) :worktree-path (plist-get res :worktree)
         :conflicts nil :error nil :finished (magit-dash-chain--now))
        (setf (hitl-plan-step-note step)
              (format "%s %s" (plist-get res :outcome) (substring sha 0 (min 10 (length sha))))))))))

(defun magit-dash-chain--settle (plan step finish res)
  "Finish the in-flight STEP of PLAN: call FINISH with RES and complete the step.
The plan's `:pause-on-error' metadata then pauses the run after a failure."
  (let ((status 'done)
        (message nil))
    (condition-case err
        (funcall finish res)
      (error
       (setq status 'failed
             message (error-message-string err))))
    (hitl-plan-complete-step plan (hitl-plan-step-id step) status message)
    (magit-dash-chain--write-record plan)))

(defun magit-dash-chain--run-step (plan step fn args finish &optional inline)
  "Run FN with ARGS for STEP of PLAN, then FINISH with its result plist.
Normally the work runs off the main Emacs and this returns the hitl async
marker, completing STEP when FINISH has run.  With INLINE, or while a
synchronous driver runs (`magit-dash-chain--inline'), it runs here and
FINISH's error, if any, propagates."
  (if (or inline magit-dash-chain--inline (not magit-dash-chain-run-in-background))
      (progn
        (funcall finish (apply fn args))
        nil)
    (magit-dash-collect-run-background
     fn args 'magit-dash-chain
     (lambda (res)
       (magit-dash-chain--settle plan step finish res))
     (lambda (msg)
       (magit-dash-chain--settle plan step finish (list :error msg))))
    (hitl-plan-async "running in the background")))

(defun magit-dash-chain--apply-update (plan step target)
  "Run the `update' STEP of PLAN for TARGET."
  (let* ((id (hitl-plan-step-id step))
         (prior (magit-dash-chain--result plan id))
         (preflight (unless (magit-dash-chain--started-p plan)
                      (seq-map #'hitl-plan-step-target (hitl-plan-steps plan)))))
    (magit-dash-chain--set-result
     plan id :status 'running :branch (plist-get target :branch)
     :started (or (plist-get prior :started) (magit-dash-chain--now))
     :attempts (1+ (or (plist-get prior :attempts) 0)) :error nil)
    (magit-dash-chain--run-step
     plan step #'magit-dash-chain-exec-update
     (list target (plist-get prior :before) preflight)
     (lambda (res) (magit-dash-chain--finish-update plan step target res)))))

(defun magit-dash-chain--land-default (target)
  "Push TARGET's branch, merge its PR with `gh', and fetch the base."
  (let ((dir (plist-get target :worktree))
        (branch (plist-get target :branch))
        (base (plist-get target :base))
        (number (plist-get target :number))
        (slug (plist-get target :slug)))
    (unless number (error "Branch %s has no PR to merge" branch))
    (let ((magit-dash-chain--allow-push t))
      (magit-dash-chain--git-ok dir "push" "origin" branch))
    (cl-flet ((gh (&rest args)
                (let ((res (magit-dash-gh--call-process
                            (append args (and slug (list "-R" slug))) dir)))
                  (unless (zerop (car res))
                    (error "gh %s failed: %s" (car args) (cdr res))))))
      (unless (equal (plist-get target :pr-base) base)
        (gh "pr" "edit" (number-to-string number) "--base" base))
      (gh "pr" "merge" (number-to-string number) "--merge"))
    (magit-dash-chain--git-ok dir "fetch" "origin" base)))

(defun magit-dash-chain--resolved-worktree (target)
  "Return TARGET with :worktree set to its branch's checked-out worktree."
  (plist-put (copy-sequence target) :worktree
             (or (magit-dash-chain--worktree-for-branch
                  (plist-get target :repo-dir) (plist-get target :branch))
                 (plist-get target :worktree))))

(defun magit-dash-chain-exec-land (target account)
  "Land TARGET through `magit-dash-chain-land-function'; return a result plist.
ACCOUNT is the TARGET repository's `gh' account plist (see
`magit-dash-gh--repo-account'), resolved by the caller because a
background Emacs does not know the registered repositories.  Never signals:
the result is (:ok t) or (:error MESSAGE)."
  (condition-case err
      (magit-dash-gh-with-account account
        (funcall magit-dash-chain-land-function
                 (magit-dash-chain--resolved-worktree target))
        (list :ok t))
    (error (list :error (error-message-string err)))))

(defun magit-dash-chain--finish-simple (plan step note res)
  "Record RES of a land or push STEP of PLAN with NOTE; signal if it failed."
  (let ((id (hitl-plan-step-id step)))
    (cond
     ((plist-get res :error)
      (magit-dash-chain--set-result plan id :status 'failed :error (plist-get res :error))
      (error "%s" (plist-get res :error)))
     (t
      (magit-dash-chain--set-result plan id :status 'done :finished (magit-dash-chain--now))
      (setf (hitl-plan-step-note step) note)))))

(defun magit-dash-chain--apply-land (plan step target)
  "Run the `land' STEP of PLAN for TARGET, only for an approved plan."
  (let ((id (hitl-plan-step-id step)))
    (unless (or (not (hitl-plan-origin-mcp-p plan)) (hitl-plan-approved-p plan))
      (error "Landing PR #%s requires user approval of this plan" (plist-get target :number)))
    (magit-dash-chain--set-result plan id :status 'running :started (magit-dash-chain--now))
    (magit-dash-chain--run-step
     plan step #'magit-dash-chain-exec-land
     (list target (magit-dash-gh--repo-account (plist-get target :repo-dir)))
     (lambda (res) (magit-dash-chain--finish-simple plan step "landed" res))
     ;; A customised land function only exists in this Emacs.
     (not (eq magit-dash-chain-land-function #'magit-dash-chain--land-default)))))

(defun magit-dash-chain--push-default (target)
  "Push TARGET's branch to origin without calling `gh pr merge'."
  (let ((dir (or (plist-get target :worktree)
                 (plist-get target :repo-dir)))
        (branch (plist-get target :branch))
        (magit-dash-chain--allow-push t))
    (magit-dash-chain--git-ok dir "push" "origin" branch)))

(defun magit-dash-chain-exec-push (target)
  "Push TARGET through `magit-dash-chain-push-function'; return a result plist.
Never signals: the result is (:ok t) or (:error MESSAGE)."
  (condition-case err
      (let ((magit-dash-chain--allow-push t))
        (funcall magit-dash-chain-push-function
                 (plist-put (copy-sequence target) :worktree
                            (or (magit-dash-chain--worktree-for-branch
                                 (plist-get target :repo-dir) (plist-get target :branch))
                                (let ((wt (plist-get target :worktree)))
                                  (and wt (file-directory-p wt) wt))
                                (plist-get target :repo-dir))))
        (list :ok t))
    (error (list :error (error-message-string err)))))

(defun magit-dash-chain--apply-push (plan step target)
  "Run the `push' STEP of PLAN for TARGET after all merges finish."
  (let ((id (hitl-plan-step-id step))
        (branch (plist-get target :branch)))
    (unless (or (not (hitl-plan-origin-mcp-p plan)) (hitl-plan-approved-p plan))
      (error "Pushing %s requires user approval of this plan" branch))
    (when-let* ((bad (seq-find
                      (lambda (s)
                        (and (eq (plist-get (hitl-plan-step-target s) :kind) 'update)
                             (let ((st (hitl-plan-step-status s))
                                   (rst (plist-get (magit-dash-chain--result
                                                    plan (hitl-plan-step-id s))
                                                   :status)))
                               (or (memq rst '(failed blocked))
                                   (not (eq st 'done))))))
                      (hitl-plan-steps plan))))
      (let* ((rst (plist-get (magit-dash-chain--result plan (hitl-plan-step-id bad))
                             :status))
             (why (if (memq rst '(failed blocked)) rst (hitl-plan-step-status bad)))
             (msg (format "Refusing to push %s: merge step %s (%s) is %s"
                          branch (hitl-plan-step-id bad)
                          (or (plist-get (hitl-plan-step-target bad) :branch) "?")
                          why)))
        (magit-dash-chain--set-result plan id :status 'failed :error msg)
        (error "%s" msg)))
    (magit-dash-chain--set-result plan id :status 'running
                                  :started (magit-dash-chain--now))
    (magit-dash-chain--run-step
     plan step #'magit-dash-chain-exec-push
     (list target)
     (lambda (res) (magit-dash-chain--finish-simple plan step "pushed" res))
     (not (eq magit-dash-chain-push-function #'magit-dash-chain--push-default)))))

(defun magit-dash-chain--finish-batch-update (plan step target res)
  "Record RES of `magit-dash-chain-exec-batch-update' for STEP of PLAN."
  (ignore target)
  (let* ((id (hitl-plan-step-id step))
         (prior (magit-dash-chain--result plan id))
         (completed (append (plist-get prior :completed)
                            (plist-get res :completed)))
         (last-done (car (last completed))))
    (cond
     ((plist-get res :error)
      (magit-dash-chain--set-result
       plan id :status 'failed :completed completed
       :error (plist-get res :error))
      (error "%s" (plist-get res :error)))
     ((eq (plist-get res :outcome) 'conflict)
      (let* ((branch (plist-get res :branch))
             (wt (plist-get res :worktree))
             (files (plist-get res :conflicts))
             (details (or (plist-get res :conflict-details)
                          (mapcar #'magit-dash-chain-classify-conflict files)))
             (merge-head (plist-get res :merge-head))
             (msg (format "Batch merge conflict on %s in %s (%d file(s): %s); resolve and run chain resume"
                          branch wt (length files) (string-join files ", "))))
        (magit-dash-chain--set-result
         plan id :status 'blocked :branch branch :worktree-path wt
         :conflicts files :conflict-details details :merge-head merge-head
         :completed completed :error msg)
        (error "%s" msg)))
     (t
      (magit-dash-chain--set-result
       plan id :status 'done :outcome "batch-done"
       :sha (and last-done (plist-get last-done :sha))
       :completed completed :conflicts nil :conflict-details nil
       :merge-head nil :error nil :finished (magit-dash-chain--now))
      (setf (hitl-plan-step-note step)
            (format "merged %d branch(es)" (length completed)))))))

(defun magit-dash-chain--apply-batch-update (plan step target)
  "Run the `batch-update' STEP of PLAN for TARGET."
  (let* ((id (hitl-plan-step-id step))
         (prior (magit-dash-chain--result plan id))
         (done-branches (mapcar (lambda (r) (plist-get r :branch))
                                (plist-get prior :completed)))
         (all-targets (plist-get target :targets))
         (remaining (seq-remove (lambda (tg)
                                  (member (plist-get tg :branch) done-branches))
                                all-targets))
         (before-alist (mapcar (lambda (r) (cons (plist-get r :branch) (plist-get r :before)))
                               (plist-get prior :completed))))
    (magit-dash-chain--set-result
     plan id :status 'running
     :started (or (plist-get prior :started) (magit-dash-chain--now))
     :attempts (1+ (or (plist-get prior :attempts) 0)) :error nil)
    (magit-dash-chain--run-step
     plan step #'magit-dash-chain-exec-batch-update
     (list remaining before-alist)
     (lambda (res) (magit-dash-chain--finish-batch-update plan step target res)))))

(defun magit-dash-chain--apply ()
  "Apply the current chain plan step (for `chain-step')."
  (let ((plan hitl-plan-current-plan)
        (step hitl-plan-current-step)
        (target hitl-plan-current-target))
    (pcase (plist-get target :kind)
      ('update (magit-dash-chain--apply-update plan step target))
      ('batch-update (magit-dash-chain--apply-batch-update plan step target))
      ('push
       (let ((decision
              (seq-find
               (lambda (candidate)
                 (and (eq (hitl-plan-op-name (hitl-plan-step-op candidate)) 'decide)
                      (eq (plist-get (hitl-plan-step-target candidate) :id)
                          'push-branches)))
               (hitl-plan-steps plan))))
         (if (and (plist-get (hitl-plan-metadata plan) :ask-push)
                  (not (and decision
                            (eq (hitl-plan-step-status decision) 'done)
                            (eq (hitl-plan-step-response decision) t))))
             (hitl-plan-skip "Branch pushing declined")
           (magit-dash-chain--apply-push plan step target))))
      ('land (magit-dash-chain--apply-land plan step target))
      (kind (error "Unknown chain step kind: %S" kind)))))

(defun magit-dash-chain--driver (plan op steps resolved)
  "Run STEPS of OP in order and stop at the first that does not finish.
Later steps depend on earlier ones, so a failed or blocked step halts
the plan, leaving the rest pending.  RESOLVED maps steps to targets."
  (catch 'halt
    (dolist (step steps)
      (let ((status (let ((magit-dash-chain--inline t))
                      (hitl-plan-run-step plan step op (cdr (assq step resolved))))))
        (magit-dash-chain--write-record plan)
        (unless (eq status 'done)
          (throw 'halt nil))))))

;;;; Domain and operation

(defun magit-dash-chain--directory ()
  "Return the directory in which chain plans are stored."
  (file-name-as-directory
   (expand-file-name (or magit-dash-chain-plan-directory
                         (expand-file-name "magit-dash-chain/" hitl-plan-directory)))))

(defun magit-dash-chain--format-target (target)
  "Return (FILE . LABEL) columns for TARGET."
  (or (hitl-plan-collect-format-target target)
      (cons (or (plist-get target :worktree) "") (magit-dash-chain--step-label target))))

(defun magit-dash-chain--visit-target (target &optional other-window)
  "Visit TARGET's worktree in Dired, in another window when OTHER-WINDOW."
  (when-let* ((dir (plist-get target :worktree))
              ((file-directory-p dir)))
    (if other-window (dired-other-window dir) (dired dir))))

(defun magit-dash-chain--sanitize-target (_target)
  "Refuse caller-supplied targets: chain plans come only from discovery."
  (user-error "Chain plans are created with chain_plan, not from explicit targets"))

(defun magit-dash-chain--regenerate (plan)
  "Rediscover PLAN's chain and return fresh targets."
  (when (plist-get (hitl-plan-metadata plan) :ask-push)
    (setf (hitl-plan-ops plan)
          (seq-remove (lambda (op) (eq (hitl-plan-op-name op) 'decide))
                      (hitl-plan-ops plan))))
  (let* ((metadata (magit-dash-chain--meta plan))
         (_push-only (when (plist-get metadata :source-plan)
                       (user-error "Push-only plan cannot be regenerated")))
         (previous (plist-get metadata :chain-data))
         (repo (plist-get metadata :repo-dir))
         (slug (plist-get previous :slug))
         (chain (magit-dash-chain-validate
                 (plist-put
                  (magit-dash-chain-discover
                   repo (plist-get metadata :root) (plist-get metadata :base)
                   (magit-dash-chain--fetch-prs slug repo))
                  :slug slug))))
    (when-let* ((errors (plist-get chain :errors)))
      (user-error "Cannot regenerate chain: %s" (string-join errors "; ")))
    (setf (plist-get metadata :chain-data) chain
          (plist-get metadata :results) nil
          (plist-get metadata :tree) (magit-dash-chain-render-ascii chain))
    (setf (hitl-plan-description plan)
          (format "PR chain %s onto %s (merge commits only, no rebase)\n\n%s"
                  (plist-get chain :root) (plist-get chain :base)
                  (plist-get metadata :tree)))
    (if (plist-get metadata :push)
        (magit-dash-chain--targets chain (plist-get metadata :land) :push t)
      (magit-dash-chain--targets chain (plist-get metadata :land)))))

(defun magit-dash-chain--after-reset (plan steps)
  "Discard cached execution results for reset STEPS of PLAN."
  (let ((metadata (magit-dash-chain--meta plan)))
    (setf (plist-get metadata :results)
          (seq-keep
           (lambda (result)
             (if (seq-some (lambda (step)
                             (equal (car result) (hitl-plan-step-id step)))
                           steps)
                 (when (and (memq (plist-get (cdr result) :status) '(blocked failed))
                            (plist-get (cdr result) :before))
                   (list (car result) :before (plist-get (cdr result) :before)))
               result))
           (plist-get metadata :results))))
  (magit-dash-chain--write-record plan))

(defun magit-dash-chain--target-directory (target)
  "Return TARGET's existing branch worktree or parent repository.
A collect target has none."
  (unless (plist-get target :collect)
    (seq-find #'file-directory-p
              (delq nil
                    (list (magit-dash-chain--worktree-for-branch
                           (plist-get target :repo-dir) (plist-get target :branch))
                          (plist-get target :worktree)
                          (plist-get target :repo-dir))))))

(defun magit-dash-chain--recover-step (_plan step)
  "Dispatch an agent task to repair failed chain STEP."
  (let* ((target (hitl-plan-step-target step))
         (directory (or (magit-dash-chain--worktree-for-branch
                         (plist-get target :repo-dir) (plist-get target :branch))
                        (plist-get target :worktree)))
         (_valid (unless (and directory (file-directory-p directory))
                   (user-error "No existing worktree for branch %s"
                               (plist-get target :branch))))
         (files (magit-dash-chain--unmerged-files directory))
         (prompt (if files
                     (magit-dash-chain--conflict-prompt
                      (plist-put (copy-sequence target) :worktree directory)
                      files (plist-get target :source))
                   (format
                    "Repair the failed PR chain step in %s on branch %s.\nFailure: %s\nDiagnose and fix the failure; do not push, rebase, or rewrite history.\nLeave the worktree ready for the user to retry the chain step."
                    directory (plist-get target :branch) (hitl-plan-step-message step)))))
    (unless (magit-dash-chain--dispatch-agent 'agent-shell directory prompt #'ignore)
      (user-error "Agent-shell is unavailable; repair this step manually"))))

(hitl-plan-register-domain 'magit-dash-chain
  :label "PR chain"
  :resolve-target #'identity
  :format-target #'magit-dash-chain--format-target
  :visit-target #'magit-dash-chain--visit-target
  :target-directory #'magit-dash-chain--target-directory
  :regenerate #'magit-dash-chain--regenerate
  :after-steps-added #'magit-dash-chain--add-push-decision
  :after-reset #'magit-dash-chain--after-reset
  :recover-step #'magit-dash-chain--recover-step
  :driver #'magit-dash-chain--driver
  :directory #'magit-dash-chain--directory
  :sanitize-target #'magit-dash-chain--sanitize-target)

(hitl-plan-register-op 'magit-dash-chain 'chain-step
  :label "chain step"
  :queueable t
  :apply #'magit-dash-chain--apply
  :describe (lambda (&rest _) "merge parent/base into each chain branch (no rebase)")
  :schema '("none: each target carries its own kind (update, push, or land)"))

(hitl-plan-register-collect 'magit-dash-chain
                           :collectors '(magit-dash-chain-collect)
                           :collected #'magit-dash-chain--collected)

;;;; Plan construction

(defun magit-dash-chain--targets (chain &optional land &rest args)
  "Return the ordered plan targets for validated CHAIN.
With LAND non-nil, add `land' steps per node.  With PUSH non-nil
\(third positional arg or `:push' keyword) and LAND nil, emit all
`update' steps first followed by `push' steps at the end.  With
`:batch' non-nil and LAND nil, emit a single `batch-update' step for
the merge phase.  `land' already pushes before merging each PR."
  (let* ((kw-p (or (keywordp land) (keywordp (car args))))
         (plist (if (keywordp land) (cons land args) args))
         (push (if kw-p (plist-get plist :push) (car args)))
         (batch (and kw-p (plist-get plist :batch)))
         (land (if (keywordp land) (plist-get plist :land) land))
         (base (plist-get chain :base))
         (repo (plist-get chain :repo-dir))
         (slug (plist-get chain :slug))
         updates
         pushes)
    (dolist (node (plist-get chain :nodes))
      (let* ((parent (plist-get node :parent))
             (common (list :branch (plist-get node :branch) :number (plist-get node :number)
                           :repo-dir repo :slug slug :base base
                           :worktree (plist-get node :worktree)
                           :file (plist-get node :worktree))))
        (push (append (list :kind 'update)
                      (if (and parent (not land))
                          (list :source-kind 'branch :source parent)
                        (list :source-kind 'base :source base :fetch (and land t)))
                      common)
              updates)
        (when land
          (push (append (list :kind 'land :pr-base (plist-get node :pr-base)) common)
                updates))
        (when (and push (not land))
          (push (append (list :kind 'push :pr-base (plist-get node :pr-base)) common)
                pushes))))
    (setq updates (nreverse updates))
    (when (and batch (not land) updates)
      (setq updates (list (list :kind 'batch-update
                                :repo-dir repo :slug slug :base base
                                :targets updates))))
    (append updates (nreverse pushes))))

(defun magit-dash-chain--description (chain ascii)
  "Return the plan description for CHAIN rendered as ASCII."
  (format "PR chain %s onto %s (merge commits only, no rebase)\n\n%s"
          (plist-get chain :root) (plist-get chain :base) ascii))

(defun magit-dash-chain--chain-metadata (chain land ascii &optional push)
  "Return the `:chain' plan metadata for CHAIN, LAND, ASCII, and PUSH."
  (list :repo-dir (plist-get chain :repo-dir)
        :base (plist-get chain :base)
        :root (plist-get chain :root)
        :land (and land t)
        :push (and push t)
        :tree ascii
        :chain-data chain
        :results nil))

(cl-defun magit-dash-chain-create-plan (chain &key land push origin directory batch)
  "Create and save a plan for validated CHAIN and return it.
LAND adds explicit push/merge-PR steps per node.  PUSH adds opt-in
branch push steps after all merges finish (when LAND is nil).  BATCH
emits a single `batch-update' step for the merge phase.  ORIGIN is
`mcp' for plans created on behalf of an MCP caller."
  (let* ((ascii (magit-dash-chain-render-ascii chain))
         (targets (cond
                   ((and push batch) (magit-dash-chain--targets chain land :push t :batch t))
                   (push (magit-dash-chain--targets chain land :push t))
                   (batch (magit-dash-chain--targets chain land :batch t))
                   (t (magit-dash-chain--targets chain land))))
         (plan (hitl-plan-create
                :domain 'magit-dash-chain
                :execution (if (eq push 'decide) 'steps 'bulk)
                :directory directory
                :targets targets
                :ops (list 'chain-step)
                :description (magit-dash-chain--description chain ascii)
                :metadata (append (and origin (list :origin origin))
                                  (when (eq push 'decide) '(:ask-push t))
                                  (magit-dash-chain--async-metadata)
                                  (list :chain (magit-dash-chain--chain-metadata
                                                chain land ascii push))))))
    (magit-dash-chain--write-record plan)
    plan))

(defun magit-dash-chain-collect (repo-dir root base land &optional push &rest rest)
  "Discover and validate the chain under ROOT in REPO-DIR; return its plan work.
Run by the plan's `collect' step, in a sprite when one is configured.  The
result is a plist of the chain's `:targets', `:description' and `:metadata'.
LAND adds land steps; PUSH (positional or `:push' keyword) adds post-merge
push steps.  An invalid chain signals an error naming its problems."
  (require 'magit-dash-mcp)
  (let* ((push (if (eq push :push) (car rest) push))
         (slug (magit-dash-mcp--resolve-repo-slug repo-dir repo-dir))
         (chain (magit-dash-chain-validate
                 (plist-put (magit-dash-chain-discover
                             repo-dir root base (magit-dash-chain--fetch-prs slug repo-dir))
                            :slug slug)))
         (errors (plist-get chain :errors))
         (ascii (magit-dash-chain-render-ascii chain))
         (targets (if push
                      (magit-dash-chain--targets chain land :push t)
                    (magit-dash-chain--targets chain land))))
    (when errors
      (error "Chain is invalid (%d error%s):\n%s\n\n%s" (length errors)
             (if (= 1 (length errors)) "" "s")
             (mapconcat (lambda (e) (concat "  - " e)) errors "\n")
             ascii))
    (list :targets targets
          :description (magit-dash-chain--description chain ascii)
          :metadata (append (magit-dash-chain--async-metadata)
                            (list :chain (magit-dash-chain--chain-metadata chain land ascii push))))))

(defun magit-dash-chain--add-push-decision (plan _steps)
  "Initialize PLAN's push decision after creation, collection or regeneration."
  (when (and (plist-get (hitl-plan-metadata plan) :ask-push)
             (not (seq-some
                   (lambda (step)
                     (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide))
                   (hitl-plan-steps plan))))
    (when-let* ((push-step
                 (seq-find (lambda (step)
                             (eq (plist-get (hitl-plan-step-target step) :kind) 'push))
                           (hitl-plan-steps plan))))
      (let* ((op (hitl-plan--normalize-op 'decide))
             (next-id (1+ (seq-reduce (lambda (maximum step)
                                        (max maximum (hitl-plan-step-id step)))
                                      (hitl-plan-steps plan) 0)))
             (decision
              (hitl-plan--make-step
               next-id
               '(:id push-branches :prompt "Push merged branches at the end?"
                 :options ((nil . "Keep merges local") (t . "Push branches"))
                 :default nil :risky t :context "Pushing updates branches on origin.")
               op)))
        (setf (hitl-plan-ops plan) (append (hitl-plan-ops plan) (list op))
              (hitl-plan-steps plan)
              (seq-mapcat (lambda (step)
                            (if (eq step push-step) (list decision step) (list step)))
                          (hitl-plan-steps plan)))))))

(defun magit-dash-chain--collected (plan _response)
  "Write PLAN's org record once its chain has been collected."
  (magit-dash-chain--write-record plan))

;;;; Resume

(defun magit-dash-chain--plan (plan-or-id)
  "Return the chain plan for PLAN-OR-ID, loading it from disk if needed."
  (let ((plan (if (hitl-plan-p plan-or-id)
                  plan-or-id
                (hitl-plan-get plan-or-id nil 'magit-dash-chain))))
    (unless plan (user-error "Unknown chain plan: %s" plan-or-id))
    (unless (eq (hitl-plan-domain plan) 'magit-dash-chain)
      (user-error "Plan %s is not a PR chain plan" (hitl-plan-id plan)))
    plan))

(defun magit-dash-chain--planned-branches (plan)
  "Return the branches PLAN still has to update, in step order.
In a `land' plan a branch whose land step is done has been merged on
GitHub, so discovery no longer returns it and it is left out.  For a
push-only plan without `update' steps, return the `push' branches."
  (let* ((steps (hitl-plan-steps plan))
         (landed (seq-keep
                  (lambda (s)
                    (let ((tg (hitl-plan-step-target s)))
                      (and (eq (plist-get tg :kind) 'land)
                           (eq (hitl-plan-step-status s) 'done)
                           (plist-get tg :branch))))
                  steps))
         (updates (seq-keep (lambda (s)
                              (let ((tg (hitl-plan-step-target s)))
                                (and (eq (plist-get tg :kind) 'update)
                                     (plist-get tg :branch))))
                            steps))
         (branches (or updates
                       (seq-keep (lambda (s)
                                   (let ((tg (hitl-plan-step-target s)))
                                     (and (eq (plist-get tg :kind) 'push)
                                          (plist-get tg :branch))))
                                 steps))))
    (seq-remove (lambda (b) (member b landed)) branches)))

(defun magit-dash-chain--check-unchanged-payload (plan)
  "Return readable plist describing PLAN for background unchanged check."
  (let ((meta (magit-dash-chain--meta plan)))
    (list :plan-id (hitl-plan-id plan)
          :slug (plist-get (plist-get meta :chain-data) :slug)
          :repo-dir (plist-get meta :repo-dir)
          :root (plist-get meta :root)
          :base (plist-get meta :base)
          :planned (magit-dash-chain--planned-branches plan))))

(defun magit-dash-chain--check-unchanged-data (data)
  "Signal a `user-error' when the chain described by DATA changed.
DATA is the readable plist from `magit-dash-chain--check-unchanged-payload'.
Safe to run in a worker sprite or detached child Emacs."
  (let ((slug (plist-get data :slug))
        (repo (plist-get data :repo-dir))
        (planned (plist-get data :planned)))
    (when slug
      (let ((fresh (mapcar (lambda (n) (plist-get n :branch))
                           (plist-get (magit-dash-chain-discover
                                       repo (plist-get data :root) (plist-get data :base)
                                       (magit-dash-chain--fetch-prs slug repo))
                                      :nodes))))
        (unless (equal fresh planned)
          (user-error "Chain changed since plan %s was made (planned: %s; now: %s); regenerate the plan"
                      (plist-get data :plan-id)
                      (if planned (string-join planned ", ") "nothing")
                      (if fresh (string-join fresh ", ") "nothing"))))
      t)))

(defun magit-dash-chain--check-unchanged (plan)
  "Signal a `user-error' when PLAN's chain no longer matches its steps.
Rediscover the chain from the PR data and compare its branches, in
order, with PLAN's update steps.  A plan without a repository slug
\(one built from a branch stack rather than from PRs) has nothing to
rediscover from and is not checked."
  (magit-dash-chain--check-unchanged-data
   (magit-dash-chain--check-unchanged-payload plan)))

(defun magit-dash-chain--start-resume (plan)
  "Reset failed steps of PLAN and start execution."
  (dolist (step (hitl-plan-steps plan))
    (when (eq (hitl-plan-step-status step) 'failed)
      (setf (hitl-plan-step-status step) 'pending
            (hitl-plan-step-message step) nil)))
  (hitl-plan-save plan)
  (if (hitl-plan-async-plan-p plan)
      (hitl-plan-execute-async plan)
    (hitl-plan-execute plan))
  (magit-dash-chain--write-record plan)
  plan)

;;;###autoload
(defun magit-dash-chain-resume (plan-or-id &optional async)
  "Retry the failed or blocked steps of chain PLAN-OR-ID and continue the plan.
A step halted by a merge conflict finds the in-progress merge, checks that
the conflicts are resolved (committing the merge when they are staged but
not yet committed), and the plan then proceeds with the remaining steps.
This works from a plan loaded from disk after an Emacs restart.
The chain is rediscovered first; when its branches or their order differ
from the plan's steps, signal a `user-error' rather than continue.
With ASYNC non-nil (and background execution enabled), run the
rediscovery check off the main thread and return immediately with the
plan marked `running'."
  (interactive
   (list (completing-read "Resume chain plan: "
                          (mapcar #'hitl-plan-id
                                  (hitl-plan-list '(draft running paused) nil 'magit-dash-chain)))))
  (let ((plan (magit-dash-chain--plan plan-or-id)))
    (if (and async
             (hitl-plan-async-plan-p plan)
             magit-dash-chain-run-in-background
             (not magit-dash-chain--inline))
        (progn
          (setf (hitl-plan-status plan) 'running)
          (hitl-plan-save plan)
          (magit-dash-collect-run-background
           #'magit-dash-chain--check-unchanged-data
           (list (magit-dash-chain--check-unchanged-payload plan))
           'magit-dash-chain
           (lambda (_res)
             (magit-dash-chain--start-resume plan))
           (lambda (msg)
             (setf (hitl-plan-status plan) 'paused)
             (hitl-plan-save plan)
             (magit-dash-chain--write-record plan)
             (hitl-plan--notify plan 'failed nil)
             (logx-error :cat 'magit-dash.chain
                         :msg (format "Chain resume check failed for %s: %s"
                                      (hitl-plan-id plan) msg)
                         :plan (hitl-plan-id plan)
                         :error msg
                         :echo t)))
          plan)
      (magit-dash-chain--check-unchanged plan)
      (magit-dash-chain--start-resume plan))))

;;;; Rollback

(defun magit-dash-chain--rollback-step (plan step)
  "Roll back the update STEP of PLAN; return (STEP-ID ACTION . REASON).
ACTION is `reset', `aborted' or `refused'."
  (let* ((id (hitl-plan-step-id step))
         (res (magit-dash-chain--result plan id))
         (status (plist-get res :status))
         (wt (plist-get res :worktree-path))
         (before (plist-get res :before)))
    (cl-flet ((refuse (why) (list id 'refused why))
              (finish (action)
                (magit-dash-chain--set-result plan id :status 'rolled-back :before nil :sha nil
                                              :rolled-back (magit-dash-chain--now))
                (setf (hitl-plan-step-status step) 'pending
                      (hitl-plan-step-message step) nil)
                (hitl-plan-save plan)
                (list id action nil)))
      (cond
       ((not (memq status '(done blocked))) (refuse "step has not merged anything"))
       ((not before) (refuse "plan has no recorded pre-merge tip (:before); it cannot be rolled back"))
       ((not (and wt (file-directory-p wt))) (refuse (format "worktree %s is gone" wt)))
       ((eq status 'blocked)
        (if (magit-dash-chain--merge-in-progress-p wt)
            (progn (magit-dash-chain--git-ok wt "merge" "--abort")
                   (finish 'aborted))
          (refuse "no merge is in progress")))
       ((equal before (plist-get res :sha)) (refuse "step made no merge commit"))
       ((magit-dash-chain--merge-in-progress-p wt) (refuse "a merge is in progress"))
       ((magit-dash-chain--dirty-p wt) (refuse "worktree has uncommitted changes"))
       ((not (equal (magit-dash-chain--head wt) (plist-get res :sha)))
        (refuse "HEAD is no longer the recorded merge commit"))
       (t (magit-dash-chain--git-ok wt "reset" "--hard" before)
          (finish 'reset))))))

;;;###autoload
(defun magit-dash-chain-rollback (plan-or-id &optional step-id)
  "Undo the merges recorded by chain PLAN-OR-ID, last step first.
With STEP-ID, roll back only that step.  A done step is reset to the tip
recorded before its merge, only when its worktree is clean and HEAD is
still the recorded merge commit.  A blocked step has its merge aborted.
Anything else is refused with the reason; if only some steps could be
undone, a message names the refused ones and the plan is paused.
Return a list of \(STEP-ID ACTION REASON) entries, ACTION being `reset',
`aborted' or `refused'."
  (interactive
   (let ((id (completing-read "Roll back chain plan: "
                              (mapcar #'hitl-plan-id
                                      (hitl-plan-list nil nil 'magit-dash-chain)))))
     (unless (yes-or-no-p (format "Reset the merged worktrees of plan %s? " id))
       (user-error "Rollback cancelled"))
     (list id)))
  (let* ((plan (magit-dash-chain--plan plan-or-id))
         (steps (seq-filter
                 (lambda (s) (and (eq (plist-get (hitl-plan-step-target s) :kind) 'update)
                                  (or (null step-id) (equal step-id (hitl-plan-step-id s)))
                                  (memq (plist-get (magit-dash-chain--result
                                                    plan (hitl-plan-step-id s))
                                                   :status)
                                        '(done blocked))))
                 (reverse (hitl-plan-steps plan))))
         (out (mapcar (lambda (s) (magit-dash-chain--rollback-step plan s)) steps)))
    ;; A rolled-back step is pending again, so a complete plan can re-run.
    ;; A partial rollback (some steps undone, some refused) leaves later
    ;; branches holding merges of states that no longer exist, so say so.
    (let ((undone (seq-filter (lambda (r) (memq (nth 1 r) '(reset aborted))) out))
          (refused (seq-filter (lambda (r) (eq (nth 1 r) 'refused)) out)))
      (when (and undone (memq (hitl-plan-status plan) '(complete paused)))
        (setf (hitl-plan-status plan) 'paused)
        (hitl-plan-save plan))
      (when (and undone refused)
        (logx-warn :cat 'magit-dash.chain
                   :msg (format "Chain plan %s partially rolled back: %s undone; refused: %s.  \
Refused branches still contain merges of the undone states"
                                (hitl-plan-id plan)
                                (mapconcat (lambda (r) (format "%s" (nth 0 r))) (reverse undone) ", ")
                                (mapconcat (lambda (r) (format "%s (%s)" (nth 0 r) (nth 2 r))) refused ", "))
                   :plan (hitl-plan-id plan)
                   :echo t)))
    (magit-dash-chain--write-record plan)
    (when (called-interactively-p 'interactive)
      (logx-echo "%s" (if out
                          (mapconcat (lambda (r) (format "step %s: %s%s" (nth 0 r) (nth 1 r)
                                                         (if (nth 2 r) (concat " (" (nth 2 r) ")") "")))
                                     out "; ")
                        "Nothing to roll back")))
    out))

;;;; Interactive entry points

(declare-function hitl-plan-review "hitl-plan-ui")
(declare-function magit-dash-pr-dashboard--entry-at-point "magit-dash-pr")
(declare-function magit-dash-pr-dashboard--find-local-path "magit-dash-pr")
(declare-function magit-dash-mcp--resolve-repo-slug "magit-dash-mcp")
(declare-function magit-dash--repo-at-point "magit-dash")
(declare-function magit-dash-repo-path "magit-dash")

(defun magit-dash-chain--context ()
  "Return (REPO-DIR . ROOT-DEFAULT) from the dashboard entry at point, or nil."
  (cond
   ((and (derived-mode-p 'tabulated-list-mode) (fboundp 'magit-dash-pr-dashboard--entry-at-point)
         (ignore-errors (magit-dash-pr-dashboard--entry-at-point)))
    (let* ((entry (magit-dash-pr-dashboard--entry-at-point))
           (path (magit-dash-pr-dashboard--find-local-path (plist-get entry :repo))))
      (when path (cons path (and (plist-get entry :number)
                                 (number-to-string (plist-get entry :number)))))))
   ((and (derived-mode-p 'magit-dash-mode) (tabulated-list-get-id))
    (cons (magit-dash-repo-path (magit-dash--repo-at-point)) nil))))

;;;###autoload
(defun magit-dash-chain-plan (repo-dir root &optional base land &rest args)
  "Plan a sequential merge of the PR chain under ROOT in REPO-DIR.
Interactively, use the PR or repository at point in a magit-dash buffer
\(else prompt) and open the plan in the hitl review buffer at once.  Its
first step discovers and validates the chain (in `magit-dash-collect-sprite'
when set) and appends the merge steps, or fails with the chain's errors;
press the review buffer's execute key to run them.  With a
prefix argument also add steps that push and merge each PR (LAND).
With PUSH (positional 5th arg, `:push' keyword, or interactive prompt
when not landing), add opt-in push steps after all merges finish.
Never rebases; merge conflicts halt the plan (see `magit-dash-chain-resume')."
  (interactive
   (let* ((ctx (magit-dash-chain--context))
          (dir (or (car ctx)
                   (read-directory-name "Repository: " (magit-dash-chain--toplevel))))
          (root (read-string "Root PR number or branch: " (cdr ctx)))
          (land current-prefix-arg)
          (push (and (not land) 'decide)))
     (list dir root nil land push)))
  (let* ((kw-base (keywordp base))
         (kw-land (keywordp land))
         (kw-args (keywordp (car args)))
         (plist (cond (kw-base (append (list base land) args))
                      (kw-land (cons land args))
                      (kw-args args)
                      (t nil)))
         (eff-base (if kw-base (plist-get plist :base) base))
         (eff-land (if (or kw-base kw-land) (plist-get plist :land) land))
         (eff-push (if (or kw-base kw-land kw-args) (plist-get plist :push) (car args)))
         (collect-args (if eff-push
                           (list repo-dir root eff-base eff-land t)
                         (list repo-dir root eff-base eff-land)))
         (plan (hitl-plan-create-collecting
                :domain 'magit-dash-chain
                :collector 'magit-dash-chain-collect
                :feature 'magit-dash-chain
                :args collect-args
                :op 'chain-step
                :label (format "discover and validate the chain under %s" root)
                :description (format "PR chain %s (collecting)" root)
                :metadata (append (when (eq eff-push 'decide) '(:ask-push t))
                                  (magit-dash-chain--async-metadata)
                                  (list :chain (list :repo-dir repo-dir :root root :base eff-base
                                                     :land (and eff-land t)
                                                     :push (and eff-push t)
                                                     :results nil))))))
    (require 'hitl-plan-ui)
    (hitl-plan-review plan)
    (magit-dash-collect-start plan)
    plan))

;;;###autoload
(defun magit-dash-chain-push-plan (plan-or-id &optional origin directory)
  "Create a push plan for all merged branches of chain PLAN-OR-ID.
Refuses if PLAN-OR-ID has no `update' steps or if any `update' step is
not `done'.  ORIGIN defaults to PLAN-OR-ID's `:origin'.  Interactively,
opens the push plan in the hitl review buffer for explicit confirmation."
  (interactive
   (list (completing-read
          "Push merged chain plan: "
          (mapcar #'hitl-plan-id
                  (hitl-plan-list '(complete paused draft running)
                                  nil 'magit-dash-chain))
          nil t)))
  (let* ((source-plan (magit-dash-chain--plan plan-or-id))
         (update-steps (seq-filter
                        (lambda (s)
                          (eq (plist-get (hitl-plan-step-target s) :kind) 'update))
                        (hitl-plan-steps source-plan))))
    (unless update-steps
      (user-error "Chain plan %s has no merge steps to push"
                  (hitl-plan-id source-plan)))
    (when-let* ((bad (seq-find
                      (lambda (s)
                        (let ((rst (plist-get (magit-dash-chain--result
                                               source-plan (hitl-plan-step-id s))
                                              :status)))
                          (or (memq rst '(failed blocked))
                              (not (eq (hitl-plan-step-status s) 'done)))))
                      update-steps)))
      (user-error "Cannot push chain %s: merge step %s (%s) is not complete"
                  (hitl-plan-id source-plan)
                  (hitl-plan-step-id bad)
                  (or (plist-get (hitl-plan-step-target bad) :branch) "?")))
    (let* ((meta (magit-dash-chain--meta source-plan))
           (origin (or origin (plist-get (hitl-plan-metadata source-plan) :origin)))
           (targets (mapcar
                     (lambda (s)
                       (let ((tg (hitl-plan-step-target s)))
                         (list :kind 'push
                               :branch (plist-get tg :branch)
                               :number (plist-get tg :number)
                               :repo-dir (plist-get tg :repo-dir)
                               :slug (plist-get tg :slug)
                               :base (plist-get tg :base)
                               :worktree (plist-get tg :worktree)
                               :file (plist-get tg :file))))
                     update-steps))
           (desc (format "Push merged branches from chain plan %s (%s onto %s)\n\n%s"
                         (hitl-plan-id source-plan)
                         (or (plist-get meta :root) "?")
                         (or (plist-get meta :base) "?")
                         (or (plist-get meta :tree) "")))
           (push-plan (hitl-plan-create
                       :domain 'magit-dash-chain
                       :directory (or directory (hitl-plan-directory source-plan))
                       :targets targets
                       :ops (list 'chain-step)
                       :description desc
                       :metadata (append (and origin (list :origin origin))
                                         (magit-dash-chain--async-metadata)
                                         (list :chain (list :repo-dir (plist-get meta :repo-dir)
                                                            :base (plist-get meta :base)
                                                            :root (plist-get meta :root)
                                                            :push t
                                                            :source-plan (hitl-plan-id source-plan)
                                                            :tree (plist-get meta :tree)
                                                            :chain-data (plist-get meta :chain-data)
                                                            :results nil))))))
      (magit-dash-chain--write-record push-plan)
      (when (called-interactively-p 'interactive)
        (require 'hitl-plan-ui)
        (hitl-plan-review push-plan))
      push-plan)))

(defun magit-dash-chain--toplevel ()
  "Return the current repository root, or `default-directory'."
  (or (and (fboundp 'magit-toplevel) (magit-toplevel)) default-directory))

;;;###autoload
(defun magit-dash-chain-open (plan-or-id)
  "Open chain PLAN-OR-ID (prompting) in the hitl review buffer."
  (interactive
   (list (completing-read "Chain plan: "
                          (mapcar #'hitl-plan-id
                                  (hitl-plan-list '(draft running paused) nil 'magit-dash-chain)))))
  (require 'hitl-plan-ui)
  (hitl-plan-review (magit-dash-chain--plan plan-or-id)))

;;;; MCP-facing entry points (JSON-ready results)

(defun magit-dash-chain--results-json (plan)
  "Return PLAN's recorded per-step results as a JSON-ready vector."
  (vconcat
   (mapcar
    (lambda (step)
      (let* ((res (magit-dash-chain--result plan (hitl-plan-step-id step)))
             (details (plist-get res :conflict-details)))
        (list :step (hitl-plan-step-id step)
              :label (magit-dash-chain--step-label (hitl-plan-step-target step))
              :status (symbol-name (hitl-plan-step-status step))
              :result_status (if (plist-get res :status) (symbol-name (plist-get res :status)) :null)
              :sha (or (plist-get res :sha) :null)
              :merge_head (or (plist-get res :merge-head) :null)
              :conflicts (vconcat (plist-get res :conflicts))
              :conflict_details (vconcat
                                 (mapcar (lambda (d)
                                           (list :file (plist-get d :file)
                                                 :class (symbol-name (plist-get d :class))
                                                 :regenerate (or (plist-get d :regenerate) :null)))
                                         details))
              :error (or (plist-get res :error) :null)
              :started (or (plist-get res :started) :null)
              :finished (or (plist-get res :finished) :null))))
    (hitl-plan-steps plan))))

(defun magit-dash-chain-plan-data (repo-dir slug root &optional base)
  "Discover, validate and render the chain under ROOT without creating a plan.
Returns a readable plist with `:chain', `:errors', `:warnings', `:base',
`:root', `:tree', and `:org'.  Safe to run in a worker sprite or detached
child Emacs."
  (let* ((prs (magit-dash-chain--fetch-prs slug repo-dir))
         (chain (magit-dash-chain-validate
                 (plist-put (magit-dash-chain-discover repo-dir root base prs)
                            :slug slug))))
    (list :chain chain
          :errors (plist-get chain :errors)
          :warnings (plist-get chain :warnings)
          :base (plist-get chain :base)
          :root (plist-get chain :root)
          :tree (magit-dash-chain-render-ascii chain)
          :org (magit-dash-chain-render-org chain))))

(defun magit-dash-chain-plan-from-data (data &optional land origin push batch)
  "Create the chain plan (when valid) from DATA and return a JSON-ready plist.
DATA is returned by `magit-dash-chain-plan-data'."
  (let* ((chain (plist-get data :chain))
         (errors (plist-get data :errors))
         (plan (and (null errors)
                    (magit-dash-chain-create-plan
                     chain :land land :push push :origin origin :batch batch))))
    (list :valid (if errors :false t)
          :errors (vconcat errors)
          :warnings (vconcat (plist-get data :warnings))
          :base (plist-get data :base)
          :root (plist-get data :root)
          :tree (plist-get data :tree)
          :org (plist-get data :org)
          :plan_id (if plan (hitl-plan-id plan) :null)
          :record_file (if plan (magit-dash-chain-record-file plan) :null)
          :steps (if plan
                     (vconcat (mapcar (lambda (s) (magit-dash-chain--step-label (hitl-plan-step-target s)))
                                      (hitl-plan-steps plan)))
                   []))))

(defun magit-dash-chain-plan-json (repo-dir slug root &optional base land origin push batch)
  "Discover, validate and render the chain under ROOT; create the plan.
Return a JSON-ready plist with the rendered tree.  No plan is created
when validation finds errors.  REPO-DIR and SLUG name the repository.
With LAND non-nil, add land steps; with PUSH non-nil, add opt-in push
steps after all merges complete.  With BATCH non-nil, emit a single
`batch-update' step for the merge phase."
  (magit-dash-chain-plan-from-data
   (magit-dash-chain-plan-data repo-dir slug root base)
   land origin push batch))

(defun magit-dash-chain-resume-json (plan-id)
  "Resume chain plan PLAN-ID non-blockingly and return a JSON-ready plist.
Subject to approval gating; returns `:status' \"running\" immediately
when asynchronous execution is enabled.  Signals `user-error' instead
of silently falling back to synchronous execution on the main thread."
  (let ((plan (magit-dash-chain--plan plan-id)))
    (cond
     ((not (hitl-plan-approved-p plan))
      (list :status "awaiting_user_confirmation" :plan_id (hitl-plan-id plan)))
     ((not (and (hitl-plan-async-plan-p plan)
                magit-dash-chain-run-in-background
                (not magit-dash-chain--inline)))
      (user-error
       "Cannot resume chain plan %s asynchronously (requires an async plan and `magit-dash-chain-run-in-background')"
       (hitl-plan-id plan)))
     (t
      (magit-dash-chain-resume plan t)
      (list :plan_id (hitl-plan-id plan)
            :status (symbol-name (hitl-plan-status plan))
            :steps (magit-dash-chain--results-json plan)
            :record_file (magit-dash-chain-record-file plan))))))

(provide 'magit-dash-chain)

;;; magit-dash-chain.el ends here
