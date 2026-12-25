;;; magit-dash-mcp.el --- MCP tool integration for magit-dash -*- lexical-binding: t -*-

;; Author: tycho garen
;; Maintainer: tychoish
;; Version: 0.1
;; Keywords: vc, tools, magit, github, mcp
;; URL: https://github.com/tychoish/dot-emacs

;; This file is not part of GNU Emacs

;;; Commentary:

;; Provides asynchronous, non-blocking `mcpkit' tools for higher-level
;; `magit-dash' PR, worktree, and branch pruning operations:
;;   - `manage_worktrees'
;;   - `create_worktree_for_pr'
;;   - `clean_merged_worktrees'
;;   - `prune_branches'
;;   - `magit_dash_pr_status'
;;   - `magit_dash_pr_threads'
;;   - `magit_dash_pr_ci_failures'
;;   - `chain_plan' and `chain_resume' (PR chain merge plans, see `magit-dash-chain')
;;   - `stack_show' and `stack_sync' (local branch stacks, see `magit-dash-stack')
;;   - `branch_update', `branch_resolve' and `branch_verify' (bring one topic
;;     worktree up to date with its base, see `magit-dash-update')
;;
;; All tools register with `:async t'.  GitHub read queries use
;; `magit-dash-gh--run-process' directly; git/gh CLI operations run off the
;; main Emacs via `magit-dash-collect-run-background' (worker sprite when
;; configured, otherwise a detached `emacs --batch -Q' child process).
;;
;; `manage_worktrees' actions: list, create, delete, move, review.
;; Worktrees follow the `.wt' convention: `<repo>/.wt/<name>' (see
;; `magit-dash-pr-worktree-path-format'); PR worktrees are `.wt/pr-<n>'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'mcpkit)
(require 'magit-dash-gh)
(require 'magit-dash-pr)
(require 'magit-dash-pr-status)
(require 'magit-dash-gh-ci)
(require 'hitl-plan-mcp nil t)
(require 'magit-dash-worktree)
(require 'magit-dash-chain)
(require 'magit-dash-stack)
(require 'magit-dash-update)
(require 'magit-dash-collect)

(declare-function magit-dash-repo-name "magit-dash")
(declare-function magit-dash-repo-path "magit-dash")
(declare-function magit-dash-repo-repo "magit-dash")
(declare-function magit-dash-repo-worktree "magit-dash")
(declare-function magit-dash-pr--discover-worktrees "magit-dash-pr")
(declare-function magit-dash-pr-fetch-threads-graphql-async "magit-dash-pr")
(declare-function magit-dash-gh-ci-pr-failures-async "magit-dash-gh-ci")
(declare-function magit-dash-pr-status-collect-all-async "magit-dash-pr-status")
(declare-function magit-dash-pr-status-collect-scope-async "magit-dash-pr-status")
(declare-function magit-dash-chain-plan-data "magit-dash-chain")
(declare-function magit-dash-chain-plan-from-data "magit-dash-chain")
(declare-function magit-dash-chain-resume-json "magit-dash-chain")
(defvar magit-dash-repo-list)
(defvar magit-dash-pr-status-author)
(defvar magit-dash-chain-verify-command)

;;;; Service definition

(defvar magit-dash-mcp-service
  (or (mcpkit-get-service 'magit-dash)
      (mcpkit-define-service 'magit-dash
        :description "Magit Dash Git Worktree, PR, and Branch Management Service"))
  "The magit-dash `mcpkit-service' instance.")

;;;###autoload
(defun magit-dash-mcp-start ()
  "Start and register the `magit-dash' MCP service with the Emacs MCP server."
  (interactive)
  (mcpkit-start-service 'magit-dash :on-collision 'namespace))

(defun magit-dash-mcp-call-tool (tool-name &optional args timeout)
  "Invoke registered tool TOOL-NAME with ARGS plist and wait for its result.
TIMEOUT defaults to 30 seconds for asynchronous tools."
  (let* ((svc (mcpkit-get-service 'magit-dash))
         (tools (and svc (mcpkit-service-tools svc)))
         (tool (and tools (gethash tool-name tools))))
    (unless tool
      (error "Unknown magit-dash-mcp tool: %s" tool-name))
    (let ((called nil)
          (result nil)
          (err-msg nil)
          (deadline (+ (float-time) (or timeout 30))))
      (funcall (mcpkit-tool-handler tool)
               args
               (lambda (err res)
                 (setq called t)
                 (if err
                     (setq err-msg err)
                   (setq result res))))
      (while (and (not called) (< (float-time) deadline))
        (accept-process-output nil 0.01))
      (unless called
        (error "Tool %s timed out after %ss" tool-name (or timeout 30)))
      (when err-msg
        (error "%s" err-msg))
      result)))

;;;; Repository, PR, and background execution helpers

(defun magit-dash-mcp--run-background (fn args on-done done)
  "Run named worker FN with readable ARGS off the main Emacs.
Calls ON-DONE with the worker result on success, or invokes DONE with
an error string on failure."
  (magit-dash-collect-run-background
   fn args 'magit-dash-mcp
   (lambda (res)
     (condition-case err
         (funcall on-done res)
       (error (funcall done (error-message-string err) nil))))
   (lambda (msg)
     (funcall done msg nil))))

(defun magit-dash-mcp--resolve-repo-dir-local (repo)
  "Resolve REPO to a local directory using only in-memory state.
Does not invoke `git' or `gh'; may return a linked worktree path."
  (unless (and (stringp repo) (not (string-empty-p (string-trim repo))))
    (error "Repository argument `repo' is required"))
  (let* ((trimmed (string-trim repo))
         (expanded (expand-file-name trimmed))
         (local-dir
          (cond
           ((file-directory-p expanded)
            expanded)
           ((fboundp 'magit-dash-pr-dashboard--find-local-path)
            (or (magit-dash-pr-dashboard--find-local-path trimmed)
                (when-let* ((r (seq-find (lambda (it)
                                           (and (not (magit-dash-repo-worktree it))
                                                (or (equal (magit-dash-repo-name it) trimmed)
                                                    (equal (magit-dash-repo-repo it) trimmed))))
                                         (and (boundp 'magit-dash-repo-list) magit-dash-repo-list))))
                  (magit-dash-repo-path r))))
           (t nil))))
    (unless (and local-dir (file-directory-p local-dir))
      (error "Cannot resolve local repository directory for %s" repo))
    (expand-file-name local-dir)))

(defun magit-dash-mcp--resolve-repo-slug-local (repo repo-dir)
  "Resolve GitHub `owner/name' slug from REPO or REPO-DIR in memory only.
Returns nil when `git' would be needed to inspect the remote."
  (let ((trimmed (and (stringp repo) (string-trim repo))))
    (cond
     ((and trimmed
           (string-match-p "\\`[^/]+/[^/]+\\'" trimmed)
           (not (file-directory-p (expand-file-name trimmed))))
      trimmed)
     ((and repo-dir (boundp 'magit-dash-repo-list))
      (when-let* ((target (directory-file-name (expand-file-name repo-dir)))
                  (r (seq-find (lambda (it)
                                 (and (not (magit-dash-repo-worktree it))
                                      (equal (directory-file-name
                                              (expand-file-name (magit-dash-repo-path it)))
                                             target)))
                               magit-dash-repo-list)))
        (or (magit-dash-repo-repo r)
            (when (and (stringp (magit-dash-repo-name r))
                       (string-match-p "/" (magit-dash-repo-name r)))
              (magit-dash-repo-name r))))))))

(defun magit-dash-mcp--resolve-repo-dir (repo)
  "Resolve REPO to an absolute main repository directory.
REPO is a local path, an `owner/name' slug, or a registered repo name."
  (let ((local-dir (magit-dash-mcp--resolve-repo-dir-local repo)))
    (if (fboundp 'magit-dash-worktree-main-dir)
        (magit-dash-worktree-main-dir local-dir)
      local-dir)))

(defun magit-dash-mcp--resolve-repo-slug (repo repo-dir)
  "Resolve GitHub `owner/name' slug from REPO or REPO-DIR."
  (or (magit-dash-mcp--resolve-repo-slug-local repo repo-dir)
      (when repo-dir
        (let ((default-directory repo-dir))
          (let ((info (ignore-errors (magit-dash-gh--repo-info))))
            (when (and (plist-get info :owner) (plist-get info :repo))
              (format "%s/%s" (plist-get info :owner) (plist-get info :repo))))))))

(defun magit-dash-mcp--worker-resolve-slug (repo repo-dir)
  "Worker: resolve (MAIN-DIR . SLUG) for REPO and REPO-DIR."
  (let* ((main-dir (when repo-dir (magit-dash-mcp--resolve-repo-dir repo-dir)))
         (slug (magit-dash-mcp--resolve-repo-slug repo main-dir)))
    (cons main-dir slug)))

(defun magit-dash-mcp--with-repo-slug-async (repo on-ready on-error &optional require-dir)
  "Resolve REPO to (REPO-DIR . SLUG) without blocking the main thread.
Uses in-memory state first; only falls back to background `git' resolution
when the slug cannot be determined from REPO or `magit-dash-repo-list'.
Calls ON-READY with (REPO-DIR . SLUG) or ON-ERROR with a message."
  (condition-case err
      (let* ((repo-dir (if require-dir
                           (magit-dash-mcp--resolve-repo-dir-local repo)
                         (ignore-errors (magit-dash-mcp--resolve-repo-dir-local repo))))
             (slug (magit-dash-mcp--resolve-repo-slug-local repo repo-dir)))
        (cond
         (slug
          (funcall on-ready (cons repo-dir slug)))
         (repo-dir
          (magit-dash-collect-run-background
           #'magit-dash-mcp--worker-resolve-slug
           (list repo repo-dir)
           'magit-dash-mcp
           (lambda (pair)
             (if (or (cdr pair) (not require-dir))
                 (funcall on-ready pair)
               (funcall on-error (format "Cannot resolve repository slug for %s" repo))))
           on-error))
         (t
          (funcall on-error (format "Cannot resolve repository slug for %s" repo)))))
    (error (funcall on-error (error-message-string err)))))

(defun magit-dash-mcp--pr-context-async (repo number on-ready on-error)
  "Validate REPO and PR NUMBER asynchronously; call ON-READY with (DIR . SLUG)."
  (cond
   ((not (and repo (stringp repo) (not (string-empty-p (string-trim repo)))))
    (funcall on-error "Repository argument `repo' is required"))
   ((not (and (numberp number) (> number 0)))
    (funcall on-error "PR `number' must be a positive integer"))
   (t
    (magit-dash-mcp--with-repo-slug-async
     repo
     (lambda (pair)
       (if (cdr pair)
           (funcall on-ready pair)
         (funcall on-error (format "Cannot resolve repository slug for %s" repo))))
     on-error))))

(defun magit-dash-mcp--repo-dispatch-spec (repo)
  "Validate REPO and return readable plist (:repo-dir DIR :slug SLUG)."
  (let* ((repo-dir (magit-dash-mcp--resolve-repo-dir-local repo))
         (slug (magit-dash-mcp--resolve-repo-slug-local repo repo-dir)))
    (list :repo-dir repo-dir :slug slug)))

(defun magit-dash-mcp--worker-canonical-repo (spec)
  "Return (REPO-DIR . SLUG) from dispatch plist SPEC inside a worker."
  (let* ((raw-dir (plist-get spec :repo-dir))
         (repo-dir (magit-dash-mcp--resolve-repo-dir raw-dir))
         (slug (or (plist-get spec :slug)
                   (magit-dash-mcp--resolve-repo-slug raw-dir repo-dir)
                   (plist-get spec :repo)
                   repo-dir)))
    (cons repo-dir slug)))

;;;; Tool 1: manage_worktrees

(defun magit-dash-mcp--resolve-worktree-path (repo-dir path)
  "Resolve PATH to a worktree directory under REPO-DIR.
Absolute (or ~) paths are expanded as is; short names such as \"foo\"
or \"pr-42\" map to the configured layout (`<root>/.wt/<name>')."
  (if (or (file-name-absolute-p path) (string-prefix-p "~" path))
      (expand-file-name path)
    (magit-dash-pr--compute-worktree-path repo-dir path)))

(defun magit-dash-mcp--worktree-main-p (repo-dir path)
  "Return non-nil if PATH is the main checkout of REPO-DIR."
  (let ((main (alist-get 'path (car (magit-dash-gh--git-worktrees repo-dir)))))
    (or (magit-dash-pr--path-equal-p path repo-dir)
        (and main (magit-dash-pr--path-equal-p path main)))))

(defun magit-dash-mcp--worker-manage-worktrees (args)
  "Worker implementing `manage_worktrees' with ARGS plist."
  (pcase-let* ((`(,repo-dir . ,repo-slug) (magit-dash-mcp--worker-canonical-repo args))
               (action (or (plist-get args :action) "list")))
    (pcase action
      ("list"
       (let* ((with-prs (or (not (plist-member args :with_prs))
                            (not (memq (plist-get args :with_prs) '(nil :false :json-false)))))
              (entries (magit-dash-pr--discover-worktrees
                        repo-dir
                        :slug repo-slug
                        :with-prs with-prs
                        :no-fetch t
                        :include-main t
                        :include-missing t
                        :check-dirty t
                        :check-git-merged t
                        :ignore-pr-errors t))
              (items
               (seq-map
                (lambda (entry)
                  (list :path (plist-get entry :worktree)
                        :branch (or (plist-get entry :branch) :null)
                        :head (or (plist-get entry :head) :null)
                        :is_main (if (plist-get entry :is-main) t :false)
                        :dirty (if (plist-get entry :dirty) t :false)
                        :pr_number (or (plist-get entry :pr-number) :null)
                        :pr_state (or (plist-get entry :pr-state) :null)
                        :pr_merged (if (plist-get entry :pr-merged) t :false)))
                entries)))
         (list :repo_dir repo-dir
               :action "list"
               :worktrees (vconcat items))))
      ("create"
       (let* ((branch (plist-get args :branch))
              (_ (unless (and (stringp branch) (not (string-empty-p (string-trim branch))))
                   (error "Argument `branch' is required when action is \"create\"")))
              (wt-path (or (plist-get args :worktree_path)
                           (magit-dash-pr--compute-worktree-path
                            repo-dir (magit-dash-worktree-short-name branch))))
              (base-ref (plist-get args :base_ref))
              (created (magit-dash-worktree-create repo-dir wt-path branch base-ref)))
         (list :repo_dir repo-dir
               :action "create"
               :branch branch
               :worktree_path created)))
      ("delete"
       (let* ((wt-path (plist-get args :worktree_path))
              (_ (unless (and (stringp wt-path) (not (string-empty-p (string-trim wt-path))))
                   (error "Argument `worktree_path' is required when action is \"delete\""))))
         (setq wt-path (magit-dash-mcp--resolve-worktree-path repo-dir wt-path))
         (condition-case err
             (let ((magit-dash-worktree-unattended t))
               (when (magit-dash-mcp--worktree-main-p repo-dir wt-path)
                 (user-error "Refusing to delete the main worktree: %s" wt-path))
               (magit-dash-pr-delete-worktree wt-path repo-dir)
               (list :repo_dir repo-dir
                     :action "delete"
                     :worktree_path wt-path
                     :deleted t))
           (user-error
            (list :repo_dir repo-dir
                  :action "delete"
                  :worktree_path wt-path
                  :deleted :false
                  :refused t
                  :reason (error-message-string err))))))
      ("move"
       (let* ((old (plist-get args :worktree_path))
              (_ (unless (and (stringp old) (not (string-empty-p (string-trim old))))
                   (error "Argument `worktree_path' is required when action is \"move\"")))
              (old (magit-dash-mcp--resolve-worktree-path repo-dir old))
              (new-path (plist-get args :new_path))
              (new-name (plist-get args :new_name))
              (pr-num (plist-get args :pr_number))
              (new (cond
                    ((and (stringp new-path) (not (string-empty-p new-path)))
                     (magit-dash-mcp--resolve-worktree-path repo-dir new-path))
                    ((and (stringp new-name) (not (string-empty-p new-name)))
                     (magit-dash-pr--compute-worktree-path repo-dir new-name))
                    (pr-num
                     (magit-dash-pr--compute-worktree-path
                      repo-dir (format "pr-%d" pr-num)))
                    (t (error "One of `new_path', `new_name' or `pr_number' is required when action is \"move\"")))))
         (when (magit-dash-mcp--worktree-main-p repo-dir old)
           (user-error "Refusing to move the main worktree: %s" old))
         (unless (file-directory-p old)
           (user-error "Worktree does not exist: %s" old))
         (when (file-exists-p new)
           (user-error "Destination worktree path already exists: %s" new))
         (let ((moved (magit-dash-pr--move-worktree repo-dir old new)))
           (unless moved
             (user-error "Failed to move worktree %s to %s" old new))
           (list :repo_dir repo-dir
                 :action "move"
                 :old_path old
                 :worktree_path moved))))
      ("review"
       (let ((res (magit-dash-pr-review-worktrees repo-dir nil)))
         (list :repo_dir repo-dir
               :action "review"
               :renamed (or (plist-get res :renamed) 0)
               :deleted (or (plist-get res :deleted) 0)
               :matching (or (plist-get res :matching) 0)
               :skipped (or (plist-get res :skipped) 0))))
      (_
       (error "Unsupported manage_worktrees action: %s" action)))))

(mcpkit-register-tool "manage_worktrees" 'magit-dash
  :description "List, create, delete, move, or review git worktrees for a repository.
Worktrees live under `<repo>/.wt/<name>' by convention (PR worktrees are
`.wt/pr-<n>').  create: new branch (required `branch'; `worktree_path'
defaults to .wt/<branch without prefix/>, `base_ref' to the default
branch).  delete: `worktree_path' may be a short name like \"pr-42\".
move: `worktree_path' (existing) to `new_path', `new_name' (.wt/<name>)
or `pr_number' (.wt/pr-<n>)."
  :async t
  :input-schema
  '(:type "object"
    :properties (:repo (:type "string"
                        :description "Local repository path, owner/repo slug, or registered repo name.")
                 :action (:type "string"
                          :enum ["list" "create" "delete" "move" "review"]
                          :description "Worktree action: list (default), create, delete, move, or review.")
                 :branch (:type "string"
                          :description "Branch name (required for action=create).")
                 :worktree_path (:type "string"
                                 :description "Worktree path or short name under .wt (optional for create; required for delete and move).")
                 :new_path (:type "string"
                            :description "Destination path for action=move.")
                 :new_name (:type "string"
                            :description "Destination short name for action=move (becomes <root>/.wt/<name>).")
                 :pr_number (:type "integer"
                             :description "For action=move, move to <root>/.wt/pr-<n>.")
                 :base_ref (:type "string"
                            :description "Base ref when creating a new branch worktree (optional).")
                 :with_prs (:type "boolean"
                            :description "For action=list: look up PR number/state through GitHub (default true).  False skips the network round trip and leaves the PR fields null."))
    :required ["repo"])
  (let* ((repo (plist-get args :repo))
         (spec (append args (magit-dash-mcp--repo-dispatch-spec repo))))
    (magit-dash-mcp--run-background
     #'magit-dash-mcp--worker-manage-worktrees
     (list spec)
     (lambda (res) (funcall done nil res))
     done)))

;;;; Tool 2: create_worktree_for_pr

(defun magit-dash-mcp--worker-create-worktree-for-pr (args)
  "Worker implementing `create_worktree_for_pr' with ARGS plist."
  (pcase-let* ((`(,repo-dir . ,repo-slug) (magit-dash-mcp--worker-canonical-repo args))
               (pr-number (plist-get args :pr_number))
               (pr-numbers (append (when pr-number (list pr-number))
                                   (seq-into (plist-get args :pr_numbers) 'list)))
               (all-open (or (eq (plist-get args :all_open) t)
                             (null pr-numbers))))
    (if (not all-open)
        (let ((created-paths nil)
              (failed 0))
          (dolist (num (seq-uniq pr-numbers))
            (let* ((pr (and repo-slug (magit-dash-pr--fetch-pr repo-slug num repo-dir)))
                   (existing-wt (when pr
                                  (alist-get 'path (magit-dash-pr--find-corroborated-worktree
                                                    repo-dir num pr repo-slug))))
                   (entry (list :number num :repo repo-slug :pr pr :repo-dir repo-dir)))
              (if (and existing-wt (file-directory-p existing-wt))
                  (push (list :pr_number num :worktree_path existing-wt :status "existing") created-paths)
                (let ((wt-path (condition-case nil
                                   (magit-dash-pr--create-worktree-for-entry entry nil)
                                 (error nil))))
                  (if wt-path
                      (push (list :pr_number num :worktree_path wt-path :status "created") created-paths)
                    (cl-incf failed))))))
          (setq created-paths (nreverse created-paths))
          (list :repo_dir repo-dir
                :repo repo-slug
                :created (seq-count (lambda (x) (equal (plist-get x :status) "created")) created-paths)
                :existing (seq-count (lambda (x) (equal (plist-get x :status) "existing")) created-paths)
                :failed failed
                :worktree_path (if (= (length created-paths) 1)
                                   (plist-get (car created-paths) :worktree_path)
                                 :null)
                :worktrees (vconcat created-paths)))
      ;; Create worktrees for all open PRs in repo-dir
      (magit-dash-pr-review-worktrees repo-dir nil)
      (let* ((open-prs (magit-dash-pr--fetch-repo-prs repo-slug "open" repo-dir))
             (wts (magit-dash-gh--git-worktrees repo-dir))
             (created 0)
             (existing 0)
             (failed 0)
             (worktree-results nil))
        (dolist (pr open-prs)
          (let* ((num (map-elt pr 'number))
                 (expected-path (magit-dash-pr--compute-worktree-path repo-dir (format "pr-%d" num)))
                 (matched-wt (or (magit-dash-pr--find-corroborated-worktree repo-dir num pr repo-slug)
                                 (seq-find
                                  (lambda (wt)
                                    (let ((wt-path (alist-get 'path wt)))
                                      (and wt-path
                                           (not (magit-dash-pr--path-equal-p wt-path repo-dir))
                                           (magit-dash-pr--worktree-branch-matches-pr-p
                                            wt pr repo-dir num repo-slug)
                                           (or (magit-dash-pr--path-equal-p wt-path expected-path)
                                               (equal (magit-dash-pr--match-worktree-corroborated
                                                       wt (list pr) repo-slug repo-dir t)
                                                      pr)))))
                                  wts))))
            (if matched-wt
                (let ((wt-path (if (consp matched-wt) (alist-get 'path matched-wt) matched-wt)))
                  (cl-incf existing)
                  (push (list :pr_number num
                              :worktree_path wt-path
                              :status "existing")
                        worktree-results))
              (let* ((entry (list :number num :repo repo-slug :pr pr :repo-dir repo-dir))
                     (wt-path (condition-case nil
                                  (magit-dash-pr--create-worktree-for-entry entry nil)
                                (error nil))))
                (if wt-path
                    (progn
                      (cl-incf created)
                      (push (list :pr_number num
                                  :worktree_path wt-path
                                  :status "created")
                            worktree-results))
                  (cl-incf failed))))))
        (list :repo_dir repo-dir
              :repo repo-slug
              :created created
              :existing existing
              :failed failed
              :worktrees (vconcat (nreverse worktree-results)))))))

(mcpkit-register-tool "create_worktree_for_pr" 'magit-dash
  :description "Create git worktree(s) for a specific PR, a list of PRs, or all open PRs in a repository."
  :async t
  :input-schema
  '(:type "object"
    :properties (:repo (:type "string"
                        :description "Local repository path, owner/repo slug, or registered repo name.")
                 :pr_number (:type "integer"
                             :description "Single pull request number to create a worktree for.")
                 :pr_numbers (:type "array"
                              :items (:type "integer")
                              :description "Multiple pull request numbers to create worktrees for.")
                 :all_open (:type "boolean"
                            :description "When true (or when no PR numbers are given), create worktrees for all open PRs."))
    :required ["repo"])
  (let* ((repo (plist-get args :repo))
         (spec (append args (magit-dash-mcp--repo-dispatch-spec repo))))
    (magit-dash-mcp--run-background
     #'magit-dash-mcp--worker-create-worktree-for-pr
     (list spec)
     (lambda (res) (funcall done nil res))
     done)))

;;;; Tool 3: clean_merged_worktrees

(defun magit-dash-mcp--worker-clean-merged-worktrees (args)
  "Worker implementing `clean_merged_worktrees' with ARGS plist."
  (pcase-let* ((`(,repo-dir . ,repo-slug) (magit-dash-mcp--worker-canonical-repo args))
               (pr-numbers (seq-into (plist-get args :pr_numbers) 'list)))
    (if pr-numbers
        (let ((deleted 0)
              (skipped 0))
          (dolist (num pr-numbers)
            (let* ((entry (list :number num :repo repo-slug :pr nil :repo-dir repo-dir))
                   (res (magit-dash-pr--clean-worktree-for-entry entry nil)))
              (cond
               ((eq res :deleted) (cl-incf deleted))
               ((eq res :skipped) (cl-incf skipped))
               ((listp res)
                (setq deleted (+ deleted (or (plist-get res :deleted) 0))
                      skipped (+ skipped (or (plist-get res :skipped) 0)))))))
          (list :repo_dir repo-dir
                :deleted deleted
                :skipped skipped))
      (let ((res (magit-dash-pr-clean-merged-worktrees repo-dir nil)))
        (list :repo_dir repo-dir
              :deleted (or (plist-get res :deleted) 0)
              :skipped (or (plist-get res :skipped) 0))))))

(mcpkit-register-tool "clean_merged_worktrees" 'magit-dash
  :description "Clean up local git worktrees whose associated pull requests have been merged or closed."
  :async t
  :input-schema
  '(:type "object"
    :properties (:repo (:type "string"
                        :description "Local repository path, owner/repo slug, or registered repo name.")
                 :pr_numbers (:type "array"
                              :items (:type "integer")
                              :description "Optional specific PR numbers to clean worktrees for."))
    :required ["repo"])
  (let* ((repo (plist-get args :repo))
         (spec (append args (magit-dash-mcp--repo-dispatch-spec repo))))
    (magit-dash-mcp--run-background
     #'magit-dash-mcp--worker-clean-merged-worktrees
     (list spec)
     (lambda (res) (funcall done nil res))
     done)))

;;;; Tool 4: prune_branches

(defun magit-dash-mcp--worker-prune-branches (args)
  "Worker implementing `prune_branches' with ARGS plist."
  (pcase-let* ((`(,repo-dir . ,_repo-slug) (magit-dash-mcp--worker-canonical-repo args))
               (dry-run (eq (plist-get args :dry_run) t))
               (clean-wts (if (plist-member args :clean_worktrees_first)
                              (not (memq (plist-get args :clean_worktrees_first)
                                         '(nil :false :json-false)))
                            t))
               (wt-res (when (and clean-wts (not dry-run))
                         (magit-dash-pr-clean-merged-worktrees repo-dir nil)))
               (default-directory repo-dir)
               (def-branch (ignore-errors (magit-dash-gh--default-branch)))
               (candidates (magit-dash-gh--prune-scan))
               (branch-names (seq-map #'car candidates))
               (del-res (when (and branch-names (not dry-run))
                          (magit-dash-gh--prune-delete-branches branch-names repo-dir nil))))
    (list :repo_dir repo-dir
          :default_branch (or def-branch "main")
          :dry_run (if dry-run t :false)
          :candidate_branches (vconcat branch-names)
          :deleted_count (if dry-run 0 (or (plist-get del-res :deleted) 0))
          :skipped_count (if dry-run 0 (or (plist-get del-res :skipped) 0))
          :skipped_details (vconcat (and (not dry-run) (plist-get del-res :details)))
          :worktrees_cleaned (if wt-res (or (plist-get wt-res :deleted) 0) 0))))

(mcpkit-register-tool "prune_branches" 'magit-dash
  :description "Scan and prune local branches whose PRs are merged/closed or merged into the default branch, optionally cleaning merged worktrees first."
  :async t
  :input-schema
  '(:type "object"
    :properties (:repo (:type "string"
                        :description "Local repository path, owner/repo slug, or registered repo name.")
                 :dry_run (:type "boolean"
                           :description "When true, only scan and return candidate branches without deleting them.")
                 :clean_worktrees_first (:type "boolean"
                                         :description "When true (default), clean merged worktrees before pruning branches."))
    :required ["repo"])
  (let* ((repo (plist-get args :repo))
         (spec (append args (magit-dash-mcp--repo-dispatch-spec repo))))
    (magit-dash-mcp--run-background
     #'magit-dash-mcp--worker-prune-branches
     (list spec)
     (lambda (res) (funcall done nil res))
     done)))

;;;; Tool 5: magit_dash_pr_status

(defun magit-dash-mcp--json-value (value)
  "Return VALUE converted for JSON: symbols to strings, nil to `:null'."
  (cond ((null value) :null)
        ((eq value t) t)
        ((keywordp value) (substring (symbol-name value) 1))
        ((symbolp value) (symbol-name value))
        (t value)))

(defun magit-dash-mcp--pr-json (pr)
  "Return PR (a plist with `:tracking') as a JSON-serializable plist."
  (let ((tr (plist-get pr :tracking)))
    (list :number (plist-get pr :number)
          :repo (magit-dash-mcp--json-value (plist-get pr :repo))
          :title (magit-dash-mcp--json-value (plist-get pr :title))
          :url (magit-dash-mcp--json-value (plist-get pr :url))
          :branch (magit-dash-mcp--json-value (plist-get pr :branch))
          :base (magit-dash-mcp--json-value (plist-get pr :base))
          :state (magit-dash-mcp--json-value (plist-get pr :state))
          :draft (if (plist-get pr :draft) t :false)
          :bucket (magit-dash-mcp--json-value (plist-get pr :bucket))
          :approvals (or (plist-get pr :approvals) 0)
          :changes_requested (or (plist-get pr :changes-requested) 0)
          :requested (vconcat (plist-get pr :requested))
          :ci (magit-dash-mcp--json-value (plist-get pr :ci))
          :failing (vconcat (mapcar (lambda (f) (if (consp f) (car f) f))
                                    (plist-get pr :failing)))
          :threads_open (or (plist-get pr :threads-open) 0)
          :threads_outdated (or (plist-get pr :threads-outdated) 0)
          :ticket (magit-dash-mcp--json-value (plist-get pr :ticket))
          :tracking
          (list :last_seen (magit-dash-mcp--json-value (plist-get tr :last-seen))
                :previous_bucket (magit-dash-mcp--json-value (plist-get tr :previous-bucket))
                :delta_type (magit-dash-mcp--json-value (plist-get tr :delta-type))
                :delta_reason (magit-dash-mcp--json-value (plist-get tr :delta-reason))
                :action_summary (magit-dash-mcp--json-value (plist-get tr :action-summary))
                :failing_checks (vconcat (plist-get tr :failing-checks))
                :threads_open (or (plist-get tr :threads-open) 0)
                :approvals (or (plist-get tr :approvals) 0)
                :stack_parent (magit-dash-mcp--json-value (plist-get tr :stack-parent))
                :ticket (magit-dash-mcp--json-value (plist-get tr :ticket))))))

(mcpkit-register-tool "magit_dash_pr_status" 'magit-dash
  :description "Return the author's open PRs classified into next-step buckets, with tracking deltas since the previous call. Without `repo', covers all repositories. Returns data only; writes no files. Read-only by default: the tracking cache is advanced (consuming deltas) only when `commit' is true."
  :async t
  :input-schema
  '(:type "object"
    :properties (:repo (:type "string"
                        :description "Optional local repository path, owner/repo slug, or registered repo name. Omit for all repositories.")
                :commit (:type "boolean"
                         :description "When true, record this snapshot so the next call reports deltas against it. Default false: inspection does not mutate tracking state."))
    :required [])
  (let* ((repo (plist-get args :repo))
         (commit (eq (plist-get args :commit) t))
         (all (or (null repo) (and (stringp repo) (string-empty-p (string-trim repo)))))
         (finish (lambda (repo-slug prs)
                   (condition-case err
                       (let* ((norm (if repo-slug
                                        (seq-map (lambda (pr)
                                                   (if (plist-get pr :repo)
                                                       pr
                                                     (plist-put (copy-sequence pr) :repo repo-slug)))
                                                 prs)
                                      prs))
                              (tracked (mapcar #'magit-dash-pr-attach-tracking norm)))
                         (when commit
                           (magit-dash-pr-commit-tracking norm))
                         (funcall done nil
                                  (list :repo (or repo-slug :null)
                                        :count (length tracked)
                                        :fingerprint (magit-dash-pr-tracking-fingerprint norm)
                                        :prs (vconcat (mapcar #'magit-dash-mcp--pr-json tracked)))))
                     (error (funcall done (error-message-string err) nil)))))
         (on-err (lambda (msg) (funcall done msg nil))))
    (if all
        (magit-dash-pr-status-collect-all-async
         (lambda (prs) (funcall finish nil prs))
         on-err)
      (magit-dash-mcp--with-repo-slug-async
       repo
       (lambda (pair)
         (let ((repo-dir (car pair))
               (repo-slug (or (cdr pair) repo)))
           (magit-dash-pr-status-collect-scope-async
            (list :type 'repo :value repo-slug :author magit-dash-pr-status-author)
            (lambda (prs) (funcall finish repo-slug prs))
            on-err
            repo-dir)))
       on-err
       t))))

(mcpkit-register-tool "magit_dash_pr_threads" 'magit-dash
  :description "Fetch unresolved review threads for a pull request (author, path, body, outdated status). Text returned from GitHub is marked untrusted. Thread count is capped at `limit' (max 50, default 20) and comment text is bounded."
  :async t
  :input-schema
  '(:type "object"
    :properties (:repo (:type "string"
                        :description "Repository path, owner/repo slug, or registered repo name.")
                :number (:type "integer"
                         :description "Pull request number.")
                :limit (:type "integer"
                        :description "Maximum number of unresolved threads to return (default 20, max 50).")
                :max_chars (:type "integer"
                            :description "Maximum characters per comment body (default 1000)."))
    :required ["repo" "number"])
  (let ((repo (plist-get args :repo))
        (number (plist-get args :number))
        (limit (plist-get args :limit))
        (max-chars (plist-get args :max_chars))
        (fail (lambda (msg) (funcall done nil (list :error msg)))))
    (magit-dash-mcp--pr-context-async
     repo number
     (lambda (ctx)
       (let ((repo-dir (car ctx))
             (slug (cdr ctx)))
         (magit-dash-pr-fetch-threads-graphql-async
          slug number
          (lambda (threads)
            (funcall done nil
                     (list :repo slug
                           :number number
                           :untrusted t
                           :count (length threads)
                           :threads (vconcat threads))))
          fail
          limit max-chars repo-dir)))
     fail)))

(mcpkit-register-tool "magit_dash_pr_ci_failures" 'magit-dash
  :description "Fetch failing checks and a bounded failed-step log tail for a pull request. Text returned from GitHub is marked untrusted. Log tail is capped at `tail_lines' (max 200, default 100)."
  :async t
  :input-schema
  '(:type "object"
    :properties (:repo (:type "string"
                        :description "Repository path, owner/repo slug, or registered repo name.")
                :number (:type "integer"
                         :description "Pull request number.")
                :tail_lines (:type "integer"
                             :description "Maximum lines of failed log tail (default 100, max 200)."))
    :required ["repo" "number"])
  (let ((repo (plist-get args :repo))
        (number (plist-get args :number))
        (tail-lines (plist-get args :tail_lines))
        (fail (lambda (msg) (funcall done nil (list :error msg)))))
    (magit-dash-mcp--pr-context-async
     repo number
     (lambda (ctx)
       (magit-dash-gh-ci-pr-failures-async
        (cdr ctx) number
        (lambda (res) (funcall done nil res))
        fail
        tail-lines (car ctx)))
     fail)))

;;;; Tools 6-7: chain_plan, chain_resume

(defun magit-dash-mcp--worker-chain-plan-data (spec)
  "Worker: discover, validate, and render a PR chain without creating a plan."
  (pcase-let* ((`(,repo-dir . ,slug) (magit-dash-mcp--worker-canonical-repo spec))
               (base (plist-get spec :base)))
    (magit-dash-chain-plan-data
     repo-dir slug (plist-get spec :root)
     (and (stringp base) (not (string-empty-p base)) base))))

(mcpkit-register-tool "chain_plan" 'magit-dash
  :description "Discover and validate a chain or tree of dependent PRs (PR base -> head edges) under a root PR or branch, render it, and create a hitl-plan (domain magit-dash-chain) that merges parent/base branches into each child with --no-ff merge commits in topological order. Never rebases. Nothing is executed and nothing is pushed by default; with push=true the plan adds opt-in push steps at the end after all merges complete, with batch=true the merge phase uses one batch-update step, and with land=true the plan contains push/merge-PR steps (both need plan approval). No plan is created when validation fails. Execute with hitl plan_execute (needs approval) and poll hitl plan_status (summary mode)."
  :async t
  :input-schema
  '(:type "object"
    :properties (:repo (:type "string"
                        :description "Local repository path, owner/repo slug, or registered repo name.")
                :root (:type "string"
                       :description "Root of the chain: PR number or branch name.")
                :base (:type "string"
                       :description "Optional branch the chain lands on (default: the root PR's base).")
                :land (:type "boolean"
                       :description "Also add explicit push + gh pr merge steps (default false).")
                :push (:type "boolean"
                       :description "Opt-in: push merged branches at the end after all merges complete (default false).")
                :batch (:type "boolean"
                        :description "Use a single batch-update step for the merge phase (default false)."))
    :required ["repo" "root"])
  (let* ((repo (plist-get args :repo))
         (spec (append args (magit-dash-mcp--repo-dispatch-spec repo)))
         (land (eq (plist-get args :land) t))
         (push-p (eq (plist-get args :push) t))
         (batch (eq (plist-get args :batch) t)))
    (magit-dash-mcp--run-background
     #'magit-dash-mcp--worker-chain-plan-data
     (list spec)
     (lambda (data)
       (funcall done nil
                (magit-dash-chain-plan-from-data data land 'mcp push-p batch)))
     done)))

(mcpkit-register-tool "chain_resume" 'magit-dash
  :description "Resume a chain plan after a halt (typically a merge conflict): retries failed/blocked steps, finishing an in-progress merge once its conflicts are resolved, then continues with the remaining steps asynchronously and returns status running immediately. Prefer hitl plan_execute to drive execution and hitl plan_status (summary mode) to monitor. Refuses to run when async execution is unavailable instead of blocking."
  :async t
  :task-support 'optional
  :input-schema
  '(:type "object"
    :properties (:plan_id (:type "string" :description "Chain plan id."))
    :required ["plan_id"])
  (funcall done nil (magit-dash-chain-resume-json (plist-get args :plan_id))))

;;;; Tools 8-9: stack_show, stack_sync

(defun magit-dash-mcp--stack-args (args)
  "Return (REPO-DIR PREFIX BASE) from tool ARGS, signalling on bad input."
  (let ((prefix (plist-get args :prefix))
        (base (plist-get args :base)))
    (unless (and (stringp prefix) (not (string-empty-p (string-trim prefix))))
      (error "Argument `prefix' is required"))
    (list (magit-dash-mcp--resolve-repo-dir (plist-get args :repo))
          prefix
          (and (stringp base) (not (string-empty-p base)) base))))

(defun magit-dash-mcp--stack-discover (repo-dir prefix base)
  "Discover the stack of PREFIX in REPO-DIR on BASE, writing nothing."
  (let* ((slug (ignore-errors (magit-dash-mcp--resolve-repo-slug repo-dir repo-dir)))
         (prs (and slug (ignore-errors (magit-dash-chain-fetch-prs slug repo-dir)))))
    (magit-dash-stack-discover repo-dir prefix base prs t)))

(defun magit-dash-mcp--stack-tree (stack)
  "Render STACK as an ASCII tree string via `magit-dash-chain-render-ascii'.
Each bottom's subtree is rendered as a chain whose node :state carries the
commit count and drift; the base line is shown once."
  (let ((base (plist-get stack :base))
        (blocks nil))
    (dolist (bottom (magit-dash-stack--bottoms stack))
      (let* ((chain (magit-dash-stack-to-chain stack (plist-get bottom :branch)))
             (nodes (mapcar
                     (lambda (cn)
                       (let ((n (magit-dash-stack--node stack (plist-get cn :branch))))
                         (append cn
                                 (list :state
                                       (format "%s%s"
                                               (magit-dash-stack--commit-word
                                                (magit-dash-stack--own-count n))
                                               (if (plist-get n :drift)
                                                   (format ", behind %d" (plist-get n :drift))
                                                 ""))))))
                     (plist-get chain :nodes)))
             (text (magit-dash-chain-render-ascii (plist-put chain :nodes nodes))))
        (push (if blocks (cdr (split-string text "\n" t)) (split-string text "\n" t)) blocks)))
    (string-join (if blocks
                     (apply #'append (nreverse blocks))
                   (list (format "%s (base)" base)))
                 "\n")))

(defun magit-dash-mcp--stack-node-json (n)
  "Return the JSON-ready plist for stack node N."
  (let ((commits (plist-get n :commits)))
    (list :branch (plist-get n :branch)
          :parent (magit-dash-mcp--json-value (plist-get n :parent))
          :parent_source (magit-dash-mcp--json-value (plist-get n :parent-source))
          :tip (magit-dash-mcp--json-value (plist-get n :tip))
          :worktree (magit-dash-mcp--json-value (plist-get n :worktree))
          :drift (or (plist-get n :drift) 0)
          :ahead (or (plist-get n :ahead) 0)
          :commit_count (magit-dash-stack--own-count n)
          :merge_commits (length (seq-filter (lambda (c) (plist-get c :merge)) commits))
          :lines_added (apply #'+ (mapcar (lambda (c) (or (plist-get c :added) 0)) commits))
          :lines_removed (apply #'+ (mapcar (lambda (c) (or (plist-get c :removed) 0)) commits)))))

(defun magit-dash-mcp--worker-stack-show (spec)
  "Worker implementing `stack_show' with dispatch plist SPEC."
  (pcase-let* ((`(,repo-dir . ,_slug) (magit-dash-mcp--worker-canonical-repo spec))
               (prefix (plist-get spec :prefix))
               (base (let ((b (plist-get spec :base)))
                       (and (stringp b) (not (string-empty-p b)) b)))
               (stack (magit-dash-mcp--stack-discover repo-dir prefix base)))
    (list :base (plist-get stack :base)
          :prefix prefix
          :nodes (vconcat (mapcar #'magit-dash-mcp--stack-node-json (plist-get stack :nodes)))
          :problems (vconcat (plist-get stack :problems))
          :tree (magit-dash-mcp--stack-tree stack)
          :dot (magit-dash-stack-dot stack)
          :mermaid (magit-dash-stack-mermaid stack))))

(defun magit-dash-mcp--worker-stack-sync-data (spec)
  "Worker discovering and validating a branch stack without creating a plan."
  (pcase-let* ((`(,repo-dir . ,_slug) (magit-dash-mcp--worker-canonical-repo spec))
               (prefix (plist-get spec :prefix))
               (base (let ((b (plist-get spec :base)))
                       (and (stringp b) (not (string-empty-p b)) b)))
               (root (let ((r (plist-get spec :root)))
                       (and (stringp r) (not (string-empty-p r)) r)))
               (stack (magit-dash-mcp--stack-discover repo-dir prefix base))
               (chain (and (cdr (plist-get stack :nodes))
                           (magit-dash-chain-validate (magit-dash-stack-to-chain stack root))))
               (errors (if chain
                           (plist-get chain :errors)
                         (list "Nothing to sync: the stack has fewer than two branches"))))
    (list :chain chain
          :errors errors
          :warnings (and chain (plist-get chain :warnings))
          :problems (plist-get stack :problems)
          :tree (magit-dash-mcp--stack-tree stack))))

(mcpkit-register-tool "stack_show" 'magit-dash
  :description "Show a stack of dependent local branches matching a glob prefix (for example \"feature/*\"): each branch's parent, worktree, drift (commits of its parent it lacks), commit counts and line totals, plus an ASCII tree and dot and mermaid graphs. Read-only: writes no files and no git config."
  :async t
  :input-schema
  '(:type "object"
    :properties (:repo (:type "string"
                        :description "Local repository path, owner/repo slug, or registered repo name.")
                :prefix (:type "string"
                         :description "Branch glob selecting the stack, e.g. feature/*.")
                :base (:type "string"
                       :description "Optional base branch (default main or master; origin/main equals main)."))
    :required ["repo" "prefix"])
  (let ((prefix (plist-get args :prefix)))
    (unless (and (stringp prefix) (not (string-empty-p (string-trim prefix))))
      (error "Argument `prefix' is required"))
    (let ((spec (append args (magit-dash-mcp--repo-dispatch-spec (plist-get args :repo)))))
      (magit-dash-mcp--run-background
       #'magit-dash-mcp--worker-stack-show
       (list spec)
       (lambda (res) (funcall done nil res))
       done))))

(mcpkit-register-tool "stack_sync" 'magit-dash
  :description "Create a chain plan (domain magit-dash-chain, origin mcp) that merges each parent branch of a local branch stack forward into its children with --no-ff merge commits. Nothing is executed and nothing is pushed by default (with push=true, opt-in push steps run at the end after all merges complete) or rebased; the plan needs user approval, then run it with hitl plan_execute and resume after a conflict with chain_resume. Returns the plan id and record file. No plan is created when validation fails."
  :async t
  :input-schema
  '(:type "object"
    :properties (:repo (:type "string"
                        :description "Local repository path, owner/repo slug, or registered repo name.")
                :prefix (:type "string"
                         :description "Branch glob selecting the stack, e.g. feature/*.")
                :base (:type "string"
                       :description "Optional base branch (default main or master).")
                :root (:type "string"
                       :description "Optional bottom branch whose subtree to sync; required when the stack has several bottoms.")
                :push (:type "boolean"
                       :description "Opt-in: push merged branches at the end after all merges complete (default false)."))
    :required ["repo" "prefix"])
  (let ((prefix (plist-get args :prefix))
        (push-p (eq (plist-get args :push) t)))
    (unless (and (stringp prefix) (not (string-empty-p (string-trim prefix))))
      (error "Argument `prefix' is required"))
    (let ((spec (append args (magit-dash-mcp--repo-dispatch-spec (plist-get args :repo)))))
      (magit-dash-mcp--run-background
       #'magit-dash-mcp--worker-stack-sync-data
       (list spec)
       (lambda (data)
         (let* ((errors (plist-get data :errors))
                (chain (plist-get data :chain))
                (plan (and (null errors)
                           (magit-dash-chain-create-plan
                            chain :origin 'mcp :push push-p))))
           (funcall done nil
                    (list :valid (if errors :false t)
                          :errors (vconcat errors)
                          :warnings (vconcat (plist-get data :warnings))
                          :problems (vconcat (plist-get data :problems))
                          :tree (plist-get data :tree)
                          :plan_id (if plan (hitl-plan-id plan) :null)
                          :record_file (if plan (magit-dash-chain-record-file plan) :null)
                          :steps (if plan
                                     (vconcat (mapcar (lambda (s)
                                                        (magit-dash-chain--step-label
                                                         (hitl-plan-step-target s)))
                                                      (hitl-plan-steps plan)))
                                   [])))))
       done))))

;;;; Tools 10-12: branch_update, branch_resolve, branch_verify

(defun magit-dash-mcp--worktree-dir-local (args &optional key)
  "Validate worktree args in memory and return a readable dispatch plist."
  (let ((wt (plist-get args (or key :worktree)))
        (repo (plist-get args :repo)))
    (unless (and (stringp wt) (not (string-empty-p (string-trim wt))))
      (error "Argument `%s' is required" (substring (symbol-name (or key :worktree)) 1)))
    (if (or (file-name-absolute-p wt) (string-prefix-p "~" wt))
        (let ((dir (expand-file-name wt)))
          (unless (file-directory-p dir)
            (error "Worktree does not exist: %s" dir))
          (list :wt wt :repo-dir nil))
      (unless (and (stringp repo) (not (string-empty-p (string-trim repo))))
        (error "A short worktree name needs `repo'"))
      (list :wt wt :repo-dir (magit-dash-mcp--resolve-repo-dir-local repo)))))

(defun magit-dash-mcp--worktree-dir-from-spec (spec)
  "Resolve worktree dispatch plist SPEC to an absolute existing directory."
  (let* ((wt (plist-get spec :wt))
         (raw-repo (plist-get spec :repo-dir))
         (dir (if (or (file-name-absolute-p wt) (string-prefix-p "~" wt))
                  (expand-file-name wt)
                (magit-dash-mcp--resolve-worktree-path
                 (magit-dash-mcp--resolve-repo-dir raw-repo) wt))))
    (unless (file-directory-p dir)
      (error "Worktree does not exist: %s" dir))
    dir))

(defun magit-dash-mcp--worktree-dir (args &optional key)
  "Return the absolute worktree directory named by ARGS under KEY.
KEY defaults to :worktree.  An absolute (or ~) path is used as is; a short
name such as \"pr-42\" needs `repo' and maps to `<root>/.wt/<name>'."
  (magit-dash-mcp--worktree-dir-from-spec (magit-dash-mcp--worktree-dir-local args key)))

(defun magit-dash-mcp--update-json (res)
  "Return the `branch_update' result plist RES as JSON-ready data."
  (if (plist-get res :error)
      res
    (let ((out nil))
      (cl-loop for (k v) on res by #'cddr
               do (setq out
                        (append out
                                (list (if (eq k :stashed-files)
                                          :stashed_files
                                        k)
                                      (cond
                                       ((eq k :conflicts)
                                        (vconcat
                                         (mapcar
                                          (lambda (c)
                                            (let ((cs (plist-get c :conflicts)))
                                              (append (list :file (plist-get c :file)
                                                            :kind (plist-get c :kind)
                                                            :hunks (plist-get c :hunks))
                                                      (and cs (list :conflicts (vconcat cs))))))
                                          v)))
                                       ((eq k :stashed-files) (vconcat v))
                                       ((memq k '(:outcome)) (magit-dash-mcp--json-value v))
                                       ((memq k '(:rerere :merging :dirty :stashed))
                                        (if v t :false))
                                       (t (or v :null)))))))
      out)))

(defun magit-dash-mcp--worker-branch-update (spec)
  "Worker implementing `branch_update' with dispatch plist SPEC."
  (let* ((magit-dash-worktree-unattended t)
         (wt-specs (plist-get spec :wt-specs))
         (many (plist-get spec :many))
         (dirs (mapcar #'magit-dash-mcp--worktree-dir-from-spec wt-specs))
         (opts (plist-get spec :opts)))
    (if many
        (list :worktrees
              (vconcat (mapcar #'magit-dash-mcp--update-json
                               (apply #'magit-dash-update-branches dirs opts))))
      (let ((res (apply #'magit-dash-update-branch (car dirs) opts)))
        (magit-dash-mcp--update-json (append (list :worktree (car dirs)) res))))))

(mcpkit-register-tool "branch_update" 'magit-dash
  :description "Merge origin/<base> into a topic worktree in one call (never rebases, never pushes): fetches only the base branch, merges with --no-ff, and returns outcome merged | up-to-date | resumed | conflict. On conflict the worktree is left in its merge state and the conflicted files come back with kind, hunk count and (include_hunks) the ours/theirs text, ready for branch_resolve. Calling again after resolving finishes the merge. merge=false only reports ahead/behind. abort=true aborts the merge in progress (refusing when resolved or staged changes exist unless stash=true or force=true). Pass `worktrees' to update several worktrees with one fetch per repository. Refuses detached HEAD, main/master and tracked changes. Push by hand only when the user asks."
  :async t
  :input-schema
  '(:type "object"
    :properties (:worktree (:type "string"
                            :description "Worktree path, or short name such as pr-42 (then `repo' is required).")
                 :worktrees (:type "array" :items (:type "string")
                             :description "Several worktrees (paths or short names) instead of `worktree'.")
                 :repo (:type "string"
                        :description "Repository path, slug or name; only needed for short worktree names.")
                 :base (:type "string"
                        :description "Base branch to merge (default: the repository's default branch).")
                 :fetch (:type "boolean"
                         :description "Fetch the base branch from origin first (default true).")
                 :merge (:type "boolean"
                         :description "Perform the merge (default true); false only reports ahead/behind.")
                 :abort (:type "boolean"
                         :description "Abort the merge in progress instead of updating.")
                 :stash (:type "boolean"
                         :description "With abort=true, stash resolved or staged changes before aborting.")
                 :force (:type "boolean"
                         :description "With abort=true, discard resolved or staged changes without stashing.")
                 :include_hunks (:type "boolean"
                                 :description "On conflict, include each hunk's ours/theirs text (default true).")
                 :max_chars (:type "integer"
                             :description "Total hunk text returned (default 6000); later hunks are marked truncated."))
    :required [])
  (let* ((many (plist-get args :worktrees))
         (wt-specs (if many
                       (mapcar (lambda (w)
                                 (magit-dash-mcp--worktree-dir-local
                                  (list :worktree w :repo (plist-get args :repo))))
                               (seq-into many 'list))
                     (list (magit-dash-mcp--worktree-dir-local args))))
         (flag (lambda (key default)
                 (if (plist-member args key)
                     (not (memq (plist-get args key) '(nil :false :json-false)))
                   default)))
         (base (let ((b (plist-get args :base))) (and (stringp b) (not (string-empty-p b)) b)))
         (opts (list :base base
                     :fetch (funcall flag :fetch t)
                     :merge (funcall flag :merge t)
                     :abort (funcall flag :abort nil)
                     :stash (funcall flag :stash nil)
                     :force (funcall flag :force nil)
                     :include-hunks (funcall flag :include_hunks t)
                     :max-chars (plist-get args :max_chars))))
    (magit-dash-mcp--run-background
     #'magit-dash-mcp--worker-branch-update
     (list (list :wt-specs wt-specs :many (and many t) :opts opts))
     (lambda (res) (funcall done nil res))
     done)))

(defun magit-dash-mcp--worker-branch-resolve (spec)
  "Worker implementing `branch_resolve' with dispatch plist SPEC."
  (let* ((dir (magit-dash-mcp--worktree-dir-from-spec (plist-get spec :wt-spec)))
         (specs (plist-get spec :specs))
         (stage (plist-get spec :stage))
         (res (magit-dash-update-resolve dir specs stage)))
    (list :worktree dir
          :files (vconcat (mapcar (lambda (r)
                                    (if (plist-get r :error)
                                        r
                                      (plist-put (copy-sequence r) :staged
                                                 (if (plist-get r :staged) t :false))))
                                  res)))))

(mcpkit-register-tool "branch_resolve" 'magit-dash
  :description "Resolve conflict hunks of a worktree mid-merge in one call, for many files at once. Each file takes ours, theirs, both, both_theirs_first, base (diff3) or text (with `text'), for every hunk or per hunk by index (from branch_update). Only files git lists as unmerged are touched; edits are byte-exact (CRLF safe). Fully resolved files are staged in a single git add unless stage=false. Hunks you do not choose stay in place. Finish with branch_verify (commit=true)."
  :async t
  :input-schema
  '(:type "object"
    :properties (:worktree (:type "string"
                            :description "Worktree path, or short name (then `repo' is required).")
                 :repo (:type "string" :description "Repository, for short worktree names.")
                 :files (:type "array"
                         :items (:type "object"
                                 :properties (:file (:type "string" :description "Conflicted path relative to the worktree.")
                                              :take (:type "string"
                                                     :enum ["ours" "theirs" "both" "both_theirs_first" "base" "text"]
                                                     :description "Choice for every hunk of the file.")
                                              :text (:type "string" :description "Replacement text when take is text.")
                                              :hunks (:type "array"
                                                      :items (:type "object"
                                                              :properties (:index (:type "integer")
                                                                           :take (:type "string"
                                                                                  :enum ["ours" "theirs" "both" "both_theirs_first" "base" "text"])
                                                                           :text (:type "string"))
                                                              :required ["index"])
                                                      :description "Per-hunk choices overriding `take'."))
                                 :required ["file"]))
                 :stage (:type "boolean" :description "Stage fully resolved files (default true)."))
    :required ["worktree" "files"])
  (let* ((wt-spec (magit-dash-mcp--worktree-dir-local args))
         (specs (mapcar
                 (lambda (f)
                   (list :file (plist-get f :file)
                         :take (plist-get f :take)
                         :text (plist-get f :text)
                         :hunks (mapcar (lambda (h) (list :index (plist-get h :index)
                                                          :take (plist-get h :take)
                                                          :text (plist-get h :text)))
                                        (seq-into (plist-get f :hunks) 'list))))
                 (seq-into (plist-get args :files) 'list)))
         (stage (if (plist-member args :stage)
                    (not (memq (plist-get args :stage) '(nil :false :json-false)))
                  t)))
    (magit-dash-mcp--run-background
     #'magit-dash-mcp--worker-branch-resolve
     (list (list :wt-spec wt-spec :specs specs :stage stage))
     (lambda (res) (funcall done nil res))
     done)))

(defun magit-dash-mcp--worker-branch-verify (spec)
  "Worker implementing `branch_verify' with dispatch plist SPEC."
  (let* ((dir (magit-dash-mcp--worktree-dir-from-spec (plist-get spec :wt-spec)))
         (magit-dash-chain-verify-command (plist-get spec :verify-command))
         (res (magit-dash-update-verify
               dir
               :tests (plist-get spec :tests)
               :commit (plist-get spec :commit)
               :message (plist-get spec :message)
               :base (plist-get spec :base))))
    (list :worktree dir
          :ok (if (plist-get res :ok) t :false)
          :failures (vconcat (plist-get res :failures))
          :markers (vconcat (plist-get res :markers))
          :needs_review (vconcat (plist-get res :needs_review))
          :packages (vconcat (plist-get res :packages))
          :committed (if (plist-get res :committed) t :false)
          :sha (or (plist-get res :sha) :null))))

(mcpkit-register-tool "branch_verify" 'magit-dash
  :description "Verify a worktree after a merge and optionally commit, in one call: fails on leftover conflict markers, then for Go modules vets only the packages the base changed (plus gofmt -l on changed files; tests=true also runs go test), then runs magit-dash-chain-verify-command when configured. With commit=true and no failures it stages tracked changes and commits: the merge in progress with git's own message, or tracked changes with `message'. Returns ok, failures, markers, needs_review (unmerged paths without markers, e.g. modify/delete: confirm before trusting the commit), packages and the new sha. Never pushes."
  :async t
  :input-schema
  '(:type "object"
    :properties (:worktree (:type "string"
                            :description "Worktree path, or short name (then `repo' is required).")
                 :repo (:type "string" :description "Repository, for short worktree names.")
                 :tests (:type "boolean" :description "Also run go test on the touched packages (never -v).")
                 :commit (:type "boolean" :description "Commit when verification passes.")
                 :message (:type "string" :description "Commit message when there is no merge in progress.")
                 :base (:type "string" :description "Base branch, only for the fallback diff range."))
    :required ["worktree"])
  (let* ((wt-spec (magit-dash-mcp--worktree-dir-local args))
         (spec (list :wt-spec wt-spec
                     :tests (eq (plist-get args :tests) t)
                     :commit (eq (plist-get args :commit) t)
                     :message (plist-get args :message)
                     :base (plist-get args :base)
                     :verify-command (bound-and-true-p magit-dash-chain-verify-command))))
    (magit-dash-mcp--run-background
     #'magit-dash-mcp--worker-branch-verify
     (list spec)
     (lambda (res) (funcall done nil res))
     done)))

;;;###autoload
(defun magit-dash-mcp-provider ()
  "Register and return the Magit Dash MCP service name."
  (unless (mcpkit-get-service 'magit-dash)
    (mcpkit-register-service magit-dash-mcp-service))
  '(magit-dash))

;;;###autoload (add-hook 'mcpkit-provider-functions #'magit-dash-mcp-provider)

(provide 'magit-dash-mcp)

;;; magit-dash-mcp.el ends here
