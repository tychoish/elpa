;;; magit-dash-pr-worktrees.el --- Plan worktrees for your open PRs via hitl-plan -*- lexical-binding: t -*-

;;; Commentary:

;; Creating a worktree for every open pull request you authored in a
;; repository needs GitHub and git lookups before the work is known.  The
;; plan opens at once with a `collect' step (see `magit-dash-collect') that
;; lists your open PRs, drops the ones that already have a worktree, and
;; appends one `create-worktree' step per remaining PR.  Review the steps,
;; skip any with `m', then run them with `x'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'map)
(require 'hitl-plan)
(require 'hitl-plan-collect)
(require 'magit-dash-collect)
(require 'magit-dash-gh)
(require 'magit-dash-pr)
(require 'magit-dash-worktree)

(declare-function hitl-plan-review "hitl-plan-ui")
(declare-function magit-dash-pr-dashboard--buffers "magit-dash-pr")
(declare-function magit-dash-pr-dashboard--rebuild-entries "magit-dash-pr")
(declare-function magit-dash-pr--create-worktree-for-entry "magit-dash-pr")
(declare-function magit-dash-pr--find-corroborated-worktree "magit-dash-pr")
(declare-function magit-toplevel "magit-git")

(defcustom magit-dash-pr-worktrees-plan-directory nil
  "Directory holding PR worktree plans.
When nil, a subdirectory of `hitl-plan-directory'."
  :type '(choice (const :tag "Under hitl-plan-directory" nil) directory)
  :group 'magit-dash)

;;;; Collection

(defun magit-dash-pr-worktrees-collect (repo-dir)
  "Return plan targets for your open PRs in REPO-DIR that have no worktree.
Run by the plan's `collect' step, in a sprite when one is configured."
  (let* ((main-dir (expand-file-name (magit-dash-worktree-main-dir repo-dir)))
         (default-directory main-dir)
         (info (magit-dash-gh--repo-info))
         (slug (and (plist-get info :owner) (plist-get info :repo)
                    (format "%s/%s" (plist-get info :owner) (plist-get info :repo)))))
    (unless slug
      (user-error "Could not determine the GitHub repository of %s" main-dir))
    (unless (executable-find "gh")
      (user-error "The gh executable is required to list pull requests"))
    (let ((result (magit-dash-gh--call-process
                   (list "pr" "list" "-R" slug "--author" "@me" "--state" "open"
                         "--limit" "100" "--json" magit-dash-pr--worktree-pr-fields)
                   main-dir)))
      (unless (zerop (car result))
        (error "gh pr list failed: %s" (string-trim (cdr result))))
      (thread-last
        (json-parse-string (cdr result) :object-type 'alist :array-type 'list)
        (seq-remove (lambda (pr)
                      (magit-dash-pr--find-corroborated-worktree
                       main-dir (map-elt pr 'number) pr slug)))
        (seq-map (lambda (pr)
                   (list :repo slug
                         :number (map-elt pr 'number)
                         :repo-dir main-dir
                         :branch (map-elt pr 'headRefName)
                         :title (map-elt pr 'title)
                         :pr pr)))))))

;;;; Domain and operation

(defun magit-dash-pr-worktrees--directory ()
  "Return the directory in which PR worktree plans are stored."
  (file-name-as-directory
   (expand-file-name (or magit-dash-pr-worktrees-plan-directory
                         (expand-file-name "magit-dash-pr-worktrees/" hitl-plan-directory)))))

(defun magit-dash-pr-worktrees--format-target (target)
  "Return (FILE . LABEL) columns for TARGET."
  (or (hitl-plan-collect-format-target target)
      (cons (abbreviate-file-name (or (plist-get target :repo-dir) ""))
            (format "PR #%s %s (%s)" (plist-get target :number)
                    (or (plist-get target :title) "")
                    (or (plist-get target :branch) "?")))))

(defun magit-dash-pr-worktrees--sanitize-target (_target)
  "Refuse caller-supplied targets: these plans only come from collection."
  (user-error "PR worktree plans are built by collection, not from explicit targets"))

(defun magit-dash-pr-worktrees--apply ()
  "Create the worktree for the current step's PR."
  (let ((target hitl-plan-current-target))
    (magit-dash-pr--create-worktree-for-entry
     (list :number (plist-get target :number)
           :repo (plist-get target :repo)
           :repo-dir (plist-get target :repo-dir)
           :pr (plist-get target :pr))
     nil)))

(defun magit-dash-pr-worktrees--after-apply (_file _steps plan)
  "Redraw the PR dashboards once worktree PLAN has run."
  (when (hitl-plan-in-domain-p plan 'magit-dash-pr-worktrees)
    (seq-do (lambda (buffer)
              (with-current-buffer buffer
                (magit-dash-pr-dashboard--rebuild-entries)))
            (magit-dash-pr-dashboard--buffers))))

(hitl-plan-register-domain 'magit-dash-pr-worktrees
  :label "PR worktrees"
  :resolve-target #'identity
  :format-target #'magit-dash-pr-worktrees--format-target
  :directory #'magit-dash-pr-worktrees--directory
  :sanitize-target #'magit-dash-pr-worktrees--sanitize-target)

(hitl-plan-register-op 'magit-dash-pr-worktrees 'create-worktree
  :key ?w
  :label "create worktree"
  :apply #'magit-dash-pr-worktrees--apply
  :describe (lambda (&rest _) "fetch the PR branch and add a worktree for it")
  :schema '("none: each target names its own PR"))

(hitl-plan-register-collect 'magit-dash-pr-worktrees
                           :collectors '(magit-dash-pr-worktrees-collect))

(add-hook 'hitl-plan-after-apply-functions #'magit-dash-pr-worktrees--after-apply)

;;;; Entry point

;;;###autoload
(defun magit-dash-pr-worktrees-plan (&optional repo-dir)
  "Plan worktrees for all of your open PRs in REPO-DIR and review the plan.
The plan opens at once; its first step lists the PRs (in
`magit-dash-collect-sprite' when set) and appends a step per PR that has no
worktree yet.  Run them from the review buffer with `x'."
  (interactive)
  (let* ((repo-dir (expand-file-name
                    (or repo-dir
                        (magit-dash-worktree-main-dir)
                        (magit-toplevel)
                        default-directory)))
         (plan (hitl-plan-create-collecting
                :domain 'magit-dash-pr-worktrees
                :collector 'magit-dash-pr-worktrees-collect
                :feature 'magit-dash-pr-worktrees
                :args (list repo-dir)
                :op 'create-worktree
                :label (format "list your open PRs in %s" (abbreviate-file-name repo-dir))
                :description (format "Create worktrees for your open PRs in %s"
                                     (abbreviate-file-name repo-dir)))))
    (require 'hitl-plan-ui)
    (hitl-plan-review plan)
    (magit-dash-collect-start plan)
    plan))

(provide 'magit-dash-pr-worktrees)
;;; magit-dash-pr-worktrees.el ends here
