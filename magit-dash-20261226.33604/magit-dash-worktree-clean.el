;;; magit-dash-worktree-clean.el --- Plan and execute merged-worktree cleanup via hitl-plan -*- lexical-binding: t -*-

;;; Commentary:

;; Deleting the worktrees of merged (or closed) pull requests used to ask a
;; `y-or-n-p' question per worktree while GitHub was being queried.  This
;; module splits that into two phases, like the ELPAish package install flow:
;;
;; 1. Plan: scan the repository's worktrees, match each to its PR, and turn
;;    every merged or closed one into a step of a `hitl-plan' in the
;;    `magit-dash-worktree-clean' domain.  Worktrees with uncommitted changes
;;    are listed too, but pre-marked `skipped'.
;; 2. Execute: review the plan in the `hitl-plan' buffer (skip steps with `m',
;;    run everything with `x', or one step with `o'), then delete.  Progress
;;    is saved after every step, so `C-g' pauses and `hitl-plan-resume'
;;    continues.
;;
;; Only the worktree is removed; the branch is kept until branch pruning.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'map)
(require 'logx)
(require 'hitl-plan)
(require 'hitl-plan-collect)
(require 'hitl-plan-decide)
(require 'magit-dash-collect)
(require 'magit-dash-pr)
(require 'magit-dash-worktree)

(declare-function hitl-plan-review "hitl-plan-ui")
(declare-function hitl-plan-skip "hitl-plan" (&optional reason))
(declare-function magit-dash-pr--fetch-repo-prs "magit-dash-pr")
(declare-function magit-dash-pr--fetch-pr "magit-dash-pr")
(declare-function magit-dash-pr--git-worktrees "magit-dash-pr")
(declare-function magit-dash-pr--discover-worktrees "magit-dash-pr")
(declare-function magit-dash-pr--match-worktree-by-branch "magit-dash-pr")
(declare-function magit-dash-pr--match-worktree-to-pr "magit-dash-pr")
(declare-function magit-dash-pr--path-equal-p "magit-dash-pr")
(declare-function magit-dash-pr--pr-merged-p "magit-dash-pr")
(declare-function magit-dash-pr--find-existing-worktree "magit-dash-pr")
(declare-function magit-dash-pr--worktree-corroborates-pr-p "magit-dash-pr")
(declare-function magit-dash-pr-delete-worktree "magit-dash-pr")
(declare-function magit-dash-pr-dashboard--current-repo-slug "magit-dash-pr")
(declare-function magit-dash-pr-dashboard--find-local-path "magit-dash-pr")
(declare-function magit-dash-pr-dashboard-refresh "magit-dash-pr")
(declare-function magit-toplevel "magit-git")

(defgroup magit-dash-worktree-clean nil
  "Plan-then-execute cleanup of merged pull request worktrees."
  :group 'magit-dash)

(defcustom magit-dash-worktree-clean-plan-directory nil
  "Directory holding worktree cleanup plans.
When nil, a subdirectory of `hitl-plan-directory'."
  :type '(choice (const :tag "Under hitl-plan-directory" nil) directory)
  :group 'magit-dash-worktree-clean)

;;;; Discovery

(defun magit-dash-worktree-clean--closed-state (pr slug number repo-dir)
  "Return \"merged\", \"closed\" or nil for PR (number NUMBER) in SLUG."
  (cond
   ((magit-dash-pr--pr-merged-p pr slug number repo-dir)
    "merged")
   ((equal (upcase (or (map-elt pr 'state) "")) "CLOSED")
    "closed")))

(defun magit-dash-worktree-clean--match (wt prs slug repo-dir)
  "Return the PR matching worktree WT among PRS, fetching when needed, or nil.
Every match must be corroborated by the worktree's branch; see
`magit-dash-pr--match-worktree-corroborated'."
  (magit-dash-pr--match-worktree-corroborated wt prs slug repo-dir))

(defun magit-dash-worktree-clean--target (wt pr state slug repo-dir)
  "Return the plan target plist for worktree WT, matched to PR in STATE."
  (let ((path (alist-get 'path wt)))
    (list :worktree path
          :repo-dir repo-dir
          :slug slug
          :number (map-elt pr 'number)
          :branch (alist-get 'branch wt)
          :head (alist-get 'head wt)
          :pr-head-oid (map-elt pr 'headRefOid)
          :state state)))

(defun magit-dash-worktree-clean--mark-dirty (targets)
  "Return TARGETS with `:dirty' and `:risks' set.
`:dirty' comes from one concurrent `git status' sweep.  `:risks' lists
`magit-dash-worktree-risks' for each clean worktree: unpublished commits and
ignored files that are not build output."
  (let ((dirty (magit-dash-worktree-dirty-many
                (seq-map (lambda (target) (plist-get target :worktree)) targets))))
    (seq-map (lambda (target)
               (let ((is-dirty (and (cdr (assoc (plist-get target :worktree) dirty)) t)))
                 (thread-first (copy-sequence target)
                               (plist-put :dirty is-dirty)
                               (plist-put :risks
                                          (unless is-dirty
                                            (magit-dash-worktree-risks
                                             (plist-get target :worktree)
                                             (plist-get target :pr-head-oid)))))))
             targets)))

(defun magit-dash-worktree-clean-scan (repo-dir)
  "Return plan targets for the merged or closed PR worktrees of REPO-DIR."
  (let ((entries (magit-dash-pr--discover-worktrees
                  repo-dir
                  :with-prs t
                  :no-fetch nil
                  :include-main nil
                  :include-missing nil
                  :check-dirty nil
                  :check-git-merged nil)))
    (thread-last
      entries
      (seq-keep (lambda (entry)
                  (when-let* ((pr (plist-get entry :pr))
                              (slug (plist-get entry :slug))
                              (state (cond
                                      ((plist-get entry :pr-merged) "merged")
                                      ((equal (upcase (or (plist-get entry :pr-state) ""))
                                              "CLOSED")
                                       "closed"))))
                    (magit-dash-worktree-clean--target
                     (plist-get entry :wt) pr state slug
                     (plist-get entry :repo-dir)))))
      (magit-dash-worktree-clean--mark-dirty))))

(defun magit-dash-worktree-clean-entry-target (entry)
  "Return a plan target for dashboard PR ENTRY, or nil when it has no worktree.
Open PRs are not candidates, so nil is returned for them too."
  (when-let* ((repo (plist-get entry :repo))
              (local-path (magit-dash-pr-dashboard--find-local-path repo))
              (repo-dir (expand-file-name local-path))
              (number (plist-get entry :number))
              (raw-pr (plist-get entry :pr))
              (pr-data
               (or (and (map-elt raw-pr 'headRefOid) raw-pr)
                   (when (and (not (string= (upcase (or (plist-get entry :state)
                                                        (map-elt raw-pr 'state)
                                                        ""))
                                            "OPEN"))
                              (file-directory-p repo-dir))
                     (when-let* ((fetched (magit-dash-pr--fetch-pr repo number repo-dir)))
                       (append fetched raw-pr)))
                   raw-pr))
              (wt (magit-dash-pr--find-corroborated-worktree repo-dir number pr-data))
              ((file-directory-p (alist-get 'path wt)))
              (state (magit-dash-worktree-clean--closed-state
                      pr-data repo number repo-dir)))
    (car (magit-dash-worktree-clean--mark-dirty
          (list (magit-dash-worktree-clean--target wt pr-data state repo repo-dir))))))

;;;; Domain and operation

(defun magit-dash-worktree-clean--directory ()
  "Return the directory in which cleanup plans are stored."
  (file-name-as-directory
   (expand-file-name (or magit-dash-worktree-clean-plan-directory
                         (expand-file-name "magit-dash-worktree-clean/"
                                           hitl-plan-directory)))))

(defun magit-dash-worktree-clean--format-target (target)
  "Return (FILE . LABEL) columns for TARGET."
  (or (hitl-plan-collect-format-target target)
      (magit-dash-worktree-clean--format-worktree-target target)))

(defun magit-dash-worktree-clean--format-worktree-target (target)
  "Return (FILE . LABEL) columns for the worktree TARGET."
  (cons (abbreviate-file-name (or (plist-get target :worktree) ""))
        (string-join
         (delq nil
               (list (format "PR #%s%s"
                             (or (plist-get target :number) "?")
                             (if-let* ((state (plist-get target :state)))
                                 (concat " " state)
                               ""))
                     (when (plist-get target :dirty)
                       "[dirty]")
                     (when-let* ((risks (plist-get target :risks)))
                       (format "[NEEDS CONFIRMATION: %s]"
                               (string-join risks "; ")))))
         " ")))

(defun magit-dash-worktree-clean--visit-target (target &optional other-window)
  "Visit TARGET's worktree in Dired, in another window when OTHER-WINDOW."
  (when-let* ((dir (plist-get target :worktree))
              ((file-directory-p dir)))
    (if other-window
        (dired-other-window dir)
      (dired dir))))

(defun magit-dash-worktree-clean--sanitize-target (_target)
  "Refuse caller-supplied targets: cleanup plans only come from discovery."
  (user-error "Worktree cleanup plans are built by scanning, not from explicit targets"))

(defun magit-dash-worktree-clean--after-steps-added (_plan steps)
  "Pre-skip the STEPS whose worktree has uncommitted changes."
  (seq-do (lambda (step)
            (when (plist-get (hitl-plan-step-target step) :dirty)
              (setf (hitl-plan-step-status step) 'skipped
                    (hitl-plan-step-message step) "uncommitted changes")))
          steps))

(defun magit-dash-worktree-clean--verify-target (target)
  "Return nil when TARGET still names the planned worktree, else the reason.
A plan can sit for days.  The path must still be a linked worktree of the
same repository, on the planned `:branch' at the planned `:head', and the
PR must still be merged or closed."
  (let* ((path (plist-get target :worktree))
         (repo-dir (plist-get target :repo-dir))
         (wt (seq-find (lambda (wt)
                         (magit-dash-pr--path-equal-p (alist-get 'path wt) path))
                       (magit-dash-pr--git-worktrees repo-dir)))
         (number (plist-get target :number)))
    (cond
     ((or (null path) (null repo-dir) (null wt)
          (not (file-directory-p path))
          (magit-dash-pr--path-equal-p path repo-dir))
      (format "%s is no longer a linked worktree of %s" path repo-dir))
     ((not (equal (alist-get 'branch wt) (plist-get target :branch)))
      (format "branch changed from %s to %s since the plan"
              (plist-get target :branch) (alist-get 'branch wt)))
     ((not (equal (alist-get 'head wt) (plist-get target :head)))
      "HEAD moved since the plan")
     ((null number)
      "the plan names no PR")
     ((not (magit-dash-worktree-clean--closed-state
            (magit-dash-pr--fetch-pr (plist-get target :slug) number repo-dir)
            (plist-get target :slug) number repo-dir))
      (format "PR #%s is no longer known to be merged or closed" number)))))

(defun magit-dash-worktree-clean--apply ()
  "Delete the current step's worktree after re-verifying the plan target.
Stale targets, worktrees that became dirty, and unconfirmed deletion
risks return `hitl-plan-skip' with a reason so the step becomes `skipped'
rather than `failed'.  Genuine deletion errors still signal an error."
  (let* ((target hitl-plan-current-target)
         (path (plist-get target :worktree))
         (pushed-oid (plist-get target :pr-head-oid))
         (ordered (and hitl-plan-current-plan
                       (eq (hitl-plan-execution hitl-plan-current-plan) 'steps)))
         (decision
          (and ordered
               (seq-find
                (lambda (step)
                  (and (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
                       (equal (plist-get (hitl-plan-step-target step) :worktree) path)))
                (hitl-plan-steps hitl-plan-current-plan))))
         (skip-reason
          (cond
           ((magit-dash-worktree-clean--verify-target target))
           ((magit-dash-worktree-uncommitted-changes-p path)
            "uncommitted changes")
           ((and decision
                 (not (and (eq (hitl-plan-step-status decision) 'done)
                           (eq (hitl-plan-step-response decision) t))))
            "deletion declined")
           ((when-let* ((risks (magit-dash-worktree-risks path pushed-oid)))
              (if ordered
                  (unless (and decision
                               (equal risks (plist-get (hitl-plan-step-target decision)
                                                       :risks)))
                    "deletion risks changed; create a new cleanup plan")
                (condition-case err
                    (unless (magit-dash-worktree-confirm-risks path risks)
                      (format "confirmation declined: %s" (string-join risks "; ")))
                  (user-error (error-message-string err)))))))))
    (cond
     ((and skip-reason (fboundp 'hitl-plan-skip))
      (hitl-plan-skip skip-reason))
     (skip-reason
      (error "%s" skip-reason))
     (t
      (magit-dash-pr-delete-worktree path (plist-get target :repo-dir)
                                     pushed-oid t)))))

(defun magit-dash-worktree-clean--after-apply (_file _steps plan)
  "Refresh a live PR dashboard once cleanup PLAN has run."
  (when (and (hitl-plan-in-domain-p plan 'magit-dash-worktree-clean)
             (get-buffer "*magit-dash-prs*"))
    (with-current-buffer "*magit-dash-prs*"
      (when (derived-mode-p 'magit-dash-pr-dashboard-mode)
        (magit-dash-pr-dashboard-refresh)))))

(hitl-plan-register-domain 'magit-dash-worktree-clean
  :label "Merged worktree cleanup"
  :resolve-target #'identity
  :format-target #'magit-dash-worktree-clean--format-target
  :visit-target #'magit-dash-worktree-clean--visit-target
  :directory #'magit-dash-worktree-clean--directory
  :after-steps-added #'magit-dash-worktree-clean--after-steps-added
  :sanitize-target #'magit-dash-worktree-clean--sanitize-target)

(hitl-plan-register-op 'magit-dash-worktree-clean 'delete-worktree
  :key ?d
  :label "delete worktree"
  :apply #'magit-dash-worktree-clean--apply
  :describe (lambda (&rest _) "remove the worktree (branch kept until pruning)")
  :schema '("none: each target names its own worktree"))

(defun magit-dash-worktree-clean--steps (targets)
  "Return ordered deletion and risk-decision steps for TARGETS."
  (seq-mapcat
   (lambda (target)
     (append
      (when (and (plist-get target :risks) (not (plist-get target :dirty)))
        (list
         (list :op 'decide
               :target (list :id (list 'cleanup (plist-get target :worktree))
                             :worktree (plist-get target :worktree)
                             :risks (plist-get target :risks)
                             :prompt (format "Delete %s despite these risks?"
                                             (plist-get target :worktree))
                             :options '((nil . "Keep worktree") (t . "Delete worktree"))
                             :default nil :risky t
                             :context (string-join (plist-get target :risks) "; ")))))
      (list (list :op 'delete-worktree :target target))))
   targets))

(defun magit-dash-worktree-clean-collect (repo-dir)
  "Scan REPO-DIR and return ordered cleanup steps with risk decisions."
  (list :steps (magit-dash-worktree-clean--steps
                (magit-dash-worktree-clean-scan repo-dir))))

(hitl-plan-register-collect 'magit-dash-worktree-clean
                           :collectors '(magit-dash-worktree-clean-scan
                                         magit-dash-worktree-clean-collect))

(add-hook 'hitl-plan-after-apply-functions #'magit-dash-worktree-clean--after-apply)

;;;; Entry points

;;;###autoload
(defun magit-dash-worktree-clean-plan-targets (targets &optional description)
  "Create a cleanup plan for TARGETS and open it for review.
Return the plan, or nil (after saying so) when TARGETS is empty."
  (if (null targets)
      (progn
        (logx-echo "magit-gh: no merged or closed PR worktrees to clean")
        nil)
    (let ((plan (hitl-plan-create
                 :domain 'magit-dash-worktree-clean
                 :execution 'steps
                 :description (or description "Delete worktrees of merged or closed PRs"))))
      (hitl-plan-insert-steps plan nil (magit-dash-worktree-clean--steps targets))
      (require 'hitl-plan-ui)
      (hitl-plan-review plan)
      plan)))

;;;###autoload
(defun magit-dash-worktree-clean-plan (&optional repo-dir)
  "Plan deletion of merged or closed PR worktrees in REPO-DIR and review it.
The plan opens at once with a `collect' step that scans REPO-DIR (in
`magit-dash-collect-sprite' when set) and appends one delete step per
merged or closed worktree.  Execute from the review buffer: `x' runs every
pending step, `m' skips the step at point."
  (interactive)
  (let* ((repo-dir (expand-file-name
                    (or repo-dir
                        (magit-dash-worktree-main-dir)
                        (magit-toplevel)
                        default-directory)))
         (plan (hitl-plan-create-collecting
                :domain 'magit-dash-worktree-clean
                :collector 'magit-dash-worktree-clean-collect
                :feature 'magit-dash-worktree-clean
                :args (list repo-dir)
                :op 'delete-worktree
                :label (format "scan %s for merged or closed PR worktrees"
                               (abbreviate-file-name repo-dir))
                :description (format "Delete worktrees of merged or closed PRs in %s"
                                     (abbreviate-file-name repo-dir)))))
    (require 'hitl-plan-ui)
    (hitl-plan-review plan)
    (magit-dash-collect-start plan)
    plan))

(provide 'magit-dash-worktree-clean)
;;; magit-dash-worktree-clean.el ends here
