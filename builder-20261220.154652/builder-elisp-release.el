;;; builder-elisp-release.el --- Optional repository ELPA releases -*- lexical-binding: t; -*-

;;; Commentary:
;; Compose ELPAish rebuild and arch upgrade after ASW repository CI.
;; Loading this integration starts no work and requires no release backend.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'agent-shell-workflow-multi-package)

(declare-function elpaish-ops-rebuild "elpaish-ops" (&key package stream behind-only))
(declare-function elpaish-ops-workflow-run "elpaish-ops" (&optional workflow repo ref))
(declare-function arch-elpa-upgrade-packages "arch-elpa-bootstrap" (&rest args))
(declare-function hitl-plan-add-op "hitl-plan" (plan op targets))
(declare-function hitl-plan-review "hitl-plan-ui" (plan &optional select))
(declare-function hitl-plan-ui-refresh-plan "hitl-plan-ui" (plan))
(defvar elpaish-github-repo-slug)
(defvar arch-elpa--active-plan)
(defvar arch-elpa-packages-list)

(defun builder-elisp-release--guard (run callback)
  "Call CALLBACK while RUN's continuation is active, reporting failures."
  (when (plist-get run :post-ci-active)
    (condition-case err
        (funcall callback)
      (quit (agent-shell-workflow-multi-package-cancel (plist-get run :id)))
      (error (funcall (plist-get run :release-done)
                      (error-message-string err))))))

(defun builder-elisp-release--upgrade-targets (run)
  "Return installed package symbols corresponding to RUN's repositories."
  (let ((candidates
         (seq-map #'agent-shell-workflow-multi-package--package-name
                  (plist-get run :repos))))
    (if (boundp 'arch-elpa-packages-list)
        (seq-filter (lambda (package) (memq package arch-elpa-packages-list))
                    candidates)
      candidates)))

(defun builder-elisp-release--upgrade (run refresh)
  "Start or append to the arch upgrade plan for RUN, with REFRESH."
  (let ((packages (builder-elisp-release--upgrade-targets run)))
    (agent-shell-workflow-multi-package--set-state run 'upgrading-packages)
    (cond
     ((and (boundp 'arch-elpa--active-plan) arch-elpa--active-plan
           (fboundp 'hitl-plan-add-op) packages)
      (hitl-plan-add-op
       arch-elpa--active-plan 'upgrade
       (seq-map (lambda (package) (list :pkg package :force nil)) packages))
      (when (fboundp 'hitl-plan-ui-refresh-plan)
        (hitl-plan-ui-refresh-plan arch-elpa--active-plan))
      (when (fboundp 'hitl-plan-review)
        (hitl-plan-review arch-elpa--active-plan nil)))
     ((fboundp 'arch-elpa-upgrade-packages)
      (apply #'arch-elpa-upgrade-packages
             (append packages (list :refresh (and refresh t) :async t))))
     (t (error "arch-elpa-upgrade-packages is not available")))
    (funcall (plist-get run :release-done))))

(defun builder-elisp-release--wait (run repo)
  "Poll REPO's latest ELPAish workflow for RUN until it completes."
  (unless (and (stringp repo) (not (string-empty-p repo)))
    (error "ELPAish dispatch did not return a repository"))
  (let ((interval (or (plist-get run :poll-interval)
                      agent-shell-workflow-multi-package-poll-interval)))
    (agent-shell-workflow-multi-package--cancel-timer run)
    (agent-shell-workflow-multi-package--set-state run 'waiting-elpaish-ci)
    (plist-put
     run :poll-timer
     (run-with-timer
      (min 10 interval) interval
      (lambda ()
        (builder-elisp-release--guard
         run
         (lambda ()
           (agent-shell-workflow-multi-package--fetch-runs-async
            repo
            (lambda (runs)
              (builder-elisp-release--guard
               run
               (lambda ()
                 (when-let* ((latest (car runs))
                             (conclusion (map-elt latest 'conclusion)))
                   (when (and (equal (map-elt latest 'status) "completed")
                              (not (string-empty-p conclusion)))
                     (agent-shell-workflow-multi-package--cancel-timer run)
                     (unless (equal conclusion "success")
                       (error "ELPAish workflow failed (%s)" conclusion))
                     (builder-elisp-release--upgrade run t))))))))))))))

(defun builder-elisp-release--choose (run choice)
  "Apply the release CHOICE to RUN."
  (cond
   ((string-match-p "locally" choice)
    (unless (fboundp 'elpaish-ops-rebuild)
      (error "elpaish-ops-rebuild is not available"))
    (agent-shell-workflow-multi-package--set-state run 'rebuilding-elpaish)
    (let ((result (elpaish-ops-rebuild
                   :behind-only t :stream (plist-get run :elpaish-stream))))
      (when (equal (plist-get result :status) "error")
        (error "ELPAish rebuild failed: %S" (plist-get result :errors)))
      (when (plist-get run :post-ci-active)
        (builder-elisp-release--upgrade run t))))
   ((string-match-p "GitHub workflow" choice)
    (unless (fboundp 'elpaish-ops-workflow-run)
      (error "elpaish-ops-workflow-run is not available"))
    (let* ((result (elpaish-ops-workflow-run))
           (repo (or (plist-get result :repo)
                     (and (boundp 'elpaish-github-repo-slug)
                          elpaish-github-repo-slug))))
      (unless (equal (plist-get result :status) "ok")
        (error "ELPAish workflow dispatch failed: %S" result))
      (when (plist-get run :post-ci-active)
        (builder-elisp-release--wait run repo))))
   ((string-match-p "directly" choice)
    (builder-elisp-release--upgrade run nil))
   (t (funcall (plist-get run :release-done)))))

(defun builder-elisp-release--continue (run done stream)
  "Offer release steps for RUN, using DONE and archive STREAM."
  (plist-put run :release-done done)
  (plist-put run :elpaish-stream stream)
  (agent-shell-workflow-multi-package--set-state run 'awaiting-post-ci-choice)
  (agent-shell-workflow-multi-package--prompt-user
   :id (format "mp-post-ci-%s" (plist-get run :id))
   :prompt "Choose the ELPA release step:"
   :options '("Rebuild ELPAish locally & wait, then arch-elpa-upgrade-packages"
              "Dispatch ELPAish GitHub workflow & wait, then arch-elpa-upgrade-packages"
              "Run arch-elpa-upgrade-packages directly"
              "Complete without upgrading")
   :default-value "Rebuild ELPAish locally & wait, then arch-elpa-upgrade-packages"
   :callback (lambda (choice)
               (builder-elisp-release--guard
                run (lambda () (builder-elisp-release--choose run choice))))))

;;;###autoload
(cl-defun builder-elisp-release-run
    (&key tag group repos commit-mode poll-interval max-ci-rounds elpaish-stream)
  "Run repository orchestration followed by optional ELPA release steps.
TAG, GROUP, REPOS, COMMIT-MODE, POLL-INTERVAL and MAX-CI-ROUNDS are passed
to ASW.  ELPAISH-STREAM defaults to `snapshot'.  Rebuilds use `elpaish-ops'
and upgrades use `arch-elpa-upgrade-packages' when available.
Completion means the arch plan was started or extended, not installed."
  (agent-shell-workflow-multi-repo-run
   :tag tag :group group :repos repos :commit-mode commit-mode
   :poll-interval poll-interval :max-ci-rounds max-ci-rounds
   :post-ci (lambda (run done)
              (builder-elisp-release--continue
               run done (or elpaish-stream 'snapshot)))))

(provide 'builder-elisp-release)
;;; builder-elisp-release.el ends here
