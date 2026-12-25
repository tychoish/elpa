;;; sprite-hitl.el --- Optional HITL review plan for sprite metadata cleanup -*- lexical-binding: t; -*-

;; Author: Sam Kleinman
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (seq "2.24"))
;; URL: https://github.com/tychoish/sprite
;; Keywords: tools, daemon, cleanup

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This package is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Optional `hitl-plan' integration for reviewing and purging accumulated
;; sprite metadata produced by `sprite-metadata-audit'.  No hard
;; dependency on `hitl' is declared: all `hitl-plan' calls are guarded
;; with `fboundp' so this file compiles and loads cleanly when `hitl' is
;; absent, falling back to `sprite-state-cleanup-review' or `user-error'.
;;
;; Entry point: `sprite-hitl-clean-plan'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sprite)
(require 'sprite-state)
(require 'sprite-daemon)

(declare-function dired "dired" (dirname &optional switches))
(declare-function dired-noselect "dired" (dirname &optional switches))
(declare-function dired-goto-file "dired" (file))

(declare-function hitl-plan-get-domain "hitl-plan" (name))
(declare-function hitl-plan-register-domain "hitl-plan" (name &rest args))
(declare-function hitl-plan-register-op "hitl-plan" (domain name &rest args))
(declare-function hitl-plan-register-collect "hitl-plan-collect" (domain &rest args))
(declare-function hitl-plan-create "hitl-plan" (&rest args))
(declare-function hitl-plan-create-collecting "hitl-plan-collect" (&rest args))
(declare-function hitl-plan-insert-steps "hitl-plan" (plan after steps))
(declare-function hitl-plan-review "hitl-plan-ui" (plan-or-id &optional display))
(declare-function hitl-plan-skip "hitl-plan" (&optional reason))
(declare-function hitl-plan-steps "hitl-plan" (plan))
(declare-function hitl-plan-step-op "hitl-plan" (step))
(declare-function hitl-plan-step-target "hitl-plan" (step))
(declare-function hitl-plan-step-status "hitl-plan" (step))
(declare-function hitl-plan-step-message "hitl-plan" (step))
(declare-function hitl-plan-step-response "hitl-plan" (step))
(declare-function hitl-plan-op-name "hitl-plan" (op))
(declare-function hitl-plan-execution "hitl-plan" (plan))
(declare-function hitl-plan-collect-start "hitl-plan-collect" (plan &optional runner))

(defvar hitl-plan-directory)
(defvar hitl-plan-current-target)
(defvar hitl-plan-current-plan)

(defun sprite-hitl--available-p ()
  "Return non-nil when `hitl-plan' core functions are available."
  (and (fboundp 'hitl-plan-get-domain)
       (fboundp 'hitl-plan-register-domain)
       (fboundp 'hitl-plan-register-op)
       (fboundp 'hitl-plan-create)
       (fboundp 'hitl-plan-review)))

(defun sprite-hitl--load-optional-hitl ()
  "Try loading optional `hitl-plan' libraries if installed.
Returns non-nil when `sprite-hitl--available-p' succeeds."
  (unless (sprite-hitl--available-p)
    (when (locate-library "hitl-plan")
      (load "hitl-plan" t t))
    (when (locate-library "hitl-plan-collect")
      (load "hitl-plan-collect" t t))
    (when (locate-library "hitl-plan-ui")
      (load "hitl-plan-ui" t t)))
  (sprite-hitl--available-p))

(defun sprite-hitl--plan-directory ()
  "Return directory where `sprite-clean' HITL plans are persisted."
  (file-name-as-directory
   (expand-file-name "sprite-clean/"
                     (or (bound-and-true-p hitl-plan-directory)
                         (sprite-state-path "hitl/")))))

(defun sprite-hitl--format-target (target)
  "Format audit TARGET plist for display in a `hitl-plan' review buffer."
  (let* ((kind (plist-get target :kind))
         (name (plist-get target :name))
         (paths (plist-get target :paths))
         (unknown (plist-get target :unknown))
         (lc (plist-get target :lifecycle))
         (prot (plist-get target :protected))
         (reason (plist-get target :reason))
         (label (or name
                    (and paths (file-name-nondirectory (car paths)))
                    (plist-get target :id)
                    "unknown"))
         (meta (delq nil
                     (list (and kind (symbol-name kind))
                           (and lc (symbol-name lc))
                           (and paths (format "%d path(s)" (length paths)))
                           (and unknown (format "%d unknown" (length unknown)))
                           (and prot (concat "PROTECTED: " (or reason "protected")))))))
    (format "%s [%s]" label (string-join meta ", "))))

(defun sprite-hitl--sanitize-target (target)
  "Return a serializable copy of audit TARGET plist."
  (list :id (plist-get target :id)
        :kind (plist-get target :kind)
        :name (plist-get target :name)
        :paths (copy-sequence (plist-get target :paths))
        :unknown (copy-sequence (plist-get target :unknown))
        :symlinks (copy-sequence (plist-get target :symlinks))
        :style (plist-get target :style)
        :lifecycle (plist-get target :lifecycle)
        :protected (and (plist-get target :protected) t)
        :reason (plist-get target :reason)))

(defun sprite-hitl--visit-target (target)
  "Open Dired inspecting the first artifact path in TARGET."
  (require 'dired)
  (let* ((paths (append (plist-get target :paths)
                        (plist-get target :unknown)
                        (plist-get target :symlinks)))
         (first (car paths)))
    (unless first
      (user-error "No path recorded for %s" (plist-get target :id)))
    (let* ((dir (if (file-directory-p first)
                    first
                  (file-name-directory first)))
           (buf (dired-noselect dir)))
      (with-current-buffer buf
        (ignore-errors (dired-goto-file first)))
      (pop-to-buffer buf))))

(defun sprite-hitl--set-step-slot (step slot value)
  "Set SLOT on HITL plan STEP struct to VALUE without compile-time coupling."
  (when (fboundp 'cl-struct-slot-offset)
    (let ((idx (funcall #'cl-struct-slot-offset 'hitl-plan-step slot)))
      (when (integerp idx)
        (aset step idx value)))))

(defun sprite-hitl--after-steps-added (_plan steps)
  "Pre-skip protected or symlink-only STEPS added to a `sprite-clean' plan."
  (when (and (fboundp 'hitl-plan-step-target)
             (fboundp 'hitl-plan-step-status))
    (seq-do
     (lambda (step)
       (let ((target (hitl-plan-step-target step)))
         (cond
          ((plist-get target :protected)
           (sprite-hitl--set-step-slot step 'status 'skipped)
           (sprite-hitl--set-step-slot
            step 'message (or (plist-get target :reason) "protected instance")))
          ((and (null (plist-get target :paths))
                (or (plist-get target :symlinks)
                    (plist-get target :unknown)))
           (sprite-hitl--set-step-slot step 'status 'skipped)
           (sprite-hitl--set-step-slot
            step 'message "no safe owned paths (only unknown or symlink entries)")))))
     steps)))

(defun sprite-hitl--decision-for-target (target)
  "Return the `decide' step matching TARGET in the current ordered plan."
  (when (and (bound-and-true-p hitl-plan-current-plan)
             (fboundp 'hitl-plan-execution)
             (fboundp 'hitl-plan-steps)
             (fboundp 'hitl-plan-step-op)
             (fboundp 'hitl-plan-op-name)
             (fboundp 'hitl-plan-step-target)
             (eq (hitl-plan-execution hitl-plan-current-plan) 'steps))
    (let ((id (plist-get target :id)))
      (seq-find
       (lambda (step)
         (and (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
              (equal (plist-get (hitl-plan-step-target step) :target-id) id)))
       (hitl-plan-steps hitl-plan-current-plan)))))

(defun sprite-hitl--delete-path-safely (path)
  "Delete a single file or directory tree PATH without following symlinks."
  (let ((state-root (sprite-state-root))
        (sprites-root (sprite-sprites-root)))
    (cond
     ((not (file-exists-p path)) nil)
     ((file-symlink-p (directory-file-name path))
      (error "Refusing to delete symlink: %s" path))
     ((not (or (sprite--canonical-containment-p path state-root)
               (sprite--canonical-containment-p path sprites-root)
               (when-let* ((sdir (bound-and-true-p server-auth-dir)))
                 (sprite--canonical-containment-p path sdir))))
      (error "Path escapes allowed roots: %s" path))
     ((file-directory-p path)
      (let* ((root (if (sprite--canonical-containment-p path sprites-root)
                       sprites-root
                     state-root))
             (res (sprite--delete-flat-artifact path root)))
        (when (plist-get res :symlinks)
          (error "Refusing directory containing symlinks: %s" path))
        (when (plist-get res :failed)
          (error "Failed deleting %s: %S" path (plist-get res :failed)))))
     (t
      (delete-file path)))))

(defun sprite-hitl--skip-or-error (reason)
  "Return a `hitl-plan-skip' marker for REASON when available, else error."
  (if (fboundp 'hitl-plan-skip)
      (hitl-plan-skip reason)
    (error "%s" reason)))

(defun sprite-hitl--apply-clean ()
  "Execute deletion for `hitl-plan-current-target' after re-checking safety."
  (let* ((target hitl-plan-current-target)
         (name (plist-get target :name))
         (kind (plist-get target :kind))
         (paths (plist-get target :paths))
         (unknown (plist-get target :unknown))
         (protected (sprite-protected-names))
         (decision (sprite-hitl--decision-for-target target)))
    (cond
     ((plist-get target :protected)
      (sprite-hitl--skip-or-error (or (plist-get target :reason) "protected")))
     ((and name (member name protected))
      (sprite-hitl--skip-or-error (format "protected instance: %s" name)))
     ((and name (sprite--running-p name))
      (sprite-hitl--skip-or-error (format "instance is now running: %s" name)))
     ((and name (sprite-bespoke-p name))
      (sprite-hitl--skip-or-error (format "bespoke instance: %s" name)))
     ((and unknown
           (or (null decision)
               (not (and (eq (hitl-plan-step-status decision) 'done)
                         (eq (hitl-plan-step-response decision) t)))))
      (sprite-hitl--skip-or-error "unknown artifacts present; cleanup declined"))
     ((and (eq kind 'worker-root) name)
      (let ((res (sprite-wipe-owned name :report t :allow-non-decommissioned t)))
        (when (eq (plist-get res :status) 'partial)
          (error "Partial wipe for %s: %S" name (plist-get res :failed)))))
     (t
      (dolist (p paths)
        (sprite-hitl--delete-path-safely p))
      (when (and name (eq kind 'flat-group))
        (sprite--wipe-server-files name))))))

(defun sprite-hitl--steps-for-items (items)
  "Build ordered `hitl-plan' step specs for audit ITEMS."
  (seq-mapcat
   (lambda (item)
     (let ((unknown (plist-get item :unknown))
           (protected (plist-get item :protected)))
       (append
        (when (and unknown (not protected))
          (list
           (list :op 'decide
                 :target (list :id (list 'sprite-clean-unknown (plist-get item :id))
                               :target-id (plist-get item :id)
                               :prompt (format "Clean known paths for %s (keeping %d unknown)?"
                                               (or (plist-get item :name)
                                                   (plist-get item :id))
                                               (length unknown))
                               :options '((nil . "Skip group")
                                          (t . "Delete known paths only"))
                               :default nil
                               :risky t
                               :context (string-join unknown "; ")))))
        (list (list :op 'clean :target item)))))
   items))

(defun sprite-hitl-clean-collect (&optional directory)
  "Audit DIRECTORY and return `(:steps STEPS)' for `sprite-clean' plans."
  (let ((items (sprite-metadata-audit directory)))
    (list :steps (sprite-hitl--steps-for-items items))))

;;;###autoload
(defun sprite-hitl-register-domain ()
  "Lazily register the `sprite-clean' domain with `hitl-plan'.
Returns non-nil if registered (or already registered), nil when
`hitl-plan' is unavailable."
  (when (sprite-hitl--load-optional-hitl)
    (unless (hitl-plan-get-domain 'sprite-clean)
      (hitl-plan-register-domain 'sprite-clean
        :label "Sprite metadata cleanup"
        :resolve-target #'identity
        :format-target #'sprite-hitl--format-target
        :visit-target #'sprite-hitl--visit-target
        :directory #'sprite-hitl--plan-directory
        :after-steps-added #'sprite-hitl--after-steps-added
        :sanitize-target #'sprite-hitl--sanitize-target)
      (hitl-plan-register-op 'sprite-clean 'clean
        :key ?d
        :label "clean sprite metadata"
        :apply #'sprite-hitl--apply-clean
        :describe (lambda (&rest _) "delete verified owned sprite metadata")
        :schema '("none: each target carries its own verified paths"))
      (when (fboundp 'hitl-plan-register-collect)
        (hitl-plan-register-collect 'sprite-clean
                                    :collectors '(sprite-hitl-clean-collect))))
    t))

;;;###autoload
(defun sprite-hitl-clean-plan (&optional directory)
  "Build and review a cleanup plan for existing sprite metadata in DIRECTORY.
Uses `hitl-plan' when installed (with async collection when
`hitl-plan-create-collecting' is available).  Falls back to
`sprite-state-cleanup-review' when `hitl-plan' is absent."
  (interactive (list (when current-prefix-arg
                       (read-directory-name "Audit sprite metadata under: "))))
  (let ((dir (expand-file-name (or directory user-emacs-directory))))
    (cond
     ((not (sprite-hitl-register-domain))
      (message "hitl-plan unavailable; falling back to stale lock review")
      (or (sprite-state-cleanup-review dir)
          (user-error "Install `hitl-plan' for full sprite metadata cleanup plans")))
     ((fboundp 'hitl-plan-create-collecting)
      (let ((plan (hitl-plan-create-collecting
                   :domain 'sprite-clean
                   :collector 'sprite-hitl-clean-collect
                   :feature 'sprite-hitl
                   :args (list dir)
                   :op 'clean
                   :label (format "audit sprite metadata under %s"
                                  (abbreviate-file-name dir))
                   :description (format "Review and purge stale sprite metadata under %s"
                                        (abbreviate-file-name dir)))))
        (hitl-plan-review plan)
        (when (fboundp 'hitl-plan-collect-start)
          (hitl-plan-collect-start plan))
        plan))
     (t
      (let* ((items (sprite-metadata-audit dir))
             (steps (sprite-hitl--steps-for-items items))
             (plan (hitl-plan-create
                    :domain 'sprite-clean
                    :execution 'steps
                    :description (format "Review and purge stale sprite metadata under %s"
                                         (abbreviate-file-name dir)))))
        (when (fboundp 'hitl-plan-insert-steps)
          (hitl-plan-insert-steps plan nil steps))
        (hitl-plan-review plan)
        plan)))))

(provide 'sprite-hitl)
;;; sprite-hitl.el ends here
