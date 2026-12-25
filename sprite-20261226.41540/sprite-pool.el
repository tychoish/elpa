;;; sprite-pool.el --- Controller worker pool reconciliation for sprite -*- lexical-binding: t; -*-

;; Author: Sam Kleinman
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (seq "2.24") (map "3.0"))
;; URL: https://github.com/tychoish/sprite
;; Keywords: tools, daemon, processes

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
;; Controller-only worker pool reconciliation for sprite.el.
;; `sprite-pool-mode' maintains a single repeating timer that invokes
;; `sprite-pool-reconcile' to keep at least `sprite-min-count' pool-eligible
;; direct child workers ready, bounded by `sprite-max-count'.
;;
;; Worker instances (where `sprite-worker-p' is non-nil) never maintain pools
;; recursively.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'map)
(require 'sprite)
(require 'sprite-daemon)

(defgroup sprite-pool nil
  "Controller worker pool supervision for sprite."
  :group 'sprite)

(defcustom sprite-min-count 0
  "Minimum number of ready pool-eligible workers maintained by `sprite-pool-mode'."
  :type 'natnum
  :group 'sprite-pool)

(defcustom sprite-pool-reconcile-interval 10
  "Seconds between periodic `sprite-pool-reconcile' passes."
  :type 'number
  :group 'sprite-pool)

(defcustom sprite-pool-probe-limit 4
  "Maximum number of direct child workers probed per reconciliation pass."
  :type 'integer
  :group 'sprite-pool)

(defcustom sprite-pool-retry-base-delay 2
  "Base cooldown seconds after a failed worker start or recovery."
  :type 'number
  :group 'sprite-pool)

(defcustom sprite-pool-retry-max-delay 60
  "Maximum capped exponential backoff seconds between recovery attempts."
  :type 'number
  :group 'sprite-pool)

(defcustom sprite-pool-max-retries 5
  "Maximum consecutive failed recovery attempts before manual reset."
  :type 'integer
  :group 'sprite-pool)

(defcustom sprite-pool-startup-timeout 30
  "Seconds before an asynchronously starting pool worker times out."
  :type 'number
  :group 'sprite-pool)

(defvar sprite-pool--timer nil
  "Repeating timer owned by `sprite-pool-mode'.")

(defvar sprite-pool--reconciling nil
  "Non-nil while `sprite-pool-reconcile' is executing.")

(defvar sprite-pool--probe-cursor 0
  "Rotating index for bounded child probing across reconciliation passes.")

(defvar sprite-pool--last-status nil
  "Status plist returned by the most recent `sprite-pool-reconcile' pass.")

(defvar sprite-pool--active nil
  "Non-nil when `sprite-pool-mode' has active controller supervision.")

(defvar sprite-pool--global-failures 0
  "Consecutive spawn/recovery failures across fresh workers.")

(defun sprite-pool--validate-settings ()
  "Validate pool configuration variables, signaling `user-error' if invalid."
  (unless (and (integerp sprite-min-count) (>= sprite-min-count 0))
    (user-error "Invalid `sprite-min-count': %S" sprite-min-count))
  (unless (and (integerp sprite-max-count) (>= sprite-max-count 0))
    (user-error "Invalid `sprite-max-count': %S" sprite-max-count))
  (when (> sprite-min-count sprite-max-count)
    (user-error "`sprite-min-count' (%d) exceeds `sprite-max-count' (%d)"
                sprite-min-count sprite-max-count))
  (unless (and (integerp sprite-pool-probe-limit) (> sprite-pool-probe-limit 0))
    (user-error "Invalid `sprite-pool-probe-limit': %S" sprite-pool-probe-limit))
  (unless (and (integerp sprite-pool-max-retries) (> sprite-pool-max-retries 0))
    (user-error "Invalid `sprite-pool-max-retries': %S" sprite-pool-max-retries))
  (unless (and (numberp sprite-pool-reconcile-interval) (> sprite-pool-reconcile-interval 0))
    (user-error "Invalid `sprite-pool-reconcile-interval': %S" sprite-pool-reconcile-interval))
  (unless (and (numberp sprite-pool-retry-base-delay) (> sprite-pool-retry-base-delay 0))
    (user-error "Invalid `sprite-pool-retry-base-delay': %S" sprite-pool-retry-base-delay))
  (unless (and (numberp sprite-pool-retry-max-delay)
               (>= sprite-pool-retry-max-delay sprite-pool-retry-base-delay))
    (user-error "Invalid `sprite-pool-retry-max-delay': %S" sprite-pool-retry-max-delay)))

(defun sprite-pool--direct-pool-children ()
  "Return sorted list of direct non-decommissioned pool-eligible children."
  (let ((self (sprite-instance-name)))
    (thread-last (sprite--registry-all)
      (seq-filter (lambda (s)
                    (and (equal (sprite-parent s) self)
                         (sprite--full-name-p (sprite-name s))
                         (sprite-pool-eligible-p s))))
      (seq-sort (lambda (a b) (string-lessp (sprite-name a) (sprite-name b)))))))

(defun sprite-pool--probe-bounded (children)
  "Probe up to `sprite-pool-probe-limit' entries in CHILDREN."
  (let* ((candidates (seq-filter (lambda (s)
                                   (let ((full (sprite-name s)))
                                     (and (not (sprite-suspended s))
                                          (not (sprite--starting-p full)))))
                                 children))
         (total (length candidates)))
    (when (> total 0)
      (let* ((limit (min sprite-pool-probe-limit total))
             (start (mod sprite-pool--probe-cursor total)))
        (dotimes (i limit)
          (let* ((s (nth (mod (+ start i) total) candidates))
                 (full (sprite-name s))
                 (live (sprite--running-p full)))
            (if live
                (sprite--clear-start-failure full)
              (unless (memq (sprite-running-status s) '(failed))
                (setf (sprite-running-status s) 'dead)))))
        (setq sprite-pool--probe-cursor (mod (+ start limit) total))))))

(defun sprite-pool--classify-children (children now)
  "Classify CHILDREN at timestamp NOW into status buckets."
  (let (ready busy starting suspended cooldown exhausted stopped)
    (dolist (s children)
      (let* ((full (sprite-name s))
             (attempts (or (sprite-start-attempts s) 0))
             (cd (sprite-cooldown-until s)))
        (cond
         ((sprite--starting-p full)
          (push s starting))
         ((sprite-suspended s)
          (push s suspended))
         ((eq (sprite-running-status s) 'running)
          (push s ready)
          (unless (sprite--available-p s)
            (push s busy)))
         ((>= attempts sprite-pool-max-retries)
          (push s exhausted))
         ((and cd (< now cd))
          (push s cooldown))
         (t
          (push s stopped)))))
    (list :ready (nreverse ready)
          :busy (nreverse busy)
          :starting (nreverse starting)
          :suspended (nreverse suspended)
          :cooldown (nreverse cooldown)
          :exhausted (nreverse exhausted)
          :stopped (nreverse stopped))))

(defun sprite-pool--allocate-fresh-worker (_active-count)
  "Pre-register a fresh pool-tagged worker entry without blocking."
  (let* ((parent (sprite-instance-name))
         (wname "worker")
         (idx (sprite--next-idx parent wname))
         (full (sprite--format-full-name parent idx wname))
         (s (sprite--make :name full
                          :idx idx
                          :parent parent
                          :unique-name wname
                          :state-dir (sprite-state-directory :full-name full :lifecycle 'pool)
                          :root-dir (sprite-instance-root full 'pool)
                          :lifecycle 'pool
                          :tags '(pool))))
    (sprite--registry-put s)
    s))

(defun sprite-pool--reap-dead-ephemeral ()
  "Reap dead direct `ephemeral' children during pool reconciliation."
  (let ((self (sprite-instance-name)))
    (dolist (s (sprite--registry-all))
      (when (and (equal (sprite-parent s) self)
                 (sprite--full-name-p (sprite-name s))
                 (sprite-ephemeral-p s)
                 (not (sprite--starting-p (sprite-name s))))
        (sprite--reap-ephemeral-if-dead (sprite-name s))))))

;;;###autoload
(defun sprite-pool-reconcile ()
  "Perform one bounded reconciliation pass for the controller worker pool.
No-op in worker instances (`sprite-worker-p') and during reentrant calls.
Returns a status plist summarizing worker counts and any spawn initiated."
  (interactive)
  (cond
   ((sprite-worker-p)
    (setq sprite-pool--last-status
          (list :status 'worker-noop :ready 0 :target 0 :max sprite-max-count)))
   (t
    (sprite-pool--validate-settings)
    (if sprite-pool--reconciling
        (list :status 'reentrant-skipped)
      (let ((sprite-pool--reconciling t))
        (sprite--discover-and-sync-registry)
        (sprite-pool--reap-dead-ephemeral)
        (let ((children (sprite-pool--direct-pool-children)))
          (sprite-pool--probe-bounded children)
          (let* ((now (float-time))
                 (buckets (sprite-pool--classify-children children now))
                 (ready-count (length (plist-get buckets :ready)))
                 (busy-count (length (plist-get buckets :busy)))
                 (starting-count (length (plist-get buckets :starting)))
                 (cooldown (plist-get buckets :cooldown))
                 (exhausted (plist-get buckets :exhausted))
                 (stopped (plist-get buckets :stopped))
                 (effective-active (+ ready-count starting-count))
                 (pending-recovery (+ (length cooldown) (length exhausted)))
                 (deficit (max 0 (- sprite-min-count effective-active)))
                 (capacity (max 0 (- sprite-max-count effective-active)))
                 spawned)
            (when (and (> deficit 0)
                       (> capacity 0)
                       (< sprite-pool--global-failures sprite-pool-max-retries)
                       (or stopped (= pending-recovery 0)))
              (let* ((target (or (car stopped)
                                 (sprite-pool--allocate-fresh-worker effective-active)))
                     (full (sprite-name target))
                     (res (sprite--ensure-running-async
                           full
                           :timeout sprite-pool-startup-timeout
                           :base-delay sprite-pool-retry-base-delay
                           :max-delay sprite-pool-retry-max-delay)))
                (pcase (plist-get res :status)
                  ('starting
                   (setq spawned full
                         starting-count (1+ starting-count)
                         sprite-pool--global-failures 0))
                  ('running
                   (setq spawned full
                         ready-count (1+ ready-count)
                         sprite-pool--global-failures 0))
                  ('failed
                   (cl-incf sprite-pool--global-failures)))))
            (setq sprite-pool--last-status
                  (list :status 'ok
                        :ready ready-count
                        :busy busy-count
                        :starting starting-count
                        :stopped (length stopped)
                        :suspended (length (plist-get buckets :suspended))
                        :cooldown (length cooldown)
                        :exhausted (length exhausted)
                        :target sprite-min-count
                        :max sprite-max-count
                        :spawned spawned)))))))))

;;;###autoload
(defun sprite-pool-reset-retries (&optional name)
  "Clear failure counters and cooldowns for NAME or all direct pool children."
  (interactive)
  (setq sprite-pool--global-failures 0)
  (let ((targets (if name
                     (list (sprite--registry-get (sprite--resolve-name name)))
                   (sprite-pool--direct-pool-children))))
    (dolist (s targets)
      (when s
        (setf (sprite-start-attempts s) 0
              (sprite-cooldown-until s) nil
              (sprite-last-failure s) nil
              (sprite-failure-reason s) nil)
        (when (eq (sprite-running-status s) 'failed)
          (setf (sprite-running-status s) 'dead))))))

(defun sprite-pool-status ()
  "Return the latest reconciliation status alongside `sprite-fleet-diagnostics'."
  (list :reconcile sprite-pool--last-status
        :fleet (sprite-fleet-diagnostics)))

(defun sprite-pool--stop-timers ()
  "Cancel the pool reconciliation timer and pending async readiness timers."
  (when sprite-pool--timer
    (cancel-timer sprite-pool--timer)
    (setq sprite-pool--timer nil))
  (dolist (full (map-keys sprite--start-reservations))
    (sprite--cancel-start-reservation full)))

;;;###autoload
(define-minor-mode sprite-pool-mode
  "Maintain a bounded minimum ready pool of sprite workers in controllers.
Does nothing in worker instances (`sprite-worker-p').  Disabling cancels
owned supervision timers without stopping healthy workers."
  :global t
  :group 'sprite-pool
  (cond
   ((and (not sprite-pool-mode) sprite-pool--active)
    (sprite-pool--stop-timers)
    (setq sprite-pool--active nil))
   ((not sprite-pool-mode) nil)
   ((sprite-worker-p)
    (setq sprite-pool-mode nil))
   ((not sprite-pool--active)
    (condition-case err
        (progn
          (sprite-pool--validate-settings)
          (sprite-pool--stop-timers)
          (sprite-pool-reset-retries)
          (setq sprite-pool--active t
                sprite-pool--timer
                (run-with-timer sprite-pool-reconcile-interval
                                sprite-pool-reconcile-interval
                                #'sprite-pool-reconcile))
          (sprite-pool-reconcile))
      (error
       (sprite-pool--stop-timers)
       (setq sprite-pool--active nil
             sprite-pool-mode nil)
       (signal (car err) (cdr err)))))))

(provide 'sprite-pool)
;;; sprite-pool.el ends here