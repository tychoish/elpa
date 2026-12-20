;;; stax-reminders.el --- Attention tracking and reminders for stax -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Keywords: tools, convenience
;; URL: https://github.com/tychoish/stax.el

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Selected-window attention tracking, opt-in per-entry reminder
;; policies (cadence, inactivity, and completed-but-retained), rate
;; limiting, snooze, quiet periods, and sleep/wake burst suppression.
;; Loading this module has no side effects; timers and hooks are only
;; installed when explicitly started and are reversed on teardown.

;;; Code:

(require 'alert)
(require 'cl-lib)
(require 'seq)
(require 'stax-model)
(require 'stax-store)
(require 'subr-x)

(declare-function sprite-system-add-on-idle "sprite-system" (fn))
(declare-function sprite-system-remove-on-idle "sprite-system" (fn))

(defvar sprite-system-before-sleep-hook)
(defvar sprite-system-after-sleep-hook)

(defcustom stax-reminder-poll-interval 60
  "Seconds between periodic reminder evaluations when active."
  :type 'integer
  :group 'stax)

(defcustom stax-reminder-min-repeat-interval 900
  "Minimum seconds before repeating the same reminder reason."
  :type 'integer
  :group 'stax)

(defcustom stax-emacs-idle-threshold 300
  "Seconds of Emacs idle before activity provider reports `idle'."
  :type 'integer
  :group 'stax)

(defcustom stax-quiet-hours nil
  "Optional `(START-HOUR . END-HOUR)' cons cell suppressing reminders.
Hours are integers 0..23.  When START-HOUR > END-HOUR, wraps midnight."
  :type '(choice (const :tag "Disabled" nil)
                 (cons (integer :tag "Start hour")
                       (integer :tag "End hour")))
  :group 'stax)

(defcustom stax-quiet-predicate nil
  "Optional zero-arg predicate returning non-nil during quiet periods."
  :type '(choice (const :tag "None" nil) function)
  :group 'stax)

(defcustom stax-enable-sprite-integration t
  "When non-nil, integrate with `sprite-system' sleep and idle hooks."
  :type 'boolean
  :group 'stax)

(defcustom stax-attention-save-threshold 30
  "Minimum seconds between attention updates before scheduling a disk save."
  :type 'integer
  :group 'stax)

(defvar stax-notify-function #'stax--default-notify
  "Function called to deliver a reminder notification.
Called with `(ENTRY REASON MESSAGE &rest PROPS)'.")

(defvar stax-activity-provider-function #'stax--default-activity-provider
  "Zero-arg function returning `active', `idle', `asleep', or `unknown'.")

(defvar stax--reminder-timer nil
  "Repeating timer for periodic reminder evaluation.")

(defvar stax--reminders-active nil
  "Non-nil when stax attention hooks and reminder timer are active.")

(defvar stax--system-sleeping nil
  "Non-nil when the system is reported asleep or locked.")

(defvar stax--last-selected-buffer nil
  "Most recently attended non-minibuffer buffer in a selected window.")

(defvar stax--sprite-hooks-installed nil
  "Non-nil when `sprite-system' hooks were registered by stax.")

(defun stax--default-notify (entry _reason message &rest props)
  "Deliver MESSAGE via `alert' (or `message' fallback) for ENTRY with PROPS."
  (let* ((title (or (plist-get props :title) "stax"))
         (severity (or (plist-get props :severity) 'normal))
         (target (and entry (stax-entry-target entry)))
         (buf (and target (stax-live-buffer-for-target target)))
         (mode (and target (plist-get target :major-mode)))
         (id (and entry (stax-entry-id entry))))
    (if (fboundp 'alert)
        (alert message
               :title title
               :severity severity
               :category 'stax
               :id id
               :buffer buf
               :mode mode)
      (message "%s: %s" title message))))

(defun stax--default-activity-provider ()
  "Return `asleep', `idle', `active', or `unknown' from local signals."
  (cond
   (stax--system-sleeping 'asleep)
   ((when-let* ((idle (current-idle-time)))
      (>= (float-time idle) stax-emacs-idle-threshold))
    'idle)
   ((current-idle-time) 'active)
   (t 'unknown)))

(defun stax-quiet-p (&optional now)
  "Return non-nil when reminders are currently suppressed by quiet rules.
NOW overrides the timestamp used for `stax-quiet-hours'."
  (or (and (functionp stax-quiet-predicate)
           (funcall stax-quiet-predicate))
      (when (consp stax-quiet-hours)
        (let* ((ts (or now (stax-now)))
               (hour (decoded-time-hour (decode-time ts)))
               (start (car stax-quiet-hours))
               (end (cdr stax-quiet-hours)))
          (if (<= start end)
              (and (>= hour start) (< hour end))
            (or (>= hour start) (< hour end)))))))

(cl-defun stax-configure-entry-reminder
    (tree entry-id &key cadence inactivity completed disabled snoozed-until)
  "Update reminder settings on ENTRY-ID in TREE.
Returns the updated reminder plist."
  (let* ((entry (stax-require-entry tree entry-id))
         (rem (copy-sequence (stax-entry-reminder entry))))
    (when cadence
      (setq rem (plist-put rem :cadence cadence)))
    (when inactivity
      (setq rem (plist-put rem :inactivity inactivity)))
    (when completed
      (setq rem (plist-put rem :completed completed)))
    (setq rem (plist-put rem :disabled (and disabled t)))
    (when snoozed-until
      (setq rem (plist-put rem :snoozed-until snoozed-until)))
    (setf (stax-entry-reminder entry) rem)
    rem))

(defun stax-snooze-entry (tree entry-id duration-seconds &optional now)
  "Snooze reminders for ENTRY-ID in TREE for DURATION-SECONDS."
  (unless (and (numberp duration-seconds) (> duration-seconds 0))
    (user-error "Snooze duration must be a positive number of seconds"))
  (let* ((entry (stax-require-entry tree entry-id))
         (ts (or now (stax-now)))
         (until (+ ts duration-seconds))
         (rem (plist-put (copy-sequence (stax-entry-reminder entry))
                         :snoozed-until until)))
    (setf (stax-entry-reminder entry) rem)
    until))

(defun stax-disable-entry-reminder (tree entry-id &optional disable)
  "Set disabled state (default t) on ENTRY-ID's reminder in TREE."
  (let* ((entry (stax-require-entry tree entry-id))
         (flag (if (null disable)
                   t
                 disable))
         (rem (plist-put (copy-sequence (stax-entry-reminder entry))
                         :disabled (and flag t))))
    (setf (stax-entry-reminder entry) rem)
    rem))

(defun stax--reason-rate-limited-p (rem reason now)
  "Return non-nil if REM notified for REASON within repeat interval at NOW."
  (let* ((by-reason (plist-get rem :last-notified-by-reason))
         (prev (or (alist-get reason by-reason)
                   (when (eq reason (plist-get rem :last-reason))
                     (plist-get rem :last-notified)))))
    (and prev
         (< (- now prev) stax-reminder-min-repeat-interval))))

(defun stax--entry-due-reasons (entry now)
  "Return ordered list of due reminder reason symbols for ENTRY at NOW."
  (let ((rem (stax-entry-reminder entry))
        (status (stax-entry-status entry)))
    (when (and rem
               (not (eq status 'done))
               (not (plist-get rem :disabled))
               (or (null (plist-get rem :snoozed-until))
                   (>= now (plist-get rem :snoozed-until))))
      (let ((reasons nil)
            (last-notified (plist-get rem :last-notified))
            (last-attended (or (stax-entry-last-attended entry)
                               (stax-entry-created-at entry)
                               now)))
        (when-let* ((comp-age (plist-get rem :completed))
                    (comp-at (stax-entry-completed-at entry)))
          (when (and (memq status '(finished failed))
                     (>= (- now comp-at) comp-age)
                     (not (stax--reason-rate-limited-p rem 'completed now)))
            (push 'completed reasons)))
        (when-let* ((inact (plist-get rem :inactivity)))
          (when (and (eq status 'active)
                     (>= (- now last-attended) inact)
                     (not (stax--reason-rate-limited-p rem 'inactivity now)))
            (push 'inactivity reasons)))
        (when-let* ((cadence (plist-get rem :cadence)))
          (let ((base (or last-notified
                          (stax-entry-created-at entry)
                          now)))
            (when (and (>= (- now base) cadence)
                       (not (stax--reason-rate-limited-p rem 'cadence now)))
              (push 'cadence reasons))))
        (nreverse reasons)))))

(defun stax-format-duration (seconds)
  "Format SECONDS into a compact human-readable duration."
  (let ((secs (max 0 (truncate seconds))))
    (cond
     ((< secs 60) (format "%ds" secs))
     ((< secs 3600) (format "%dm" (/ secs 60)))
     ((< secs 86400) (format "%dh" (/ secs 3600)))
     (t (format "%dd" (/ secs 86400))))))

(defun stax--format-reminder-message (tree entry reasons now)
  "Format notification message for ENTRY in TREE with due REASONS at NOW."
  (let* ((stack (stax-get-stack tree (stax-entry-stack-id entry)))
         (stack-title (if stack
                          (stax-stack-title stack)
                        "Root"))
         (primary (car reasons))
         (note (stax-entry-annotation entry))
         (reason-text
          (pcase primary
            ('completed
             (format "%s %s (%s ago)"
                     (if (eq (stax-entry-status entry) 'failed)
                         "Failed"
                       "Finished")
                     (or (stax-entry-status-context entry) "")
                     (stax-format-duration
                      (- now (or (stax-entry-completed-at entry) now)))))
            ('inactivity
             (format "Inactive for %s"
                     (stax-format-duration
                      (- now (or (stax-entry-last-attended entry) now)))))
            ('cadence "Scheduled check-in")
            (_ "Reminder")))
         (extra (when (cdr reasons)
                  (format " (+%s)"
                          (mapconcat #'symbol-name (cdr reasons) ", ")))))
    (string-trim
     (format "[%s] %s: %s%s%s"
             stack-title
             (stax-entry-label entry)
             (string-trim reason-text)
             (or extra "")
             (if (and note (not (string-empty-p note)))
                 (format " — %s" note)
               "")))))

(defun stax--record-delivery (entry reasons now)
  "Record delivery timestamp NOW for REASONS on ENTRY."
  (let* ((rem (copy-sequence (stax-entry-reminder entry)))
         (by-reason (copy-alist (plist-get rem :last-notified-by-reason))))
    (seq-do (lambda (r)
              (setf (alist-get r by-reason) now))
            reasons)
    (setq rem (plist-put rem :last-notified now))
    (setq rem (plist-put rem :last-reason (car reasons)))
    (setq rem (plist-put rem :last-notified-by-reason by-reason))
    (setf (stax-entry-reminder entry) rem)))

(defun stax--deliver-wake-summary (tree candidates ts)
  "Deliver at most one coalesced summary for CANDIDATES in TREE at TS."
  (when-let* ((valid (seq-filter (lambda (pair)
                                   (stax-get-entry tree (stax-entry-id (car pair))))
                                 candidates))
              (labels (seq-map (lambda (pair) (stax-entry-label (car pair)))
                               valid))
              (msg (format "%d stax reminders due after resume: %s"
                           (length valid)
                           (string-join (seq-take labels 3) ", "))))
    (seq-do (lambda (pair)
              (stax--record-delivery (car pair) (cdr pair) ts))
            valid)
    (funcall stax-notify-function (caar valid) 'wake-summary msg
             :title "stax" :severity 'normal)
    (stax-request-save)
    (list (list :entry-id (stax-entry-id (caar valid))
                :reasons '(wake-summary)
                :message msg))))

(cl-defun stax-evaluate-reminders (tree &key now wake)
  "Evaluate all reminders in TREE at NOW and deliver due alerts.
When WAKE is non-nil, coalesce all due reminders into at most one
summary notification to suppress post-sleep bursts.
Returns a list of delivered plists `(:entry-id ID :reasons LIST :message STR)'."
  (let* ((ts (or now (stax-now)))
         (activity (funcall stax-activity-provider-function)))
    (unless (or (eq activity 'asleep) (stax-quiet-p ts))
      (when-let* ((candidates
                   (thread-last (stax-tree-all-entries tree)
                                (seq-map (lambda (entry)
                                           (when-let* ((reasons (stax--entry-due-reasons entry ts)))
                                             (cons entry reasons))))
                                (seq-filter #'identity))))
        (if (and wake (> (length candidates) 1))
            (stax--deliver-wake-summary tree candidates ts)
          (let ((delivered nil))
            (seq-do
             (lambda (pair)
               (when-let* ((eid (stax-entry-id (car pair)))
                           (live-entry (stax-get-entry tree eid))
                           (reasons (stax--entry-due-reasons live-entry ts)))
                 (let ((msg (stax--format-reminder-message
                             tree live-entry reasons ts))
                       (sev (if (eq (stax-entry-status live-entry) 'failed)
                                'high
                              'normal)))
                   (stax--record-delivery live-entry reasons ts)
                   (funcall stax-notify-function live-entry (car reasons) msg
                            :title "stax" :severity sev)
                   (push (list :entry-id eid :reasons reasons :message msg)
                         delivered))))
             candidates)
            (when delivered
              (stax-request-save))
            (nreverse delivered)))))))

(defun stax--on-reminder-tick ()
  "Periodic timer callback evaluating reminders for the active tree."
  (when (and stax--reminders-active stax--tree)
    (stax-evaluate-reminders stax--tree)))

(defun stax--sync-leaving-buffer (prev-buf next-buf)
  "Update target locations on entries matching PREV-BUF before NEXT-BUF."
  (when (and (buffer-live-p prev-buf)
             (not (eq prev-buf next-buf))
             stax--tree)
    (let ((matches (stax-find-entries-by-buffer stax--tree prev-buf)))
      (when matches
        (seq-do (lambda (entry)
                  (stax-update-target-from-buffer entry prev-buf))
                matches)
        (stax-request-save)))))

(defun stax--record-window-buffer-attention (buf)
  "Record attention for BUF if it is a normal live buffer."
  (when (and (buffer-live-p buf)
             (not (minibufferp buf))
             (not (equal (buffer-name buf) "*stax*"))
             stax--tree)
    (stax--sync-leaving-buffer stax--last-selected-buffer buf)
    (setq stax--last-selected-buffer buf)
    (let* ((now (stax-now))
           (matches (stax-find-entries-by-buffer stax--tree buf))
           (should-save
            (seq-some (lambda (entry)
                        (let ((prev (stax-entry-last-attended entry)))
                          (or (null prev)
                              (>= (- now prev) stax-attention-save-threshold))))
                      matches)))
      (when matches
        (stax-record-attention stax--tree buf now)
        (when should-save
          (stax-request-save))))))

(defun stax--on-kill-emacs ()
  "Flush pending stax changes when Emacs exits."
  (stax-flush-save))

(defun stax--on-window-selection-change (_frame)
  "Track `selected-window' focus changes for attention updates."
  (let ((inhibit-quit t))
    (when-let* ((win (selected-window))
                (buf (window-buffer win)))
      (stax--record-window-buffer-attention buf))))

(defun stax--on-window-buffer-change (frame-or-win)
  "Track buffer switches inside the selected window for FRAME-OR-WIN."
  (let ((inhibit-quit t)
        (win (if (windowp frame-or-win)
                 frame-or-win
               (frame-selected-window frame-or-win))))
    (when (and (window-live-p win)
               (eq win (selected-window)))
      (stax--record-window-buffer-attention (window-buffer win)))))

(defun stax-on-sleep ()
  "Handle system sleep or lock notification."
  (setq stax--system-sleeping t))

(defun stax-on-wake ()
  "Handle system resume or unlock with burst-suppressed evaluation."
  (setq stax--system-sleeping nil)
  (when (and stax--reminders-active stax--tree)
    (stax-evaluate-reminders stax--tree :wake t)))

(defun stax--on-sprite-idle ()
  "Evaluate reminders when `sprite-system-idle-hook' fires."
  (when (and stax--reminders-active stax--tree)
    (stax-evaluate-reminders stax--tree)))

(defun stax-enable-reminders ()
  "Start attention tracking hooks and periodic reminder evaluation."
  (unless stax--reminders-active
    (setq stax--reminders-active t)
    (setq stax--last-selected-buffer (window-buffer (selected-window)))
    (add-hook 'window-selection-change-functions #'stax--on-window-selection-change)
    (add-hook 'window-buffer-change-functions #'stax--on-window-buffer-change)
    (add-hook 'kill-emacs-hook #'stax--on-kill-emacs)
    (when (and stax-enable-sprite-integration
               (featurep 'sprite-system))
      (add-hook 'sprite-system-before-sleep-hook #'stax-on-sleep)
      (add-hook 'sprite-system-after-sleep-hook #'stax-on-wake)
      (when (fboundp 'sprite-system-add-on-idle)
        (sprite-system-add-on-idle #'stax--on-sprite-idle))
      (setq stax--sprite-hooks-installed t))
    (when stax--reminder-timer
      (cancel-timer stax--reminder-timer))
    (setq stax--reminder-timer
          (run-with-timer stax-reminder-poll-interval
                          stax-reminder-poll-interval
                          #'stax--on-reminder-tick))))

(defun stax-disable-reminders ()
  "Stop attention tracking hooks and reminder timers cleanly."
  (setq stax--reminders-active nil)
  (setq stax--system-sleeping nil)
  (setq stax--last-selected-buffer nil)
  (remove-hook 'window-selection-change-functions #'stax--on-window-selection-change)
  (remove-hook 'window-buffer-change-functions #'stax--on-window-buffer-change)
  (remove-hook 'kill-emacs-hook #'stax--on-kill-emacs)
  (when stax--sprite-hooks-installed
    (remove-hook 'sprite-system-before-sleep-hook #'stax-on-sleep)
    (remove-hook 'sprite-system-after-sleep-hook #'stax-on-wake)
    (when (fboundp 'sprite-system-remove-on-idle)
      (sprite-system-remove-on-idle #'stax--on-sprite-idle))
    (setq stax--sprite-hooks-installed nil))
  (when stax--reminder-timer
    (cancel-timer stax--reminder-timer)
    (setq stax--reminder-timer nil)))

(provide 'stax-reminders)
;;; stax-reminders.el ends here
