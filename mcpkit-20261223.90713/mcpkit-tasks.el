;;; mcpkit-tasks.el --- Wire-agnostic MCP task lifecycle store -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: comm, tools, mcp, rpc
;; URL: https://github.com/tychoish/mcpkit.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Wire-format-agnostic, bounded, session-scoped asynchronous task store
;; for MCP servers.  Each task belongs to an owning session ID, carries an
;; unguessable ID, and transitions atomically from `working' to one
;; terminal state (`completed', `failed', or `cancelled').
;;
;; Task state is strictly process-local and in-memory; daemon restarts
;; discard active and retained tasks.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'map)
(require 'seq)
(require 'logx)

(define-error 'mcpkit-task-error "MCP task error")
(define-error 'mcpkit-task-capacity-error
              "MCP task capacity exceeded"
              'mcpkit-task-error)

(defgroup mcpkit-tasks nil
  "Asynchronous task lifecycle management for mcpkit."
  :group 'mcpkit
  :prefix "mcpkit-task-")

(defcustom mcpkit-task-max-per-session 16
  "Maximum number of active or retained tasks allowed per session."
  :type 'integer
  :group 'mcpkit-tasks)

(defcustom mcpkit-task-max-total 64
  "Maximum number of active or retained tasks allowed across the store."
  :type 'integer
  :group 'mcpkit-tasks)

(defcustom mcpkit-task-default-ttl 300
  "Default task retention TTL in seconds when the client omits one."
  :type 'integer
  :group 'mcpkit-tasks)

(defcustom mcpkit-task-max-ttl 1800
  "Maximum allowed task retention TTL in seconds."
  :type 'integer
  :group 'mcpkit-tasks)

(defcustom mcpkit-task-max-result-bytes (* 1024 1024)
  "Maximum serialized byte size retained for a single task result."
  :type 'integer
  :group 'mcpkit-tasks)

(defcustom mcpkit-task-wait-timeout 30
  "Maximum seconds a deferred task waiter blocks before timing out."
  :type 'number
  :group 'mcpkit-tasks)

(defcustom mcpkit-task-poll-interval-ms 500
  "Suggested client polling interval in milliseconds."
  :type 'integer
  :group 'mcpkit-tasks)

(defvar mcpkit-tasks--current-task nil
  "Dynamically bound to the active `mcpkit-task' during tool startup.")

(defvar mcpkit-tasks--default-store nil
  "Default process-local `mcpkit-task-store' instance.")

(cl-defstruct (mcpkit-task
               (:constructor make-mcpkit-task--raw)
               (:conc-name mcpkit-task-))
  "In-memory record for an asynchronous MCP tool execution."
  (id "" :type string :documentation "Unguessable task identifier.")
  (session-id "" :type string :documentation "Owning session identifier.")
  (tool-name "" :type string :documentation "Canonical tool name.")
  (status 'working :type symbol
          :documentation "Lifecycle state: working, completed, failed, cancelled.")
  (status-message nil :type (or null string)
                  :documentation "Optional human-readable status message.")
  (created-at "" :type string :documentation "ISO-8601 UTC creation time.")
  (last-updated-at "" :type string :documentation "ISO-8601 UTC update time.")
  (created-epoch 0.0 :type number :documentation "Float-time creation stamp.")
  (ttl-ms 300000 :type integer :documentation "Task TTL in milliseconds.")
  (poll-interval-ms 500 :type integer
                    :documentation "Suggested poll interval in ms.")
  (result nil :documentation "Normalized result payload when completed.")
  (error nil :documentation "Error plist (:code :message :data) when failed.")
  (cancel-fns nil :type list :documentation "Cleanup callbacks on cancel.")
  (waiters nil :type list :documentation "Pending (CALLBACK . TIMER) waiters.")
  (ttl-timer nil :documentation "Active Emacs timer for TTL expiry."))

(cl-defstruct (mcpkit-task-store
               (:constructor make-mcpkit-task-store--raw)
               (:conc-name mcpkit-task-store-))
  "Bounded, session-scoped store of `mcpkit-task' records."
  (tasks (make-hash-table :test #'equal)
         :documentation "Map from task ID string to `mcpkit-task'.")
  (by-session (make-hash-table :test #'equal)
              :documentation "Map from session ID to list of task IDs."))

(defun mcpkit-tasks-make-store ()
  "Create and return a fresh, empty `mcpkit-task-store'."
  (make-mcpkit-task-store--raw))

(defun mcpkit-tasks-default-store ()
  "Return the default `mcpkit-task-store', creating it lazily."
  (or mcpkit-tasks--default-store
      (setq mcpkit-tasks--default-store (mcpkit-tasks-make-store))))

(defun mcpkit-tasks--iso-timestamp (&optional time)
  "Format TIME (default now) as an ISO-8601 UTC string."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" time t))

(defun mcpkit-tasks-generate-id ()
  "Generate an unguessable task identifier without external binaries."
  (let ((hex
         (condition-case nil
             (when (file-readable-p "/dev/urandom")
               (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally "/dev/urandom" nil 0 16)
                 (when (= (buffer-size) 16)
                   (let (parts)
                     (dotimes (i 16)
                       (push (format "%02x" (char-after (1+ i))) parts))
                     (apply #'concat (nreverse parts))))))
           (error nil))))
    (concat "tsk_"
            (or hex
                (secure-hash 'sha256
                             (format "%s:%s:%s:%s"
                                     (emacs-pid)
                                     (float-time)
                                     (random most-positive-fixnum)
                                     (random most-positive-fixnum)))))))

(defun mcpkit-task-terminal-p (task)
  "Return non-nil when TASK is in a terminal state."
  (memq (mcpkit-task-status task) '(completed failed cancelled)))

(defun mcpkit-tasks--clamp-ttl-ms (requested-ms)
  "Clamp REQUESTED-MS into [1, `mcpkit-task-max-ttl' * 1000] milliseconds."
  (let ((max-ms (max 1 (* 1000 (max 1 mcpkit-task-max-ttl))))
        (def-ms (max 1 (* 1000 (max 1 mcpkit-task-default-ttl)))))
    (if (and (integerp requested-ms) (> requested-ms 0))
        (min requested-ms max-ms)
      (min def-ms max-ms))))

(defun mcpkit-tasks--cancel-timer (timer)
  "Cancel TIMER safely if it is a live timer object."
  (when (timerp timer)
    (ignore-errors (cancel-timer timer))))

(defun mcpkit-tasks--run-cancel-hooks (task)
  "Invoke and clear all registered cancellation hooks on TASK."
  (let ((fns (nreverse (mcpkit-task-cancel-fns task))))
    (setf (mcpkit-task-cancel-fns task) nil)
    (dolist (fn fns)
      (condition-case err
          (funcall fn)
        (error
         (logx-warn :cat 'mcpkit-tasks
                    :msg (format "Task %s cancel hook failed: %s"
                                 (mcpkit-task-id task)
                                 (error-message-string err))))))))

(defun mcpkit-tasks--notify-waiters (task outcome)
  "Cancel waiter timers and notify all pending waiters on TASK with OUTCOME."
  (let ((waiters (nreverse (mcpkit-task-waiters task))))
    (setf (mcpkit-task-waiters task) nil)
    (dolist (entry waiters)
      (mcpkit-tasks--cancel-timer (cdr entry))
      (condition-case err
          (funcall (car entry) outcome task)
        (error
         (logx-warn :cat 'mcpkit-tasks
                    :msg (format "Task %s waiter callback failed: %s"
                                 (mcpkit-task-id task)
                                 (error-message-string err))))))))

(defun mcpkit-tasks--remove-task (store task)
  "Delete TASK from STORE, cancelling its timers."
  (let ((id (mcpkit-task-id task))
        (sid (mcpkit-task-session-id task)))
    (mcpkit-tasks--cancel-timer (mcpkit-task-ttl-timer task))
    (setf (mcpkit-task-ttl-timer task) nil)
    (map-delete (mcpkit-task-store-tasks store) id)
    (let ((remaining (delete id (copy-sequence
                                 (map-elt (mcpkit-task-store-by-session store)
                                          sid)))))
      (if remaining
          (setf (map-elt (mcpkit-task-store-by-session store) sid) remaining)
        (map-delete (mcpkit-task-store-by-session store) sid)))))

(defun mcpkit-tasks--oldest-terminal (tasks)
  "Return the oldest terminal `mcpkit-task' in TASKS, or nil."
  (let ((terminal (seq-filter #'mcpkit-task-terminal-p tasks)))
    (car (sort terminal
               (lambda (a b)
                 (< (mcpkit-task-created-epoch a)
                    (mcpkit-task-created-epoch b)))))))

(defun mcpkit-tasks--ensure-capacity (store session-id)
  "Ensure STORE has room for another task in SESSION-ID.
Evicts the oldest terminal tasks before rejecting with
`mcpkit-task-capacity-error'."
  (let ((tasks-tbl (mcpkit-task-store-tasks store))
        (sess-tbl (mcpkit-task-store-by-session store)))
    (while (>= (length (map-elt sess-tbl session-id))
               (max 1 mcpkit-task-max-per-session))
      (let* ((sess-tasks (delq nil
                               (mapcar (lambda (id) (map-elt tasks-tbl id))
                                       (map-elt sess-tbl session-id))))
             (victim (mcpkit-tasks--oldest-terminal sess-tasks)))
        (unless victim
          (signal 'mcpkit-task-capacity-error
                  (list (format "Per-session active task limit (%d) reached"
                                mcpkit-task-max-per-session))))
        (mcpkit-tasks--remove-task store victim)))
    (while (>= (map-length tasks-tbl) (max 1 mcpkit-task-max-total))
      (let ((victim (mcpkit-tasks--oldest-terminal (map-values tasks-tbl))))
        (unless victim
          (signal 'mcpkit-task-capacity-error
                  (list (format "Global active task limit (%d) reached"
                                mcpkit-task-max-total))))
        (mcpkit-tasks--remove-task store victim)))))

(defun mcpkit-tasks--expire-task (store task-id)
  "Expire TASK-ID from STORE when its TTL elapses."
  (when-let* ((task (map-elt (mcpkit-task-store-tasks store) task-id)))
    (when (eq (mcpkit-task-status task) 'working)
      (setf (mcpkit-task-status task) 'cancelled
            (mcpkit-task-last-updated-at task) (mcpkit-tasks--iso-timestamp)
            (mcpkit-task-status-message task) "Task expired after TTL")
      (mcpkit-tasks--run-cancel-hooks task)
      (mcpkit-tasks--notify-waiters task :terminal))
    (mcpkit-tasks--remove-task store task)))

(cl-defun mcpkit-tasks-create (store session-id tool-name &key ttl-ms status-message)
  "Create a new working task in STORE owned by SESSION-ID for TOOL-NAME.
TTL-MS is clamped to [1, `mcpkit-task-max-ttl' * 1000] ms.  Optional
STATUS-MESSAGE sets the initial task status text.  Signals
`mcpkit-task-capacity-error' when quotas cannot be freed."
  (unless (and (stringp session-id) (not (string-empty-p session-id)))
    (error "Session ID must be a non-empty string"))
  (unless (and (stringp tool-name) (not (string-empty-p tool-name)))
    (error "Tool name must be a non-empty string"))
  (mcpkit-tasks--ensure-capacity store session-id)
  (let* ((now (float-time))
         (iso (mcpkit-tasks--iso-timestamp))
         (clamped-ttl (mcpkit-tasks--clamp-ttl-ms ttl-ms))
         (id (mcpkit-tasks-generate-id))
         (task (make-mcpkit-task--raw
                :id id
                :session-id session-id
                :tool-name tool-name
                :status 'working
                :status-message status-message
                :created-at iso
                :last-updated-at iso
                :created-epoch now
                :ttl-ms clamped-ttl
                :poll-interval-ms (max 50 mcpkit-task-poll-interval-ms))))
    (setf (map-elt (mcpkit-task-store-tasks store) id) task)
    (push id (map-elt (mcpkit-task-store-by-session store) session-id))
    (setf (mcpkit-task-ttl-timer task)
          (run-at-time (/ clamped-ttl 1000.0) nil
                       #'mcpkit-tasks--expire-task store id))
    task))

(defun mcpkit-tasks-get (store session-id task-id)
  "Return the `mcpkit-task' for TASK-ID in STORE if owned by SESSION-ID."
  (when (and (stringp session-id) (stringp task-id))
    (when-let* ((task (map-elt (mcpkit-task-store-tasks store) task-id)))
      (when (equal (mcpkit-task-session-id task) session-id)
        task))))

(defun mcpkit-tasks--payload-bytes (payload)
  "Return serialized UTF-8 byte length of PAYLOAD."
  (condition-case nil
      (string-bytes
       (if (stringp payload)
           payload
         (json-serialize payload :false-object :json-false :null-object nil)))
    (error (string-bytes (format "%S" payload)))))

(defun mcpkit-tasks-complete (store task-id result &optional status-message)
  "Atomically transition TASK-ID in STORE from `working' to `completed'.
Stores RESULT when within `mcpkit-task-max-result-bytes'; otherwise fails
the task cleanly.  Returns non-nil if TASK-ID transitioned."
  (when-let* ((task (map-elt (mcpkit-task-store-tasks store) task-id)))
    (when (eq (mcpkit-task-status task) 'working)
      (let ((bytes (mcpkit-tasks--payload-bytes result)))
        (if (> bytes mcpkit-task-max-result-bytes)
            (progn
              (mcpkit-tasks-fail
               store task-id -32603
               (format "Task result (%d bytes) exceeds retention limit (%d bytes)"
                       bytes mcpkit-task-max-result-bytes))
              nil)
          (setf (mcpkit-task-status task) 'completed
                (mcpkit-task-result task) result
                (mcpkit-task-last-updated-at task) (mcpkit-tasks--iso-timestamp)
                (mcpkit-task-cancel-fns task) nil)
          (when status-message
            (setf (mcpkit-task-status-message task) status-message))
          (mcpkit-tasks--notify-waiters task :terminal)
          t)))))

(defun mcpkit-tasks-fail (store task-id code message &optional data)
  "Atomically transition TASK-ID in STORE from `working' to `failed'.
Records error plist from CODE, MESSAGE, and optional DATA.  Returns
non-nil if TASK-ID transitioned."
  (when-let* ((task (map-elt (mcpkit-task-store-tasks store) task-id)))
    (when (eq (mcpkit-task-status task) 'working)
      (let ((err (if data
                     (list :code code :message message :data data)
                   (list :code code :message message))))
        (setf (mcpkit-task-status task) 'failed
              (mcpkit-task-error task) err
              (mcpkit-task-status-message task) message
              (mcpkit-task-last-updated-at task) (mcpkit-tasks--iso-timestamp)
              (mcpkit-task-cancel-fns task) nil)
        (mcpkit-tasks--notify-waiters task :terminal)
        t))))

(defun mcpkit-tasks-cancel (store session-id task-id &optional status-message)
  "Cancel TASK-ID in STORE if owned by SESSION-ID.
Returns nil when missing or owned by another session.  If the task is
already terminal, returns it unchanged without overwriting its state.
Otherwise transitions it atomically to `cancelled', notifies waiters, and
runs registered cancellation hooks."
  (when-let* ((task (mcpkit-tasks-get store session-id task-id)))
    (when (eq (mcpkit-task-status task) 'working)
      (setf (mcpkit-task-status task) 'cancelled
            (mcpkit-task-last-updated-at task) (mcpkit-tasks--iso-timestamp))
      (when status-message
        (setf (mcpkit-task-status-message task) status-message))
      (mcpkit-tasks--notify-waiters task :terminal)
      (mcpkit-tasks--run-cancel-hooks task))
    task))

(defun mcpkit-tasks-await (store session-id task-id callback &optional timeout-seconds)
  "Await terminal completion of TASK-ID in STORE for SESSION-ID.
Invokes CALLBACK with `(OUTCOME TASK)' where OUTCOME is `:not-found',
`:terminal', `:timeout', or `:shutdown'.  Returns `:immediate' if
resolved synchronously or `:waiting' if deferred."
  (let ((task (mcpkit-tasks-get store session-id task-id)))
    (cond
     ((null task)
      (funcall callback :not-found nil)
      :immediate)
     ((mcpkit-task-terminal-p task)
      (funcall callback :terminal task)
      :immediate)
     (t
      (let* ((secs (or timeout-seconds mcpkit-task-wait-timeout 30))
             (entry (cons callback nil))
             (timer
              (run-at-time
               (max 0.001 secs) nil
               (lambda ()
                 (when (memq entry (mcpkit-task-waiters task))
                   (setf (mcpkit-task-waiters task)
                         (delq entry (mcpkit-task-waiters task)))
                   (funcall callback :timeout task))))))
        (setcdr entry timer)
        (push entry (mcpkit-task-waiters task))
        :waiting)))))

(defun mcpkit-tasks-delete-session (store session-id)
  "Tear down all tasks owned by SESSION-ID in STORE."
  (when-let* ((ids (copy-sequence
                    (map-elt (mcpkit-task-store-by-session store) session-id))))
    (dolist (id ids)
      (when-let* ((task (map-elt (mcpkit-task-store-tasks store) id)))
        (when (eq (mcpkit-task-status task) 'working)
          (setf (mcpkit-task-status task) 'cancelled
                (mcpkit-task-last-updated-at task) (mcpkit-tasks--iso-timestamp)
                (mcpkit-task-status-message task) "Session closed")
          (mcpkit-tasks--notify-waiters task :terminal)
          (mcpkit-tasks--run-cancel-hooks task))
        (mcpkit-tasks--remove-task store task)))))

(defun mcpkit-tasks-shutdown (store)
  "Cancel all working tasks and clear all timers and records in STORE."
  (when store
    (dolist (task (map-values (mcpkit-task-store-tasks store)))
      (when (eq (mcpkit-task-status task) 'working)
        (setf (mcpkit-task-status task) 'cancelled
              (mcpkit-task-last-updated-at task) (mcpkit-tasks--iso-timestamp)
              (mcpkit-task-status-message task) "Server shutting down")
        (mcpkit-tasks--notify-waiters task :shutdown)
        (mcpkit-tasks--run-cancel-hooks task))
      (mcpkit-tasks--cancel-timer (mcpkit-task-ttl-timer task))
      (setf (mcpkit-task-ttl-timer task) nil))
    (clrhash (mcpkit-task-store-tasks store))
    (clrhash (mcpkit-task-store-by-session store))))

(defun mcpkit-on-cancel (fn)
  "Register cleanup callback FN on the currently starting MCP task.
Does nothing outside task-augmented tool execution.  If the task was
already cancelled before FN was registered, invokes FN immediately."
  (when (and fn mcpkit-tasks--current-task)
    (if (eq (mcpkit-task-status mcpkit-tasks--current-task) 'cancelled)
        (condition-case err
            (funcall fn)
          (error
           (logx-warn :cat 'mcpkit-tasks
                      :msg (format "Immediate cancel hook failed: %s"
                                   (error-message-string err)))))
      (push fn (mcpkit-task-cancel-fns mcpkit-tasks--current-task))))
  nil)

(defun mcpkit-task-cancelled-p ()
  "Return non-nil if the current MCP task has been cancelled."
  (and mcpkit-tasks--current-task
       (eq (mcpkit-task-status mcpkit-tasks--current-task) 'cancelled)))

(defmacro with-mcpkit-task (task &rest body)
  "Execute BODY with `mcpkit-tasks--current-task' bound to TASK."
  (declare (indent 1))
  `(let ((mcpkit-tasks--current-task ,task))
     ,@body))

(provide 'mcpkit-tasks)
;;; mcpkit-tasks.el ends here