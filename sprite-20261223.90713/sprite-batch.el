;;; sprite-batch.el --- Yielding batch execution engine for sprite -*- lexical-binding: t; -*-

;; Author: Sam Kleinman
;; Keywords: tools, processes, convenience

;;; Commentary:
;; Sequential batch execution of operations yielding between tasks via idle
;; timers, with argument passing, error isolation, `logx' timing telemetry,
;; and execution in designated frame and buffer contexts.
;; Cancel with `sprite-batch-cancel' (ACR menu).  Opt in to `C-g' / `C-x C-g'
;; keys with `sprite-batch-mode' (buffer) or `global-sprite-batch-mode'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'map)
(require 'pcase)
(require 'subr-x)
(require 'logx)
(require 'clix)
(require 'sprite)

(defgroup sprite-batch nil
  "Yielding batch execution for sprite."
  :group 'tools
  :prefix "sprite-batch-")

(cl-defstruct (sprite-batch-handle (:constructor sprite-batch-handle--make) (:copier nil))
  "Handle for an active batch execution."
  id                 ; unique integer ID
  name               ; human-readable batch name or prefix
  state              ; 'running, 'cancelled, 'done
  (current 0)        ; completed items count
  total              ; total items count (integer or nil)
  timer              ; idle timer handle
  cancel-fn          ; cancellation function
  created-at)        ; start timestamp

(defvar sprite-batch--active-handles nil
  "List of currently active `sprite-batch-handle' instances.")

(defvar sprite-batch--id-counter 0
  "Monotonically increasing ID counter for batch operations.")

(defun sprite-batch-active-handles ()
  "Return a copy of the currently active `sprite-batch-handle' instances."
  (copy-sequence sprite-batch--active-handles))

(defun sprite-batch--progress (handle)
  "Return HANDLE's progress as \"N/TOTAL\", or \"N\" when TOTAL is unknown."
  (let ((curr (sprite-batch-handle-current handle))
        (tot (sprite-batch-handle-total handle)))
    (if tot (format "%d/%d" curr tot) (format "%d" curr))))

(defmacro sprite-batch--with-context (frame buffer &rest body)
  "Execute BODY with optional FRAME and BUFFER context.
If BUFFER is `temp', BODY executes inside `with-temp-buffer'.
If BUFFER is a buffer or string name, BODY executes in that buffer.
If FRAME is non-nil and live, BODY executes with FRAME selected."
  (declare (indent 2))
  (let ((buf-sym (gensym "buf"))
        (frm-sym (gensym "frm")))
    `(let ((,frm-sym ,frame)
           (,buf-sym ,buffer))
       (when (or (null ,frm-sym) (frame-live-p ,frm-sym))
         (with-selected-frame (or ,frm-sym (selected-frame))
           (cond ((eq ,buf-sym 'temp)
                  (with-temp-buffer ,@body))
                 ((bufferp ,buf-sym)
                  (when (buffer-live-p ,buf-sym)
                    (with-current-buffer ,buf-sym ,@body)))
                 ((stringp ,buf-sym)
                  (with-current-buffer (get-buffer-create ,buf-sym) ,@body))
                 (t ,@body)))))))

(defun sprite-batch--condition-met-p (plist)
  "Return non-nil when PLIST satisfies its `:when' and `:unless' conditions.
When `:when' is present, its predicate or form must evaluate non-nil.
When `:unless' is present, its predicate or form must evaluate nil."
  (let ((has-when (plist-member plist :when))
        (has-unless (plist-member plist :unless)))
    (and (or (null has-when)
             (sprite-batch--eval-condition (cadr has-when)))
         (or (null has-unless)
             (not (sprite-batch--eval-condition (cadr has-unless)))))))

(defun sprite-batch--eval-condition (condition)
  "Evaluate CONDITION, either a zero-argument function or a Lisp form."
  (if (functionp condition)
      (funcall condition)
    (eval condition t)))

(defun sprite-batch--startup-mode (entry)
  "Return the mode named by ENTRY, or signal a user error.
ENTRY is `(:mode MODE [PLIST...])' where optional PLIST keys are in
`sprite-batch--entry-keys' for `:mode'."
  (let ((tail (cddr entry))
        (allowed (map-elt sprite-batch--entry-keys :mode)))
    (unless (and (consp (cdr entry))
                 (symbolp (cadr entry)) (cadr entry) (not (keywordp (cadr entry)))
                 (or (null tail)
                     (and (proper-list-p tail)
                          (cl-evenp (length tail))
                          (keywordp (car tail))
                          (seq-every-p (lambda (pair) (memq (car pair) allowed))
                                       (seq-partition tail 2)))))
      (user-error "Startup mode entry must contain exactly one mode symbol: %S" entry))
    (cadr entry)))

(defconst sprite-batch--entry-keys
  '((:op :args :name :interactive-only :when :unless)
    (:form :name :interactive-only :when :unless)
    (:mode :interactive-only :when :unless))
  "Keys each keyword-headed operation entry may use, by operation type.")

(defun sprite-batch--entry-label (entry)
  "Return a concise label for ENTRY without exposing `:args' or full plists."
  (cond
   ((symbolp entry) entry)
   ((and (consp entry) (eq (car entry) :mode) (symbolp (cadr entry)))
    (cadr entry))
   ((and (proper-list-p entry) (cl-evenp (length entry)) (keywordp (car entry)))
    (let ((name (plist-get entry :name)))
      (or (and (stringp name) (not (string-empty-p name)) name)
          (plist-get entry :op)
          (plist-get entry :form)
          entry)))
   (t entry)))

(defun sprite-batch--entry-kind (entry)
  "Return `:op' or `:form' for plist ENTRY, or signal if ambiguous."
  (when (and (proper-list-p entry) (cl-evenp (length entry)))
    (let ((has-op (plist-member entry :op))
          (has-form (plist-member entry :form)))
      (cond ((and has-op has-form)
             (user-error "Operation entry cannot specify both :op and :form: %S"
                         (sprite-batch--entry-label entry)))
            (has-op :op)
            (has-form :form)))))

(defun sprite-batch--validate-entry (entry &optional kind)
  "Signal a user error unless keyword-headed ENTRY is a well-formed plist.
KIND is `:op' or `:form', or inferred from ENTRY."
  (let* ((entry-kind (or kind (sprite-batch--entry-kind entry) (car entry)))
         (allowed (cons entry-kind (map-elt sprite-batch--entry-keys entry-kind))))
    (unless (and (proper-list-p entry) (cl-evenp (length entry))
                 (memq entry-kind '(:op :form))
                 (plist-get entry entry-kind)
                 (or (not (eq entry-kind :form))
                     (and (stringp (plist-get entry :name))
                          (not (string-empty-p (plist-get entry :name)))))
                 (seq-every-p (lambda (pair) (memq (car pair) allowed))
                              (seq-partition entry 2)))
      (user-error "Malformed %s operation entry (allowed keys %S%s): %S"
                  entry-kind allowed
                  (if (eq entry-kind :form) "; :name string required" "")
                  (sprite-batch--entry-label entry)))))

(defun sprite-batch--function-thunk (fn args)
  "Return a thunk running FN: without arguments when nilary, else with ARGS."
  (lambda ()
    (when (and (symbolp fn) (fboundp fn) (autoloadp (symbol-function fn)))
      (autoload-do-load (symbol-function fn) fn))
    (if (equal (cdr (func-arity fn)) 0)
        (funcall fn)
      (apply fn (ensure-list args)))))

(defun sprite-batch--resolve-entry (entry args)
  "Return (LABEL . THUNK) for operation ENTRY, with batch ARGS.
ENTRY is a function, (:mode MODE [PLIST...]),
\(:op FN [:args ARGS] [:name LABEL] [COND-PLIST...]) or
\(:form FORM :name LABEL [COND-PLIST...]), where a `:form' entry must be
named and optional keys include `:interactive-only', `:when', and
`:unless' (in any order).  `:op' passes only its own `:args' (none by
default), never batch ARGS; `:form' is evaluated with lexical binding.
When `:interactive-only' is non-nil in a `noninteractive' session, or
when `:when' evaluates nil or `:unless' evaluates non-nil, THUNK is
`ignore' so the entry is a no-op."
  (cond
   ((and (consp entry) (eq (car entry) :mode))
    (let* ((mode (sprite-batch--startup-mode entry))
           (tail (cddr entry))
           (skip-p (or (and noninteractive (plist-get tail :interactive-only))
                       (not (sprite-batch--condition-met-p tail)))))
      (cons mode
            (if skip-p
                #'ignore
              (sprite-batch--function-thunk mode args)))))
   ((and (consp entry) (keywordp (car entry)))
    (let ((kind (sprite-batch--entry-kind entry)))
      (sprite-batch--validate-entry entry kind)
      (let ((label (plist-get entry :name))
            (skip-p (or (and noninteractive (plist-get entry :interactive-only))
                        (not (sprite-batch--condition-met-p entry)))))
        (pcase kind
          (:op (let ((fn (plist-get entry :op))
                     (own-args (plist-get entry :args)))
                 (cons (or label fn)
                       (if skip-p
                           #'ignore
                         (sprite-batch--function-thunk fn own-args)))))
          (:form (let ((form (plist-get entry :form)))
                   (cons label
                         (if skip-p
                             #'ignore
                           (lambda () (eval form t))))))))))
   (t (cons entry (sprite-batch--function-thunk entry args)))))

(defvar sprite-batch--current-batch nil
  "Dynamic plist describing the active `sprite-run-batch' context.")

(defun sprite-batch--entry-metadata (entry resolved)
  "Return cause metadata plist for ENTRY and RESOLVED `(LABEL . THUNK)'."
  (let* ((kind (cond
                ((and (consp entry) (eq (car entry) :mode)) 'mode)
                ((and (consp entry) (keywordp (car entry)))
                 (pcase (sprite-batch--entry-kind entry)
                   (:op 'op)
                   (:form 'form)
                   (_ 'entry)))
                (t 'fn)))
         (target (cond
                  ((and (consp entry) (eq (car entry) :mode))
                   (sprite-batch--startup-mode entry))
                  ((and (consp entry) (keywordp (car entry)))
                   (or (plist-get entry :op) (car resolved)))
                  (t entry)))
         (autoload-p (and (symbolp target)
                          (fboundp target)
                          (autoloadp (symbol-function target))
                          t))
         (skipped-p (and (eq (cdr resolved) #'ignore) t)))
    (list :kind kind
          :target (if (symbolp target) target (format "%s" (car resolved)))
          :autoload autoload-p
          :skipped skipped-p)))

(defun sprite-batch--execute-operation (fn &optional args frame buffer log-prefix)
  "Run operation FN with ARGS in FRAME and BUFFER context, reporting errors.
FN is anything `sprite-batch--resolve-entry' accepts.
Emits `logx-time' telemetry under category `sprite' at `:debug' level
with LOG-PREFIX, the resolved operation label, and cause metadata."
  (let ((label (sprite-batch--entry-label fn))
        (prefix (or log-prefix "[run]")))
    (condition-case err
        (sprite-batch--with-context frame buffer
          (let* ((resolved (sprite-batch--resolve-entry fn args))
                 (meta (sprite-batch--entry-metadata fn resolved))
                 (ctx sprite-batch--current-batch))
            (setq label (car resolved))
            (logx-time (:cat 'sprite
                        :level :debug
                        :msg (format "%s %s" prefix label)
                        :op label
                        :kind (plist-get meta :kind)
                        :target (plist-get meta :target)
                        :prefix prefix
                        :batch (plist-get ctx :batch)
                        :batch_id (plist-get ctx :batch_id)
                        :step (plist-get ctx :step)
                        :total (plist-get ctx :total)
                        :autoload (plist-get meta :autoload)
                        :skipped (plist-get meta :skipped)
                        :frame (and frame (format "%s" frame))
                        :buffer (and buffer (format "%s" buffer)))
              (funcall (cdr resolved)))))
      (error (message "[sprite] sprite-run-batch operation %S failed: %s"
                      label (error-message-string err))))))

;;;###autoload
(cl-defun sprite-run-batch (&key operations ops (delay 0.1) run-after initial-delay
                                 args arglist on-done frame buffer (log-prefix "[run]")
                                 name interactive-only
                                 ((:when when-cond) nil when-supplied)
                                 ((:unless unless-cond) nil unless-supplied))
  "Run OPERATIONS in order, yielding between each in interactive sessions.
OPERATIONS (or OPS) may be a list of functions, a vector, a generator
iterator, a gen stream, a single function, or a symbol whose value is
a list of functions (such as a hook).

Supported keyword arguments:
  :operations or :ops
    List of operations, vector, generator iterator, single function,
    or hook symbol.
  :run-after or :initial-delay SECONDS
    Initial delay before the first operation (defaults to :delay).
  :delay SECONDS
    Amount of idle time between operations (defaults to 0.1).
  :args or :arglist LIST or ATOM
    Arguments passed to any non-nilary operation.
  :on-done FUNCTION
    Callback invoked when all operations finish.
  :frame FRAME
    Optional frame context for `with-selected-frame'.
  :buffer BUFFER
    Optional buffer context: `temp' executes in `with-temp-buffer',
    a buffer object or string name executes in `with-current-buffer'.
  :log-prefix STRING
    Timer log prefix (defaults to \"[run]\").
  :name STRING
    Human-readable batch identifier for status display and cancel menus.
  :interactive-only BOOL
    When non-nil, skip execution in `noninteractive' (batch) sessions.
  :when COND
    Predicate function or form; skip the entire batch unless non-nil.
  :unless COND
    Predicate function or form; skip the entire batch when non-nil.

In noninteractive (batch) sessions, runs all operations synchronously
unless `:interactive-only' is non-nil or `:when'/`:unless' skips it.
Return a cancellation function."
  (if (or (and interactive-only noninteractive)
          (and when-supplied (not (sprite-batch--eval-condition when-cond)))
          (and unless-supplied (sprite-batch--eval-condition unless-cond)))
      #'ignore
    (let* ((source (or operations ops))
           (items (cond ((and (symbolp source) (boundp source)
                              (listp (symbol-value source)))
                         ;; Hooks may contain `t' (run the global value); drop it.
                         (remq t (symbol-value source)))
                        ((and (symbolp source) (fboundp source))
                         (list source))
                        ((and (functionp source)
                              (not (equal (func-arity source) '(2 . 2)))
                              (not (and (featurep 'gen) (fboundp 'gen-p) (funcall 'gen-p source))))
                         (list source))
                        (t source)))
           (iter (sprite--make-iterator items))
           (total (car iter))
           (next-fn (cdr iter))
           (wait (or run-after initial-delay delay 0.1))
           (delay-sec (or delay 0.1))
           (fn-args (ensure-list (or args arglist))))
      (if (or noninteractive (eq total 0))
          (let ((step-idx 0)
                next)
            (while (setq next (funcall next-fn))
              (let ((sprite-batch--current-batch
                     (list :batch name :step step-idx :total total)))
                (sprite-batch--execute-operation
                 (cdr next) fn-args frame buffer log-prefix))
              (cl-incf step-idx))
            (when on-done (funcall on-done))
            #'ignore)
        (let* ((batch-id (cl-incf sprite-batch--id-counter))
               (handle (sprite-batch-handle--make
                        :id batch-id
                        :name (or name (format "batch-%d" batch-id))
                        :state 'running
                        :total total
                        :created-at (current-time))))
          (letrec ((timer nil)
                   ;; Move HANDLE from `running' to STATE exactly once.
                   ;; Return non-nil only for the call that made the transition.
                   ;; Cancellation logs how far the batch got.
                   (finish
                    (lambda (state &optional reason)
                      (when (eq (sprite-batch-handle-state handle) 'running)
                        (setf (sprite-batch-handle-state handle) state
                              (sprite-batch-handle-timer handle) nil)
                        (when timer (cancel-timer timer))
                        (setq timer nil
                              sprite-batch--active-handles
                              (delq handle sprite-batch--active-handles))
                        (when (eq state 'cancelled)
                          (message "[sprite] cancelled #%d %s at %s ops completed%s"
                                   (sprite-batch-handle-id handle)
                                   (sprite-batch-handle-name handle)
                                   (sprite-batch--progress handle)
                                   (if reason (format " (%s)" reason) "")))
                        t)))
                   (cancel-fn (lambda () (funcall finish 'cancelled)))
                   (schedule
                    (lambda (secs)
                      (setq timer (run-with-idle-timer secs nil step))
                      (setf (sprite-batch-handle-timer handle) timer)))
                   (step
                    (lambda ()
                      (setq timer nil)
                      (when (eq (sprite-batch-handle-state handle) 'running)
                        (let ((next (condition-case err (funcall next-fn)
                                      (error
                                       (message "[sprite] %s iterator failed: %s"
                                                (sprite-batch-handle-name handle)
                                                (error-message-string err))
                                       nil))))
                          (if (null next)
                              (when (funcall finish 'done)
                                (when on-done
                                  (condition-case err (funcall on-done)
                                    (error (message "[sprite] %s on-done failed: %s"
                                                    (sprite-batch-handle-name handle)
                                                    (error-message-string err))))))
                            ;; C-g during an operation cancels the batch instead
                            ;; of leaving it registered but never rescheduled.
                            (condition-case nil
                                (let ((sprite-batch--current-batch
                                       (list :batch (sprite-batch-handle-name handle)
                                             :batch_id (sprite-batch-handle-id handle)
                                             :step (sprite-batch-handle-current handle)
                                             :total (sprite-batch-handle-total handle))))
                                  (sprite-batch--execute-operation
                                   (cdr next) fn-args frame buffer log-prefix))
                              (quit (funcall finish 'cancelled
                                             "interrupted by quit during an operation")))
                            (cl-incf (sprite-batch-handle-current handle))
                            (when (eq (sprite-batch-handle-state handle) 'running)
                              (funcall schedule delay-sec))))))))
            (setf (sprite-batch-handle-cancel-fn handle) cancel-fn)
            (push handle sprite-batch--active-handles)
            (funcall schedule wait)
            cancel-fn))))))

;;;###autoload
(defalias 'sprite-batch-run #'sprite-run-batch)

;;;###autoload
(defalias 'sprite-run #'sprite-run-batch)


(defvar sprite-state-reload-hook nil
  "Hook run after startup mode recovery completes.")

(defun sprite-state--reload-finished ()
  "Run `sprite-state-reload-hook' after recovery."
  (run-hooks 'sprite-state-reload-hook))

;;;###autoload
(defun sprite-state-reload ()
  "Re-enable inactive startup modes asynchronously.
Report individual failures in *Messages*.  Return a cancellation function,
or nil if all configured modes are active.  Run `sprite-state-reload-hook'
when recovery completes, including when no modes needed recovery."
  (interactive)
  (let (inactive)
    (seq-do (lambda (entry)
              (when (and (consp entry) (eq (car entry) :mode))
                (let ((tail (cddr entry)))
                  (unless (and (consp (cdr entry))
                               (or (null tail) (keywordp (car tail)))
                               (symbolp (cadr entry)) (cadr entry)
                               (not (keywordp (cadr entry)))
                               (default-boundp (cadr entry))
                               (default-value (cadr entry)))
                    (when (or (null tail)
                              (not (or (and noninteractive
                                            (plist-get tail :interactive-only))
                                       (not (condition-case nil
                                                (sprite-batch--condition-met-p tail)
                                              (error t))))))
                      (push entry inactive))))))
            sprite-startup-operations)
    (if inactive
        (sprite-batch-startup (nreverse inactive) :name "mode recovery"
                              :on-done #'sprite-state--reload-finished)
      (sprite-state--reload-finished)
      nil)))

;;;###autoload
(defun sprite-batch-startup (&optional operations &rest args)
  "Run startup OPERATIONS yielding between each in interactive sessions.
OPERATIONS defaults to `sprite-startup-operations'.
Supported ARGS keyword arguments include :delay, :run-after, :on-done, :frame,
:buffer, :name, :interactive-only, :when, and :unless.
Specialized case of `sprite-run-batch' with default args `(1)' and log
prefix \"[startup]\"."
  (let* ((has-ops (not (or (null operations) (keywordp operations))))
         (ops (if has-ops operations sprite-startup-operations))
         (rest-args (if (keywordp operations)
                        (cons operations args)
                      args))
         (defaults (list :operations ops
                         :args '(1)
                         :log-prefix "[startup]"
                         :name "startup")))
    (apply #'sprite-run-batch (append rest-args defaults))))

;;;###autoload
(defalias 'sprite-run-startup-operations #'sprite-batch-startup)

;;;; Startup lifecycle: GC suspension and timing

(defcustom sprite-startup-gc-suppress t
  "When non-nil, `sprite-startup-run' suspends GC while startup operations run.
Only applies to interactive sessions."
  :type 'boolean
  :group 'sprite-batch)

(defcustom sprite-startup-gc-restore-timeout 15
  "Idle seconds after which suspended GC settings are restored regardless.
Settings are normally restored when the startup batch finishes."
  :type 'number
  :group 'sprite-batch)

(defvar sprite-startup-complete-time nil
  "Time recorded by `sprite-startup-mark-complete'.")

(defvar sprite-startup-end-to-end-time nil
  "Duration from `before-init-time' until startup operations finished.")

(defvar sprite-batch--saved-gc nil
  "Saved `(GC-CONS-THRESHOLD . GC-CONS-PERCENTAGE)' during the startup batch.")

(defvar sprite-batch--gc-timer nil
  "Debounced idle timer that runs `garbage-collect' after startup.")

;;;###autoload
(defun sprite-startup-mark-complete ()
  "Record `sprite-startup-complete-time' the first time this runs.
Add to `emacs-startup-hook' to measure time spent in user init."
  (setq sprite-startup-complete-time (or sprite-startup-complete-time (current-time))))

(defun sprite-batch--schedule-gc ()
  "Run `garbage-collect' once Emacs has been idle for a few seconds."
  (when (timerp sprite-batch--gc-timer)
    (cancel-timer sprite-batch--gc-timer))
  (setq sprite-batch--gc-timer
        (run-with-idle-timer 8 nil (lambda ()
                                     (setq sprite-batch--gc-timer nil)
                                     (garbage-collect)))))

(defun sprite-batch--suspend-gc ()
  "Save GC settings, suspend collection, and arm the restore timeout."
  (unless sprite-batch--saved-gc
    (setq sprite-batch--saved-gc (cons gc-cons-threshold gc-cons-percentage)))
  (setq gc-cons-threshold most-positive-fixnum
        gc-cons-percentage 1.0)
  (run-with-idle-timer sprite-startup-gc-restore-timeout nil #'sprite-batch--restore-gc))

(defun sprite-batch--restore-gc ()
  "Restore GC settings saved by `sprite-batch--suspend-gc', once."
  (when sprite-batch--saved-gc
    (setq gc-cons-threshold (car sprite-batch--saved-gc)
          gc-cons-percentage (cdr sprite-batch--saved-gc)
          sprite-batch--saved-gc nil)
    (unless noninteractive
      (sprite-batch--schedule-gc))))

;;;###autoload
(defun sprite-startup-report-timing ()
  "Restore GC settings and log init, user, and wall startup times via `logx'."
  (sprite-batch--restore-gc)
  (let* ((id (sprite-instance-name))
         (init-s (when (and after-init-time before-init-time)
                   (float-time (time-subtract after-init-time before-init-time))))
         (user-s (when (and sprite-startup-complete-time before-init-time)
                   (float-time (time-subtract sprite-startup-complete-time before-init-time))))
         (wall (setq sprite-startup-end-to-end-time
                     (or sprite-startup-end-to-end-time
                         (when before-init-time (time-since before-init-time)))))
         (wall-s (when wall (float-time wall))))
    (logx-notice :cat 'sprite
                 :msg (format "<%s> startup init=%s%s wall=%s"
                              id
                              (if init-s (format "%.3fs" init-s) "n/a")
                              (if user-s (format " user=%.3fs" user-s) "")
                              (if wall-s (format "%.3fs" wall-s) "n/a"))
                 :cause 'startup-complete
                 :instance id
                 :init_s init-s
                 :user_s user-s
                 :wall_s wall-s)))

;;;###autoload
(defun sprite-startup-run (&rest args)
  "Run `sprite-startup-operations', then call `sprite-startup-report-timing'.
When `sprite-startup-gc-suppress' is non-nil in an interactive session, GC
is suspended until the batch finishes.  ARGS are keyword arguments for
`sprite-batch-startup'; `:delay' defaults to 0 and any `:on-done' runs
after the timing report.  Intended for `emacs-startup-hook'."
  (when (and sprite-startup-gc-suppress (not noninteractive))
    (sprite-batch--suspend-gc))
  (let ((on-done (plist-get args :on-done))
        (rest (map-into (map-remove (lambda (k _) (eq k :on-done)) args) 'plist)))
    (apply #'sprite-batch-startup
           (append rest
                   (list :delay 0
                         :on-done (lambda ()
                                    (sprite-startup-report-timing)
                                    (when on-done (funcall on-done))))))))

;;;###autoload
(register-clix-flag init-timing
  :flag "--with-init-timing"
  :doc "Enable `logx' debug timing for `sprite' and `init' operations."
  :consume nil
  :action (progn
            (logx-set-category-level 'sprite 'debug)
            (logx-set-category-level 'init 'debug)))

;;;###autoload
(defun sprite-batch-cancel (&optional target)
  "Cancel in-flight batch execution identified by TARGET.
TARGET may be:
- `:all' to cancel all active batches
- A `sprite-batch-handle' instance
- An integer batch ID
- A cancellation function returned by `sprite-run-batch'
- nil: interactively, prompt via `sprite-batch-cancel-menu'; from Lisp,
  same as `:all'.
Return the list of handles that were actually cancelled."
  (interactive)
  (if (and (null target) (called-interactively-p 'interactive))
      (sprite-batch-cancel-menu)
    (let ((handles
           (cond
            ((memq target '(nil :all)) (copy-sequence sprite-batch--active-handles))
            ((sprite-batch-handle-p target) (list target))
            ((integerp target)
             (seq-filter (lambda (h) (= (sprite-batch-handle-id h) target))
                         sprite-batch--active-handles))
            ((functionp target)
             (seq-filter (lambda (h) (eq (sprite-batch-handle-cancel-fn h) target))
                         sprite-batch--active-handles))
            (t (user-error "Unknown batch target: %S" target)))))
      (seq-filter (lambda (h)
                    (let ((fn (sprite-batch-handle-cancel-fn h)))
                      (and fn (funcall fn))))
                  handles))))

(defun sprite-batch--candidate (handle)
  "Return the completion candidate string for HANDLE."
  (format "#%d: %s" (sprite-batch-handle-id handle) (sprite-batch-handle-name handle)))

(defun sprite-batch--annotation (handle)
  "Return the progress annotation for HANDLE."
  (format "%s completed" (sprite-batch--progress handle)))

;;;###autoload
(defun sprite-batch-cancel-menu (&optional include-quit)
  "Interactively select an active batch to cancel, cancel all, or do nothing.
With INCLUDE-QUIT, also offer (as the default) \"Quit current operation\",
the stock `keyboard-quit', which leaves batches running.  Pressing `C-g'
inside the menu aborts it as a normal quit."
  (interactive)
  (let ((active (sprite-batch-active-handles)))
    (if (null active)
        (progn (message "[sprite-batch] No active batches running") nil)
      (let* ((quit-candidate "Quit current operation")
             (all-candidate "Cancel ALL active batches")
             (nothing-candidate "Do nothing")
             (table (append
                     (when include-quit
                       (list (cons quit-candidate "Normal C-g; batches keep running")))
                     (mapcar (lambda (h) (cons (sprite-batch--candidate h)
                                               (sprite-batch--annotation h)))
                             active)
                     (when (cdr active)
                       (list (cons all-candidate
                                   (format "%d batches active" (length active)))))
                     (list (cons nothing-candidate "Dismiss this menu"))))
             (choice (sprite--annotated-or-plain-read
                      "Select batch to cancel: " table
                      (and include-quit quit-candidate))))
        (cond
         ((string= choice nothing-candidate) nil)
         ((member choice (list nil "" quit-candidate))
          (keyboard-quit))
         ((string= choice all-candidate)
          (sprite-batch-cancel :all))
         (t
          (let ((handle (cl-find choice active :key #'sprite-batch--candidate
                                 :test #'string=)))
            (unless (and handle (sprite-batch-cancel handle))
              (message "[sprite-batch] Batch %s no longer active" choice)))))))))

;;;###autoload
(defun sprite-batch-cancel-or-quit (&optional force-quit)
  "Offer `sprite-batch-cancel-menu' when batches are running, else quit.
Behaves exactly like `keyboard-quit' when no batches are active, inside the
minibuffer, with an active region, or with FORCE-QUIT (\\[universal-argument])."
  (interactive "P")
  (if (or force-quit
          (minibufferp)
          (use-region-p)
          (null sprite-batch--active-handles))
      (keyboard-quit)
    (sprite-batch-cancel-menu t)))

;;;###autoload
(defvar sprite-batch-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [remap keyboard-quit] #'sprite-batch-cancel-or-quit)
    (define-key map (kbd "C-x C-g") #'sprite-batch-cancel)
    map)
  "Keymap for `sprite-batch-mode'.
`C-g' offers the batch menu while batches run (`C-u C-g' always quits);
`C-x C-g' opens the cancel menu directly, from anywhere.")

;;;###autoload
(define-minor-mode sprite-batch-mode
  "Opt-in batch cancellation keys in the current buffer.
While batches are running, `C-g' offers a menu to cancel them; otherwise
`C-g' is the normal `keyboard-quit'.  `C-x C-g' always opens the cancel
menu.  Without this mode, `C-g' is never altered; use `sprite-batch-cancel'.
See `global-sprite-batch-mode' to enable it everywhere."
  :lighter " Batch"
  :keymap sprite-batch-mode-map
  :group 'sprite-batch)

;;;###autoload
(define-globalized-minor-mode global-sprite-batch-mode
  sprite-batch-mode sprite-batch-mode
  :group 'sprite-batch)

(provide 'sprite-batch)
;;; sprite-batch.el ends here
