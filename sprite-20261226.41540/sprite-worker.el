;;; sprite-worker.el --- Isolated fresh-process Emacs Lisp batch worker -*- lexical-binding: t; -*-

;; Author: Sam Kleinman
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (seq "2.24"))
;; URL: https://github.com/tychoish/sprite
;; Keywords: tools, processes, convenience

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
;; sprite-worker.el executes Emacs Lisp forms in isolated fresh
;; `emacs -Q --batch' child processes without loading `sprite' or
;; `sprite-worker' inside the child.
;;
;; Entry points:
;;   `sprite-worker-run-async'     -- run a form in an isolated batch child
;;   `sprite-worker-cancel'        -- cancel a running job idempotently
;;   `sprite-worker-job-live-p'    -- check whether a job is still running
;;   `sprite-worker-write-sexp-file' / `sprite-worker-read-sexp-file'
;;

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(defgroup sprite-worker nil
  "Isolated fresh-process Emacs Lisp batch workers."
  :group 'tools
  :prefix "sprite-worker-")

(defcustom sprite-worker-default-max-output-bytes (* 256 1024)
  "Default per-stream byte limit for captured stdout and stderr output."
  :type 'natnum
  :group 'sprite-worker)

(defcustom sprite-worker-emacs-program nil
  "Emacs executable used for batch worker processes.
When nil, falls back to the currently running Emacs binary."
  :type '(choice (const :tag "Current Emacs binary" nil)
                 file)
  :group 'sprite-worker)

(defconst sprite-worker--truncation-marker "\n...[truncated]"
  "Marker appended once when captured worker output exceeds its byte limit.")

(cl-defstruct (sprite-worker-job
               (:constructor sprite-worker-job--make)
               (:copier nil))
  "Handle for an asynchronous isolated batch worker execution."
  name
  state
  process
  stderr-process
  stdout-buffer
  stderr-buffer
  timer
  temp-files
  done-p
  on-cancel)

(defun sprite-worker-job-live-p (job)
  "Return non-nil if JOB is a currently running worker job."
  (and (sprite-worker-job-p job)
       (eq (sprite-worker-job-state job) 'running)
       (let ((proc (sprite-worker-job-process job)))
         (and (processp proc) (process-live-p proc)))))

;;;; Serialization validation and sexp I/O

(defun sprite-worker--unserializable-type (value)
  "Return a descriptive type name if VALUE cannot be serialized, else nil."
  (cond
   ((bufferp value) "buffer")
   ((processp value) "process")
   ((markerp value) "marker")
   ((framep value) "frame")
   ((windowp value) "window")
   ((overlayp value) "overlay")
   ((byte-code-function-p value) "byte-code function")
   ((subrp value) "built-in function")
   ((and (fboundp 'interpreted-function-p)
         (interpreted-function-p value))
    "interpreted function")
   ((and (fboundp 'closurep) (closurep value)) "closure")
   ((and (consp value) (eq (car value) 'closure)) "closure")
   ((and (functionp value) (not (symbolp value)) (not (consp value)))
    "function")
   (t nil)))

(defun sprite-worker--validate-cons (cons-cell visited)
  "Validate CONS-CELL and its spine, guarding cycles with VISITED."
  (let ((cur cons-cell))
    (while (and (consp cur) (not (map-elt visited cur)))
      (setf (map-elt visited cur) t)
      (sprite-worker--validate-serializable-1 (car cur) visited)
      (setq cur (cdr cur)))
    (unless (or (null cur) (consp cur))
      (sprite-worker--validate-serializable-1 cur visited))))

(defun sprite-worker--validate-serializable-1 (value visited)
  "Recursively validate VALUE using eq hash table VISITED for cycle tracking."
  (when-let* ((bad-type (sprite-worker--unserializable-type value)))
    (user-error "Cannot serialize %s object" bad-type))
  (cond
   ((consp value)
    (unless (map-elt visited value)
      (sprite-worker--validate-cons value visited)))
   ((vectorp value)
    (unless (map-elt visited value)
      (setf (map-elt visited value) t)
      (seq-do (lambda (elem)
                (sprite-worker--validate-serializable-1 elem visited))
              value)))
   ((hash-table-p value)
    (unless (map-elt visited value)
      (setf (map-elt visited value) t)
      (map-do (lambda (k v)
                (sprite-worker--validate-serializable-1 k visited)
                (sprite-worker--validate-serializable-1 v visited))
              value)))
   ((recordp value)
    (unless (map-elt visited value)
      (setf (map-elt visited value) t)
      (seq-do (lambda (idx)
                (sprite-worker--validate-serializable-1 (aref value idx) visited))
              (number-sequence 0 (1- (length value))))))))

(defun sprite-worker--validate-serializable (value)
  "Verify VALUE contains no unserializable Emacs objects.
Signals `user-error' for buffers, processes, markers, frames, windows,
overlays, and non-symbol callable objects (while allowing quoted lambda
forms).  Handles circular graphs and improper cons cells."
  (sprite-worker--validate-serializable-1 value (make-hash-table :test #'eq)))

(defun sprite-worker-write-sexp-file (file value)
  "Validate VALUE and write it as a single UTF-8 sexp to FILE.
Returns FILE."
  (sprite-worker--validate-serializable value)
  (let ((coding-system-for-write 'utf-8-unix)
        (print-length nil)
        (print-level nil)
        (print-circle t)
        (print-escape-newlines t)
        (print-quoted t))
    (with-temp-file file
      (prin1 value (current-buffer))
      (insert "\n")))
  file)

(defun sprite-worker-read-sexp-file (file)
  "Read and return a single UTF-8 sexp from FILE.
Signals an error if FILE does not exist, is empty, or cannot be read."
  (unless (file-exists-p file)
    (error "Worker output file does not exist: %s" file))
  (let ((size (file-attribute-size (file-attributes file))))
    (when (or (null size) (zerop size))
      (error "Worker output file is empty: %s" file)))
  (let ((coding-system-for-read 'utf-8-unix)
        (read-circle t))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (read (current-buffer)))))

;;;; Output capture

(defun sprite-worker--prefix-bytes (str limit)
  "Return the longest UTF-8 prefix of STR fitting within LIMIT bytes."
  (if (<= limit 0)
      ""
    (let* ((bytes (encode-coding-string str 'utf-8-unix))
           (len (length bytes)))
      (if (<= len limit)
          str
        (let ((end limit))
          (while (and (> end 0)
                      (= (logand (aref bytes end) #xC0) #x80))
            (setq end (1- end)))
          (decode-coding-string (substring bytes 0 end) 'utf-8-unix))))))

(defun sprite-worker--make-bounded-filter (buffer max-bytes)
  "Return a process filter appending at most MAX-BYTES to BUFFER.
Once output exceeds MAX-BYTES, appends `sprite-worker--truncation-marker'
once and discards all subsequent output."
  (let ((used 0)
        (truncated nil))
    (lambda (_proc chunk)
      (when (and (not truncated) (buffer-live-p buffer))
        (let ((remaining (- max-bytes used))
              (chunk-bytes (string-bytes
                            (encode-coding-string chunk 'utf-8-unix))))
          (with-current-buffer buffer
            (goto-char (point-max))
            (cond
             ((<= chunk-bytes remaining)
              (insert chunk)
              (setq used (+ used chunk-bytes)))
             (t
              (when (> remaining 0)
                (insert (sprite-worker--prefix-bytes chunk remaining)))
              (insert sprite-worker--truncation-marker)
              (setq used max-bytes)
              (setq truncated t)))))))))

;;;; Script generation

(defun sprite-worker--build-eval-form (form require input-file catch-errors)
  "Build the child evaluation form for FORM.
REQUIRE is a list of feature symbols to load.  When INPUT-FILE is
non-nil, binds `input' dynamically from that file.  When CATCH-ERRORS is
non-nil, wraps evaluation in `condition-case' emitting (:ok VAL) or
\(:err MSG)."
  (let* ((with-input (if input-file
                         `(let ((input
                                 (let ((coding-system-for-read 'utf-8-unix)
                                       (read-circle t))
                                   (with-temp-buffer
                                     (insert-file-contents ,input-file)
                                     (goto-char (point-min))
                                     (read (current-buffer))))))
                            ,form)
                       form))
         (body (if require
                   `(progn
                      (mapc #'require ',require)
                      ,with-input)
                 with-input)))
    (if catch-errors
        `(condition-case sprite-worker--child-err
             (list :ok ,body)
           (error
            (list :err (error-message-string sprite-worker--child-err))))
      `(list :ok ,body))))

(cl-defun sprite-worker--build-script-forms
    (form output-file &key ((:load-path extra-load-path)) replace-load-path
          require bindings input-file catch-errors inhibit-local-variables)
  "Return the list of top-level forms for the child batch script.
Writes the result envelope for FORM to OUTPUT-FILE.  Keywords mirror
`sprite-worker-run-async'."
  (let ((forms '((setq coding-system-for-read 'utf-8-unix)
                 (setq coding-system-for-write 'utf-8-unix))))
    (when inhibit-local-variables
      (setq forms (append forms
                          '((setq enable-local-variables nil)
                            (setq enable-dir-local-variables nil)))))
    (cond
     (replace-load-path
      (setq forms (append forms `((setq load-path ',extra-load-path)))))
     (extra-load-path
      (setq forms (append forms
                          `((setq load-path
                                  (append ',extra-load-path load-path)))))))
    (when bindings
      (setq forms
            (append forms
                    `((mapc (lambda (pair) (set (car pair) (cdr pair)))
                            ',bindings)))))
    (let ((eval-form (sprite-worker--build-eval-form
                      form require input-file catch-errors)))
      (append forms
              `((let ((sprite-worker--child-result ,eval-form))
                  (let ((coding-system-for-write 'utf-8-unix)
                        (print-length nil)
                        (print-level nil)
                        (print-circle t)
                        (print-escape-newlines t)
                        (print-quoted t))
                    (with-temp-file ,output-file
                      (prin1 sprite-worker--child-result (current-buffer))
                      (insert "\n")))))))))

(defun sprite-worker--write-script-file (file forms)
  "Write top-level Lisp FORMS to script FILE using UTF-8 encoding."
  (let ((coding-system-for-write 'utf-8-unix)
        (print-length nil)
        (print-level nil)
        (print-circle t)
        (print-escape-newlines t)
        (print-quoted t))
    (with-temp-file file
      (seq-do (lambda (expr)
                (prin1 expr (current-buffer))
                (insert "\n"))
              forms)))
  file)

;;;; Validation and lifecycle helpers

(defun sprite-worker--validate-options
    (form bindings input input-p require extra-load-path directory timeout
          max-bytes)
  "Validate all `sprite-worker-run-async' inputs before creating resources.
Signals `user-error' on invalid arguments or unserializable values."
  (sprite-worker--validate-serializable form)
  (unless (and (proper-list-p bindings)
               (seq-every-p (lambda (pair)
                              (and (consp pair) (symbolp (car pair))))
                            bindings))
    (user-error "Worker :bindings must be an alist of (SYMBOL . VALUE)"))
  (sprite-worker--validate-serializable bindings)
  (when input-p
    (sprite-worker--validate-serializable input))
  (unless (and (proper-list-p require) (seq-every-p #'symbolp require))
    (user-error "Worker :require must be a list of symbols"))
  (unless (and (proper-list-p extra-load-path)
               (seq-every-p #'stringp extra-load-path))
    (user-error "Worker :load-path must be a list of strings"))
  (when (and directory (not (and (stringp directory)
                                 (file-directory-p directory))))
    (user-error "Worker :directory does not exist: %s" directory))
  (when (and timeout (not (and (numberp timeout) (> timeout 0))))
    (user-error "Worker :timeout must be a positive number: %S" timeout))
  (unless (and (integerp max-bytes) (>= max-bytes 0))
    (user-error "Worker :max-output-bytes must be a non-negative integer: %S"
                max-bytes)))

(defun sprite-worker--temp-prefix (name)
  "Return a filesystem-safe temporary file prefix derived from NAME."
  (concat (replace-regexp-in-string "[^A-Za-z0-9_-]" "-"
                                    (or name "sprite-worker"))
          "-"))

(defun sprite-worker--delete-files (files)
  "Delete each existing file path in FILES, ignoring deletion errors."
  (seq-do (lambda (file)
            (when (and file (file-exists-p file))
              (ignore-errors (delete-file file))))
          files))

(defun sprite-worker--cleanup-process (proc)
  "Detach handlers and terminate PROC if it is still live."
  (when (processp proc)
    (set-process-sentinel proc #'ignore)
    (set-process-filter proc #'ignore)
    (when (process-live-p proc)
      (delete-process proc))))

(defun sprite-worker--cleanup-job (job)
  "Release timer, processes, buffers, and temp files owned by JOB."
  (when-let* ((timer (sprite-worker-job-timer job)))
    (when (timerp timer)
      (cancel-timer timer))
    (setf (sprite-worker-job-timer job) nil))
  (sprite-worker--cleanup-process (sprite-worker-job-process job))
  (setf (sprite-worker-job-process job) nil)
  (sprite-worker--cleanup-process (sprite-worker-job-stderr-process job))
  (setf (sprite-worker-job-stderr-process job) nil)
  (when-let* ((buf (sprite-worker-job-stdout-buffer job)))
    (when (buffer-live-p buf)
      (kill-buffer buf))
    (setf (sprite-worker-job-stdout-buffer job) nil))
  (when-let* ((buf (sprite-worker-job-stderr-buffer job)))
    (when (buffer-live-p buf)
      (kill-buffer buf))
    (setf (sprite-worker-job-stderr-buffer job) nil))
  (sprite-worker--delete-files (sprite-worker-job-temp-files job))
  (setf (sprite-worker-job-temp-files job) nil))

(defun sprite-worker--buffer-text (buffer)
  "Return the contents of BUFFER as a string, or empty string if dead."
  (if (buffer-live-p buffer)
      (with-current-buffer buffer
        (buffer-string))
    ""))

(defun sprite-worker--drain-stderr (stderr-proc)
  "Drain buffered output from STDERR-PROC within a short finite bound."
  (when (and (processp stderr-proc) (process-live-p stderr-proc))
    (let ((attempts 0))
      (while (and (< attempts 5)
                  (process-live-p stderr-proc)
                  (accept-process-output stderr-proc 0.02 nil t))
        (setq attempts (1+ attempts))))))

(defun sprite-worker--decode-output (output-file stdout stderr)
  "Decode OUTPUT-FILE and return (STATE . OUTCOME) using STDOUT and STDERR."
  (condition-case err
      (let ((envelope (sprite-worker-read-sexp-file output-file)))
        (cond
         ((and (consp envelope)
               (eq (car envelope) :ok)
               (consp (cdr envelope))
               (null (cddr envelope)))
          (cons 'completed
                (list :status 'ok
                      :value (cadr envelope)
                      :exit-code 0
                      :stdout stdout
                      :stderr stderr)))
         ((and (consp envelope)
               (eq (car envelope) :err)
               (consp (cdr envelope))
               (null (cddr envelope)))
          (let ((msg (if (stringp (cadr envelope))
                         (cadr envelope)
                       (format "%S" (cadr envelope)))))
            (cons 'failed
                  (list :status 'error
                        :kind 'child-error
                        :error msg
                        :exit-code 0
                        :stdout stdout
                        :stderr stderr))))
         (t
          (cons 'failed
                (list :status 'error
                      :kind 'decode-error
                      :error (format "Malformed worker envelope: %S" envelope)
                      :exit-code 0
                      :stdout stdout
                      :stderr stderr)))))
    (error
     (cons 'failed
           (list :status 'error
                 :kind 'decode-error
                 :error (error-message-string err)
                 :exit-code 0
                 :stdout stdout
                 :stderr stderr)))))

(defun sprite-worker--finish-exit (job proc event callback output-file)
  "Settle JOB when PROC reaches exit or signal with EVENT.
Decodes OUTPUT-FILE and cleans up before invoking CALLBACK outside any
internal error handler."
  (when (and (not (sprite-worker-job-done-p job))
             (memq (process-status proc) '(exit signal)))
    (setf (sprite-worker-job-done-p job) t)
    (when-let* ((timer (sprite-worker-job-timer job)))
      (when (timerp timer)
        (cancel-timer timer))
      (setf (sprite-worker-job-timer job) nil))
    (sprite-worker--drain-stderr (sprite-worker-job-stderr-process job))
    (let* ((stdout (sprite-worker--buffer-text (sprite-worker-job-stdout-buffer job)))
           (stderr (sprite-worker--buffer-text (sprite-worker-job-stderr-buffer job)))
           (status (process-status proc))
           (exit-code (process-exit-status proc))
           (result (if (and (eq status 'exit) (zerop exit-code))
                       (sprite-worker--decode-output output-file stdout stderr)
                     (cons 'failed
                           (list :status 'error
                                 :kind 'process-exit
                                 :error (format "Worker exited (%s, code %s): %s"
                                                status exit-code (string-trim event))
                                 :exit-code exit-code
                                 :stdout stdout
                                 :stderr stderr)))))
      (setf (sprite-worker-job-state job) (car result))
      (sprite-worker--cleanup-job job)
      (funcall callback (cdr result)))))

(defun sprite-worker--finish-timeout (job callback timeout-secs)
  "Settle JOB as timed out after TIMEOUT-SECS and invoke CALLBACK."
  (unless (sprite-worker-job-done-p job)
    (setf (sprite-worker-job-done-p job) t)
    (setf (sprite-worker-job-state job) 'timed-out)
    (let ((stdout (sprite-worker--buffer-text (sprite-worker-job-stdout-buffer job)))
          (stderr (sprite-worker--buffer-text (sprite-worker-job-stderr-buffer job)))
          (msg (format "Worker %s timed out after %ss"
                       (sprite-worker-job-name job) timeout-secs)))
      (sprite-worker--cleanup-job job)
      (funcall callback
               (list :status 'timeout
                     :kind 'timeout
                     :error msg
                     :exit-code nil
                     :stdout stdout
                     :stderr stderr)))))

(defun sprite-worker--spawn-process (job script-file output-file callback
                                         directory max-bytes timeout)
  "Spawn the batch worker process for JOB and attach filters and timers.
Returns nil on success, or an error message string if spawning fails."
  (condition-case err
      (let* ((default-directory (or directory default-directory))
             (program (or sprite-worker-emacs-program
                          (expand-file-name invocation-name
                                            invocation-directory)))
             (job-name (sprite-worker-job-name job))
             (stdout-buf (generate-new-buffer
                          (format " *sprite-worker-stdout-%s*" job-name)))
             (stderr-buf (generate-new-buffer
                          (format " *sprite-worker-stderr-%s*" job-name))))
        (with-current-buffer stdout-buf (buffer-disable-undo))
        (with-current-buffer stderr-buf (buffer-disable-undo))
        (setf (sprite-worker-job-stdout-buffer job) stdout-buf)
        (setf (sprite-worker-job-stderr-buffer job) stderr-buf)
        (let ((stderr-proc (make-pipe-process
                            :name (format "sprite-worker-stderr-%s" job-name)
                            :buffer nil
                            :noquery t
                            :coding 'utf-8-unix
                            :filter (sprite-worker--make-bounded-filter
                                     stderr-buf max-bytes)
                            :sentinel #'ignore)))
          (setf (sprite-worker-job-stderr-process job) stderr-proc)
          (let ((proc (make-process
                       :name (format "sprite-worker-%s" job-name)
                       :command (list program "-Q" "--batch" "-l" script-file)
                       :buffer nil
                       :connection-type 'pipe
                       :noquery t
                       :coding 'utf-8-unix
                       :stderr stderr-proc
                       :filter (sprite-worker--make-bounded-filter
                                stdout-buf max-bytes)
                       :sentinel (lambda (p event)
                                   (sprite-worker--finish-exit
                                    job p event callback output-file)))))
            (setf (sprite-worker-job-process job) proc)))
        (when timeout
          (setf (sprite-worker-job-timer job)
                (run-at-time timeout nil
                             #'sprite-worker--finish-timeout
                             job callback timeout)))
        nil)
    (error
     (error-message-string err))))

;;;; Public API

(cl-defun sprite-worker-run-async
    (form callback &key name directory ((:load-path extra-load-path))
          replace-load-path require bindings (input nil input-p) timeout
          max-output-bytes (catch-errors t) inhibit-local-variables on-cancel)
  "Run FORM in an isolated fresh `emacs -Q --batch' child process.
Invokes CALLBACK once with an outcome plist after all resources owned by
the job have been cleaned up.  Returns the `sprite-worker-job' handle.

Keyword arguments:
  NAME                    Human-readable job label.
  DIRECTORY               Working directory for the child process.
  LOAD-PATH               List of directories added to child `load-path'.
  REPLACE-LOAD-PATH       When non-nil, replace child `load-path' instead.
  REQUIRE                 List of feature symbols required before FORM.
  BINDINGS                Alist of (SYMBOL . VALUE) dynamically set first.
  INPUT                   Serializable value bound to `input' in FORM.
  TIMEOUT                 Positive number of seconds before terminating.
  MAX-OUTPUT-BYTES        Per-stream capture limit in bytes.
  CATCH-ERRORS            When non-nil (default), catch errors inside child.
  INHIBIT-LOCAL-VARIABLES When non-nil, disable file and dir local vars.
  ON-CANCEL               Zero-arg function invoked on cancellation."
  (let ((job-name (or name "sprite-worker"))
        (limit (or max-output-bytes sprite-worker-default-max-output-bytes))
        (norm-dir (when directory
                    (file-name-as-directory (expand-file-name directory)))))
    (sprite-worker--validate-options
     form bindings input input-p require extra-load-path directory timeout limit)
    (let* ((prefix (sprite-worker--temp-prefix job-name))
           (expanded-lp (seq-map #'expand-file-name extra-load-path))
           (temp-files nil)
           (script-file nil)
           (output-file nil)
           (input-file nil))
      (condition-case err
          (progn
            (setq script-file (make-temp-file prefix nil ".el"))
            (push script-file temp-files)
            (setq output-file (make-temp-file prefix nil ".sexp"))
            (push output-file temp-files)
            (when input-p
              (setq input-file (make-temp-file prefix nil ".sexp"))
              (push input-file temp-files)
              (sprite-worker-write-sexp-file input-file input))
            (sprite-worker--write-script-file
             script-file
             (sprite-worker--build-script-forms
              form output-file
              :load-path expanded-lp
              :replace-load-path replace-load-path
              :require require
              :bindings bindings
              :input-file input-file
              :catch-errors catch-errors
              :inhibit-local-variables inhibit-local-variables)))
        (error
         (sprite-worker--delete-files temp-files)
         (signal (car err) (cdr err))))
      (let* ((job (sprite-worker-job--make
                   :name job-name
                   :state 'running
                   :temp-files temp-files
                   :on-cancel on-cancel))
             (spawn-err (sprite-worker--spawn-process
                         job script-file output-file callback
                         norm-dir limit timeout)))
        (when spawn-err
          (setf (sprite-worker-job-done-p job) t)
          (setf (sprite-worker-job-state job) 'failed)
          (sprite-worker--cleanup-job job)
          (funcall callback
                   (list :status 'error
                         :kind 'spawn-error
                         :error spawn-err
                         :exit-code nil
                         :stdout ""
                         :stderr "")))
        job))))

(defun sprite-worker-cancel (job)
  "Cancel running worker JOB idempotently.
Cleans up timer, processes, buffers, and temp files before invoking the
job's `:on-cancel' handler once.  Does not invoke the main callback.
Returns t if JOB was cancelled, nil if it was already settled."
  (unless (sprite-worker-job-p job)
    (user-error "Expected a sprite-worker-job: %S" job))
  (if (sprite-worker-job-done-p job)
      nil
    (setf (sprite-worker-job-done-p job) t)
    (setf (sprite-worker-job-state job) 'cancelled)
    (sprite-worker--cleanup-job job)
    (when-let* ((on-cancel (sprite-worker-job-on-cancel job)))
      (setf (sprite-worker-job-on-cancel job) nil)
      (funcall on-cancel))
    t))

(provide 'sprite-worker)
;;; sprite-worker.el ends here
