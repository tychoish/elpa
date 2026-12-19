;;; sprite-compile.el --- Ergonomic sprite offload, compile buffers, and caching -*- lexical-binding: t; -*-

;; Author: Sam Kleinman
;; Version: 0.1.0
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
;; High-level, non-invasive tools for pushing potentially blocking Emacs
;; Lisp work off the main thread onto a worker sprite and delivering results
;; back to the caller:
;;
;;   1. `sprite-offload' / `with-sprite-offload' — run a function or body in
;;      a sprite (handling `default-directory', `load-path', `require', and
;;      result/error unwrapping) and invoke `:on-done' / `:on-error' back in
;;      the calling Emacs.
;;   2. `sprite-compile' / `with-sprite-compile' — run an operation in a
;;      sprite while streaming its `standard-output' and `message' lines
;;      into a local `compilation-mode' buffer (`sprite-compile-mode'),
;;      supporting `C-c C-k' cancellation, `g' recompilation, and an
;;      `:on-done' callback with the structured return value.
;;   3. `sprite-cache-fetch' / `sprite-cache-put' / `sprite-cache-invalidate'
;;      — use a persistent worker sprite as an in-memory cache source with
;;      optional stale-while-revalidate refresh off the main thread.

;;; Code:

(require 'cl-lib)
(require 'compile)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'sprite)
(require 'sprite-daemon)
(require 'sprite-future)

(defgroup sprite-compile nil
  "Ergonomic sprite offloading, compile buffers, and caching."
  :group 'sprite)

(defcustom sprite-compile-poll-interval 0.15
  "Seconds between output file tail checks for active `sprite-compile' runs."
  :type 'number
  :group 'sprite-compile)

(defcustom sprite-compile-default-ttl 300
  "Default cache TTL in seconds for `sprite-cache-fetch' and `sprite-cache-put'."
  :type 'number
  :group 'sprite-compile)

;;;; Shared remote form construction & target selection

(defun sprite-compile--resolve-target (sprite &optional fallback)
  "Resolve SPRITE (struct, name, or nil) to a target sprite name.
When SPRITE is nil, calls `sprite-get-or-create-next'.  If acquiring a
sprite fails and FALLBACK is non-nil, returns nil so callers can run
locally; otherwise re-signals the error."
  (cond
   (sprite (sprite--target-name sprite))
   (fallback (condition-case nil
                 (when-let* ((s (sprite-get-or-create-next)))
                   (sprite-name s))
               (error nil)))
   (t (sprite-name (sprite-get-or-create-next)))))

(cl-defun sprite-compile--build-eval-form (body-form &key require
                                                     ((:load-path extra-paths))
                                                     directory)
  "Wrap BODY-FORM to sync EXTRA-PATHS, REQUIRE features, and bind DIRECTORY.
Evaluates to `(:ok VALUE)' on success or `(:err MESSAGE)' on error."
  (let ((reqs (seq-map (lambda (feat) `(require ',feat)) (ensure-list require)))
        (paths (ensure-list extra-paths))
        (dir (or directory default-directory)))
    `(progn
       ,@(when paths
           `((dolist (p ',paths)
               (add-to-list 'load-path p))))
       ,@reqs
       (let ((default-directory ,dir))
         (condition-case err
             (list :ok ,body-form)
           (error (list :err (error-message-string err))))))))

(cl-defun sprite-compile--dispatch-wrapped (target wrapped on-done on-error &key log)
  "Evaluate WRAPPED in TARGET asynchronously, routing result to callbacks.
WRAPPED must return `(:ok VALUE)' or `(:err MESSAGE)'.  Calls ON-DONE
with VALUE or ON-ERROR with an error message string."
  (let ((future (sprite-future-eval target wrapped :log log)))
    (sprite-future-then
     future
     (lambda (result)
       (pcase result
         (`(:ok ,val)
          (when on-done (funcall on-done val)))
         (`(:err ,msg)
          (if on-error
              (funcall on-error msg)
            (display-warning 'sprite
                             (format "Sprite operation failed on %s: %s" target msg)
                             :warning)))
         (_
          (if on-error
              (funcall on-error
                       (format "Unexpected response from %s: %S" target result))
            (display-warning 'sprite
                             (format "Unexpected response from %s: %S" target result)
                             :warning)))))
     (lambda (reason)
       (let ((msg (format "Sprite %s failed or was cancelled: %S" target reason)))
         (if on-error
             (funcall on-error msg)
           (display-warning 'sprite msg :warning)))))
    future))

(defun sprite-compile--run-inline (body-form extra-paths require directory on-done on-error)
  "Evaluate BODY-FORM locally after EXTRA-PATHS/REQUIRE and invoke callbacks.
Returns a settled `sprite-future'."
  (let ((future (sprite-future--make :target "local" :state :pending)))
    (condition-case err
        (progn
          (dolist (p (ensure-list extra-paths))
            (add-to-list 'load-path p))
          (dolist (feat (ensure-list require))
            (require feat))
          (let* ((default-directory (or directory default-directory))
                 (val (eval body-form t)))
            (sprite-future--settle future :resolved (list :ok val))
            (when on-done (funcall on-done val))))
      (error
       (let ((msg (error-message-string err)))
         (sprite-future--settle future :rejected msg)
         (if on-error
             (funcall on-error msg)
           (display-warning 'sprite (format "Local fallback failed: %s" msg) :warning)))))
    future))

;;;; 1. Ergonomic offload (`sprite-offload' / `with-sprite-offload')

;;;###autoload
(cl-defun sprite-offload (fn &optional args
                             &key sprite require ((:load-path extra-paths))
                             directory on-done on-error fallback log)
  "Run FN with ARGS asynchronously in a sprite; invoke ON-DONE in this Emacs.
FN is a function symbol available in the sprite (after requiring REQUIRE).
ARGS is a list of readable data arguments.
SPRITE names the target sprite (or nil to use `sprite-get-or-create-next').
REQUIRE is a feature symbol or list of symbols to `require' in the sprite.
`:load-path' (EXTRA-PATHS) adds directories to `load-path' in the sprite.
DIRECTORY sets `default-directory' in the sprite (defaults to current).
ON-DONE receives FN's return value in this Emacs; ON-ERROR receives an
error string.  When FALLBACK is `inline' and no sprite can be acquired,
run locally in this Emacs instead.  Returns a `sprite-future'."
  (let ((call-form `(apply #',fn ',(ensure-list args))))
    (if-let* ((target (sprite-compile--resolve-target sprite (eq fallback 'inline))))
        (sprite-compile--dispatch-wrapped
         target
         (sprite-compile--build-eval-form
          call-form :require require :load-path extra-paths :directory directory)
         on-done on-error :log log)
      (sprite-compile--run-inline call-form extra-paths require directory on-done on-error))))

;;;###autoload
(defmacro with-sprite-offload (keys &rest body)
  "Evaluate BODY asynchronously in a sprite and push the result back.
KEYS is a plist accepting `:sprite', `:require', `:load-path',
`:directory', `:on-done', `:on-error', `:fallback', and `:log' (see
`sprite-offload').  BODY is sent literally, like `with-sprite'.
Returns a `sprite-future'."
  (declare (indent 1))
  (let ((body-form (if (cdr body) `(progn ,@body) (car body))))
    `(sprite-compile--offload-form ',body-form ,@keys)))

(cl-defun sprite-compile--offload-form (body-form &key sprite require
                                                  ((:load-path extra-paths))
                                                  directory on-done on-error
                                                  fallback log)
  "Helper for `with-sprite-offload' evaluating BODY-FORM with offload KEYS."
  (if-let* ((target (sprite-compile--resolve-target sprite (eq fallback 'inline))))
      (sprite-compile--dispatch-wrapped
       target
       (sprite-compile--build-eval-form
        body-form :require require :load-path extra-paths :directory directory)
       on-done on-error :log log)
    (sprite-compile--run-inline body-form extra-paths require directory on-done on-error)))

;;;; 2. Compile-mode runner (`sprite-compile' / `with-sprite-compile')

(defvar-local sprite-compile--state nil
  "Plist tracking active or finished `sprite-compile' run in this buffer.")

(defvar-keymap sprite-compile-mode-map
  :parent compilation-mode-map
  "C-c C-k" #'sprite-compile-kill
  "g"       #'sprite-compile-recompile)

(define-derived-mode sprite-compile-mode compilation-mode "Sprite-Compile"
  "Major mode for streaming output from an asynchronous sprite evaluation.
\\{sprite-compile-mode-map}"
  (setq-local revert-buffer-function (lambda (_ignore-auto _noconfirm)
                                       (sprite-compile-recompile))))

(defun sprite-compile--append-text (buffer text)
  "Insert TEXT into compilation BUFFER at end."
  (when (and (buffer-live-p buffer) (stringp text) (not (string-empty-p text)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (move-point (= (point) (point-max))))
        (save-excursion
          (goto-char (point-max))
          (insert text))
        (when move-point
          (goto-char (point-max)))))))

(defun sprite-compile--tail-file (buffer)
  "Read any newly appended bytes from BUFFER's log file into BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((st sprite-compile--state)
                  (file (plist-get st :log-file))
                  ((file-exists-p file)))
        (let ((offset (or (plist-get st :offset) 0))
              (size (file-attribute-size (file-attributes file))))
          (when (and size (> size offset))
            (let ((chunk (with-temp-buffer
                           (insert-file-contents file nil offset size)
                           (buffer-string))))
              (plist-put st :offset size)
              (sprite-compile--append-text buffer chunk))))))))

(defun sprite-compile--cleanup (buffer)
  "Stop tail timer and delete temporary log file for BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let* ((st sprite-compile--state))
        (when-let* ((timer (plist-get st :timer)))
          (when (timerp timer) (cancel-timer timer))
          (plist-put st :timer nil))
        (when-let* ((file (plist-get st :log-file)))
          (when (file-exists-p file)
            (ignore-errors (delete-file file)))
          (plist-put st :log-file nil))))))

(defun sprite-compile--finish-buffer (buffer status-line exit-code)
  "Finalize compilation BUFFER with STATUS-LINE and EXIT-CODE."
  (sprite-compile--tail-file buffer)
  (sprite-compile--cleanup buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (sprite-compile--append-text
       buffer (format "\n%s at %s\n" status-line (current-time-string)))
      (setq mode-line-process
            (format ":exit [%s]" (if (zerop exit-code) "0" (number-to-string exit-code))))
      (force-mode-line-update))))

(cl-defun sprite-compile--wrap-streaming-form (body-form log-file
                                                       &key require
                                                       ((:load-path extra-paths))
                                                       directory)
  "Wrap BODY-FORM to stream `standard-output' and `message' into LOG-FILE."
  (let ((inner
         `(let* ((sprite-compile--log-file ,log-file)
                 (sprite-compile--chars nil)
                 (sprite-compile--emit
                  (lambda (str)
                    (when (and (stringp str) (not (string-empty-p str)))
                      (let ((inhibit-message t))
                        (write-region str nil sprite-compile--log-file t 'quiet)))))
                 (sprite-compile--flush
                  (lambda ()
                    (when sprite-compile--chars
                      (funcall sprite-compile--emit
                               (apply #'string (nreverse sprite-compile--chars)))
                      (setq sprite-compile--chars nil))))
                 (standard-output
                  (lambda (ch)
                    (push ch sprite-compile--chars)
                    (when (or (eq ch ?\n) (>= (length sprite-compile--chars) 256))
                      (funcall sprite-compile--flush)))))
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (when fmt
                           (funcall sprite-compile--flush)
                           (funcall sprite-compile--emit
                                    (concat (apply #'format fmt args) "\n"))))))
              (unwind-protect
                  ,body-form
                (funcall sprite-compile--flush))))))
    (sprite-compile--build-eval-form
     inner :require (cons 'cl-lib (ensure-list require))
     :load-path extra-paths :directory directory)))

(defun sprite-compile--start-run (buffer target body-form opts)
  "Execute BODY-FORM on TARGET streaming into compilation BUFFER with OPTS."
  (sprite-compile--cleanup buffer)
  (let* ((log-file (make-temp-file "sprite-compile-"))
         (dir (or (plist-get opts :directory) default-directory))
         (on-done (plist-get opts :on-done))
         (on-error (plist-get opts :on-error))
         (log (plist-get opts :log))
         (wrapped (sprite-compile--wrap-streaming-form
                   body-form log-file
                   :require (plist-get opts :require)
                   :load-path (plist-get opts :load-path)
                   :directory dir))
         (state (list :target target :body-form body-form :opts opts
                      :log-file log-file :offset 0 :future nil :timer nil)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'sprite-compile-mode)
        (sprite-compile-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (setq default-directory dir)
        (insert (format "-*- mode: sprite-compile; sprite: %s; default-directory: %S -*-\n"
                        target dir)
                (format "Sprite compile started at %s\n\n" (current-time-string))))
      (setq sprite-compile--state state
            mode-line-process ":run")
      (add-hook 'kill-buffer-hook (lambda () (sprite-compile--cleanup (current-buffer))) nil t))
    (unless noninteractive
      (plist-put state :timer
                 (run-with-timer sprite-compile-poll-interval
                                 sprite-compile-poll-interval
                                 #'sprite-compile--tail-file buffer)))
    (let ((future (sprite-future-eval target wrapped :log log)))
      (plist-put state :future future)
      (sprite-future-then
       future
       (lambda (result)
         (pcase result
           (`(:ok ,val)
            (sprite-compile--finish-buffer buffer "Sprite compile finished" 0)
            (when on-done (funcall on-done val)))
           (`(:err ,msg)
            (sprite-compile--append-text buffer (format "\nError: %s\n" msg))
            (sprite-compile--finish-buffer buffer "Sprite compile exited abnormally" 1)
            (when on-error (funcall on-error msg)))
           (_
            (sprite-compile--append-text
             buffer (format "\nUnexpected response: %S\n" result))
            (sprite-compile--finish-buffer buffer "Sprite compile exited abnormally" 1)
            (when on-error (funcall on-error (format "%S" result))))))
       (lambda (reason)
         (let ((msg (format "Sprite %s failed or was cancelled: %S" target reason)))
           (sprite-compile--append-text buffer (format "\n%s\n" msg))
           (sprite-compile--finish-buffer buffer "Sprite compile interrupted" 1)
           (when on-error (funcall on-error msg)))))
      future)))

;;;###autoload
(cl-defun sprite-compile (form &key sprite buffer require
                               ((:load-path extra-paths))
                               directory on-done on-error (display t) log)
  "Evaluate FORM in a sprite, streaming output into a compilation buffer.
FORM is an Elisp form evaluated in SPRITE (or `sprite-get-or-create-next'
when nil).  Output from `standard-output' (`princ', `print') and `message'
is tailed live into BUFFER (default \"*sprite-compile*\") in
`sprite-compile-mode'.
REQUIRE, `:load-path' (EXTRA-PATHS), DIRECTORY, ON-DONE, ON-ERROR, and
LOG behave as in `sprite-offload'.  When DISPLAY is non-nil (default t),
display BUFFER.  Returns `(BUFFER . FUTURE)'."
  (let* ((target (sprite-compile--resolve-target sprite))
         (buf (get-buffer-create (or buffer "*sprite-compile*")))
         (opts (list :require require :load-path extra-paths
                     :directory directory :on-done on-done
                     :on-error on-error :log log))
         (future (sprite-compile--start-run buf target form opts)))
    (when display
      (display-buffer buf))
    (cons buf future)))

;;;###autoload
(defmacro with-sprite-compile (keys &rest body)
  "Evaluate BODY in a sprite while streaming output to a compile buffer.
KEYS is a plist accepting `:sprite', `:buffer', `:require', `:load-path',
`:directory', `:on-done', `:on-error', `:display', and `:log'.
See `sprite-compile'.  Returns `(BUFFER . FUTURE)'."
  (declare (indent 1))
  (let ((body-form (if (cdr body) `(progn ,@body) (car body))))
    `(sprite-compile ',body-form ,@keys)))

(defun sprite-compile-kill ()
  "Cancel the running `sprite-compile' evaluation in the current buffer."
  (interactive)
  (let ((future (plist-get sprite-compile--state :future)))
    (if (and future (sprite-future-pending-p future))
        (sprite-future-cancel future :user-cancel)
      (user-error "No active sprite compilation in this buffer"))))

(defun sprite-compile-recompile ()
  "Re-run the `sprite-compile' evaluation recorded in the current buffer."
  (interactive)
  (unless sprite-compile--state
    (user-error "No sprite compilation recorded in this buffer"))
  (let ((target (plist-get sprite-compile--state :target))
        (form (plist-get sprite-compile--state :body-form))
        (opts (plist-get sprite-compile--state :opts)))
    (sprite-compile--start-run (current-buffer) target form opts)))

;;;; 3. Sprite-as-cache (`sprite-cache-*')

(defvar sprite-compile--cache (make-hash-table :test #'equal)
  "Daemon-local cache table mapping keys to `(:value :timestamp :ttl)' plists.")

(defun sprite-compile--cache-lookup (key &optional max-stale)
  "Inspect local `sprite-compile--cache' for KEY inside the worker sprite.
Returns `(:hit VALUE :age AGE)', `(:stale VALUE :age AGE)' when within
MAX-STALE seconds, or `(:miss)'."
  (if-let* ((entry (map-elt sprite-compile--cache key)))
      (let* ((age (float-time (time-since (plist-get entry :timestamp))))
             (ttl (or (plist-get entry :ttl) sprite-compile-default-ttl))
             (val (plist-get entry :value)))
        (cond
         ((<= age ttl) (list :hit val :age age))
         ((and max-stale (<= age max-stale)) (list :stale val :age age))
         (t (list :miss))))
    (list :miss)))

(defun sprite-compile--cache-store (key value &optional ttl)
  "Store VALUE under KEY in local `sprite-compile--cache' with TTL seconds."
  (setf (map-elt sprite-compile--cache key)
        (list :value value
              :timestamp (current-time)
              :ttl (or ttl sprite-compile-default-ttl)))
  value)

;;;###autoload
(cl-defun sprite-cache-fetch (key producer &key sprite args require
                                  ((:load-path extra-paths))
                                  directory ttl max-stale on-hit on-done
                                  on-error log)
  "Fetch KEY from SPRITE's in-memory cache, or compute via PRODUCER.
PRODUCER is a function symbol callable inside SPRITE (with ARGS) after
requiring REQUIRE (with optional `:load-path' EXTRA-PATHS).  Wait-free in
the calling Emacs:
- On fresh cache hit (age <= TTL), calls ON-HIT (or ON-DONE) with VALUE.
- On stale hit (TTL < age <= MAX-STALE), immediately calls ON-HIT with the
  stale VALUE, then runs PRODUCER in SPRITE to refresh the cache and calls
  ON-DONE with the fresh VALUE.
- On cache miss, runs PRODUCER in SPRITE, stores the result with TTL
  (default `sprite-compile-default-ttl'), and calls ON-DONE with VALUE.
Returns the `sprite-future' for the initial lookup/fetch."
  (let* ((target (sprite-compile--resolve-target sprite))
         (effective-ttl (or ttl sprite-compile-default-ttl))
         (hit-cb (or on-hit on-done))
         (lookup-form
          `(let ((res (sprite-compile--cache-lookup ',key ,max-stale)))
             (pcase (car res)
               (:hit (list :hit (cadr res)))
               (:stale (list :stale (cadr res)))
               (_ (list :refreshed
                        (sprite-compile--cache-store
                         ',key (apply #',producer ',(ensure-list args))
                         ,effective-ttl))))))
         (wrapped (sprite-compile--build-eval-form
                   lookup-form
                   :require (cons 'sprite-compile (ensure-list require))
                   :load-path extra-paths
                   :directory directory)))
    (sprite-compile--dispatch-wrapped
     target wrapped
     (lambda (outcome)
       (pcase outcome
         (`(:hit ,val)
          (when hit-cb (funcall hit-cb val)))
         (`(:refreshed ,val)
          (when on-done (funcall on-done val)))
         (`(:stale ,val)
          (when hit-cb (funcall hit-cb val))
          (sprite-cache-refresh key producer
                                :sprite target :args args
                                :require require :load-path extra-paths
                                :directory directory :ttl effective-ttl
                                :on-done on-done :on-error on-error :log log))))
     on-error :log log)))

;;;###autoload
(cl-defun sprite-cache-refresh (key producer &key sprite args require
                                    ((:load-path extra-paths))
                                    directory ttl on-done on-error log)
  "Recompute KEY in SPRITE using PRODUCER and store with TTL.
Calls ON-DONE with the fresh value or ON-ERROR on failure.
REQUIRE, `:load-path' (EXTRA-PATHS), DIRECTORY, and LOG work as in
`sprite-offload'."
  (let* ((target (sprite-compile--resolve-target sprite))
         (effective-ttl (or ttl sprite-compile-default-ttl))
         (form `(sprite-compile--cache-store
                 ',key (apply #',producer ',(ensure-list args))
                 ,effective-ttl)))
    (sprite-compile--dispatch-wrapped
     target
     (sprite-compile--build-eval-form
      form :require (cons 'sprite-compile (ensure-list require))
      :load-path extra-paths :directory directory)
     on-done on-error :log log)))

;;;###autoload
(cl-defun sprite-cache-put (key value &key sprite ttl on-done on-error)
  "Store readable VALUE under KEY in SPRITE's cache with TTL seconds."
  (let ((target (sprite-compile--resolve-target sprite)))
    (sprite-compile--dispatch-wrapped
     target
     (sprite-compile--build-eval-form
      `(sprite-compile--cache-store ',key ',value ,(or ttl sprite-compile-default-ttl))
      :require 'sprite-compile)
     on-done on-error)))

;;;###autoload
(cl-defun sprite-cache-invalidate (key &key sprite on-done on-error)
  "Remove KEY (or `:all' to clear the entire table) from SPRITE's cache."
  (let* ((target (sprite-compile--resolve-target sprite))
         (form (if (eq key :all)
                   '(progn (clrhash sprite-compile--cache) t)
                 `(progn (map-delete sprite-compile--cache ',key) t))))
    (sprite-compile--dispatch-wrapped
     target
     (sprite-compile--build-eval-form form :require 'sprite-compile)
     on-done on-error)))

(provide 'sprite-compile)
;;; sprite-compile.el ends here
