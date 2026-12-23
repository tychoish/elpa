;;; sprite-mcp-tools.el --- MCP tools for managing plain sprite daemons -*- lexical-binding: t; -*-

;; Author: Sam Kleinman
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (seq "2.24") (sprite "0.1.0") (mcpkit "0.1.0"))
;; URL: https://github.com/tychoish/sprite-mcp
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
;; Registers MCP tools, on an mcpkit service named `sprite', for driving
;; *plain* sprite daemons: ephemeral, isolated Emacs processes used to
;; run ERT suites or byte-compile checks per git worktree without
;; touching the user's main daemon.  This is distinct from
;; `sprite-mcp-spawn' (sprite-mcp.el), which additionally creates a git
;; worktree + branch and hosts its own MCP service inside the sprite.
;;
;; Tools:
;;   sprite_start            start a sprite (optionally rooted in a directory)
;;   sprite_eval             evaluate an expression in a sprite
;;   sprite_restart          restart a sprite, re-applying its directory setup
;;   sprite_stop             stop a sprite
;;   sprite_list             list running sprites
;;   sprite_cleanup_stale    report/remove stale state directories
;;
;; Teardown is always `sprite-stop', never `sprite-decommission'.
;; Decommissioning writes a permanent DECOMMISSIONED marker into the
;; sprite's state directory; because sprite indexes are reused once a
;; sprite is gone, a leftover marker later makes `sprite-create' refuse
;; the reused full name.  `sprite_cleanup_stale' removes such leftovers.
;;
;; Every tool returns a plist.  Success: (:ok t ...).  Failure:
;; (:ok nil :error MESSAGE).  Handlers never signal and never prompt.
;; The current Emacs instance and its parent are never stopped or
;; evaluated in by these tools.
;;
;; Evaluation in the user's main daemon (e.g. through the `emacs' MCP
;; service) is NOT isolated; use `sprite_eval' against a per-worktree
;; sprite for anything that loads code or runs tests.
;;
;; How values come back: `sprite_eval' wraps the form in a
;; `condition-case' that returns (:ok PRINTED-STRING) or (:error MSG)
;; over the sprite's server connection, so a nil result, a remote error
;; and a dead connection are all distinguishable.  (`with-sprite' and
;; `sprite-direct-eval-blocking' return plain nil for all three.)

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'server)
(require 'sprite)
(require 'sprite-daemon)
(require 'sprite-direct)
(require 'mcpkit)
(require 'mcpkit-proxy)

(declare-function sprite-protected-names "sprite-daemon")
(declare-function sprite-cleanup-stale-async "sprite-daemon")
(declare-function sprite--ensure-state-dir "sprite-daemon")
(declare-function sprite--spawn "sprite-daemon")
(declare-function sprite--next-idx "sprite-daemon")
(declare-function sprite--format-full-name "sprite-daemon")
(declare-function sprite--starting-p "sprite-daemon")
(declare-function sprite--cancel-start-reservation "sprite-daemon")
(declare-function sprite--record-start-failure "sprite-daemon")
(declare-function sprite--clear-start-failure "sprite-daemon")
(declare-function sprite--direct-target "sprite-daemon")
(defvar sprite--start-reservations)

;;;; Customization and state

(defcustom sprite-mcp-tools-default-timeout 30
  "Default seconds for sprite start, restart and eval operations."
  :type 'integer
  :group 'sprite)

(defvar sprite-mcp-tools--directories (make-hash-table :test #'equal)
  "Map of sprite full name to the directory given at start/restart.
Used by `sprite_restart' to re-apply the setup of a blank restarted daemon.")

;; Set inside a sprite by the setup form.  emacsclient binds
;; `default-directory' to the *client's* cwd for every eval, so a plain
;; `setq' of it would not persist; `sprite-mcp-tools--remote-eval' rebinds
;; it from this variable instead.
(defvar sprite-mcp-tools-directory nil
  "Worktree directory a sprite was set up with; meaningful inside the sprite.")

(defvar sprite-mcp-tools--poll-interval 0.2
  "Seconds between readiness/stop polls.")

;;;; Result and error helpers

(defun sprite-mcp-tools--error (fmt &rest args)
  "Return a structured error result formatted from FMT and ARGS."
  (list :ok nil :error (apply #'format fmt args)))

(defmacro sprite-mcp-tools--guard-async (done &rest body)
  "Run BODY; pass any signalled error as a structured result to DONE."
  (declare (indent 1))
  `(condition-case err
       (progn ,@body)
     (error (funcall ,done nil
                     (sprite-mcp-tools--error "%s" (error-message-string err))))))

(defun sprite-mcp-tools--timeout (args)
  "Return the positive numeric timeout in ARGS, or the default."
  (let ((v (plist-get args :timeout)))
    (if (and (numberp v) (> v 0)) v sprite-mcp-tools-default-timeout)))

(defun sprite-mcp-tools--string-arg (args key)
  "Return the non-empty string at KEY in ARGS, or signal `user-error'."
  (let ((v (plist-get args key)))
    (unless (and (stringp v) (not (string-empty-p v)))
      (user-error "Argument %s is required and must be a non-empty string"
                  (substring (symbol-name key) 1)))
    v))

;;;; Name resolution and self-protection

(defun sprite-mcp-tools--resolve (name)
  "Resolve NAME (full or unique) to a full sprite name; refuse protected ones.
Signals `user-error' when NAME is unknown or names this Emacs or its parent."
  (let ((protected (sprite-protected-names)))
    (when (member name protected)
      (user-error "Refusing to operate on the current Emacs instance or its parent: %s"
                  name))
    (sprite--discover-and-sync-registry)
    (let ((full (sprite--resolve-name name)))
      (when (member full protected)
        (user-error "Refusing to operate on the current Emacs instance or its parent: %s"
                    full))
      full)))

;;;; Remote evaluation

(defun sprite-mcp-tools--wrap-form (form)
  "Wrap FORM so remote errors and nil results are distinguishable."
  `(let ((debug-on-error nil) (debug-on-signal nil))
     (condition-case err
         (list :ok (prin1-to-string
                    (let ((default-directory
                           (or (bound-and-true-p sprite-mcp-tools-directory)
                               default-directory)))
                      ,form)))
       ((debug error) (list :error (error-message-string err))))))

(defun sprite-mcp-tools--call-async-emacsclient (full-name form timeout finish)
  "Evaluate FORM in FULL-NAME via async emacsclient; call FINISH with value.
Kills the subprocess and passes nil to FINISH if TIMEOUT seconds elapse."
  (let* ((buf (generate-new-buffer " *sprite-mcp-tools*"))
         (proc nil)
         (timer nil)
         (settled nil)
         (cleanup (lambda ()
                    (when (timerp timer)
                      (cancel-timer timer)
                      (setq timer nil))
                    (when (and proc (process-live-p proc))
                      (delete-process proc))
                    (when (buffer-live-p buf)
                      (kill-buffer buf)))))
    (condition-case nil
        (progn
          (setq proc
                (make-process
                 :name (format "sprite-mcp-eval-%s" full-name)
                 :buffer buf
                 :noquery t
                 :command (append (list "emacsclient")
                                  (sprite--emacsclient-address-args full-name)
                                  (list "-w" (number-to-string (ceiling timeout))
                                        "--eval" (format "%S" form)))
                 :sentinel
                 (lambda (p _event)
                   (when (and (not settled) (not (process-live-p p)))
                     (setq settled t)
                     (let ((val (when (and (= 0 (process-exit-status p))
                                           (buffer-live-p buf))
                                  (with-current-buffer buf
                                    (condition-case nil
                                        (read (buffer-string))
                                      (error nil))))))
                       (funcall cleanup)
                       (funcall finish val))))))
          (setq timer
                (run-at-time timeout nil
                             (lambda ()
                               (unless settled
                                 (setq settled t)
                                 (funcall cleanup)
                                 (funcall finish nil))))))
      (error
       (unless settled
         (setq settled t)
         (funcall cleanup)
         (funcall finish nil))))))

(defun sprite-mcp-tools--call-async-direct (full-name form timeout finish)
  "Evaluate FORM in FULL-NAME via async direct socket; call FINISH with value.
Deletes the socket and passes nil to FINISH if TIMEOUT seconds elapse."
  (let* ((promise nil)
         (poll-timer nil)
         (timeout-timer nil)
         (settled nil)
         (cleanup (lambda ()
                    (when (timerp timeout-timer)
                      (cancel-timer timeout-timer)
                      (setq timeout-timer nil))
                    (when (timerp poll-timer)
                      (cancel-timer poll-timer)
                      (setq poll-timer nil))
                    (when promise
                      (let ((proc (sprite-direct-promise-proc promise)))
                        (when (and proc (process-live-p proc))
                          (delete-process proc))
                        (when-let* ((buf (and proc (process-buffer proc)))
                                    ((buffer-live-p buf)))
                          (kill-buffer buf)))))))
    (condition-case nil
        (let ((conn (sprite-direct-open (sprite--direct-target full-name))))
          (setq promise (sprite-direct-eval-non-blocking conn form))
          (setq poll-timer
                (sprite-direct-promise-then
                 promise
                 (lambda (state value)
                   (unless settled
                     (setq settled t)
                     (funcall cleanup)
                     (funcall finish (when (eq state :resolved) value))))))
          (setq timeout-timer
                (run-at-time timeout nil
                             (lambda ()
                               (unless settled
                                 (setq settled t)
                                 (funcall cleanup)
                                 (funcall finish nil))))))
      (error
       (unless settled
         (setq settled t)
         (funcall cleanup)
         (funcall finish nil))))))

(defun sprite-mcp-tools--call-async (full-name form timeout callback)
  "Evaluate FORM in sprite FULL-NAME without blocking the main thread.
TIMEOUT is in seconds.  Invokes CALLBACK once with the read Lisp value,
or nil on failure or timeout.  Uses `sprite-direct' when
`sprite-communication-backend' is `direct', else async emacsclient.
This is the single transport function unit tests mock."
  (let* ((called nil)
         (finish (lambda (val)
                   (unless called
                     (setq called t)
                     (funcall callback val)))))
    (if (eq sprite-communication-backend 'direct)
        (sprite-mcp-tools--call-async-direct full-name form timeout finish)
      (sprite-mcp-tools--call-async-emacsclient full-name form timeout finish))))

(defun sprite-mcp-tools--remote-eval-async (full-name form timeout callback)
  "Evaluate FORM in FULL-NAME asynchronously without blocking.
Calls CALLBACK with (:ok PRINTED) on success or (:error MESSAGE) on
failure, distinguishing nil results from errors and timeouts."
  ;; ERT on Emacs 29 uses the debugger to capture failures.  Permit that
  ;; inside its tests while keeping ordinary remote errors non-interactive.
  (let ((debug-on-error nil)
        (debug-on-signal nil)
        (wrapped (sprite-mcp-tools--wrap-form form))
        (handle-res
         (lambda (res)
           (if (and (consp res) (memq (car res) '(:ok :error)))
               (funcall callback res)
             (funcall callback
                      (list :error
                            (format "No response from %s (not running, or timed out after %ss)"
                                    full-name timeout)))))))
    (condition-case err
        (sprite-mcp-tools--call-async full-name wrapped timeout handle-res)
      ((debug error)
       (funcall callback (list :error (error-message-string err)))))))

(defun sprite-mcp-tools--ping-async (full-name timeout callback)
  "Call CALLBACK non-nil when FULL-NAME answers within TIMEOUT seconds."
  (sprite-mcp-tools--remote-eval-async
   full-name t timeout
   (lambda (res) (funcall callback (eq :ok (car res))))))

(defun sprite-mcp-tools--running-p-async (full-name callback &optional timeout)
  "Check whether sprite FULL-NAME is live without blocking; call CALLBACK.
Checks the log buffer's live process first (instant, no I/O) before
falling back to a non-blocking ping with TIMEOUT seconds (default 2)."
  (if (when-let* ((buf (get-buffer (sprite--log-buffer-name full-name)))
                  (proc (get-buffer-process buf))
                  ((process-live-p proc))
                  (s (sprite--registry-get full-name))
                  (pid (sprite-pid s))
                  ((= pid (process-id proc))))
        t)
      (funcall callback t)
    (sprite-mcp-tools--ping-async full-name (or timeout 2) callback)))

(defun sprite-mcp-tools--wait-until-async (pred-async timeout callback)
  "Poll async PRED-ASYNC until non-nil or TIMEOUT seconds pass.
PRED-ASYNC receives a single callback argument invoked with its result.
Never blocks; schedules subsequent polls with `run-at-time' only after
the previous poll finishes.  Calls CALLBACK with the last result."
  (let ((deadline (+ (float-time) timeout))
        (done nil))
    (letrec ((step
              (lambda ()
                (unless done
                  (condition-case nil
                      (funcall pred-async
                               (lambda (val)
                                 (unless done
                                   (if (or val (>= (float-time) deadline))
                                       (progn
                                         (setq done t)
                                         (funcall callback val))
                                     (run-at-time sprite-mcp-tools--poll-interval
                                                  nil step)))))
                    (error
                     (unless done
                       (setq done t)
                       (funcall callback nil))))))))
      (funcall step))))

(defun sprite-mcp-tools--wait-ready-async (full-name timeout callback)
  "Poll until FULL-NAME answers a ping, up to TIMEOUT seconds, asynchronously."
  (sprite-mcp-tools--wait-until-async
   (lambda (cb) (sprite-mcp-tools--ping-async full-name 2 cb))
   timeout callback))

(defun sprite-mcp-tools--wait-stopped-async (full-name timeout callback)
  "Poll until FULL-NAME is no longer running, up to TIMEOUT seconds."
  (sprite-mcp-tools--wait-until-async
   (lambda (cb)
     (sprite-mcp-tools--running-p-async
      full-name (lambda (alive) (funcall cb (not alive)))))
   timeout callback))

(defun sprite-mcp-tools--fan-out (items fn done)
  "Call (FN ITEM CB) for each item in ITEMS concurrently.
Invokes DONE once with the list of results preserving ITEMS order."
  (let* ((count (length items))
         (results (make-vector count nil))
         (remaining count))
    (if (zerop count)
        (funcall done nil)
      (cl-loop for item in items
               for idx from 0
               do (let ((i idx)
                        (called nil))
                    (funcall fn item
                             (lambda (val)
                               (unless called
                                 (setq called t)
                                 (aset results i val)
                                 (cl-decf remaining)
                                 (when (zerop remaining)
                                   (funcall done (append results nil)))))))))))

;;;; Directory setup

(defun sprite-mcp-tools--setup-form (directory)
  "Return the form that applies DIRECTORY (expanded) to a blank sprite.
Sets `default-directory' (globally and in non-file buffers) and prepends
DIRECTORY, plus its \"lisp\" subdirectory when present, to `load-path'."
  (let* ((dir (directory-file-name (expand-file-name directory)))
         (lisp (expand-file-name "lisp" dir))
         (paths (if (file-directory-p lisp) (list dir lisp) (list dir))))
    `(progn
       ;; `default-directory' is buffer-local: set the default for new
       ;; buffers and every existing non-file buffer (the buffer current
       ;; during a server eval is typically *scratch*).
       (set 'sprite-mcp-tools-directory ,(file-name-as-directory dir))
       (setq-default default-directory ,(file-name-as-directory dir))
       (dolist (b (buffer-list))
         (with-current-buffer b
           (unless buffer-file-name
             (setq default-directory ,(file-name-as-directory dir)))))
       (let ((new ',paths))
         (setq load-path (append new (seq-remove (lambda (p) (member p new))
                                                 load-path))))
       (list sprite-mcp-tools-directory (car load-path)))))

(defun sprite-mcp-tools--apply-directory-async (full-name directory timeout callback)
  "Apply DIRECTORY setup to FULL-NAME asynchronously.
Calls CALLBACK with nil on success or an error string on failure."
  (sprite-mcp-tools--remote-eval-async
   full-name (sprite-mcp-tools--setup-form directory) timeout
   (lambda (res)
     (if (eq :ok (car res))
         (progn
           (puthash full-name (expand-file-name directory)
                    sprite-mcp-tools--directories)
           (funcall callback nil))
       (funcall callback (cadr res))))))

(defun sprite-mcp-tools--check-directory (directory)
  "Signal `user-error' unless DIRECTORY is a string naming an existing directory."
  (unless (and (stringp directory) (file-directory-p directory))
    (user-error "directory does not exist: %s" directory)))

(defun sprite-mcp-tools--pid-async (full-name callback)
  "Call CALLBACK with FULL-NAME's real Emacs pid or launcher pid fallback."
  (sprite-mcp-tools--remote-eval-async
   full-name '(emacs-pid) 3
   (lambda (res)
     (funcall callback
              (or (and (eq :ok (car res)) (ignore-errors (read (cadr res))))
                  (when-let* ((s (sprite--registry-get full-name)))
                    (sprite-pid s)))))))

;;;; Startup options and test running

(defvar sprite-mcp-tools--options (make-hash-table :test #'equal)
  "Map of sprite full name to the startup options it was last set up with.")

(defvar sprite-mcp-tools-test-timeout 120
  "Default seconds `sprite_run_tests' waits for a run to finish.")

(defun sprite-mcp-tools--list-arg (args key)
  "Return the list of strings under KEY in ARGS (JSON array), or nil.
Signal `user-error' when KEY holds anything but strings."
  (let ((v (plist-get args key)))
    (when v
      (unless (or (vectorp v) (listp v))
        (user-error "%s must be an array of strings" key))
      (let ((l (append v nil)))
        (dolist (e l)
          (unless (and (stringp e) (not (string-empty-p e)))
            (user-error "%s must contain only non-empty strings" key)))
        l))))

(defun sprite-mcp-tools--parse-options (args)
  "Validate and return the startup options plist from ARGS.
Keys: :load_path (existing dirs), :require (features), :load (existing files)."
  (let ((paths (mapcar #'expand-file-name (sprite-mcp-tools--list-arg args :load_path)))
        (files (mapcar #'expand-file-name (sprite-mcp-tools--list-arg args :load)))
        (features (sprite-mcp-tools--list-arg args :require)))
    (dolist (d paths)
      (unless (file-directory-p d) (user-error "load_path entry is not a directory: %s" d)))
    (dolist (f files)
      (unless (file-regular-p f) (user-error "load entry is not a file: %s" f)))
    (list :load_path paths :require features :load files)))

(defun sprite-mcp-tools--options-form (opts)
  "Return the form applying startup options OPTS to a sprite."
  (let ((paths (plist-get opts :load_path))
        (features (mapcar #'intern (plist-get opts :require)))
        (files (plist-get opts :load)))
    `(progn
       (let ((new ',paths))
         (setq load-path (append new (seq-remove (lambda (p) (member p new)) load-path))))
       (dolist (f ',features) (require f))
       (dolist (f ',files) (load f nil t))
       t)))

(defun sprite-mcp-tools--apply-options-async (full-name opts timeout callback)
  "Apply OPTS to FULL-NAME asynchronously.
Calls CALLBACK with nil on success or an error string on failure."
  (if (seq-some #'identity (list (plist-get opts :load_path)
                                 (plist-get opts :require)
                                 (plist-get opts :load)))
      (sprite-mcp-tools--remote-eval-async
       full-name (sprite-mcp-tools--options-form opts) timeout
       (lambda (res)
         (if (eq :ok (car res))
             (progn
               (puthash full-name opts sprite-mcp-tools--options)
               (funcall callback nil))
           (funcall callback (cadr res)))))
    (funcall callback nil)))

(defun sprite-mcp-tools--run-tests-form (load-path-dirs features files selector)
  "Return the form that runs ERT SELECTOR after loading FEATURES and FILES.
LOAD-PATH-DIRS are prepended to `load-path' first.  The form returns
\(:passed N :failed N :skipped N :total N :failing LIST)."
  `(progn
     (require 'ert)
     (let ((new ',load-path-dirs))
       (setq load-path (append new (seq-remove (lambda (p) (member p new)) load-path))))
     (dolist (f ',(mapcar #'intern features)) (require f))
     (dolist (f ',files) (load f nil t))
     (let* ((stats (ert-run-tests ',selector #'ignore))
            (tests (ert--stats-tests stats))
            (results (ert--stats-test-results stats))
            (passed 0) (failed 0) (skipped 0) failing)
       (dotimes (i (length tests))
         (let ((r (aref results i)) (test (aref tests i)))
           (cond
            ((null r))
            ((ert-test-skipped-p r) (cl-incf skipped))
            ((ert-test-result-expected-p test r) (cl-incf passed))
            (t (cl-incf failed)
               (push (list :name (symbol-name (ert-test-name test))
                           :message (truncate-string-to-width
                                     (prin1-to-string
                                      (and (ert-test-result-with-condition-p r)
                                           (ert-test-result-with-condition-condition r)))
                                     400))
                     failing)))))
       (list :passed passed :failed failed :skipped skipped
             :total (length tests) :failing (nreverse failing)))))

(defun sprite-mcp-tools--parse-selector (selector)
  "Return the ERT selector for the string SELECTOR (nil or \"\" means t).
A string starting with an open paren is read as an ERT selector form;
anything else is a test-name regexp."
  (cond
   ((or (null selector) (equal selector "") (equal selector "t")) t)
   ((not (stringp selector)) (user-error "selector must be a string"))
   ((string-prefix-p "(" selector) (car (read-from-string selector)))
   (t selector)))

(defun sprite-mcp-tools--format-test-result (full res)
  "Format remote test evaluation RES for FULL into a structured result plist."
  (if (eq :ok (car res))
      (let ((r (read (cadr res))))
        (append (list :ok t :name full
                      :success (if (zerop (plist-get r :failed)) t :json-false))
                (plist-put (copy-sequence r) :failing
                           (vconcat (plist-get r :failing)))))
    (list :ok nil :name full :error (cadr res))))

(defun sprite-mcp-tools--run-tests-async (args done)
  "Handle `sprite_run_tests' asynchronously with ARGS, passing result to DONE."
  (sprite-mcp-tools--guard-async done
    (let* ((name (sprite-mcp-tools--string-arg args :name))
           (full (sprite-mcp-tools--resolve name))
           (opts (sprite-mcp-tools--parse-options
                  (list :load_path (plist-get args :load_path)
                        :require (plist-get args :main_features)
                        :load (plist-get args :test_files))))
           (selector (sprite-mcp-tools--parse-selector (plist-get args :selector)))
           (timeout (let ((v (plist-get args :timeout)))
                      (if (and (numberp v) (> v 0)) v sprite-mcp-tools-test-timeout)))
           (form (sprite-mcp-tools--run-tests-form
                  (plist-get opts :load_path) (plist-get opts :require)
                  (plist-get opts :load) selector)))
      (sprite-mcp-tools--remote-eval-async
       full form timeout
       (lambda (res)
         (funcall done nil (sprite-mcp-tools--format-test-result full res)))))))

;;;; Non-blocking lifecycle helpers

(defun sprite-mcp-tools--create-async (unique-name timeout callback)
  "Spawn a new sprite daemon with UNIQUE-NAME without blocking.
Polls readiness asynchronously for up to TIMEOUT seconds.  Calls
CALLBACK with (:ok SPRITE-STRUCT) or (:error MESSAGE)."
  (let* ((parent (sprite-instance-name))
         (idx (sprite--next-idx parent))
         (full-name (sprite--format-full-name parent idx unique-name)))
    (cond
     ((sprite--decommissioned-p full-name)
      (funcall callback
               (list :error (format "Sprite %s is decommissioned and cannot be restarted"
                                    full-name))))
     ((sprite--starting-p full-name)
      (funcall callback
               (list :error (format "Sprite %s already has a start in flight" full-name))))
     (t
      (setf (map-elt sprite--start-reservations full-name)
            (list :started (float-time) :deadline (+ (float-time) timeout)))
      (condition-case err
          (progn
            (sprite--ensure-state-dir full-name)
            (let ((s (sprite--spawn full-name)))
              (setf (sprite-spawned-by s) (buffer-name (current-buffer)))
              (sprite--registry-put s)
              (sprite-mcp-tools--wait-ready-async
               full-name timeout
               (lambda (ready)
                 (sprite--cancel-start-reservation full-name)
                 (if ready
                     (progn
                       (sprite--clear-start-failure full-name)
                       (funcall callback (list :ok (or (sprite--registry-get full-name) s))))
                   (let ((msg (format "Sprite %s did not become ready within %ds"
                                      full-name timeout)))
                     (sprite--record-start-failure full-name msg 'timeout)
                     (setf (sprite-running-status s) 'failed)
                     (funcall callback (list :error msg))))))))
        (error
         (sprite--cancel-start-reservation full-name)
         (when-let* ((s (sprite--registry-get full-name)))
           (setf (sprite-running-status s) 'failed))
         (funcall callback (list :error (error-message-string err)))))))))

(defun sprite-mcp-tools--stop-sprite-async (full-name callback)
  "Mark FULL-NAME suspended and send (kill-emacs) without blocking.
Calls CALLBACK once the shutdown request finishes or times out."
  (when-let* ((s (sprite--registry-get full-name)))
    (setf (sprite-suspended s) t
          (sprite-running-status s) 'suspended))
  (sprite--cancel-start-reservation full-name)
  (sprite-mcp-tools--call-async full-name '(kill-emacs) 5
                                (lambda (_val) (funcall callback t))))

(defun sprite-mcp-tools--restart-spawn (full-name)
  "Spawn a fresh daemon for FULL-NAME without calling blocking `sprite-stop'."
  (let ((s (sprite--registry-get full-name)))
    (sprite--ensure-state-dir full-name)
    (sprite--spawn full-name)
    (when s
      (when-let* ((fresh (sprite--registry-get full-name)))
        (setf (sprite-start-time fresh) (current-time))))))

;;;; Tool handlers

(defun sprite-mcp-tools--service-form (service-sym port)
  "Return the form that starts an mcpkit service SERVICE-SYM on PORT."
  `(progn
     (require 'mcpkit)
     (mcpkit-define-service ',service-sym
       :port ,port
       :description ,(format "sprite service %s" service-sym))
     (mcpkit-start-service ',service-sym :on-collision 'error :port ,port)
     (require 'mcpkit-editing)
     (mcpkit-editing-register-tools ',service-sym)
     t))

(defun sprite-mcp-tools--start-service-async (full-name port timeout callback)
  "Start an mcpkit service on PORT inside FULL-NAME asynchronously.
Calls CALLBACK with non-nil on success."
  (sprite-mcp-tools--remote-eval-async
   full-name
   (sprite-mcp-tools--service-form (intern full-name) port)
   timeout
   (lambda (res) (funcall callback (eq :ok (car res))))))

(defun sprite-mcp-tools--expose-async (full-name timeout callback)
  "Start an MCP service in FULL-NAME and register its proxy route.
Calls CALLBACK with the bound port, or nil if the service failed to start."
  (mcpkit-proxy-unregister-route full-name)
  (let ((port (mcpkit-allocate-free-port)))
    (sprite-mcp-tools--start-service-async
     full-name port timeout
     (lambda (ok)
       (if ok
           (progn
             (mcpkit-proxy-register-route full-name port)
             (funcall callback port))
         (funcall callback nil))))))

(defun sprite-mcp-tools--setup-async (full dir opts timeout callback)
  "Apply DIR and OPTS sequentially to FULL without blocking.
Calls CALLBACK with nil on success or an error string on failure."
  (let ((apply-opts
         (lambda ()
           (sprite-mcp-tools--apply-options-async full opts timeout callback))))
    (if dir
        (sprite-mcp-tools--apply-directory-async
         full dir timeout
         (lambda (err)
           (if err (funcall callback err) (funcall apply-opts))))
      (funcall apply-opts))))

(defun sprite-mcp-tools--finish-start-async (s timeout done)
  "Expose S, fetch pid and directory, and pass `sprite_start' result to DONE."
  (let ((full (sprite-name s)))
    (sprite-mcp-tools--expose-async
     full timeout
     (lambda (port)
       (sprite-mcp-tools--pid-async
        full
        (lambda (pid)
          (sprite-mcp-tools--remote-eval-async
           full 'default-directory 3
           (lambda (r)
             (funcall done nil
                      (list :ok t
                            :name full
                            :target_id (and port full)
                            :unique_name (sprite-unique-name s)
                            :pid pid
                            :directory (and (eq :ok (car r))
                                            (ignore-errors (read (cadr r))))))))))))))

(defun sprite-mcp-tools--start-async (args done)
  "Handle `sprite_start' asynchronously with ARGS, passing result to DONE."
  (sprite-mcp-tools--guard-async done
    (let* ((name (sprite-mcp-tools--string-arg args :name))
           (dir (plist-get args :directory))
           (timeout (sprite-mcp-tools--timeout args))
           opts)
      (when (or (string-match-p "\\." name) (string-match-p "[[:space:]/]" name))
        (user-error "name must be a short name without dots, spaces or slashes: %s" name))
      (when dir (sprite-mcp-tools--check-directory dir))
      (setq opts (sprite-mcp-tools--parse-options args))
      (when (member name (sprite-protected-names))
        (user-error "Refusing to use the name of the current instance or its parent: %s"
                    name))
      (sprite-mcp-tools--create-async
       name timeout
       (lambda (created)
         (if (eq :error (car created))
             (funcall done nil (sprite-mcp-tools--error "%s" (cadr created)))
           (let* ((s (cadr created))
                  (full (sprite-name s)))
             (sprite-mcp-tools--setup-async
              full dir opts timeout
              (lambda (dir-err)
                (if dir-err
                    (funcall done nil
                             (list :ok nil :name full
                                   :error (format "Sprite started but setup failed: %s"
                                                  dir-err)))
                  (sprite-mcp-tools--finish-start-async s timeout done)))))))))))

(defun sprite-mcp-tools--eval-async (args done)
  "Handle `sprite_eval' asynchronously with ARGS, passing result to DONE."
  (sprite-mcp-tools--guard-async done
    (let* ((name (sprite-mcp-tools--string-arg args :name))
           (expr (sprite-mcp-tools--string-arg args :expression))
           (timeout (sprite-mcp-tools--timeout args))
           (full (sprite-mcp-tools--resolve name))
           (form (condition-case err
                     (read (concat "(progn " expr "\n)"))
                   (error (user-error "Cannot read expression: %s"
                                      (error-message-string err))))))
      (sprite-mcp-tools--remote-eval-async
       full form timeout
       (lambda (res)
         (funcall done nil
                  (if (eq :ok (car res))
                      (list :ok t :name full :result (cadr res))
                    (list :ok nil :name full :error (cadr res)))))))))

(defun sprite-mcp-tools--restart-after-stop-async (full dir timeout done)
  "Spawn FULL, wait for readiness, apply setup, expose, and call DONE."
  (condition-case err
      (progn
        (sprite-mcp-tools--restart-spawn full)
        (sprite-mcp-tools--wait-ready-async
         full timeout
         (lambda (ready)
           (if (not ready)
               (funcall done nil
                        (sprite-mcp-tools--error
                         "Sprite %s did not answer within %ss after restart"
                         full timeout))
             (sprite-mcp-tools--setup-async
              full dir (gethash full sprite-mcp-tools--options) timeout
              (lambda (dir-err)
                (if dir-err
                    (funcall done nil
                             (list :ok nil :name full
                                   :error (format "Sprite restarted but setup failed: %s"
                                                  dir-err)))
                  (sprite-mcp-tools--expose-async
                   full timeout
                   (lambda (port)
                     (sprite-mcp-tools--pid-async
                      full
                      (lambda (pid)
                        (funcall done nil
                                 (list :ok t
                                       :name full
                                       :target_id (and port full)
                                       :pid pid
                                       :directory (and dir
                                                       (file-name-as-directory
                                                        (expand-file-name dir))))))))))))))))
    (error
     (funcall done nil (sprite-mcp-tools--error "%s" (error-message-string err))))))

(defun sprite-mcp-tools--restart-async (args done)
  "Handle `sprite_restart' asynchronously with ARGS, passing result to DONE."
  (sprite-mcp-tools--guard-async done
    (let* ((name (sprite-mcp-tools--string-arg args :name))
           (timeout (sprite-mcp-tools--timeout args))
           (full (sprite-mcp-tools--resolve name))
           (dir (or (plist-get args :directory)
                    (gethash full sprite-mcp-tools--directories))))
      (when dir (sprite-mcp-tools--check-directory dir))
      (when (sprite--decommissioned-p full)
        (user-error "Sprite %s is decommissioned; run sprite_cleanup_stale" full))
      (sprite-mcp-tools--running-p-async
       full
       (lambda (alive)
         (if (not alive)
             (sprite-mcp-tools--restart-after-stop-async full dir timeout done)
           (sprite-mcp-tools--stop-sprite-async
            full
            (lambda (_ok)
              (sprite-mcp-tools--wait-stopped-async
               full 10
               (lambda (stopped)
                 (if stopped
                     (sprite-mcp-tools--restart-after-stop-async full dir timeout done)
                   (funcall done nil
                            (sprite-mcp-tools--error
                             "Sprite %s did not stop within 10s" full)))))))))))))

(defun sprite-mcp-tools--stop-async (args done)
  "Handle `sprite_stop' asynchronously with ARGS.  Never decommissions."
  (sprite-mcp-tools--guard-async done
    (let* ((name (sprite-mcp-tools--string-arg args :name))
           (full (sprite-mcp-tools--resolve name))
           (confirm-stopped
            (lambda ()
              (sprite-mcp-tools--wait-stopped-async
               full 10
               (lambda (stopped)
                 (if stopped
                     (progn
                       (remhash full sprite-mcp-tools--directories)
                       (remhash full sprite-mcp-tools--options)
                       (funcall done nil (list :ok t :name full :running nil)))
                   (funcall done nil
                            (list :ok nil :name full :running t
                                  :error (format "Sprite %s is still running after 10s"
                                                 full)))))))))
      (mcpkit-proxy-unregister-route full)
      (sprite-mcp-tools--running-p-async
       full
       (lambda (alive)
         (if alive
             (sprite-mcp-tools--stop-sprite-async
              full (lambda (_ok) (funcall confirm-stopped)))
           (funcall confirm-stopped)))))))

(defun sprite-mcp-tools--list-entry-async (s callback)
  "Query running sprite struct S asynchronously and pass plist to CALLBACK."
  (let ((full (sprite-name s)))
    (sprite-mcp-tools--remote-eval-async
     full '(list (emacs-pid) default-directory
                 (float-time (time-since before-init-time)))
     3
     (lambda (info)
       (let ((vals (and (eq :ok (car info)) (ignore-errors (read (cadr info))))))
         (funcall callback
                  (list :name full
                        :unique_name (sprite-unique-name s)
                        :pid (or (nth 0 vals) (sprite-pid s))
                        :uptime_seconds
                        (cond ((nth 2 vals) (round (nth 2 vals)))
                              ((sprite-start-time s)
                               (round (float-time (time-since (sprite-start-time s)))))
                              (t nil))
                        :directory (nth 1 vals))))))))

(defun sprite-mcp-tools--list-async (_args done)
  "Handle `sprite_list' asynchronously, passing result to DONE."
  (sprite-mcp-tools--guard-async done
    (sprite--discover-and-sync-registry)
    (let* ((protected (sprite-protected-names))
           (candidates (seq-remove (lambda (s) (member (sprite-name s) protected))
                                   (sprite-resolve-list))))
      (sprite-mcp-tools--fan-out
       candidates
       (lambda (s cb)
         (sprite-mcp-tools--running-p-async
          (sprite-name s)
          (lambda (alive) (funcall cb (and alive s)))))
       (lambda (checked)
         (let ((running (delq nil checked)))
           (sprite-mcp-tools--fan-out
            running
            (lambda (s cb)
              (condition-case err
                  (sprite-mcp-tools--list-entry-async s cb)
                (error (funcall cb (list :name (sprite-name s)
                                         :unique_name (sprite-unique-name s)
                                         :error (error-message-string err))))))
            (lambda (entries)
              (funcall done nil
                       (list :ok t
                             :count (length entries)
                             :sprites (vconcat entries)))))))))))

(defun sprite-mcp-tools--cleanup-stale-async (args done)
  "Handle `sprite_cleanup_stale' asynchronously with ARGS.
Dry-run unless :dry_run is explicitly false.  Invokes DONE with result."
  (sprite-mcp-tools--guard-async done
    (let ((dry-run (or (not (plist-member args :dry_run))
                       (not (memq (plist-get args :dry_run) '(nil :json-false))))))
      (sprite-cleanup-stale-async
       dry-run
       (lambda (res)
         (condition-case err
             (let ((found (plist-get res :found))
                   (removed (plist-get res :removed))
                   (stale-files (plist-get res :stale-server-files)))
               (unless dry-run
                 (dolist (entry removed)
                   (let ((full (plist-get entry :name)))
                     (mcpkit-proxy-unregister-route full)
                     (remhash full sprite-mcp-tools--directories))))
               (funcall done nil
                        (list :ok t
                              :dry_run (if dry-run t :json-false)
                              :stale_server_files (vconcat stale-files)
                              :server_file_errors (vconcat (plist-get res :server-file-errors))
                              :found (vconcat found)
                              :removed (vconcat removed))))
           (error (funcall done nil
                           (sprite-mcp-tools--error "%s" (error-message-string err))))))))))

;;;; Service and tool registration

(defvar sprite-mcp-tools-service
  (or (mcpkit-get-service 'sprite)
      (mcpkit-define-service 'sprite
        :description "Ephemeral sprite Emacs daemons for isolated testing"))
  "The sprite `mcpkit-service' instance.")

(mcpkit-register-autostart 'sprite :on-collision 'namespace)

(mcpkit-register-tool 'sprite_start 'sprite
  :description "Start an ephemeral, isolated Emacs daemon (a sprite) for per-git-worktree ERT or byte-compile checks.  Use this instead of evaluating in the user's main daemon, which is NOT isolated.  If `directory' is given, the sprite's default-directory is set to it and it (plus <directory>/lisp when present) is prepended to load-path.  Optional `load_path', `require' and `load' arrays prepare the sprite non-interactively (they are re-applied on sprite_restart).  Returns the full name (use it, or the short name, with the other sprite_* tools), pid, directory and proxy target_id.  Stop it with sprite_stop when done."
  :async t
  :input-schema '(:type "object"
                  :properties (:name (:type "string" :description "Short unique name for the sprite (no dots), e.g. wt-foo")
                               :directory (:type "string" :description "Optional worktree directory to set as default-directory and add to load-path")
                               :load_path (:type "array" :items (:type "string") :description "Optional extra existing directories to prepend to load-path (e.g. a ~/src/<pkg> checkout)")
                               :require (:type "array" :items (:type "string") :description "Optional features to require after setup, in order")
                               :load (:type "array" :items (:type "string") :description "Optional existing files to load after the features, in order")
                               :timeout (:type "number" :description "Seconds to wait for the daemon to become ready (default 30)"))
                  :required ["name"])
  (sprite-mcp-tools--start-async args done))

(mcpkit-register-tool 'sprite_run_tests 'sprite
  :description "Run ERT tests inside a sprite started with sprite_start and return a structured summary: success, passed/failed/skipped/total counts and the failing tests (name and truncated condition).  `main_features' are required and `test_files' loaded first; `load_path' dirs are prepended.  `selector' is a test-name regexp, or an ERT selector form starting with an open paren, e.g. \"(tag foo)\"; default runs all tests loaded.  Run it in a fresh or restarted sprite so earlier tests do not pollute the run.  Refuses the current Emacs instance and its parent."
  :async t
  :input-schema '(:type "object"
                  :properties (:name (:type "string" :description "Full or short sprite name")
                               :main_features (:type "array" :items (:type "string") :description "Features to require (the code under test)")
                               :test_files (:type "array" :items (:type "string") :description "Existing ERT test files to load")
                               :load_path (:type "array" :items (:type "string") :description "Extra directories to prepend to load-path")
                               :selector (:type "string" :description "Regexp or ERT selector form (default: all)")
                               :timeout (:type "number" :description "Seconds to wait for the run (default 120)"))
                  :required ["name"])
  (sprite-mcp-tools--run-tests-async args done))

(mcpkit-register-tool 'sprite_eval 'sprite
  :description "Evaluate Emacs Lisp (one or more forms; the last value is returned, printed) inside a sprite started with sprite_start, e.g. to run ERT tests or byte-compile files in isolation.  `name' may be the full name or the short name.  Returns the printed result or the error text; a nil result is distinguishable from a failure.  Evaluating in the user's main daemon instead is NOT isolated.  Refuses the current Emacs instance and its parent."
  :async t
  :input-schema '(:type "object"
                  :properties (:name (:type "string" :description "Full sprite name (e.g. work.6.wt-foo) or its short unique name")
                               :expression (:type "string" :description "Emacs Lisp to evaluate; may contain several forms")
                               :timeout (:type "number" :description "Seconds to wait for the result (default 30)"))
                  :required ["name" "expression"])
  (sprite-mcp-tools--eval-async args done))

(mcpkit-register-tool 'sprite_restart 'sprite
  :description "Restart a sprite under the same name, for a clean Emacs state (a restarted daemon is blank).  The directory/load-path setup is re-applied from `directory', or from the directory the sprite was last started/restarted with."
  :async t
  :input-schema '(:type "object"
                  :properties (:name (:type "string" :description "Full or short sprite name")
                               :directory (:type "string" :description "Optional directory to re-apply (defaults to the one used at start)")
                               :timeout (:type "number" :description "Seconds to wait for readiness (default 30)"))
                  :required ["name"])
  (sprite-mcp-tools--restart-async args done))

(mcpkit-register-tool 'sprite_stop 'sprite
  :description "Stop a sprite (kill its Emacs daemon) and confirm it is no longer running.  This never decommissions: decommissioning leaves a permanent marker that later breaks reuse of the same sprite index.  Use this for ephemeral teardown.  Refuses the current Emacs instance and its parent."
  :async t
  :input-schema '(:type "object"
                  :properties (:name (:type "string" :description "Full or short sprite name"))
                  :required ["name"])
  (sprite-mcp-tools--stop-async args done))

(mcpkit-register-tool 'sprite_list 'sprite
  :description "List running sprites with full name, unique name, pid, uptime in seconds and default-directory (directory/uptime come from querying each sprite and may be null if it does not answer)."
  :async t
  :input-schema '(:type "object" :properties ())
  (sprite-mcp-tools--list-async args done))

(mcpkit-register-tool 'sprite_cleanup_stale 'sprite
  :description "Find, and optionally delete, stale sprite state directories: ones for sprites that are not running and contain nothing, or only a DECOMMISSIONED marker (which otherwise makes a reused sprite index fail to start).  Dry run by default; set dry_run to false to delete.  Never touches a running sprite."
  :async t
  :input-schema '(:type "object"
                  :properties (:dry_run (:type "boolean" :description "Report only (default true); false deletes"))
                  :required [])
  (sprite-mcp-tools--cleanup-stale-async args done))

;;;###autoload
(defun sprite-mcp-tools-provider ()
  "Register and return the sprite MCP service name."
  (unless (mcpkit-get-service 'sprite)
    (mcpkit-register-service sprite-mcp-tools-service))
  '(sprite))

;;;###autoload (add-hook 'mcpkit-provider-functions #'sprite-mcp-tools-provider)

(provide 'sprite-mcp-tools)
;;; sprite-mcp-tools.el ends here
