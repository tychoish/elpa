;;; builder-mcp.el --- Model Context Protocol service for builder -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, compilation, convenience

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Exposes builder task discovery, compilation execution, output buffer
;; retrieval, and asynchronous process awaiting over Model Context Protocol (MCP)
;; using `mcpkit', plus Elisp package tools: `elisp_preflight',
;; `builder_run_tests', `builder_package_build', `builder_package_unused',
;; `elisp_package_spinout', `elisp_ci_setup', `doc_generate_api' and
;; `doc_validate'.  When ELPAish is installed, `builder-elpaish' adds its
;; `elpaish_*' tools on a separate `elpaish' service.
;;
;; Tools are registered at top-level on the `'builder' service upon loading.
;; Services merge into the centralized `mcpkit' HTTP server (default port 8765)
;; via `mcpkit-start-service' or `mcpkit-register-autostart' with `:on-collision 'namespace'.

;;; Code:

(require 'compile)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'url)
(require 'mcpkit)
(require 'builder-core)
(require 'builder-isolate-elisp)

(defvar builder-elisp-check-use-cache)
(declare-function builder-elisp-check-package "builder-elisp-check")
(declare-function builder-elisp-check--ci-fail-on-warning-p "builder-elisp-check")
(declare-function builder-scaffold-package "builder-scaffold")
(declare-function builder-scaffold-ci "builder-scaffold")
(declare-function builder-docs-validate "builder-docs")
(declare-function builder-docs-generate-api "builder-docs")
(declare-function mcpkit-on-cancel "mcpkit-tasks" (fn))
(declare-function mcpkit-proxy--route-port "mcpkit-proxy" (target-id))
(declare-function mcpkit-proxy-list-routes "mcpkit-proxy" ())

(defcustom builder-mcp-proxy-timeout 120
  "Timeout in seconds for proxied `elisp_validate' HTTP requests."
  :type 'number
  :group 'builder-mcp)

(defun builder-mcp--on-cancel (fn)
  "Register FN with `mcpkit-on-cancel' when task cancellation is available."
  (when (fboundp 'mcpkit-on-cancel)
    (mcpkit-on-cancel fn)))

(defun builder-mcp--run-batch-async (form done &optional transform)
  "Evaluate FORM in a fast async batch subprocess and invoke DONE.
When TRANSFORM is non-nil, apply it to the raw result before calling DONE
with (FAILURE VALUE).  DONE is called at most once, outside any error
handler.  Task cancellation cancels the child and suppresses DONE."
  (let ((cancelled nil)
        (handle nil))
    (builder-mcp--on-cancel
     (lambda ()
       (setq cancelled t)
       (when handle
         (builder-isolate-elisp--cancel-handle handle))))
    (unless cancelled
      (setq handle
            (builder-emacs-conf--fast-batch-eval-async
             form
             (lambda (result)
               (unless cancelled
                 (let (failure value)
                   (condition-case err
                       (cond
                        ((and (listp result)
                              (eq (plist-get result :mcp-error) t))
                         (setq failure (plist-get result :error)))
                        (transform (setq value (funcall transform result)))
                        (t (setq value result)))
                     (error (setq failure (error-message-string err))))
                   (funcall done failure value)))))))
    handle))

(defun builder-mcp--compile-result (result file start-time)
  "Build the `builder_byte_compile' payload for RESULT of compiling FILE.
RESULT is either a transport error plist (:status \"error\" :error MSG)
or a (SUCCESS . LOG) cons.  START-TIME is the `float-time' at start."
  (let* ((transport-error (and (eq (car-safe result) :status)
                               (plist-get result :error)))
         (ok (eq (car-safe result) t))
         (log (or transport-error (cdr-safe result) "")))
    (builder-emacs-conf--report-log "*Compile-Log*" log)
    (list :file file
          :status (if ok "ok" "error")
          :success (if ok t :json-false)
          :duration_ms (* 1000.0 (- (float-time) start-time))
          :log log)))

(defgroup builder-mcp nil
  "Model Context Protocol service for builder."
  :group 'builder
  :prefix "builder-mcp-")

(defvar builder-mcp-service
  (or (mcpkit-get-service 'builder)
      (mcpkit-define-service 'builder
        :description "Compilation and Task Runner Service"))
  "The builder `mcpkit-service' instance.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tool 1: discover_tasks

(mcpkit-register-tool 'discover_tasks 'builder
  :description "Discover available build, test, and lint tasks for a project directory."
  :input-schema '(:type "object"
                  :properties (:directory (:type "string" :description "Project root directory (defaults to current)")
                               :command (:type "string" :description "Optional command filter or rerun command"))
                  :required [])
  :blocking t
  (let* ((dir (or (plist-get args :directory) default-directory))
         (cmd (plist-get args :command))
         (table (builder--get-candidates dir cmd)))
    (when (hash-table-p table)
      (thread-last (map-values table)
                   (seq-map
                    (lambda (cand)
                      (list :id (when-let* ((id (builder-candidate-id cand)))
                                  (symbol-name id))
                            :action (when-let* ((act (builder-candidate-action cand)))
                                      (symbol-name act))
                            :name (builder-candidate-name cand)
                            :command (or (builder-candidate-command cand)
                                         (builder-candidate-name cand))
                            :directory (or (builder-candidate-directory cand) dir)
                            :priority (builder-candidate-priority cand)
                            :annotation (or (builder-candidate-annotation cand) ""))))
                   (seq-sort-by (lambda (t-item) (plist-get t-item :priority)) #'<)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tool 2: run_task

(mcpkit-register-tool 'run_task 'builder
  :description "Execute a build or test command in an Emacs compilation buffer."
  :input-schema '(:type "object"
                  :properties (:target (:type "string" :description "Candidate symbol ID, semantic action (e.g. 'rust-test-workspace, 'test, 'build), or command name")
                               :id (:type "string" :description "Alias for target")
                               :command (:type "string" :description "Raw shell command to run directly")
                               :directory (:type "string" :description "Working directory (defaults to current)")
                               :buffer_name (:type "string" :description "Custom compilation buffer name"))
                  :required [])
  (let* ((target-str (or (plist-get args :target)
                         (plist-get args :id)))
         (cmd (plist-get args :command))
         (dir (or (plist-get args :directory) default-directory))
         (custom-buf (plist-get args :buffer_name)))
    (if target-str
        (let* ((target-sym (intern target-str))
               (buf (builder-select target-sym :force t :directory dir :buffer-name custom-buf)))
          (list :buffer_name (buffer-name buf)
                :target target-str
                :directory dir
                :status "started"))
      (if (null cmd)
          (error "Either target/id or command must be provided to run_task")
        (let* ((target-name (or custom-buf
                                (format "*compilation*<%s>" (file-name-nondirectory (directory-file-name dir))))))
          (let ((compilation-buffer-name-function (lambda (_mode) target-name))
                (default-directory dir))
            (let ((buf (compilation-start cmd)))
              (list :buffer_name (buffer-name buf)
                    :command cmd
                    :directory dir
                    :status "started"))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tool 3: read_buffer

(mcpkit-register-tool 'read_buffer 'builder
  :description "Read output lines, status, and line count of a compilation buffer."
  :input-schema '(:type "object"
                  :properties (:buffer_name (:type "string" :description "Compilation buffer name")
                               :tail_lines (:type "integer" :description "Number of tail lines to return (default 100, 0 for all)"))
                  :required ["buffer_name"])
  (let* ((buf-name (plist-get args :buffer_name))
         (tail (or (plist-get args :tail_lines) 100))
         (buf (get-buffer buf-name)))
    (if (null buf)
        (list :buffer_name buf-name :exists nil :error "Buffer not found")
      (with-current-buffer buf
        (let* ((proc (get-buffer-process buf))
               (live (and proc (process-live-p proc)))
               (status (cond
                        (live "running")
                        ((and proc (zerop (process-exit-status proc))) "finished")
                        (proc "failed")
                        (t "finished")))
               (total-lines (count-lines (point-min) (point-max)))
               (content
                (if (zerop tail)
                    (buffer-substring-no-properties (point-min) (point-max))
                  (save-excursion
                    (goto-char (point-max))
                    (forward-line (- tail))
                    (buffer-substring-no-properties (point) (point-max))))))
          (list :buffer_name buf-name
                :exists t
                :status status
                :exit_status (when (and proc (not live)) (process-exit-status proc))
                :total_lines total-lines
                :output content))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tool 4: await_build

(defun builder-mcp--await-result (buf-name proc start-time)
  "Return completion payload for PROC in BUF-NAME started at START-TIME."
  (let ((exit (process-exit-status proc)))
    (list :buffer_name buf-name
          :status (if (zerop exit) "finished" "failed")
          :exit_status exit
          :elapsed_seconds (- (float-time) start-time))))

(mcpkit-register-tool 'await_build 'builder
  :description "Wait for a compilation buffer process to exit with a timeout."
  :input-schema '(:type "object"
                  :properties (:buffer_name (:type "string" :description "Compilation buffer name")
                               :timeout_seconds (:type "number" :description "Timeout in seconds (default 30)"))
                  :required ["buffer_name"])
  :async t
  (let* ((buf-name (plist-get args :buffer_name))
         (timeout (or (plist-get args :timeout_seconds) 30))
         (buf (get-buffer buf-name)))
    (cond
     ((null buf)
      (funcall done nil
               (list :buffer_name buf-name :status "not_found" :error "Buffer not found")))
     ((null (get-buffer-process buf))
      (funcall done nil
               (list :buffer_name buf-name :status "finished" :message "No active process in buffer")))
     (t
      (let* ((proc (get-buffer-process buf))
             (start-time (float-time)))
        (if (not (process-live-p proc))
            (funcall done nil (builder-mcp--await-result buf-name proc start-time))
          (let* ((finished nil)
                 (timer nil)
                 (watcher nil)
                 (cleanup
                  (lambda ()
                    (when timer
                      (cancel-timer timer)
                      (setq timer nil))
                    (when (and watcher (processp proc))
                      (ignore-errors (remove-function (process-sentinel proc) watcher))
                      (setq watcher nil))))
                 (finish
                  (lambda (payload)
                    (unless finished
                      (setq finished t)
                      (funcall cleanup)
                      (funcall done nil payload)))))
            (setq watcher
                  (lambda (p _event)
                    (when (and (eq p proc) (not (process-live-p proc)))
                      (funcall finish (builder-mcp--await-result buf-name proc start-time)))))
            (add-function :after (process-sentinel proc) watcher)
            (setq timer
                  (run-with-timer
                   timeout nil
                   (lambda ()
                     (if (process-live-p proc)
                         (funcall finish
                                  (list :buffer_name buf-name
                                        :status "timeout"
                                        :message (format "Timed out after %s seconds" timeout)))
                       (funcall finish (builder-mcp--await-result buf-name proc start-time))))))
            (builder-mcp--on-cancel
             (lambda ()
               (unless finished
                 (setq finished t)
                 (funcall cleanup))))
            (unless (process-live-p proc)
              (funcall finish (builder-mcp--await-result buf-name proc start-time))))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tool 5: list_buffers

(mcpkit-register-tool 'list_buffers 'builder
  :description "List all active or recent compilation buffers."
  :input-schema '(:type "object" :properties () :required [])
  (ignore args)
  (let (buffers)
    (seq-do (lambda (buf)
              (when (and (buffer-live-p buf)
                         (with-current-buffer buf (derived-mode-p 'compilation-mode)))
                (let* ((proc (get-buffer-process buf))
                       (live (and proc (process-live-p proc))))
                  (push (list :buffer_name (buffer-name buf)
                              :status (cond (live "running")
                                            ((and proc (zerop (process-exit-status proc))) "finished")
                                            (proc "failed")
                                            (t "idle"))
                              :lines (with-current-buffer buf (count-lines (point-min) (point-max))))
                        buffers))))
            (buffer-list))
    (nreverse buffers)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tool 6: builder_byte_compile (alias: byte_compile)

(mcpkit-register-tool 'builder_byte_compile 'builder
  :description "Byte-compile an Elisp file in an isolated subprocess and delete the artifact (.elc)."
  :input-schema '(:type "object"
                  :properties (:file (:type "string" :description "Path to Elisp file (relative to Emacs dir or absolute)"))
                  :required ["file"])
  :async t
  (let* ((file (plist-get args :file))
         (expanded (expand-file-name file user-emacs-directory))
         (start-time (float-time)))
    (builder-mcp--run-batch-async
     `(builder-emacs-conf--do-byte-compile-check ,expanded)
     done
     (lambda (result)
       (builder-mcp--compile-result result file start-time)))))

(when (fboundp (quote mcpkit-register-tool-alias))
  (mcpkit-register-tool-alias "byte_compile" "builder_byte_compile"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tool 7: builder_check_parens (alias: check_parens)

(mcpkit-register-tool 'builder_check_parens 'builder
  :description "Check parenthesis balance in an Elisp file or buffer using check-parens. Files are checked in a scratch buffer, not visited."
  :input-schema '(:type "object"
                  :properties (:file (:type "string" :description "Path to Elisp file")
                               :buffer_name (:type "string" :description "Buffer name to check"))
                  :required [])
  (let* ((file (plist-get args :file))
         (buf-name (plist-get args :buffer_name))
         (live (and buf-name (get-buffer buf-name))))
    (unless (or live (and file (file-readable-p file)))
      (user-error "Must specify an existing file or buffer_name"))
    (let ((check (lambda ()
                   (condition-case err
                       (save-excursion
                         (save-restriction
                           (widen)
                           (goto-char (point-min))
                           (check-parens)
                           (list :status "ok" :balanced t :file file
                                 :buffer_name (and live (buffer-name live)))))
                     (error
                      (list :status "error"
                            :balanced :json-false
                            :file file
                            :buffer_name (and live (buffer-name live))
                            :line (line-number-at-pos)
                            :column (current-column)
                            :error (error-message-string err)))))))
      (if live
          (with-current-buffer live (funcall check))
        (with-temp-buffer
          (insert-file-contents file)
          (delay-mode-hooks (emacs-lisp-mode))
          (funcall check))))))

(when (fboundp (quote mcpkit-register-tool-alias))
  (mcpkit-register-tool-alias "check_parens" "builder_check_parens"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tool 8: builder_run_tests / run_tests

(mcpkit-register-tool 'builder_run_tests 'builder
  :description "Run package ERT tests in an isolated subprocess. `root' (or `directory') defaults to the daemon's default-directory. `selector' is a test-name regexp; `prefix' and `glob' narrow it further. Returns structured counts and failing tests."
  :input-schema '(:type "object"
                  :properties (:root (:type "string" :description "Package directory to test in an isolated subprocess")
                               :directory (:type "string" :description "Alias for root")
                               :selector (:type "string" :description "Test-name regexp")
                               :prefix (:type "string" :description "Only tests whose name starts with this")
                               :glob (:type "string" :description "Only tests whose name matches this wildcard"))
                  :required [])
  :async t
  :task-support 'optional
  (let* ((root (or (plist-get args :root) (plist-get args :directory)))
         (dir (if (and root (not (string-empty-p root))) root default-directory))
         (cancelled nil)
         (proc nil))
    (builder-mcp--on-cancel
     (lambda ()
       (setq cancelled t)
       (when proc
         (builder-isolate-elisp--cancel-handle proc))))
    (unless cancelled
      (setq proc
            (builder-emacs-conf-package-test-report-async
             (lambda (report)
               (unless cancelled
                 (funcall done nil
                          (append (list :success (if (equal (plist-get report :status) "ok")
                                                     t :json-false))
                                  report))))
             dir
             :selector (plist-get args :selector)
             :prefix (plist-get args :prefix)
             :glob (plist-get args :glob))))))

(when (fboundp (quote mcpkit-register-tool-alias))
  (mcpkit-register-tool-alias "run_tests" "builder_run_tests"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tool 9: builder_load_file / load_file

(mcpkit-register-tool 'builder_load_file 'builder
  :description "Safely load an Elisp file into the live Emacs instance, catching any errors."
  :input-schema '(:type "object"
                  :properties (:file (:type "string" :description "Path to Elisp file to load"))
                  :required ["file"])
  :blocking t
  (let* ((file (plist-get args :file)))
    (unless (and file (file-exists-p file))
      (user-error "File does not exist: %s" file))
    (condition-case err
        (progn
          (load-file file)
          (list :file file :status "ok" :loaded t))
      (error
       (list :file file :status "error" :loaded :json-false :error (error-message-string err))))))

(when (fboundp (quote mcpkit-register-tool-alias))
  (mcpkit-register-tool-alias "load_file" "builder_load_file"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Elisp package tools: preflight, build, scaffold, docs

(defun builder-mcp--list (value)
  "Return JSON array VALUE (vector or list) as a list, or nil."
  (cond ((vectorp value) (append value nil))
        ((listp value) value)))

(defun builder-mcp--flag (args key default)
  "Return the boolean ARGS value for KEY, or DEFAULT when absent.
Handles both `:json-false' and JSON `false' decoded as `nil'."
  (if (not (plist-member args key))
      default
    (let ((value (plist-get args key)))
      (and value (not (eq value :json-false)) t))))

(defun builder-mcp--directory (args)
  "Return the :directory in ARGS, or `default-directory'."
  (let ((dir (plist-get args :directory)))
    (if (and (stringp dir) (not (string-empty-p dir))) dir default-directory)))

(defun builder-mcp--required-directory (args)
  "Return the required :directory in ARGS."
  (let ((dir (plist-get args :directory)))
    (unless (and (stringp dir) (not (string-empty-p dir)))
      (user-error "Directory is required"))
    dir))

(defun builder-mcp--resolve-min-severity (args summary)
  "Return validated `min_severity' from ARGS, defaulting from SUMMARY."
  (let ((raw (plist-get args :min_severity)))
    (cond
     ((and (stringp raw) (not (string-empty-p raw))) raw)
     (summary "warning")
     (t "info"))))

(defun builder-mcp--check-options (args default-summary)
  "Parse and validate compact output options from ARGS.
DEFAULT-SUMMARY sets the default for `:summary' when omitted."
  (let* ((summary (builder-mcp--flag args :summary default-summary))
         (min-sev (builder-mcp--resolve-min-severity args summary))
         (max-samples (plist-get args :max_samples))
         (max-findings (plist-get args :max_findings)))
    (unless (member min-sev '("error" "warning" "info"))
      (user-error "Invalid min_severity %S (expected error, warning, or info)"
                  min-sev))
    (unless (or (null max-samples) (and (integerp max-samples) (>= max-samples 0)))
      (user-error "max_samples must be a non-negative integer: %S" max-samples))
    (unless (or (null max-findings) (and (integerp max-findings) (>= max-findings 0)))
      (user-error "max_findings must be a non-negative integer: %S" max-findings))
    (list :summary summary
          :min-severity min-sev
          :max-samples max-samples
          :max-findings max-findings)))

(defun builder-mcp--strip-plist-key (plist key)
  "Return a shallow copy of PLIST without KEY and its value."
  (let ((out nil)
        (cur plist))
    (while cur
      (unless (eq (car cur) key)
        (setq out (cons (cadr cur) (cons (car cur) out))))
      (setq cur (cddr cur)))
    (nreverse out)))

(defun builder-mcp--lookup-route-port (target-id)
  "Return the localhost TCP port registered for TARGET-ID, or signal."
  (let ((has-port-fn (fboundp 'mcpkit-proxy--route-port))
        (has-list-fn (fboundp 'mcpkit-proxy-list-routes)))
    (unless (or has-port-fn has-list-fn)
      (error "mcpkit-proxy route lookup is unavailable"))
    (let ((port (or (and has-port-fn (mcpkit-proxy--route-port target-id))
                    (when has-list-fn
                      (when-let* ((entry (seq-find
                                          (lambda (route)
                                            (equal (plist-get route :target_id)
                                                   target-id))
                                          (mcpkit-proxy-list-routes))))
                        (plist-get entry :port))))))
      (unless (and (integerp port) (> port 0))
        (error "Unknown target_id: %s" target-id))
      port)))

(defun builder-mcp--decode-tool-text (text)
  "Decode MCP tool text payload TEXT as JSON, Lisp plist, or raw string."
  (let ((trimmed (string-trim (or text ""))))
    (cond
     ((or (string-prefix-p "{" trimmed)
          (string-prefix-p "[" trimmed))
      (condition-case nil
          (json-parse-string trimmed
                             :object-type 'plist
                             :false-object :json-false
                             :null-object nil)
        (error text)))
     ((string-prefix-p "(" trimmed)
      (condition-case nil
          (let ((parsed (read-from-string trimmed)))
            (if (and (listp (car parsed))
                     (= (cdr parsed) (length trimmed)))
                (car parsed)
              text))
        (error text)))
     (t text))))

(defun builder-mcp--extract-content-text (content)
  "Return the first text string in MCP CONTENT vector or list, or nil."
  (when-let* ((items (builder-mcp--list content))
              (block (seq-find (lambda (item)
                                 (and (listp item) (stringp (plist-get item :text))))
                               items)))
    (plist-get block :text)))

(defun builder-mcp--decode-rpc-result (result target-id port)
  "Convert JSON-RPC RESULT plist from TARGET-ID:PORT into (ERR . VALUE)."
  (cond
   ((null result)
    (cons (format "Malformed JSON-RPC response from target %s (port %d): missing result"
                  target-id port)
          nil))
   ((eq (plist-get result :isError) t)
    (cons (or (builder-mcp--extract-content-text (plist-get result :content))
              (format "Remote elisp_validate failed on target %s (port %d)"
                      target-id port))
          nil))
   ((plist-member result :structuredContent)
    (cons nil (plist-get result :structuredContent)))
   ((plist-member result :content)
    (if-let* ((text (builder-mcp--extract-content-text (plist-get result :content))))
        (cons nil (builder-mcp--decode-tool-text text))
      (cons nil result)))
   (t (cons nil result))))

(defun builder-mcp--decode-proxy-response (status buf target-id port)
  "Decode `url-retrieve' STATUS and BUF from TARGET-ID:PORT as (ERR . VALUE)."
  (if (not (buffer-live-p buf))
      (cons (format "No HTTP response buffer from target %s (port %d)"
                    target-id port)
            nil)
    (with-current-buffer buf
      (goto-char (point-min))
      (let* ((http-code (when (looking-at "HTTP/[0-9.]+[[:space:]]+\\([0-9]+\\)")
                          (string-to-number (match-string 1))))
             (sep (re-search-forward "\r?\n\r?\n" nil t))
             (body (if sep
                       (string-trim (buffer-substring-no-properties (point) (point-max)))
                     ""))
             (rpc (when (and sep (not (string-empty-p body)))
                    (condition-case nil
                        (json-parse-string body
                                           :object-type 'plist
                                           :false-object :json-false
                                           :null-object nil)
                      (error nil))))
             (rpc-err (and (listp rpc) (plist-get rpc :error)))
             (status-err (plist-get status :error)))
        (cond
         (rpc-err
          (cons (or (and (listp rpc-err) (plist-get rpc-err :message))
                    (format "%S" rpc-err))
                nil))
         (status-err
          (cons (format "Proxy request to target %s (port %d) failed: %S"
                        target-id port status-err)
                nil))
         ((not sep)
          (cons (format "No HTTP response from target %s (port %d)"
                        target-id port)
                nil))
         ((and http-code (>= http-code 400))
          (cons (format "HTTP %d from target %s (port %d): %s"
                        http-code target-id port body)
                nil))
         ((string-empty-p body)
          (cons (format "Empty response from target %s (port %d)"
                        target-id port)
                nil))
         ((null rpc)
          (cons (format "Invalid JSON response from target %s (port %d): %s"
                        target-id port body)
                nil))
         (t
          (builder-mcp--decode-rpc-result (plist-get rpc :result)
                                          target-id port)))))))

(defun builder-mcp--forward-elisp-validate (target-id args done)
  "Asynchronously forward `elisp_validate' ARGS to TARGET-ID and invoke DONE."
  (condition-case err
      (let* ((port (builder-mcp--lookup-route-port target-id))
             (fwd-args (builder-mcp--strip-plist-key args :target_id))
             (payload (list :jsonrpc "2.0"
                            :id (format "elisp-validate-%d"
                                        (random most-positive-fixnum))
                            :method "tools/call"
                            :params (list :name "builder__elisp_validate"
                                          :arguments (or fwd-args
                                                         (make-hash-table)))))
             (target-url (format "http://127.0.0.1:%d/mcp" port))
             (timeout builder-mcp-proxy-timeout)
             (finished nil)
             (timer nil)
             (resp-buf nil)
             (cleanup
              (lambda ()
                (when timer
                  (cancel-timer timer)
                  (setq timer nil))
                (when (buffer-live-p resp-buf)
                  (when-let* ((proc (get-buffer-process resp-buf)))
                    (when (process-live-p proc)
                      (ignore-errors (delete-process proc))))
                  (kill-buffer resp-buf))
                (setq resp-buf nil)))
             (finish
              (lambda (failure value)
                (unless finished
                  (setq finished t)
                  (funcall cleanup)
                  (funcall done failure value)))))
        (builder-mcp--on-cancel
         (lambda ()
           (unless finished
             (setq finished t)
             (funcall cleanup))))
        (setq timer
              (run-with-timer
               timeout nil
               (lambda ()
                 (funcall finish
                          (format "Timed out forwarding elisp_validate to target %s (port %d) after %ss"
                                  target-id port timeout)
                          nil))))
        (let ((url-request-method "POST")
              (url-request-extra-headers
               '(("Content-Type" . "application/json; charset=utf-8")))
              (url-request-data
               (encode-coding-string (mcpkit--serialize-response payload) 'utf-8)))
          (let ((buf (url-retrieve
                      target-url
                      (lambda (status)
                        (let ((cb-buf (current-buffer)))
                          (when (buffer-live-p cb-buf)
                            (setq resp-buf cb-buf))
                          (if finished
                              (when (buffer-live-p cb-buf)
                                (kill-buffer cb-buf))
                            (pcase-let ((`(,failure . ,value)
                                         (builder-mcp--decode-proxy-response
                                          status cb-buf target-id port)))
                              (funcall finish failure value)))))
                      nil t t)))
            (if finished
                (when (buffer-live-p buf)
                  (kill-buffer buf))
              (setq resp-buf buf)))))
    (error
     (funcall done (error-message-string err) nil))))

(mcpkit-register-tool 'elisp_preflight 'builder
  :description "Lint an Elisp package: check-parens, byte-compile, checkdoc, package-lint and relint (when installed), plus builder static checks. Returns structured findings (file, line, severity, message, tool, rule); line 0 means unknown. Only errors fail the run; advisory complexity/style checks carry severity \"info\" and are rolled into style_summary. Tools not installed are listed under skipped. Defaults to isolated=true, summary=false, min_severity=\"info\". Pass isolated=false for cached in-process checks, summary=true to keep findings compact, or strict=true to treat byte-compile warnings (including free-vars and docstrings-wide) as errors."
  :input-schema '(:type "object"
                  :properties (:directory (:type "string" :description "Package root (defaults to the daemon's default-directory)")
                               :files (:type "array" :items (:type "string")
                                       :description "Files to check instead of the discovered sources (relative to directory)")
                               :tools (:type "array"
                                       :items (:type "string"
                                               :enum ["parens" "compile" "checkdoc" "package-lint" "relint" "static"])
                                       :description "Subset of checks to run (default all)")
                               :cache (:type "boolean" :description "Reuse findings for unchanged files when isolated=false (default true)")
                               :isolated (:type "boolean" :description "Run in a fresh emacs subprocess (default true)")
                               :strict (:type "boolean" :description "Treat all byte-compile warnings including free-vars and docstrings-wide as errors (default false)")
                               :summary (:type "boolean" :description "Compact output: default min_severity to warning while summarizing advisory info checks (default false)")
                               :min_severity (:type "string" :enum ["error" "warning" "info"]
                                              :description "Minimum severity included in findings (default info, or warning when summary=true)")
                               :max_samples (:type "integer" :description "Max sample entries per rule in style_summary (default 3)")
                               :max_findings (:type "integer" :description "Max findings returned while preserving all error findings"))
                  :required [])
  :async t
  :task-support (lambda (a) (builder-mcp--flag a :isolated t))
  (require 'builder-elisp-check)
  (condition-case err
      (let* ((dir (builder-mcp--directory args))
             (files (builder-mcp--list (plist-get args :files)))
             (tools (seq-map #'intern (builder-mcp--list (plist-get args :tools))))
             (strict (builder-mcp--flag args :strict nil))
             (opts (builder-mcp--check-options args nil))
             (summary (plist-get opts :summary))
             (min-sev (plist-get opts :min-severity))
             (max-samples (plist-get opts :max-samples))
             (max-findings (plist-get opts :max-findings)))
        (if (builder-mcp--flag args :isolated t)
            (builder-mcp--run-batch-async
             `(progn (require 'builder-elisp-check)
                     (let ((builder-elisp-check-use-cache nil))
                       (builder-elisp-check-package ,dir
                                                    :files ',files
                                                    :tools ',tools
                                                    :strict ,strict
                                                    :summary ,summary
                                                    :min-severity ,min-sev
                                                    :max-samples ,max-samples
                                                    :max-findings ,max-findings)))
             done)
          (let ((builder-elisp-check-use-cache (builder-mcp--flag args :cache t)))
            (funcall done nil
                     (builder-elisp-check-package dir
                                                  :files files
                                                  :tools tools
                                                  :strict strict
                                                  :summary summary
                                                  :min-severity min-sev
                                                  :max-samples max-samples
                                                  :max-findings max-findings)))))
    (error (funcall done (error-message-string err) nil))))

(mcpkit-register-tool 'elisp_validate 'builder
  :description "Pre-commit CI validation gate for an Elisp package or Emacs config in one call: runs isolated async fresh --batch strict preflight (check-parens, byte-compile with free-vars/docstrings-wide matching CI fail-on-warning, and static checks separating CI-gating errors from advisory \"info\" complexity/style findings) plus isolated ERT tests. Defaults to summary=true and min_severity=\"warning\" so findings stay compact while rolling advisory style checks into style_summary; pass min_severity=\"info\" or summary=false for full findings. Pass target_id to proxy-forward asynchronously to a registered mcpkit-proxy daemon/sprite."
  :input-schema '(:type "object"
                  :properties (:directory (:type "string" :description "Package or Emacs config root (defaults to the daemon's default-directory)")
                               :target_id (:type "string" :description "Optional mcpkit-proxy target ID to forward validation asynchronously to another daemon/sprite")
                               :tests (:type "boolean" :description "Also run isolated ERT tests (default true)")
                               :selector (:type "string" :description "Optional ERT test-name regexp to narrow tests")
                               :strict (:type "boolean" :description "Override CI fail-on-warning detection (defaults to CI workflow setting, or true)")
                               :summary (:type "boolean" :description "Compact output: default min_severity to warning while summarizing advisory info checks (default true)")
                               :min_severity (:type "string" :enum ["error" "warning" "info"]
                                              :description "Minimum severity included in preflight findings (default warning, or info when summary=false)")
                               :max_samples (:type "integer" :description "Max sample entries per rule in style_summary (default 3)")
                               :max_findings (:type "integer" :description "Max preflight findings returned while preserving all error findings"))
                  :required [])
  :async t
  :task-support 'optional
  (let ((target-id (plist-get args :target_id)))
    (cond
     ((and target-id (not (stringp target-id)))
      (funcall done "target_id must be a string" nil))
     ((and (stringp target-id) (not (string-empty-p target-id)))
      (builder-mcp--forward-elisp-validate target-id args done))
     (t
      (require 'builder-elisp-check)
      (condition-case err
          (let* ((start (float-time))
                 (dir (file-name-as-directory (expand-file-name (builder-mcp--directory args))))
                 (run-tests (builder-mcp--flag args :tests t))
                 (strict (if (plist-member args :strict)
                             (builder-mcp--flag args :strict t)
                           (builder-elisp-check--ci-fail-on-warning-p dir)))
                 (opts (builder-mcp--check-options args t))
                 (summary (plist-get opts :summary))
                 (min-sev (plist-get opts :min-severity))
                 (max-samples (plist-get opts :max-samples))
                 (max-findings (plist-get opts :max-findings))
                 (selector (plist-get args :selector))
                 (cancelled nil)
                 (active-proc nil))
            (builder-mcp--on-cancel
             (lambda ()
               (setq cancelled t)
               (when active-proc
                 (builder-isolate-elisp--cancel-handle active-proc))))
            (unless cancelled
              (setq active-proc
                    (builder-emacs-conf--fast-batch-eval-async
                     `(progn (require 'builder-elisp-check)
                             (let ((builder-elisp-check-use-cache nil))
                               (builder-elisp-check-package ,dir
                                                            :tools '(parens compile static)
                                                            :strict ,strict
                                                            :summary ,summary
                                                            :min-severity ,min-sev
                                                            :max-samples ,max-samples
                                                            :max-findings ,max-findings)))
                     (lambda (preflight)
                       (unless cancelled
                         (let ((finish
                                (lambda (tests)
                                  (unless cancelled
                                    (let ((ok (and (equal (plist-get preflight :status) "ok")
                                                   (or (not run-tests)
                                                       (equal (plist-get tests :status) "ok")))))
                                      (funcall done nil
                                               (list :status (if ok "ok" "failed")
                                                     :success (if ok t :json-false)
                                                     :root dir :strict (if strict t :json-false)
                                                     :preflight preflight :tests tests
                                                     :elapsed_ms (round (* 1000 (- (float-time) start))))))))))
                           (if (not run-tests)
                               (funcall finish nil)
                             (setq active-proc
                                   (builder-emacs-conf-package-test-report-async
                                    finish dir :selector selector))))))))))
        (error (funcall done (error-message-string err) nil)))))))

(mcpkit-register-tool 'builder_package_build 'builder
  :description "Build an installable .tar for an Elisp package into build/packages/ (from git HEAD; uncommitted changes are not included), or clean build artifacts (build/, .cache/, *.elc). action is build (default), clean or rebuild."
  :input-schema '(:type "object"
                  :properties (:directory (:type "string" :description "Package root (defaults to the daemon's default-directory)")
                               :action (:type "string" :enum ["build" "clean" "rebuild"]
                                        :description "build (default), clean, or clean then build"))
                  :required [])
  :async t
  (let* ((dir (file-name-as-directory
               (expand-file-name (builder-mcp--directory args))))
         (action (or (plist-get args :action) "build")))
    (unless (member action '("build" "clean" "rebuild"))
      (user-error "Unknown action: %s" action))
    (builder-mcp--run-batch-async
     `(condition-case err
          (let ((default-directory ,dir)
                (noninteractive nil)
                artifact)
            (when (member ,action '("clean" "rebuild"))
              (builder-elisp-package-clean default-directory))
            (when (member ,action '("build" "rebuild"))
              (builder-elisp-package-build)
              (setq artifact
                    (car (seq-sort-by
                          (lambda (f)
                            (float-time (file-attribute-modification-time
                                         (file-attributes f))))
                          #'> (file-expand-wildcards
                               (expand-file-name "build/packages/*.tar")))))
              (unless artifact
                (user-error "Build produced no archive")))
            (list :status "ok" :action ,action :directory ,dir :artifact artifact))
        (error (list :mcp-error t :error (error-message-string err))))
     done)))

(mcpkit-register-tool 'builder_package_unused 'builder
  :description "Audit packages installed under package-user-dir that are not in the dependency closure of package-selected-packages and the use-package declarations in init files."
  :input-schema '(:type "object" :properties () :required [])
  :async t
  (ignore args)
  (let ((selected (bound-and-true-p package-selected-packages))
        (pkg-dir (and (boundp 'package-user-dir) package-user-dir))
        (emacs-dir user-emacs-directory))
    (builder-mcp--run-batch-async
     `(condition-case err
          (let ((package-user-dir ,pkg-dir)
                (user-emacs-directory ,emacs-dir)
                (package-alist nil))
            (require 'package)
            (when (and package-user-dir (file-directory-p package-user-dir))
              (package-load-all-descriptors))
            (let ((unused (builder-package-unused ',selected)))
              (list :status "ok"
                    :unused_count (length unused)
                    :unused_packages (vconcat (mapcar #'symbol-name unused)))))
        (error (list :mcp-error t :error (error-message-string err))))
     done)))

(mcpkit-register-tool 'elisp_package_spinout 'builder
  :description "Scaffold a standalone package repository (.gitignore, starter <pkg>.el, starter test, CI workflow). Local file writes only: no git, no network. Existing files are never overwritten. dry_run defaults to true; pass dry_run=false to write."
  :input-schema '(:type "object"
                  :properties (:package (:type "string" :description "Package name")
                               :target_dir (:type "string" :description "Repository directory (default ~/src/<package>)")
                               :summary (:type "string" :description "One-line package description")
                               :url (:type "string" :description "Homepage URL")
                               :dependencies (:type "array" :items (:type "string")
                                              :description "Packages the CI workflow must install")
                               :dry_run (:type "boolean" :description "Report without writing (default true)"))
                  :required ["package"])
  (require 'builder-scaffold)
  (let ((pkg (plist-get args :package)))
    (unless (and (stringp pkg) (not (string-empty-p pkg)))
      (user-error "Package is required"))
    (builder-scaffold-package pkg
                              :directory (plist-get args :target_dir)
                              :summary (plist-get args :summary)
                              :url (plist-get args :url)
                              :dependencies (builder-mcp--list (plist-get args :dependencies))
                              :dry-run (builder-mcp--flag args :dry_run t))))

(mcpkit-register-tool 'elisp_ci_setup 'builder
  :description "Generate .github/workflows/ci.yml using composite actions (Emacs matrix, lint, ERT, coverage, Codecov). Dependencies default to the Package-Requires headers. Returns the generated workflow; an existing workflow is only replaced with overwrite=true. dry_run defaults to true; pass dry_run=false to write."
  :input-schema '(:type "object"
                  :properties (:directory (:type "string" :description "Package directory")
                               :dependencies (:type "array" :items (:type "string")
                                              :description "Override the inferred dependency list")
                               :with_lint (:type "boolean" :description "Include the lint step (default true)")
                               :with_coverage (:type "boolean" :description "Include coverage (default true)")
                               :with_codecov (:type "boolean" :description "Include the Codecov upload (default true)")
                               :overwrite (:type "boolean" :description "Replace an existing ci.yml")
                               :dry_run (:type "boolean" :description "Report without writing (default true)"))
                  :required ["directory"])
  (require 'builder-scaffold)
  (builder-scaffold-ci
   (builder-mcp--required-directory args)
   :dependencies (builder-mcp--list (plist-get args :dependencies))
   :with-lint (builder-mcp--flag args :with_lint t)
   :with-coverage (builder-mcp--flag args :with_coverage t)
   :with-codecov (builder-mcp--flag args :with_codecov t)
   :overwrite (builder-mcp--flag args :overwrite nil)
   :dry-run (builder-mcp--flag args :dry_run t)))

(mcpkit-register-tool 'doc_generate_api 'builder
  :description "Scaffold (when missing) or regenerate docs/api.org for a package with org-docsgen. dry_run reports the action without running it."
  :input-schema '(:type "object"
                  :properties (:directory (:type "string" :description "Package directory")
                               :dry_run (:type "boolean" :description "Report the action without running it"))
                  :required ["directory"])
  :async t
  (let ((dir (builder-mcp--required-directory args))
        (dry-run (builder-mcp--flag args :dry_run nil)))
    (builder-mcp--run-batch-async
     `(condition-case err
          (progn
            (require 'builder-docs)
            (builder-docs-generate-api ,dir ,dry-run))
        (error (list :mcp-error t :error (error-message-string err))))
     done)))

(mcpkit-register-tool 'doc_validate 'builder
  :description "Validate Org links (files, line numbers, CUSTOM_IDs, headings, internal anchors) in a package's *.org and docs/*.org. Returns errors with file, line and message."
  :input-schema '(:type "object"
                  :properties (:directory (:type "string" :description "Package directory"))
                  :required ["directory"])
  :async t
  (let ((dir (builder-mcp--required-directory args)))
    (builder-mcp--run-batch-async
     `(condition-case err
          (progn
            (require 'builder-docs)
            (builder-docs-validate ,dir))
        (error (list :mcp-error t :error (error-message-string err))))
     done)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Lifecycle & Orchestration


;;;###autoload
(defun builder-mcp-start ()
  "Start or merge the builder MCP service into the central mcpkit server."
  (interactive)
  (mcpkit-start-service 'builder :on-collision 'namespace))

(defun builder-mcp-call-tool (tool-name &optional args)
  "Call MCP tool TOOL-NAME on service \\='builder with plist ARGS."
  (when (and args (not (plistp args)))
    (error "builder-mcp-call-tool expects a plist or nil for ARGS, got %S" args))
  (let* ((service (mcpkit-get-service 'builder))
         (tool-str (if (symbolp tool-name) (symbol-name tool-name) tool-name))
         (tool (map-elt (mcpkit-service-tools service) tool-str))
         result completed failure)
    (unless tool
      (error "Tool %s not found on service builder" tool-str))
    (funcall (mcpkit-tool-handler tool)
             (or args '())
             (lambda (err res)
               (setq failure err result res completed t)))
    (while (not completed)
      (accept-process-output nil 0.1))
    (when failure (error "%s" failure))
    result))

(require 'builder-elpaish nil t)

;;;###autoload
(defun builder-mcp-provider ()
  "Register and return the builder MCP service name."
  (unless (mcpkit-get-service 'builder)
    (mcpkit-register-service builder-mcp-service))
  '(builder))

;;;###autoload (add-hook 'mcpkit-provider-functions #'builder-mcp-provider)

(provide 'builder-mcp)
;;; builder-mcp.el ends here
