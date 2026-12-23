;;; orgx-mcp.el --- MCP tools for orgx capture and bulk operations -*- lexical-binding: t; -*-

;; Author: tychoish <tychoish@tychoish.com>
;; URL: https://github.com/tychoish/orgx
;; Keywords: org, tools, mcp

;;; Commentary:
;; The single mcpkit entry point for orgx.  Registers tools on the `orgx'
;; service:
;;
;; Capture (into agentic.org):
;; - `org_capture_task', `org_capture_journal', `org_capture_clock_in'.
;;
;; Bulk operations (see `orgx-bulk'), as thin wrappers over the generic
;; `hitl-plan-mcp' functions (`hitl-plan-mcp-ops', `-create', `-list',
;; `-status', `-discard', `-execute'), scoped to the `org-agenda' domain
;; and `orgx-bulk-directory':
;; - `bulk_ops', `bulk_plan_create', `bulk_plan_list', `bulk_plan_status',
;;   `bulk_plan_discard' and `bulk_plan_execute'.
;;
;; Only `bulk_plan_create' translates its arguments (orgx scope names and
;; `message' become a `:scope' plist and a `:note'), and the other tools just
;; add the domain and directory.  Hitl produces the results and the
;; (:error MESSAGE) failures.  Handlers never prompt, the tools accept only
;; `:queueable' operations, and `hitl-plan-agent-may-apply' (alias
;; `orgx-mcp-agent-may-apply') gates execution.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'logx)
(require 'org-capture)
(require 'mcpkit)
(require 'hitl-plan)
(require 'hitl-plan-mcp)
(require 'orgx)
(require 'orgx-bulk)
(require 'orgx-bulk-ops)
(require 'orgx-bulk-agenda)
(require 'orgx-bulk-buffer)
(require 'orgx-denote)
(require 'orgx-fill)
(require 'orgx-custom-id)
(require 'orgx-diff)
(require 'orgx-maintenance)

(defvar denote-directory)
(defvar org-todo-keywords)
(declare-function denote-directories "denote")

(defcustom orgx-mcp-async-scan-threshold 5
  "File count at or above which `bulk_plan_create' scans asynchronously.
`scope=\"denote\"' always scans asynchronously regardless of count."
  :type 'natnum
  :group 'orgx)

(defvar orgx-mcp-service
  (or (mcpkit-get-service 'orgx)
      (mcpkit-define-service 'orgx
        :description "Org capture and bulk task operations"))
  "The orgx `mcpkit-service' instance.")

(mcpkit-register-autostart 'orgx :on-collision 'namespace)

;;; Async batch helper

(defun orgx-mcp--write-sexp-file (file data)
  "Write Lisp object DATA to FILE in UTF-8 without truncation."
  (with-temp-file file
    (let ((print-length nil)
          (print-level nil)
          (print-quoted t)
          (coding-system-for-write 'utf-8-unix))
      (prin1 data (current-buffer)))))

(defun orgx-mcp--read-sexp-file (file)
  "Read and return one Lisp object from UTF-8 FILE."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (goto-char (point-min))
    (read (current-buffer))))

(defun orgx-mcp--run-batch-elisp-async (code callback &optional input-data)
  "Evaluate CODE asynchronously in a fresh `emacs -Q --batch' process.
CODE is evaluated with `input' bound to INPUT-DATA and the parent's
`load-path' installed.  CALLBACK receives (ERR RESULT)."
  (let* ((emacs-bin (expand-file-name invocation-name invocation-directory))
         (script-file (make-temp-file "orgx-mcp-script-" nil ".el"))
         (input-file (make-temp-file "orgx-mcp-in-" nil ".eld"))
         (output-file (make-temp-file "orgx-mcp-out-" nil ".eld"))
         (err-buf (generate-new-buffer " *orgx-mcp-err*"))
         (dirs (seq-filter (lambda (d) (and (stringp d) (file-directory-p d)))
                           load-path))
         (finished nil)
         (cleanup (lambda ()
                    (when-let* ((eproc (and (buffer-live-p err-buf)
                                            (get-buffer-process err-buf))))
                      (ignore-errors (delete-process eproc)))
                    (when (buffer-live-p err-buf) (kill-buffer err-buf))
                    (dolist (f (list script-file input-file output-file))
                      (when (and f (file-exists-p f))
                        (ignore-errors (delete-file f)))))))
    (condition-case err
        (progn
          (orgx-mcp--write-sexp-file input-file input-data)
          (with-temp-file script-file
            (let ((print-length nil)
                  (print-level nil)
                  (coding-system-for-write 'utf-8-unix))
              (prin1
               `(progn
                  (setq load-path (append ',dirs load-path)
                        coding-system-for-read 'utf-8-unix
                        coding-system-for-write 'utf-8-unix
                        enable-local-variables nil
                        enable-dir-local-variables nil)
                  (let* ((input (with-temp-buffer
                                  (insert-file-contents ,input-file)
                                  (goto-char (point-min))
                                  (read (current-buffer))))
                         (res (condition-case e
                                  (list :ok ,code)
                                (error (list :err (error-message-string e))))))
                    (with-temp-file ,output-file
                      (let ((print-length nil)
                            (print-level nil))
                        (prin1 res (current-buffer))))))
               (current-buffer))))
          (make-process
           :name "orgx-mcp-batch"
           :command (list emacs-bin "-Q" "--batch" "-l" script-file)
           :stderr err-buf
           :connection-type 'pipe
           :coding 'utf-8-unix
           :noquery t
           :sentinel
           (lambda (proc _event)
             (when (and (not finished)
                        (memq (process-status proc) '(exit signal)))
               (setq finished t)
               (let ((status (process-exit-status proc))
                     (stderr (if (buffer-live-p err-buf)
                                 (with-current-buffer err-buf (buffer-string))
                               ""))
                     payload read-err)
                 (if (and (zerop status) (file-exists-p output-file)
                          (> (file-attribute-size (file-attributes output-file)) 0))
                     (condition-case rerr
                         (setq payload (orgx-mcp--read-sexp-file output-file))
                       (error (setq read-err (error-message-string rerr))))
                   (setq read-err
                         (format "Batch process failed (exit %s)%s"
                                 status
                                 (if (string-empty-p (string-trim stderr))
                                     ""
                                   (concat ": " (string-trim stderr))))))
                 (funcall cleanup)
                 (cond
                  (read-err (funcall callback read-err nil))
                  ((plist-member payload :err)
                   (funcall callback (plist-get payload :err) nil))
                  (t (funcall callback nil (plist-get payload :ok)))))))))
      (error
       (funcall cleanup)
       (funcall callback (error-message-string err) nil)))))

;;; Capture

(defun orgx-mcp-capture-target (keys)
  "Return the target of the first `org-capture-templates' entry matching KEYS.
Falls back to the \"t\" template, then to ~/org/agentic.org."
  (if-let* ((tpl (seq-some (lambda (k) (assoc k org-capture-templates)) keys)))
      (nth 3 tpl)
    (if-let* ((default-entry (assoc "t" org-capture-templates)))
        (nth 3 default-entry)
      (list 'file (expand-file-name "~/org/agentic.org")))))

(defconst orgx-mcp--capture-forbidden-body-regexp
  (concat "^[ \t]*\\(?:#\\+begin_src\\|:PROPERTIES:\\|# Local Variables\\)"
          "\\|^\\*+[ \t]")
  "Body lines an agent may not capture.
They would open a source block, add a property drawer, start a file-local
variables block (which can run code), or start a new heading.")

(defun orgx-mcp--capture-heading (heading)
  "Return HEADING as a safe one-line string, or signal an error.
HEADING must be a non-empty string.  Newlines and other control characters
become spaces, so it cannot span or start lines."
  (unless (stringp heading)
    (error "`heading' must be a string"))
  (when (> (length heading) hitl-plan-max-string-length)
    (error "`heading' is too long (max %d characters)" hitl-plan-max-string-length))
  (let ((clean (string-trim (replace-regexp-in-string "[[:cntrl:]]+" " " heading))))
    (when (string-empty-p clean)
      (error "`heading' is empty"))
    clean))

(defun orgx-mcp--capture-body (body)
  "Return BODY (nil or a string) checked for safety, or signal an error.
Multi-line text is fine, but no line may start a heading, a source block, a
property drawer or a file-local variables block."
  (cond
   ((null body) nil)
   ((not (stringp body)) (error "`body' must be a string"))
   ((> (length body) (* 8 hitl-plan-max-string-length))
    (error "`body' is too long"))
   (t
    (let ((text (replace-regexp-in-string "\r\n?" "\n" body)))
      (when (string-match-p "[\0-\10\13\14\16-\37\177]" text)
        (error "`body' contains control characters"))
      (let ((case-fold-search t))
        (when (string-match-p orgx-mcp--capture-forbidden-body-regexp text)
          (error "`body' may not contain lines starting a heading, source block, property drawer or local-variables block")))
      text))))

(defun orgx-mcp-capture-run (target heading &optional body-str clock-in-p)
  "Capture HEADING and BODY-STR at TARGET, clocking in if CLOCK-IN-P.
HEADING and BODY-STR come from an untrusted agent: they are validated (see
`orgx-mcp--capture-heading' and `orgx-mcp--capture-body') and are never
part of the capture template, whose `%'-escapes can evaluate Lisp.  The
template holds inert placeholders that are replaced by the literal text
just before the entry is finalized."
  (let* ((heading (orgx-mcp--capture-heading heading))
         (body-str (orgx-mcp--capture-body body-str))
         (timestamp (format-time-string "[%Y-%m-%d %a %H:%M]"))
         (token (md5 (format "%s%s%s" (random) (float-time) (emacs-pid))))
         (h-token (concat "ORGXHEADING" token))
         (b-token (concat "ORGXBODY" token))
         (has-body (and body-str (not (string-empty-p body-str))))
         ;; Use a single star: Org-capture automatically adjusts the heading
         ;; level based on the target (level 1 for file, level 2 for file+headline).
         (content (concat "* " h-token "\n"
                          ":PROPERTIES:\n:CREATED:  " timestamp "\n:END:\n"
                          (if has-body (concat b-token "\n") "")))
         (fill (lambda ()
                 (save-excursion
                   (save-restriction
                     (widen)
                     (dolist (pair `((,h-token . ,heading) (,b-token . ,body-str)))
                       (goto-char (point-min))
                       (when (and (cdr pair) (search-forward (car pair) nil t))
                         (replace-match (cdr pair) t t))))))))
    (let ((org-capture-templates
           `(("_" "" entry ,target ,content
              :immediate-finish t :kill-buffer t :prepend t
              :clock-in ,(if clock-in-p t nil))))
          (org-capture-before-finalize-hook
           (cons fill org-capture-before-finalize-hook)))
      (save-window-excursion
        (org-capture nil "_")))))

(defun orgx-mcp--capture-tool (args keys target-name clock-in-p add-todo)
  "Run a capture tool for ARGS, returning its result plist or (:error MSG).
KEYS selects the template target; TARGET-NAME labels the result; CLOCK-IN-P
clocks in; ADD-TODO prefixes \"TODO \" when missing."
  (hitl-plan-mcp--guard
    (let ((heading (orgx-mcp--capture-heading (plist-get args :heading)))
          (body (orgx-mcp--capture-body (plist-get args :body))))
      (when (and add-todo (not (string-prefix-p "TODO " heading)))
        (setq heading (concat "TODO " heading)))
      (if clock-in-p
          (orgx-mcp-capture-run (orgx-mcp-capture-target keys) heading body t)
        (orgx-mcp-capture-run (orgx-mcp-capture-target keys) heading body))
      (list :status "ok" :target target-name :heading heading))))

(mcpkit-register-tool 'org_capture_context 'orgx
  :description "Discover configured quick-task, planning-inbox, and active-plan capture destinations. Use these roles instead of hardcoded files; Denote agenda df lists notes with active work."
  :input-schema '(:type "object" :properties ())
  (ignore args)
  (orgx-capture-register-templates)
  (let (context)
    (seq-do
     (lambda (spec)
       (let ((target (orgx-mcp-capture-target (cdr spec))))
         (setq context
               (plist-put context (car spec)
                          (list :file (orgx-mcp--target-file target)
                                :target target)))))
     '((:quick "att" "at")
       (:planning "aptt" "apt")
       (:plan "artt" "art" "att" "at")))
    context))

(mcpkit-register-tool 'org_capture_task 'orgx
  :description "Capture a task using the configured quick, planning (needs a plan), or plan (standing link) destination. Discover targets with org_capture_context."
  :input-schema '(:type "object"
                  :properties (:heading (:type "string" :description "Task heading (with or without TODO)")
                               :body (:type "string" :description "Optional task body text")
                               :kind (:type "string" :enum ["quick" "planning" "plan"]
                                      :description "Task role; defaults to quick"))
                  :required ["heading"])
  (orgx-capture-register-templates)
  (orgx-mcp--capture-tool
   args (pcase (plist-get args :kind)
          ("planning" '("aptt" "apt"))
          ("plan" '("artt" "art"))
          (_ '("att" "at")))
   (or (plist-get args :kind) "task") nil t))

(mcpkit-register-tool 'org_capture_journal 'orgx
  :description "Capture a journal entry heading and optional body to today's Journal datetree in agentic.org."
  :input-schema '(:type "object"
                  :properties (:heading (:type "string" :description "Journal entry heading")
                               :body (:type "string" :description "Optional journal entry body text"))
                  :required ["heading"])
  (orgx-mcp--capture-tool args '("ajj" "aj") "journal" nil nil))

(mcpkit-register-tool 'org_capture_clock_in 'orgx
  :description "Capture a task heading and body to agentic.org and immediately clock into it."
  :input-schema '(:type "object"
                  :properties (:heading (:type "string" :description "Task heading to clock in")
                               :body (:type "string" :description "Optional body text"))
                  :required ["heading"])
  (orgx-mcp--capture-tool args '("att" "at") "clock-in" t t))

;;; Programmatic capture (skill helpers)

;;;###autoload
(defun orgx-mcp-capture-task (heading &optional body)
  "Capture HEADING and optional BODY as a task in agentic.org.
Same validated path as the `org_capture_task' tool, minus the TODO prefix:
callers supply \"TODO \" themselves."
  (orgx-mcp-capture-run (orgx-mcp-capture-target '("att" "at")) heading body))

;;;###autoload
(defun orgx-mcp-capture-journal (heading &optional body)
  "Capture HEADING and optional BODY to today's Journal datetree in agentic.org."
  (orgx-mcp-capture-run (orgx-mcp-capture-target '("ajj" "aj")) heading body))

(defun orgx-mcp--target-file (target)
  "Return the absolute file path in capture TARGET, or signal `user-error'.
Resolved with `org-capture-expand-file' (relative to `org-directory'), never
`default-directory', which an `emacsclient --eval' caller may have set
to its own cwd."
  (if-let* ((file (cl-find-if #'stringp target)))
      (org-capture-expand-file file)
    (user-error "Could not find a file path in capture target %S" target)))

;;;###autoload
(defun orgx-mcp-close-task (plan-file)
  "Mark DONE the plan-index TODO heading whose link points to PLAN-FILE.
Matches on the denote ID in PLAN-FILE's name, so renaming the note does not
break the match.  Return the index path if a heading was closed, else
nil (already closed, or never captured)."
  (let* ((base (file-name-nondirectory plan-file))
         (id (and (string-match "\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)" base)
                  (match-string 1 base)))
         (agentic-file (orgx-mcp--target-file
                        (orgx-mcp-capture-target '("artt" "art" "att" "at")))))
    (unless id
      (user-error "Could not extract a denote ID from %S" plan-file))
    (with-current-buffer (find-file-noselect agentic-file)
      (org-with-wide-buffer
       (let ((closed nil))
         (org-map-entries
          (lambda ()
            (when (and (not closed)
                       (member (org-get-todo-state) (or org-not-done-keywords '("TODO")))
                       (string-search id (org-get-heading t t t t)))
              (org-todo "DONE")
              (setq closed t)))
          nil 'file)
         (when closed
           (save-buffer)
           agentic-file))))))

;;; Bulk Operations

(defvaralias 'orgx-mcp-agent-may-apply 'hitl-plan-agent-may-apply
  "When non-nil, `bulk_plan_execute' executes plans without user confirmation.
Otherwise it reports `awaiting_user_confirmation' and opens the review buffer.")

(defun orgx-mcp--parse-scope-spec (args)
  "Validate and parse the scope descriptor from `bulk_plan_create' ARGS.
Unlike `orgx-mcp--build-scope', does not walk `denote-directories'."
  (let* ((files (let ((raw (plist-get args :files)))
                  (unless (or (null raw) (proper-list-p raw) (vectorp raw))
                    (error "`files' must be an array of strings"))
                  (append raw nil)))
         (scope-str (or (plist-get args :scope)
                        (if files "files" "agenda_files")))
         (match (plist-get args :match))
         (from-states (let ((raw (plist-get args :from_states)))
                        (unless (or (null raw) (proper-list-p raw) (vectorp raw))
                          (error "`from_states' must be an array of strings"))
                        (append raw nil))))
    (unless (stringp scope-str) (error "`scope' must be a string"))
    (unless (cl-every #'stringp files) (error "`files' must be an array of strings"))
    (unless (cl-every #'stringp from-states)
      (error "`from_states' must be an array of strings"))
    (unless (or (null match) (stringp match)) (error "`match' must be a string"))
    (let ((bn (plist-get args :buffer_name)))
      (unless (or (null bn) (stringp bn)) (error "`buffer_name' must be a string")))
    (let ((scope-type
           (pcase scope-str
             ("files" 'files)
             ((or "agenda_files" "agenda-files") 'agenda-files)
             ((or "denote" "denote_files") 'denote-files)
             ("agenda" 'agenda)
             (_ (error "Unknown bulk scope: %s" scope-str)))))
      (list :type scope-type
            :files (pcase scope-type
                     ('files files)
                     ('agenda-files (org-agenda-files))
                     ('denote-files nil))
            :buffer-name (plist-get args :buffer_name)
            :match match
            :from-states from-states
            :only-open (and (null match) (null from-states))))))

(defun orgx-mcp--build-scope (args)
  "Construct an `org-agenda' scope plist from `bulk_plan_create' ARGS."
  (let ((scope (orgx-mcp--parse-scope-spec args)))
    (when (eq (plist-get scope :type) 'denote-files)
      (setq scope (plist-put scope :files (orgx-denote-files))))
    scope))

(defun orgx-mcp--display-review-buffer (plan)
  "Build and display the review buffer for PLAN without selecting it."
  (let ((buf (orgx-bulk-review plan nil)))
    (when (bufferp buf)
      (display-buffer buf '(nil (inhibit-same-window . t)))
      (logx-info :cat 'orgx
                 :msg (format "Plan %s awaits review in %s"
                              (hitl-plan-id plan) (buffer-name buf))
                 :plan_id (hitl-plan-id plan)
                 :buffer (buffer-name buf))
      (message "orgx: plan %s awaits your review in %s"
               (hitl-plan-id plan) (buffer-name buf)))))

(defun orgx-mcp--create (args)
  "Create a plan for `bulk_plan_create' ARGS through `hitl-plan-mcp-create'.
The `org-agenda' domain stores the plan in `orgx-bulk-directory' and, like
plans made by `orgx-bulk-create-plan', skips steps whose target is already
in the requested state.  Like every MCP handler it returns (:error MESSAGE)
rather than signalling.  The plan is origin `mcp' (untrusted); its review
buffer is displayed without taking focus."
  (hitl-plan-mcp--guard
    (let* ((msg (or (plist-get args :message) (plist-get args :note)))
           (show (hitl-plan-mcp-show-p args))
           (result
            (hitl-plan-mcp-create
             :domain "org-agenda"
             :scope (orgx-mcp--build-scope args)
             :ops (plist-get args :ops)
             :log_notes (plist-get args :log_notes)
             :note msg
             :description (or (plist-get args :description) msg)
             :show :json-false)))
      (when-let* (show
                  ((not (plist-get result :error)))
                  (plan (hitl-plan-get (plist-get result :plan_id))))
        (orgx-mcp--display-review-buffer plan))
      result)))

(defun orgx-mcp--scope-modified-buffer-p (files)
  "Return non-nil if any file in FILES has a live modified buffer."
  (seq-some (lambda (f)
              (when-let* ((buf (and (stringp f) (get-file-buffer f))))
                (buffer-modified-p buf)))
            files))

(defun orgx-mcp--denote-buffer-snapshots (roots)
  "Snapshot modified visiting Org buffers under ROOTS for a worker scan."
  (let (snapshots)
    (seq-do
     (lambda (buffer)
       (with-current-buffer buffer
         (when (and buffer-file-name
                    (buffer-modified-p)
                    (string-suffix-p ".org" buffer-file-name)
                    (seq-some (lambda (root)
                                (and (stringp root)
                                     (file-in-directory-p buffer-file-name root)))
                              roots))
           (save-restriction
             (widen)
             (push (cons (file-truename buffer-file-name)
                         (buffer-substring-no-properties (point-min) (point-max)))
                   snapshots)))))
     (buffer-list))
    snapshots))

(defun orgx-mcp--create-async (args done)
  "Asynchronously create a plan for `bulk_plan_create' ARGS, calling DONE.
For `scope=\"denote\"' and large file scans without unsaved open buffers,
computes plan targets in an async batch subprocess and registers the plan
in the main Emacs session on callback.  Denote scans use snapshots of
unsaved visiting note buffers captured before dispatch."
  (let ((validation
         (hitl-plan-mcp--guard
           (let* ((hitl-plan-restricted t)
                  (scope (orgx-mcp--parse-scope-spec args))
                  (checked (hitl-plan-mcp--validate-create-args
                            (list :ops (plist-get args :ops)
                                  :description (or (plist-get args :description)
                                                   (plist-get args :message)
                                                   (plist-get args :note))
                                  :note (or (plist-get args :message)
                                            (plist-get args :note)))))
                  (raw-ops (cadr checked))
                  (log-notes (hitl-plan-mcp--parse-log-notes (plist-get args :log_notes)))
                  (_ (unless raw-ops (error "At least one operation in `ops' is required")))
                  (ops (mapcar (lambda (e) (hitl-plan-mcp--parse-op 'org-agenda e)) raw-ops))
                  (note (or (plist-get args :message) (plist-get args :note))))
             (when (and (eq log-notes 'one) (null note))
               (error "`note' is required when log_notes is `one'"))
             (list :scope scope :ops ops :log-notes log-notes :note note)))))
    (if (plist-get validation :error)
        (funcall done nil validation)
      (let* ((scope (plist-get validation :scope))
             (scope-type (plist-get scope :type))
             (scope-files (plist-get scope :files))
             (use-async (or (eq scope-type 'denote-files)
                            (and (memq scope-type '(files agenda-files))
                                 (>= (length scope-files) orgx-mcp-async-scan-threshold)
                                 (not (orgx-mcp--scope-modified-buffer-p scope-files))))))
        (if (not use-async)
            (funcall done nil (orgx-mcp--create args))
          (let ((msg (plist-get validation :note))
                (ops (plist-get validation :ops))
                (log-notes (plist-get validation :log-notes))
                (show (hitl-plan-mcp-show-p args))
                (denote-dirs (cond
                              ((and (fboundp 'denote-directories)
                                    (ignore-errors (denote-directories))))
                              ((boundp 'denote-directory)
                               (if (listp denote-directory)
                                   denote-directory
                                 (list denote-directory))))))
            (orgx-mcp--run-batch-elisp-async
             '(progn
                (require 'org)
                (require 'orgx-bulk)
                (require 'orgx-bulk-ops)
                (require 'orgx-bulk-agenda)
                (let* ((hitl-plan-restricted t)
                       (org-todo-keywords (plist-get input :todo-keywords))
                       (orgx-bulk-mcp-allowed-files (plist-get input :allowed-files))
                       (orgx-bulk-log-notes (plist-get input :log-notes-default))
                       (roots (plist-get input :denote-dirs))
                       (scope (copy-sequence (plist-get input :scope)))
                       (files (if (eq (plist-get scope :type) 'denote-files)
                                  (seq-mapcat
                                   (lambda (d)
                                     (when (and (stringp d) (file-directory-p d))
                                       (seq-filter #'file-regular-p
                                                   (directory-files-recursively d "\\.org\\'"))))
                                   roots)
                                (plist-get scope :files))))
                  (when (eq (plist-get scope :type) 'denote-files)
                    (orgx-bulk-agenda--visit-snapshots files (plist-get input :snapshots)))
                  (let* ((res (if (eq (plist-get scope :type) 'denote-files)
                                  (orgx-bulk-batch-for-scope scope files)
                                (orgx-bulk-batch-for-scope scope)))
                         (buf (car res))
                         (targets (cdr res)))
                    (when (buffer-live-p buf)
                      (let ((kill-buffer-query-functions nil))
                        (kill-buffer buf)))
                    (list :files files :targets targets))))
             (lambda (err data)
               (if err
                   (funcall done nil (list :error err))
                 (funcall done nil
                          (hitl-plan-mcp--guard
                            (let* ((hitl-plan-restricted t)
                                   (targets (plist-get data :targets))
                                   (files (plist-get data :files))
                                   (final-scope (plist-put (copy-sequence scope) :files files)))
                              (dolist (tgt targets)
                                (orgx-bulk--check-file (plist-get tgt :file)))
                              (hitl-plan-mcp--check-count (* (length targets) (length ops)))
                              (let ((plan (hitl-plan-create
                                           :domain 'org-agenda
                                           :targets targets
                                           :ops ops
                                           :execution 'bulk
                                           :scope final-scope
                                           :directory (hitl-plan-mcp--directory
                                                       (list :domain "org-agenda"))
                                           :metadata (list :origin 'mcp)
                                           :description (or (plist-get args :description)
                                                            msg
                                                            (format "MCP plan (%s)"
                                                                    (mapconcat
                                                                     (lambda (o)
                                                                       (hitl-plan-describe-op 'org-agenda o))
                                                                     ops ", ")))
                                           :log-notes log-notes
                                           :note (when (eq log-notes 'one) msg))))
                                (when show
                                  (orgx-mcp--display-review-buffer plan))
                                (hitl-plan-summary plan nil t)))))))
             (list :scope scope
                   :todo-keywords org-todo-keywords
                   :allowed-files orgx-bulk-mcp-allowed-files
                   :log-notes-default orgx-bulk-log-notes
                   :denote-dirs denote-dirs
                   :snapshots (when (eq scope-type 'denote-files)
                                (orgx-mcp--denote-buffer-snapshots denote-dirs))))))))))

(mcpkit-register-tool 'bulk_ops 'orgx
  :description "List registered orgx-bulk operations with their keys, queueability, and argument schemas."
  :input-schema '(:type "object" :properties ())
  (ignore args)
  (hitl-plan-mcp-ops :domain "org-agenda"))

(mcpkit-register-tool 'bulk_plan_create 'orgx
  :async t
  :description "Create and save a bulk operation plan over a scope and open its review buffer. Nothing is modified until executed."
  :input-schema '(:type "object"
                  :properties (:scope (:type "string" :enum ["files" "agenda_files" "denote" "agenda"]
                                       :description "Where to collect headings; defaults to files if files is given, else agenda_files")
                               :files (:type "array" :items (:type "string") :description "Org files to search when scope is files")
                               :buffer_name (:type "string" :description "Agenda buffer name when scope is agenda")
                               :match (:type "string" :description "Optional Org tags/todo/property match string")
                               :from_states (:type "array" :items (:type "string")
                                             :description "Only include headings in these TODO states")
                               :ops (:type "array"
                                     :description "Operations to apply as [{op, args}]"
                                     :items (:type "object"))
                               :log_notes (:type "string" :enum ["ignore" "one"]
                                           :description "Note logging mode: ignore or one (each is rejected over MCP)")
                               :message (:type "string" :description "Note message (for log_notes=one) or plan description")
                               :show (:type "boolean" :description "Prepare/display the plan buffer (default true)"))
                  :required ["ops"])
  (orgx-mcp--create-async args done))

(mcpkit-register-tool 'bulk_plan_list 'orgx
  :description "List saved orgx-bulk plans, optionally filtered by status."
  :input-schema '(:type "object"
                  :properties (:status (:type "string"
                                        :description "Optional status filter (draft, running, paused, complete, discarded)")))
  (apply #'hitl-plan-mcp-list :domain "org-agenda" args))

(mcpkit-register-tool 'bulk_plan_status 'orgx
  :description "Return the current status and step details of a saved bulk plan."
  :input-schema '(:type "object"
                  :properties (:plan_id (:type "string"))
                  :required ["plan_id"])
  (apply #'hitl-plan-mcp-status :domain "org-agenda" args))

(mcpkit-register-tool 'bulk_plan_discard 'orgx
  :description "Discard a bulk plan and close its review buffer if open."
  :input-schema '(:type "object"
                  :properties (:plan_id (:type "string"))
                  :required ["plan_id"])
  (apply #'hitl-plan-mcp-discard :domain "org-agenda" args))

(mcpkit-register-tool 'bulk_plan_execute 'orgx
  :blocking t
  :description "Execute a saved bulk plan when `orgx-mcp-agent-may-apply' is non-nil; otherwise open the review buffer and return awaiting_user_confirmation."
  :input-schema '(:type "object"
                  :properties (:plan_id (:type "string")
                               :exclude (:type "array" :items (:type "integer")
                                         :description "Step IDs to skip before executing"))
                  :required ["plan_id"])
  (apply #'hitl-plan-mcp-execute :domain "org-agenda" args))

;;; Entry editing

(defmacro orgx-mcp--entry-guard (&rest body)
  "Evaluate BODY, returning structured entry failures and ordinary errors."
  (declare (indent 0))
  `(condition-case failure
       (let ((args (hitl-plan-mcp-denull args)))
         (ignore args)
         (cl-labels ((needs-input (&rest _arguments)
                       (signal 'quit nil)))
           (cl-letf (((symbol-function 'y-or-n-p) #'needs-input)
                     ((symbol-function 'yes-or-no-p) #'needs-input)
                     ((symbol-function 'read-string) #'needs-input)
                     ((symbol-function 'read-from-minibuffer) #'needs-input)
                     ((symbol-function 'completing-read) #'needs-input)
                     ((symbol-function 'read-coding-system) #'needs-input))
             ,@body)))
     (orgx-entry-error
      (list :error (cadr failure) :code (nth 2 failure)))
     (quit (list :error "Operation requires interactive input" :code "interactive-input"))
     (error (list :error (error-message-string failure)))))

(defun orgx-mcp--string-args (args keys)
  "Signal an error unless every key in KEYS is a non-empty string in ARGS."
  (dolist (k keys)
    (let ((v (plist-get args k)))
      (unless (and (stringp v) (not (string-empty-p v)))
        (error "`%s' must be a non-empty string" (substring (symbol-name k) 1))))))

(defun orgx-mcp--entry-edit (args keys fn)
  "Run FN on the heading ARGS selects, returning the result plist.
KEYS are the required string arguments.  FILE must be allowed (see
`orgx-bulk-file-allowed-p'); file-local variables are ignored."
  (orgx-mcp--entry-guard
    (orgx-mcp--string-args args (append '(:file :match_property :match_value) keys))
    (let* ((file (orgx-bulk--check-file (plist-get args :file)))
           (enable-local-variables nil)
           (enable-dir-local-variables nil)
           (res (orgx-entry-update-in-file
                 file (plist-get args :match_property) (plist-get args :match_value)
                 fn)))
      (append res (list :status (cond ((plist-get res :error) "partial-failure")
                                     ((eq t (plist-get res :blocked)) "blocked")
                                     ((eq t (plist-get res :partial_failure)) "partial-failure")
                                     (t "updated")))))))

(defconst orgx-mcp--match-schema
  '(:file (:type "string" :description "Org file containing the heading")
    :match_property (:type "string" :description "Property identifying the heading (e.g. CUSTOM_ID)")
    :match_value (:type "string" :description "Value of match_property on the heading"))
  "Input schema properties shared by the entry editing tools.")

(mcpkit-register-tool 'org_heading_set_property 'orgx
  :description "Set a property on the heading whose match_property equals match_value."
  :input-schema `(:type "object"
                  :properties (,@orgx-mcp--match-schema
                               :property (:type "string" :description "Property to set")
                               :value (:type "string" :description "New property value"))
                  :required ["file" "match_property" "match_value" "property" "value"])
  (orgx-mcp--entry-edit
   args '(:property :value)
   (lambda (pos) (orgx-entry-set-property (plist-get args :property)
                                          (plist-get args :value) pos))))

(mcpkit-register-tool 'org_heading_set_todo 'orgx
  :description "Set the TODO state of the heading whose match_property equals match_value."
  :input-schema `(:type "object"
                  :properties (,@orgx-mcp--match-schema
                               :state (:type "string" :description "TODO keyword, e.g. TODO or DONE")
                               :log_note (:type "string" :description "Required for a transition configured to log a note"))
                  :required ["file" "match_property" "match_value" "state"])
  (orgx-mcp--entry-edit
   args '(:state)
   (lambda (pos) (orgx-entry-set-todo (plist-get args :state) pos
                                    (plist-get args :log_note)))))

(mcpkit-register-tool 'org_heading_refresh_statistics 'orgx
  :description "Refresh native statistics within one unique subtree and its affected parents, then save through buffer hooks."
  :input-schema `(:type "object" :properties ,orgx-mcp--match-schema
                  :required ["file" "match_property" "match_value"])
  (orgx-mcp--entry-edit args nil
                        (lambda (pos) (orgx-entry-refresh-statistics pos))))

(mcpkit-register-tool 'org_heading_log_note 'orgx
  :description "Record execution progress as a native Org log note in the heading's LOGBOOK drawer, preserving its TODO state and body."
  :input-schema `(:type "object"
                        :properties (,@orgx-mcp--match-schema
                                     :note (:type "string" :description "Progress or finding to log"))
                        :required ["file" "match_property" "match_value" "note"])
  (orgx-mcp--entry-edit
   args '(:note)
   (lambda (pos) (orgx-entry-log-note (plist-get args :note) pos))))

(mcpkit-register-tool 'org_heading_append_note 'orgx
  :description "Append a timestamped bullet note to the body of the heading whose match_property equals match_value, after its drawers; optionally under a child heading."
  :input-schema `(:type "object"
                  :properties (,@orgx-mcp--match-schema
                               :note (:type "string" :description "Note text")
                               :target_section (:type "string"
                                                :description "Optional child heading title to append under (created if missing)"))
                  :required ["file" "match_property" "match_value" "note"])
  (orgx-mcp--entry-edit
   args '(:note)
   (lambda (pos)
     (let ((section (plist-get args :target_section)))
       (unless (or (null section) (stringp section))
         (error "`target_section' must be a string"))
       (orgx-entry-append-note (plist-get args :note) pos section)))))

(defun orgx-mcp--entry-json (entry file)
  "Convert ENTRY plist from `orgx-entry-get' into a JSON-safe plist for FILE."
  (let ((ht (make-hash-table :test #'equal)))
    (dolist (pair (plist-get entry :properties))
      (setf (map-elt ht (car pair)) (cdr pair)))
    (list :file file
          :heading (or (plist-get entry :heading) "")
          :todo (plist-get entry :todo)
          :properties ht
          :body (or (plist-get entry :body) "")
          :children (vconcat (mapcar (lambda (c) (orgx-mcp--entry-json c file))
                                     (plist-get entry :children))))))

(mcpkit-register-tool 'org_heading_get 'orgx
  :description "Get the details of the heading whose match_property equals match_value (heading, TODO state, properties, body, and children)."
  :input-schema `(:type "object"
                  :properties ,orgx-mcp--match-schema
                  :required ["file" "match_property" "match_value"])
  (orgx-mcp--entry-guard
    (orgx-mcp--string-args args '(:file :match_property :match_value))
    (let* ((file (orgx-bulk--check-file (plist-get args :file)))
           (enable-local-variables nil)
           (enable-dir-local-variables nil)
           (entry (orgx-entry-read-in-file
                   file (plist-get args :match_property) (plist-get args :match_value))))
      (orgx-mcp--entry-json entry file))))

(mcpkit-register-tool 'org_heading_edit 'orgx
  :description "Preview or apply a scoped body/title edit with expected prior content; preserves metadata, drawers and children. Preview defaults true; apply rejects unsaved buffers."
  :input-schema `(:type "object"
                  :properties (,@orgx-mcp--match-schema
                               :expected_body (:type "string" :description "Current trimmed direct body from org_heading_get")
                               :body (:type "string" :description "Replacement direct body, without children or metadata")
                               :expected_heading (:type "string" :description "Current title from org_heading_get")
                               :heading (:type "string" :description "Replacement heading title")
                               :preview (:type "boolean" :default t))
                  :required ["file" "match_property" "match_value"])
  (orgx-mcp--entry-guard
    (orgx-mcp--string-args args '(:file :match_property :match_value))
    (let ((enable-local-variables nil)
          (enable-dir-local-variables nil))
      (orgx-entry-edit-in-file
       (orgx-bulk--check-file (plist-get args :file))
       (plist-get args :match_property) (plist-get args :match_value)
       (plist-get args :expected_body) (plist-get args :body)
       (plist-get args :expected_heading) (plist-get args :heading)
       (if (plist-member args :preview) (eq t (plist-get args :preview)) t)))))

(mcpkit-register-tool 'org_question_create 'orgx
  :description "Create a native QUESTION child (tagged question) with an optional Context; Response is created when the question is resolved; question_id is its retry-safe CUSTOM_ID. Parent must be uniquely identified."
  :input-schema `(:type "object"
                  :properties (,@orgx-mcp--match-schema
                               :question_id (:type "string")
                               :question (:type "string")
                               :context (:type "string"))
                  :required ["file" "match_property" "match_value" "question_id" "question"])
  (orgx-mcp--entry-edit
   args '(:question_id :question)
   (lambda (position)
     (orgx-entry-create-question (plist-get args :question_id) (plist-get args :question)
                                (plist-get args :context) position))))

(mcpkit-register-tool 'org_question_resolve 'orgx
  :description "Write a substantive Response, preserve Context, log the resolution natively and verify ANSWERED. Repeated identical answers do not duplicate children or logs."
  :input-schema `(:type "object"
                  :properties (,@orgx-mcp--match-schema
                               :response (:type "string")
                               :log_note (:type "string")
                               :expected_response (:type "string"))
                  :required ["file" "match_property" "match_value" "response" "log_note" "expected_response"])
  (orgx-mcp--entry-edit
   args '(:response :log_note)
   (lambda (position)
     (unless (stringp (plist-get args :expected_response))
       (user-error "expected_response must be a string"))
     (orgx-entry-resolve-question (plist-get args :response) (plist-get args :log_note)
                                 (plist-get args :expected_response) position))))

;;; Filling

(mcpkit-register-tool 'org_lint_file 'orgx
  :async t
  :description "Read-only AST lint of one allowed Org file (up to 5 MiB), including unsaved text; returns bounded findings and unverified external targets."
  :input-schema '(:type "object"
                  :properties (:file (:type "string")
                               :limit (:type "integer" :minimum 1 :maximum 500))
                  :required ["file"])
  (let ((prep
         (orgx-mcp--entry-guard
           (orgx-mcp--string-args args '(:file))
           (let ((file (orgx-bulk--check-file (plist-get args :file)))
                 (limit (plist-get args :limit)))
             (when (and limit (not (and (integerp limit) (<= 1 limit 500))))
               (user-error "Limit must be between 1 and 500"))
             (list :file file :limit limit)))))
    (if (plist-get prep :error)
        (funcall done nil prep)
      (let* ((file (plist-get prep :file))
             (limit (plist-get prep :limit))
             (visiting (get-file-buffer file)))
        (if (and visiting (buffer-modified-p visiting))
            ;; Preserve unsaved live buffer text via synchronous in-session lint.
            (funcall done nil
                     (orgx-mcp--entry-guard
                       (let ((enable-local-variables nil)
                             (enable-dir-local-variables nil))
                         (orgx-lint-file file limit))))
          (orgx-mcp--run-batch-elisp-async
           '(progn
              (require 'orgx-maintenance)
              (let ((enable-local-variables nil)
                    (enable-dir-local-variables nil))
                (orgx-lint-file (plist-get input :file) (plist-get input :limit))))
           (lambda (err res)
             (if err
                 (funcall done nil (list :error err))
               (funcall done nil res)))
           (list :file file :limit limit)))))))

(mcpkit-register-tool 'org_fill_file 'orgx
  :description "Fill (re-wrap) paragraphs of FILE with Emacs' fill-paragraph, leaving headings, keywords, drawers and source/example blocks untouched, plus whatever other modes (e.g. markdown) have registered with orgx-fill. Saves unless DRY_RUN is true."
  :input-schema '(:type "object"
                  :properties (:file (:type "string" :description "Path to the file to fill")
                               :column (:type "integer" :description "Fill column, defaults to 72")
                               :dry_run (:type "boolean" :description "Report whether the file would change without writing"))
                  :required ["file"])
  (let ((res (orgx-fill-file (plist-get args :file)
                             (plist-get args :column)
                             (eq (plist-get args :dry_run) t))))
    (list :file (plist-get res :file)
          :changed (if (plist-get res :changed) t :false))))

(mcpkit-register-tool 'org_fill_custom_ids 'orgx
  :description "Assign slugged CUSTOM_ID properties to headings in FILE that lack one. Saves unless DRY_RUN is true; refuses buffers with unsaved changes."
  :input-schema '(:type "object"
                  :properties (:file (:type "string" :description "Org file to populate")
                               :scope (:type "string" :description "Scope: file (default)")
                               :only_todo (:type "boolean" :description "Only headings with a TODO keyword")
                               :prefix (:type "string" :description "Optional prefix for generated IDs")
                               :dry_run (:type "boolean" :description "Return proposed IDs without modifying the file"))
                  :required ["file"])
  (let* ((args (hitl-plan-mcp-denull args))
         (file (orgx-bulk--check-file (plist-get args :file)))
         (res (orgx-fill-custom-ids-in-file
               file
               :scope (or (plist-get args :scope) "file")
               :only-todo (eq (plist-get args :only_todo) t)
               :prefix (plist-get args :prefix)
               :dry-run (eq (plist-get args :dry_run) t))))
    (list :file (plist-get res :file)
          :changed (if (plist-get res :changed) t :false)
          :dry_run (if (plist-get res :dry_run) t :false)
          :assigned (vconcat (mapcar (lambda (pair)
                                       (list :heading (car pair) :custom_id (cdr pair)))
                                     (plist-get res :assigned))))))

;;; Diff-Apply Block and Review Loop Tools

(defun orgx-mcp--diff-match-prop (args)
  "Return the `:match_property' string from ARGS, defaulting to \"CUSTOM_ID\"."
  (let ((prop (plist-get args :match_property)))
    (if (and (stringp prop) (not (string-empty-p prop))) prop "CUSTOM_ID")))

(mcpkit-register-tool 'org_diff_block_status 'orgx
  :blocking t
  :description "Dry-run diff-apply blocks under a heading in FILE and return per-hunk statuses without modifying any target or creating buffers."
  :input-schema '(:type "object"
                  :properties (:file (:type "string" :description "Org note file containing the heading")
                               :match_property (:type "string" :description "Property identifying the heading (default CUSTOM_ID)")
                               :match_value (:type "string" :description "Property value identifying the heading")
                               :block_index (:type "integer" :description "Optional 0-based block index under the heading"))
                  :required ["file" "match_value"])
  (orgx-mcp--entry-guard
    (orgx-mcp--string-args args '(:file :match_value))
    (let* ((enable-local-variables nil)
           (enable-dir-local-variables nil)
           (hitl-plan-restricted t)
           (res (orgx-diff-block-status-in-file
                 (orgx-bulk--check-file (plist-get args :file))
                 (orgx-mcp--diff-match-prop args)
                 (plist-get args :match_value)
                 (plist-get args :block_index))))
      (list :file (plist-get res :file)
            :match_property (plist-get res :match_property)
            :match_value (plist-get res :match_value)
            :blocks
            (vconcat
             (mapcar
              (lambda (blk)
                (list :index (plist-get blk :index)
                      :clean (if (plist-get blk :clean) t :json-false)
                      :results
                      (vconcat
                       (mapcar (lambda (r)
                                 (list :hunk (plist-get r :index)
                                       :file (plist-get r :file)
                                       :status (symbol-name (plist-get r :status))
                                       :offset (or (plist-get r :offset) :null)))
                               (plist-get blk :results)))))
              (plist-get res :blocks)))))))

(mcpkit-register-tool 'org_diff_block_create 'orgx
  :description "Insert a diff-apply source block under a heading in FILE from target_file plus old_text/new_text or a raw diff. Never modifies target_file."
  :input-schema '(:type "object"
                  :properties (:file (:type "string" :description "Org note file where the block is inserted")
                               :match_property (:type "string" :description "Property identifying the heading (default CUSTOM_ID)")
                               :match_value (:type "string" :description "Property value identifying the heading")
                               :target_file (:type "string" :description "Target file the diff applies to")
                               :old_text (:type "string" :description "Original text in target_file")
                               :new_text (:type "string" :description "Replacement text")
                               :diff (:type "string" :description "Raw unified diff body (alternative to old_text/new_text)")
                               :dir (:type "string" :description "Optional :dir root for the block"))
                  :required ["file" "match_value" "target_file"])
  (orgx-mcp--entry-guard
    (orgx-mcp--string-args args '(:file :match_value :target_file))
    (let ((enable-local-variables nil)
          (enable-dir-local-variables nil))
      (orgx-diff-create-block-in-file
       (orgx-bulk--check-file (plist-get args :file))
       (orgx-mcp--diff-match-prop args)
       (plist-get args :match_value)
       (orgx-bulk--check-file (plist-get args :target_file))
       :old-text (plist-get args :old_text)
       :new-text (plist-get args :new_text)
       :diff (plist-get args :diff)
       :dir (plist-get args :dir)))))

(mcpkit-register-tool 'orgx_diff_plan_create 'orgx
  :description "Derive a restricted MCP-origin hitl review plan in the orgx-diff domain from editing-plan note FILE."
  :input-schema '(:type "object"
                  :properties (:file (:type "string" :description "Editing-plan Org file")
                               :description (:type "string" :description "Optional plan description")
                               :show (:type "boolean" :description "Open review buffer without selecting it (default true)"))
                  :required ["file"])
  (hitl-plan-mcp--guard
    (orgx-mcp--string-args args '(:file))
    (let ((file (file-truename (orgx-bulk--check-file (plist-get args :file)))))
      (if-let* ((existing (orgx-diff-find-active-plan file)))
          (progn
            (when (hitl-plan-mcp-show-p args)
              (hitl-plan-mcp--show existing))
            (hitl-plan-summary existing))
        (hitl-plan-mcp-create
         :domain "orgx-diff"
         :scope (list :file file)
         :ops '((:op "apply"))
         :description (or (plist-get args :description)
                          (format "Diff review: %s" (file-name-nondirectory file)))
         :show (plist-get args :show))))))

(mcpkit-register-tool 'orgx_diff_plan_status 'orgx
  :description "Return the current status and step details of an orgx-diff review plan."
  :input-schema '(:type "object"
                  :properties (:plan_id (:type "string" :description "Plan ID"))
                  :required ["plan_id"])
  (apply #'hitl-plan-mcp-status :domain "orgx-diff" args))

;;;###autoload
(defun orgx-mcp-provider ()
  "Register and return the Orgx MCP service name."
  (unless (mcpkit-get-service 'orgx)
    (mcpkit-register-service orgx-mcp-service))
  '(orgx))

;;;###autoload (add-hook 'mcpkit-provider-functions #'orgx-mcp-provider)

(provide 'orgx-mcp)
;;; orgx-mcp.el ends here
