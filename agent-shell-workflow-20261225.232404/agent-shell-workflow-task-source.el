;;; agent-shell-workflow-task-source.el --- Uniform task-source adapters -*- lexical-binding: t; -*-

;;; Commentary:
;; Normalized adapter protocol (`list-ready', `claim', `checkpoint',
;; `log-evidence', `complete', `block') over Org/Denote plans, Beads
;; (`bd'), and beads_rust (`br') issue trackers.  A SOURCE is a plist
;; such as (:backend org-denote :file PATH), (:backend beads :dir REPO),
;; or (:backend br :dir REPO).
;;
;; Org mutations use native Org APIs only.  Denote/orgx helpers are used
;; when present (`fboundp'), never required.  Load-time pure.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'org)
(require 'org-element)
(require 'seq)
(require 'subr-x)

(declare-function denote-mcp-plan-next-tasks "denote-workflow-plan" (file))
(declare-function denote-mcp-plan-update "denote-workflow-plan" (file &rest args))
(declare-function orgx-entry-log-note "orgx" (note &optional pos))
(declare-function orgx-entry-set-todo "orgx" (state &optional pos log-note))

(defvar agent-shell-workflow-task-source--backends nil
  "Alist mapping backend symbol to a plist of operation functions.")

(defvar agent-shell-workflow-task-beads-runner nil
  "Optional function (DIR ARGS) returning (:exit INT :output STRING).
When nil, `agent-shell-workflow-task-source--run-bd' is used.")

(defcustom agent-shell-workflow-task-source-bd-program "bd"
  "Executable name of the Beads CLI."
  :type 'string
  :group 'agent-shell-workflow)

(defvar agent-shell-workflow-task-br-runner nil
  "Optional function (DIR ARGS) returning (:exit INT :output STRING).
When nil, `agent-shell-workflow-task-source--run-br' is used.")

(defcustom agent-shell-workflow-task-source-br-program "br"
  "Executable name of the `beads_rust' (`br') CLI."
  :type 'string
  :group 'agent-shell-workflow)

;;; Registry

(defun agent-shell-workflow-task-source-register (backend ops)
  "Register BACKEND symbol with OPS plist of operation functions.
OPS keys: `:list-ready', `:claim', `:checkpoint', `:log-evidence',
`:complete', `:block'.  Each takes the source plist first."
  (setf (map-elt agent-shell-workflow-task-source--backends backend) ops)
  backend)

(defun agent-shell-workflow-task-source--op (source op)
  "Return operation function OP for SOURCE's backend, or signal."
  (let* ((backend (plist-get source :backend))
         (ops (map-elt agent-shell-workflow-task-source--backends backend)))
    (unless ops
      (user-error "Unknown task-source backend: %S" backend))
    (or (plist-get ops op)
        (user-error "Backend %S lacks operation %S" backend op))))

(defun agent-shell-workflow-task-detect-source (dir &optional note-or-file)
  "Return a source plist for DIR, preferring NOTE-OR-FILE when it is Org."
  (cond
   ((and (stringp note-or-file) (file-regular-p note-or-file)
         (string-suffix-p ".org" note-or-file))
    (list :backend 'org-denote :file (expand-file-name note-or-file)))
   ((and (stringp dir) (file-directory-p (expand-file-name ".beads" dir)))
    (list :backend (agent-shell-workflow-task-source--detect-beads-backend)
          :dir (expand-file-name dir)))
   (t nil)))

(defun agent-shell-workflow-task-source--detect-beads-backend ()
  "Return `br' when only the `br' executable is available, else `beads'."
  (if (and (not (executable-find agent-shell-workflow-task-source-bd-program))
           (executable-find agent-shell-workflow-task-source-br-program))
      'br
    'beads))

;;; Public uniform API

(cl-defun agent-shell-workflow-task-list-ready (source &key filter)
  "Return ready tasks from SOURCE, optionally narrowed by FILTER predicate."
  (let ((res (funcall (agent-shell-workflow-task-source--op source :list-ready)
                      source)))
    (if (and filter (plist-get res :ok))
        (plist-put (copy-sequence res) :tasks
                   (seq-filter filter (plist-get res :tasks)))
      res)))

(cl-defun agent-shell-workflow-task-claim (source task-ref &key actor session-id)
  "Claim TASK-REF in SOURCE for ACTOR and optional SESSION-ID."
  (funcall (agent-shell-workflow-task-source--op source :claim)
           source task-ref actor session-id))

(cl-defun agent-shell-workflow-task-checkpoint (source task-ref checkpoint
                                                       &key note)
  "Record CHECKPOINT (string or plist) for TASK-REF in SOURCE with NOTE."
  (funcall (agent-shell-workflow-task-source--op source :checkpoint)
           source task-ref
           (concat (or note "")
                   (if (stringp checkpoint)
                       checkpoint
                     (prin1-to-string checkpoint)))))

(defun agent-shell-workflow-task-log-evidence (source task-ref evidence)
  "Log verification EVIDENCE text for TASK-REF in SOURCE."
  (funcall (agent-shell-workflow-task-source--op source :log-evidence)
           source task-ref evidence))

(cl-defun agent-shell-workflow-task-complete (source task-ref &key summary evidence)
  "Complete TASK-REF in SOURCE with SUMMARY and optional EVIDENCE."
  (when evidence
    (agent-shell-workflow-task-log-evidence source task-ref evidence))
  (funcall (agent-shell-workflow-task-source--op source :complete)
           source task-ref summary))

(cl-defun agent-shell-workflow-task-block (source task-ref reason &key evidence)
  "Block TASK-REF in SOURCE with REASON and optional EVIDENCE."
  (when evidence
    (agent-shell-workflow-task-log-evidence source task-ref evidence))
  (funcall (agent-shell-workflow-task-source--op source :block)
           source task-ref reason))

;;; Org / Denote backend

(defun agent-shell-workflow-task-source--org-denote-links ()
  "Return denote IDs linked within the narrowed subtree at point."
  (save-restriction
    (org-narrow-to-subtree)
    (org-element-map (org-element-parse-buffer) 'link
      (lambda (link)
        (let ((type (org-element-property :type link))
              (raw (org-element-property :raw-link link)))
          (cond
           ((equal type "denote") (org-element-property :path link))
           ((and (stringp raw) (string-prefix-p "denote:" raw))
            (substring raw 7))))))))

(defun agent-shell-workflow-task-source--org-task-at-point ()
  "Return normalized task plist for the heading at point, or nil."
  (when-let* ((id (or (org-entry-get nil "CUSTOM_ID")
                      (org-entry-get nil "ID"))))
    (list :id id
          :title (org-get-heading t t t t)
          :status (org-get-todo-state)
          :model-tier (org-entry-get nil "MODEL_TIER")
          :verify-command (org-entry-get nil "VERIFY_COMMAND")
          :runtime (org-entry-get nil "RUNTIME")
          :denote-links (agent-shell-workflow-task-source--org-denote-links))))

(defmacro agent-shell-workflow-task-source--with-org (file &rest body)
  "Run BODY in an Org buffer visiting FILE, saving it silently when modified."
  (declare (indent 1))
  (let ((buf (make-symbol "buf")))
    `(let* ((,buf (find-file-noselect ,file))
            (save-silently t))
       (with-current-buffer ,buf
         (unless (derived-mode-p 'org-mode)
           (delay-mode-hooks (org-mode)))
         (prog1 (save-excursion (save-restriction (widen) ,@body))
           (when (buffer-modified-p)
             (save-buffer)))))))

(defun agent-shell-workflow-task-source--org-goto (task-ref)
  "Move point to heading whose CUSTOM_ID or ID is TASK-REF; return non-nil."
  (goto-char (point-min))
  (let ((found nil))
    (org-map-entries
     (lambda ()
       (when (and (not found)
                  (member task-ref (list (org-entry-get nil "CUSTOM_ID")
                                         (org-entry-get nil "ID"))))
         (setq found (point))))
     nil 'file)
    (when found
      (goto-char found)
      t)))

(defun agent-shell-workflow-task-source--org-log (text)
  "Insert a native Org log item with TEXT at the current heading's log spot."
  (if (fboundp 'orgx-entry-log-note)
      (orgx-entry-log-note text)
    (let ((org-log-into-drawer "LOGBOOK"))
      (goto-char (org-log-beginning t))
      (insert (format "- Note taken on %s \\\\\n  %s\n"
                      (format-time-string (org-time-stamp-format t t))
                      (replace-regexp-in-string "\n" "\n  " text))))))

(defun agent-shell-workflow-task-source--org-mutate (source task-ref fn)
  "Apply FN at TASK-REF heading in SOURCE's file; return result plist."
  (agent-shell-workflow-task-source--with-org (plist-get source :file)
    (if (agent-shell-workflow-task-source--org-goto task-ref)
        (progn (funcall fn) (list :ok t :id task-ref))
      (list :ok nil :id task-ref :reason "task-not-found"))))

(defun agent-shell-workflow-task-source--org-set-state (state)
  "Set TODO STATE at point without interactive logging prompts."
  (let ((org-log-done nil)
        (org-todo-log-states nil))
    (cond
     ((fboundp 'orgx-entry-set-todo)
      (orgx-entry-set-todo state (point)))
     ((member state org-todo-keywords-1)
      (org-todo state))
     (t
      (let ((org-todo-keywords
             (list (cons 'sequence
                         (append '("TODO" "INPROGRESS" "BLOCKED" "HOLD" "|")
                                 '("DONE" "INCOMPLETE" "SKIPPED" "CANCELED"))))))
        (org-set-regexps-and-options)
        (org-todo state))))))

(defun agent-shell-workflow-task-source--org-list-ready (source)
  "List ready TODO tasks in SOURCE's Org file with task metadata."
  (let* ((file (plist-get source :file))
         (plan-res (and (fboundp 'denote-mcp-plan-next-tasks)
                        (ignore-errors (denote-mcp-plan-next-tasks file))))
         (ready-ids (when (plist-get plan-res :ready)
                      (seq-map (lambda (item) (plist-get item :id))
                               (plist-get plan-res :ready))))
         (tasks nil))
    (agent-shell-workflow-task-source--with-org file
      (org-map-entries
       (lambda ()
         (when (equal (org-get-todo-state) "TODO")
           (when-let* ((task (agent-shell-workflow-task-source--org-task-at-point)))
             (when (or (null ready-ids)
                       (member (plist-get task :id) ready-ids))
               (push task tasks)))))
       nil 'file))
    (list :ok t :tasks (nreverse tasks))))

(defun agent-shell-workflow-task-source--org-claim (source ref actor session-id)
  "Claim REF in SOURCE by moving to INPROGRESS and logging ACTOR/SESSION-ID."
  (agent-shell-workflow-task-source--org-mutate
   source ref
   (lambda ()
     (agent-shell-workflow-task-source--org-set-state "INPROGRESS")
     (agent-shell-workflow-task-source--org-log
      (format "Claimed by %s (session %s)" (or actor "agent")
              (or session-id "n/a"))))))

(defun agent-shell-workflow-task-source--org-log-op (source ref text)
  "Log TEXT on REF in SOURCE."
  (agent-shell-workflow-task-source--org-mutate
   source ref
   (lambda () (agent-shell-workflow-task-source--org-log text))))

(defun agent-shell-workflow-task-source--org-complete (source ref summary)
  "Mark REF DONE in SOURCE and log SUMMARY."
  (agent-shell-workflow-task-source--org-mutate
   source ref
   (lambda ()
     (agent-shell-workflow-task-source--org-set-state "DONE")
     (when summary
       (agent-shell-workflow-task-source--org-log summary)))))

(defun agent-shell-workflow-task-source--org-block (source ref reason)
  "Mark REF BLOCKED in SOURCE and log REASON."
  (agent-shell-workflow-task-source--org-mutate
   source ref
   (lambda ()
     (agent-shell-workflow-task-source--org-set-state "BLOCKED")
     (agent-shell-workflow-task-source--org-log
      (format "Blocked: %s" reason)))))

;;; Beads (`bd') and beads_rust (`br') backends

(defun agent-shell-workflow-task-source--run-bd (dir args)
  "Run bd with ARGS in DIR; return (:exit INT :output STRING)."
  (with-temp-buffer
    (let ((code (apply #'call-process
                       agent-shell-workflow-task-source-bd-program nil t nil
                       "-C" dir args)))
      (list :exit code :output (buffer-string)))))

(defun agent-shell-workflow-task-source--run-br (dir args)
  "Run br with ARGS in DIR with color disabled.
Return (:exit INT :output STRING)."
  (let ((default-directory (file-name-as-directory dir))
        (process-environment (cons "NO_COLOR=1" process-environment)))
    (with-temp-buffer
      (let ((code (apply #'call-process
                         agent-shell-workflow-task-source-br-program
                         nil t nil args)))
        (list :exit code :output (buffer-string))))))

(defun agent-shell-workflow-task-source--cli-preflight
    (source program runner not-found-reason)
  "Return nil when SOURCE's Beads CLI setup is usable, else an error plist.
PROGRAM is the executable name, RUNNER is an optional mock function, and
NOT-FOUND-REASON is returned when PROGRAM cannot be found."
  (let ((dir (plist-get source :dir)))
    (cond
     ((and (null runner) (not (executable-find program)))
      (list :ok nil :reason not-found-reason
            :error (format "%s executable not found" program)))
     ((not (and dir (file-directory-p (expand-file-name ".beads" dir))))
      (list :ok nil :reason "beads-not-initialized"
            :error (format "No .beads directory under %s" dir))))))

(defun agent-shell-workflow-task-source--cli-run
    (source program default-runner custom-runner
            not-found-reason fail-reason args)
  "Run ARGS plus --json for SOURCE using CUSTOM-RUNNER or DEFAULT-RUNNER.
PROGRAM, NOT-FOUND-REASON, and FAIL-REASON label preflight and exit errors."
  (or (agent-shell-workflow-task-source--cli-preflight
       source program custom-runner not-found-reason)
      (let* ((dir (plist-get source :dir))
             (runner (or custom-runner default-runner))
             (res (funcall runner dir (append args (list "--json"))))
             (out (string-trim (or (plist-get res :output) ""))))
        (if (not (eql (plist-get res :exit) 0))
            (list :ok nil :reason fail-reason :error out)
          (condition-case nil
              (list :ok t :data (unless (string-empty-p out)
                                  (json-parse-string
                                   out :object-type 'alist :array-type 'list
                                   :null-object nil :false-object nil)))
            (error (list :ok t :data out)))))))

(defun agent-shell-workflow-task-source--beads-run (source args)
  "Run bd ARGS plus --json for SOURCE; return (:ok BOOL :data X ...)."
  (agent-shell-workflow-task-source--cli-run
   source
   agent-shell-workflow-task-source-bd-program
   #'agent-shell-workflow-task-source--run-bd
   agent-shell-workflow-task-beads-runner
   "bd-not-found"
   "bd-failed"
   args))

(defun agent-shell-workflow-task-source--br-run (source args)
  "Run br ARGS plus --json for SOURCE; return (:ok BOOL :data X ...)."
  (agent-shell-workflow-task-source--cli-run
   source
   agent-shell-workflow-task-source-br-program
   #'agent-shell-workflow-task-source--run-br
   agent-shell-workflow-task-br-runner
   "br-not-found"
   "br-failed"
   args))

(defun agent-shell-workflow-task-source--beads-label-value (labels prefixes)
  "Return value of first label in LABELS starting with one of PREFIXES."
  (seq-some (lambda (label)
              (seq-some (lambda (p)
                          (when (string-prefix-p p label)
                            (substring label (length p))))
                        prefixes))
            labels))

(defun agent-shell-workflow-task-source--beads-task (issue)
  "Normalize Beads ISSUE alist into a task plist."
  (let ((labels (map-elt issue 'labels)))
    (list :id (map-elt issue 'id)
          :title (map-elt issue 'title)
          :status (map-elt issue 'status)
          :model-tier (agent-shell-workflow-task-source--beads-label-value
                       labels '("tier:" "model-tier:"))
          :denote-links (seq-keep
                         (lambda (l)
                           (when (string-prefix-p "denote:" l)
                             (substring l 7)))
                         labels))))

(defun agent-shell-workflow-task-source--make-beads-ops (run-fn comment-args-fn)
  "Build a task-source ops plist using RUN-FN and COMMENT-ARGS-FN.
COMMENT-ARGS-FN receives (REF TEXT) and returns CLI arguments."
  (list
   :list-ready
   (lambda (source)
     (let ((res (funcall run-fn source '("ready"))))
       (if (plist-get res :ok)
           (list :ok t
                 :tasks (seq-map #'agent-shell-workflow-task-source--beads-task
                                 (plist-get res :data)))
         res)))
   :claim
   (lambda (source ref actor _session)
     (funcall run-fn source
              (append (list "update" ref "--claim")
                      (when actor (list "--assignee" actor)))))
   :checkpoint
   (lambda (source ref text)
     (funcall run-fn source (list "update" ref "--append-notes" text)))
   :log-evidence
   (lambda (source ref text)
     (funcall run-fn source (funcall comment-args-fn ref text)))
   :complete
   (lambda (source ref summary)
     (funcall run-fn source
              (append (list "close" ref)
                      (when summary (list "--reason" summary)))))
   :block
   (lambda (source ref reason)
     (funcall run-fn source
              (list "update" ref "--status" "blocked" "--append-notes" reason)))))

;;; Built-in backend registration (explicit; call once)

;;;###autoload
(defun agent-shell-workflow-task-source-register-builtin ()
  "Register the built-in `org-denote', `beads', and `br' backends."
  (agent-shell-workflow-task-source-register
   'org-denote
   (list :list-ready #'agent-shell-workflow-task-source--org-list-ready
         :claim #'agent-shell-workflow-task-source--org-claim
         :checkpoint #'agent-shell-workflow-task-source--org-log-op
         :log-evidence #'agent-shell-workflow-task-source--org-log-op
         :complete #'agent-shell-workflow-task-source--org-complete
         :block #'agent-shell-workflow-task-source--org-block))
  (agent-shell-workflow-task-source-register
   'beads
   (agent-shell-workflow-task-source--make-beads-ops
    #'agent-shell-workflow-task-source--beads-run
    (lambda (ref text) (list "comments" "add" ref text))))
  (agent-shell-workflow-task-source-register
   'br
   (agent-shell-workflow-task-source--make-beads-ops
    #'agent-shell-workflow-task-source--br-run
    (lambda (ref text) (list "comments" "add" ref "--message" text))))
  t)

(provide 'agent-shell-workflow-task-source)
;; Local Variables:
;; package-lint-main-file: "agent-shell-workflow.el"
;; End:
;;; agent-shell-workflow-task-source.el ends here
