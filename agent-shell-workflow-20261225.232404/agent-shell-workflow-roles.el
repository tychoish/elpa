;;; agent-shell-workflow-roles.el --- Fleet role contracts -*- lexical-binding: t; -*-

;;; Commentary:
;; Role definitions (`front-desk', `orchestrator', `leaf', `leaf-readonly'),
;; capability validation, direct-dispatcher bypass routing, compact
;; fleet-digest formatting (strictly omitting raw leaf transcripts), and
;; Front Desk context rollover keyed off normalized runtime usage.
;;
;; Load-time pure: starts no timers, buffers, or external processes.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(declare-function agent-shell-queue-runtime-usage
                  "agent-shell-queue-runtime" (buf))

;;; Customization and Role Specs

(defcustom agent-shell-workflow-roles-rollover-percent 70.0
  "Context utilization percentage at which Front Desk rolls over."
  :type 'number
  :group 'agent-shell-workflow)

(defcustom agent-shell-workflow-roles-digest-max-chars 4000
  "Maximum character length of generated fleet status digests."
  :type 'integer
  :group 'agent-shell-workflow)

(defconst agent-shell-workflow-role-specs
  '((front-desk
     :permission-profile front-desk
     :default-model-tier balanced
     :can-edit nil
     :can-execute-shell nil
     :distribute-only nil
     :rollover-context-percent 70.0
     :allowed-mcp-tools ("asq_list_items" "asq_get_item" "asq_enqueue"
                         "asq_interject" "asq_train_list" "asq_train_status"
                         "asq_train_control" "asq_session_status"
                         "asq_dispatch_task" "asq_steer_session"))
    (orchestrator
     :permission-profile orchestrator
     :default-model-tier deep
     :can-edit nil
     :can-execute-shell nil
     :distribute-only t
     :rollover-context-percent 60.0
     :allowed-mcp-tools ("asq_spawn_session" "asq_dispatch_task"
                         "asq_steer_session" "asq_session_status"
                         "asq_train_list" "asq_train_status"
                         "asq_train_propose_tasks" "denote_next_tasks"
                         "denote_update_note"))
    (leaf
     :permission-profile leaf-worktree
     :default-model-tier balanced
     :can-edit t
     :can-execute-shell t
     :distribute-only nil
     :rollover-context-percent nil
     :allowed-mcp-tools ("asq_result_submit" "asq_event_publish"))
    (leaf-readonly
     :permission-profile leaf-readonly
     :default-model-tier fast
     :can-edit nil
     :can-execute-shell nil
     :distribute-only nil
     :rollover-context-percent nil
     :allowed-mcp-tools ("asq_result_submit" "asq_event_publish")))
  "Declarative role contract specifications for the three-tier fleet.")

;;; Role Lookup and Capability Checks

(defun agent-shell-workflow-role-get (role)
  "Return role contract plist for ROLE symbol or string, or nil."
  (let ((sym (cond
              ((symbolp role) role)
              ((and (stringp role) (not (string-empty-p role))) (intern role)))))
    (and sym (cdr (assq sym agent-shell-workflow-role-specs)))))

(defun agent-shell-workflow-role-validate-capability (role action)
  "Validate whether ROLE may perform ACTION (`edit', `shell', or tool string).
Returns plist (:allowed BOOL :reason STR)."
  (let ((spec (agent-shell-workflow-role-get role)))
    (cond
     ((null spec)
      (list :allowed nil :reason (format "unknown-role:%S" role)))
     ((eq action 'edit)
      (if (plist-get spec :can-edit)
          (list :allowed t :reason "edit-allowed")
        (list :allowed nil :reason (format "role-forbids-edit:%s" role))))
     ((eq action 'shell)
      (if (plist-get spec :can-execute-shell)
          (list :allowed t :reason "shell-allowed")
        (list :allowed nil :reason (format "role-forbids-shell:%s" role))))
     ((stringp action)
      (if (member action (plist-get spec :allowed-mcp-tools))
          (list :allowed t :reason "tool-allowed")
        (list :allowed nil :reason (format "role-forbids-tool:%s" action))))
     (t
      (list :allowed nil :reason (format "unknown-action:%S" action))))))

;;; Routing Policy (Three-Tier Hop Tax Mitigation)

(defun agent-shell-workflow-role-routing-mode (task-spec)
  "Choose `direct-dispatcher' or `llm-orchestrator' for TASK-SPEC plist.
Concrete single-step tasks bypass an LLM Orchestrator hop."
  (let ((needs-decomp (plist-get task-spec :needs-decomposition))
        (triage-p (plist-get task-spec :failure-triage))
        (ambiguous-p (plist-get task-spec :ambiguous-scope))
        (has-objective (and (stringp (plist-get task-spec :objective))
                            (not (string-empty-p (plist-get task-spec :objective)))))
        (has-target (or (plist-get task-spec :directory)
                        (plist-get task-spec :file-slices)
                        (plist-get task-spec :verify-command))))
    (if (and (not needs-decomp)
             (not triage-p)
             (not ambiguous-p)
             has-objective
             has-target)
        'direct-dispatcher
      'llm-orchestrator)))

;;; Compact Fleet Status Digest (Zero Raw Leaf Transcripts)

(defun agent-shell-workflow-roles--format-session-line (session)
  "Format one fleet SESSION plist without raw transcript fields."
  (let ((usage (plist-get session :usage)))
    (format "- [%s] %s (%s) inst=%s model=%s status=%s ctx=%.0f%% cost=$%.2f"
            (or (plist-get session :role) "?")
            (or (plist-get session :session-id) "?")
            (or (plist-get session :runtime) 'agent-shell)
            (or (plist-get session :instance-id) "-")
            (or (plist-get session :model-id) "-")
            (or (plist-get session :status) "-")
            (float (or (plist-get usage :context-percent) 0.0))
            (float (or (plist-get usage :cost-usd) 0.0)))))

(defun agent-shell-workflow-roles--format-train-line (train)
  "Format one durable TRAIN summary line."
  (format "- train %s state=%s rev=%s tasks=%d"
          (or (plist-get train :id) "?")
          (or (plist-get train :state) "?")
          (or (plist-get train :revision) 0)
          (length (plist-get train :tasks))))

(cl-defun agent-shell-workflow-roles-build-fleet-digest
    (snapshot &key max-chars)
  "Render a bounded plain-text fleet digest from SNAPSHOT plist.
Strictly omits `:transcript' and `:raw-output' fields and truncates cleanly
to MAX-CHARS (default `agent-shell-workflow-roles-digest-max-chars')."
  (let* ((limit (or max-chars agent-shell-workflow-roles-digest-max-chars))
         (sessions (plist-get snapshot :sessions))
         (trains (plist-get snapshot :trains))
         (leases (plist-get snapshot :leases))
         (instances (plist-get snapshot :instances))
         (header (format "Fleet Digest: %d sessions, %d trains, %d leases, %d instances"
                         (length sessions)
                         (length trains)
                         (length leases)
                         (length instances)))
         (lines (append
                 (list header)
                 (when sessions
                   (cons "Sessions:"
                         (seq-map #'agent-shell-workflow-roles--format-session-line
                                  sessions)))
                 (when trains
                   (cons "Trains:"
                         (seq-map #'agent-shell-workflow-roles--format-train-line
                                  trains)))))
         (text (string-join lines "\n")))
    (if (> (length text) limit)
        (concat (substring text 0 (max 0 (- limit 15))) "\n[...truncated]")
      text)))

;;; Front Desk Context Rollover

(cl-defun agent-shell-workflow-roles-check-rollover
    (session-or-buf &key threshold usage-fn)
  "Check whether SESSION-OR-BUF should roll over based on context percentage.
Uses normalized USAGE-FN (defaults to `agent-shell-queue-runtime-usage').
Returns plist (:rollover-needed BOOL :context-percent NUM :threshold NUM)."
  (let* ((thresh (or threshold agent-shell-workflow-roles-rollover-percent))
         (usage (cond
                 ((functionp usage-fn) (funcall usage-fn session-or-buf))
                 ((and (bufferp session-or-buf)
                       (fboundp 'agent-shell-queue-runtime-usage))
                  (agent-shell-queue-runtime-usage session-or-buf))
                 ((listp session-or-buf)
                  (or (plist-get session-or-buf :usage) session-or-buf))))
         (ctx-pct (float (or (plist-get usage :context-percent)
                             (let ((used (or (plist-get usage :context-used) 0))
                                   (size (or (plist-get usage :context-size) 0)))
                               (if (> size 0)
                                   (/ (* 100.0 used) size)
                                 0.0))))))
    (list :rollover-needed (>= ctx-pct thresh)
          :context-percent ctx-pct
          :threshold thresh)))

(cl-defun agent-shell-workflow-roles-perform-rollover
    (session-id snapshot &key checkpoint-fn spawn-fn max-chars)
  "Snapshot a compact digest for SESSION-ID and spawn a replacement Front Desk.
Returns plist (:ok BOOL :previous-session-id STR :digest STR
:checkpoint ANY :new-session ANY)."
  (let* ((digest (agent-shell-workflow-roles-build-fleet-digest
                  snapshot :max-chars max-chars))
         (ckpt (when (functionp checkpoint-fn)
                 (funcall checkpoint-fn session-id digest)))
         (new-sess (when (functionp spawn-fn)
                     (funcall spawn-fn
                              (list :role 'front-desk
                                    :previous-session-id session-id
                                    :digest digest)))))
    (list :ok t
          :previous-session-id session-id
          :digest digest
          :checkpoint ckpt
          :new-session new-sess)))

(cl-defun agent-shell-workflow-roles-system-prompt
    (role &key digest denote-links)
  "Build compact system prompt framing for ROLE with optional DIGEST and links."
  (let* ((spec (agent-shell-workflow-role-get role))
         (role-desc
          (pcase role
            ('front-desk
             (concat "You are the Front Desk agent. Translate human steering "
                     "into queue/train mutations and report compact status "
                     "digests. Never edit repository files or run builds."))
            ('orchestrator
             (concat "You are the Orchestrator agent. Decompose ambiguous "
                     "work, triage failures, and dispatch leaf sessions via "
                     "MCP. Never edit files or execute shell commands."))
            ('leaf-readonly
             (concat "You are a read-only Leaf agent. Inspect context, "
                     "review or analyze within scope, and submit structured "
                     "results."))
            (_
             (concat "You are a scoped Leaf agent. Execute only the assigned "
                     "task inside your worktree, verify, and submit a "
                     "structured result."))))
         (tools (plist-get spec :allowed-mcp-tools))
         (parts (delq nil
                      (list role-desc
                            (when tools
                              (format "Permitted MCP tools: %s"
                                      (string-join tools ", ")))
                            (when denote-links
                              (format "Denote context: %s"
                                      (mapconcat (lambda (id)
                                                   (format "denote:%s" id))
                                                 denote-links ", ")))
                            (when digest
                              (concat "Current fleet snapshot:\n" digest))))))
    (string-join parts "\n\n")))

(provide 'agent-shell-workflow-roles)
;; Local Variables:
;; package-lint-main-file: "agent-shell-workflow.el"
;; End:
;;; agent-shell-workflow-roles.el ends here