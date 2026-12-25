;;; agent-shell-workflow-train.el --- Reusable workflow train templates -*- lexical-binding: t; -*-

;;; Commentary:
;; Versioned workflow templates, frozen train instantiation, named continuation
;; registry, pure-data plan-to-template preview/registration, immutable handoff
;; checkpoints, and MCP prompt delivery bridge for `agent-shell-workflow'.
;;
;; Load-time pure: starts no timers, daemons, or agent work on `require'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'json)
(require 'agent-shell-workflow-train-contract)

(declare-function agent-shell-queue-train-create "agent-shell-queue-train" (&rest args))
(declare-function agent-shell-queue-train-dag-cycle-p "agent-shell-queue-train-contract" (adjacency))
(declare-function mcpkit-register-prompt "mcpkit" (name service &rest plist))
(declare-function agent-shell-workflow-task-log-evidence
                  "agent-shell-workflow-task-source" (source task-ref evidence))
(declare-function agent-shell-workflow-task-complete
                  "agent-shell-workflow-task-source" (source task-ref &rest args))
(declare-function agent-shell-workflow-task-block
                  "agent-shell-workflow-task-source" (source task-ref reason &rest args))
(declare-function agent-shell-workflow-task-checkpoint
                  "agent-shell-workflow-task-source" (source task-ref checkpoint &rest args))

(defcustom agent-shell-workflow-train-handoff-max-bytes 8192
  "Maximum serialized byte size permitted for compact leaf handoff packets."
  :type 'integer
  :group 'agent-shell-workflow)

;;; Registries

(defvar agent-shell-workflow-train--templates (make-hash-table :test #'equal)
  "Map of (TEMPLATE-ID . VERSION) to immutable template spec plist.")

(defvar agent-shell-workflow-train--continuations (make-hash-table :test #'equal)
  "Map of (HANDLER-NAME . VERSION) to continuation function.")

;;; Template Registration and Lookup

(defun agent-shell-workflow-train-register-template (spec)
  "Validate and register versioned workflow template SPEC plist.
Returns the frozen copy stored in the registry."
  (let ((check (agent-shell-workflow-train-validate-template spec)))
    (unless (plist-get check :ok)
      (user-error "Invalid workflow template: %s"
                  (string-join (plist-get check :errors) "; ")))
    (let* ((id (plist-get spec :id))
           (ver (plist-get spec :version))
           (frozen (copy-tree spec)))
      (setf (map-elt agent-shell-workflow-train--templates (cons id ver)) frozen)
      frozen)))

(defun agent-shell-workflow-train-get-template (id &optional version)
  "Return registered template for ID at VERSION (or highest registered version)."
  (if version
      (map-elt agent-shell-workflow-train--templates (cons id version))
    (let ((best-ver 0)
          (best-spec nil))
      (map-do (lambda (k v)
                (when (and (eq (car k) id) (> (cdr k) best-ver))
                  (setq best-ver (cdr k)
                        best-spec v)))
              agent-shell-workflow-train--templates)
      best-spec)))

(defun agent-shell-workflow-train-list-templates ()
  "Return list of all registered versioned workflow template specs."
  (let (out)
    (map-do (lambda (_k v) (push v out)) agent-shell-workflow-train--templates)
    (nreverse out)))

;;; Named Versioned Continuations

(defun agent-shell-workflow-train-register-continuation (name version handler)
  "Register continuation HANDLER under NAME and positive integer VERSION."
  (unless (and (symbolp name) (integerp version) (> version 0) (functionp handler))
    (user-error "Continuation requires symbol NAME, positive VERSION, and function HANDLER"))
  (setf (map-elt agent-shell-workflow-train--continuations (cons name version)) handler))

(defun agent-shell-workflow-train-resolve-continuation (name version)
  "Resolve registered continuation handler for NAME and VERSION.
Signals an error with migration guidance if the handler is not registered."
  (or (map-elt agent-shell-workflow-train--continuations (cons name version))
      (error "Unknown continuation handler %S v%S; register or migrate train before resuming"
             name version)))

;;; Immutable Handoff Checkpoints

(defun agent-shell-workflow-train--compact-outcomes (outcomes max-items)
  "Keep at most MAX-ITEMS entries from OUTCOMES, preserving summary keys."
  (when outcomes
    (seq-take outcomes (max 0 max-items))))

(cl-defun agent-shell-workflow-train-build-handoff
    (train task &key objective expected-revision artifacts previous-outcomes
           denote-links task-source-ref file-slices verify-command
           model-tier permission-profile runtime max-bytes
           require-verify-command)
  "Build and validate an immutable worker handoff checkpoint for TRAIN and TASK."
  (let* ((limits (plist-get train :limits))
         (usage (plist-get train :usage))
         (def (plist-get train :definition))
         (eff-links (or denote-links
                        (plist-get task :denote-links)
                        (when-let* ((nid (plist-get def :source-note-id)))
                          (list nid))))
         (eff-verify (or verify-command (plist-get task :verify-command)))
         (eff-bytes (or max-bytes agent-shell-workflow-train-handoff-max-bytes))
         (remaining
          (list :max-turns (max 0 (- (or (plist-get limits :max-turns) 0)
                                     (or (plist-get usage :turns) 0)))
                :max-retries (max 0 (- (or (plist-get limits :max-retries) 0)
                                       (or (plist-get usage :retries) 0)))
                :max-duration (or (plist-get limits :max-duration) 0)))
         (checkpoint
          (list :schema-version agent-shell-workflow-train-contract-version
                :train-id (plist-get train :id)
                :task-id (plist-get task :id)
                :objective (or objective (plist-get task :objective)
                               (format "Execute task %s" (plist-get task :id)))
                :resource (plist-get train :resource)
                :expected-revision (or expected-revision (plist-get train :revision))
                :artifacts artifacts
                :previous-outcomes (agent-shell-workflow-train--compact-outcomes
                                    previous-outcomes 5)
                :denote-links eff-links
                :task-source-ref (or task-source-ref (plist-get task :task-source-ref))
                :file-slices (or file-slices (plist-get task :file-slices))
                :verify-command eff-verify
                :model-tier (or model-tier (plist-get task :model-tier))
                :permission-profile (or permission-profile
                                        (plist-get task :permission-profile))
                :runtime (or runtime (plist-get task :runtime))
                :authorization (plist-get train :authorization)
                :remaining-limits remaining
                :deadline (plist-get train :deadline))))
    (when (and (> (string-bytes (prin1-to-string checkpoint)) eff-bytes)
               (plist-get checkpoint :previous-outcomes))
      (setq checkpoint (plist-put checkpoint :previous-outcomes
                                  (agent-shell-workflow-train--compact-outcomes
                                   (plist-get checkpoint :previous-outcomes) 1))))
    (let ((check (agent-shell-workflow-train-validate-handoff
                  checkpoint
                  (list :max-bytes eff-bytes
                        :require-verify-command require-verify-command))))
      (unless (plist-get check :ok)
        (error "Invalid handoff checkpoint: %s"
               (string-join (plist-get check :errors) "; ")))
      checkpoint)))

(defun agent-shell-workflow-train-format-handoff-prompt (checkpoint)
  "Render compact leaf execution prompt from validated CHECKPOINT plist."
  (let* ((links (plist-get checkpoint :denote-links))
         (slices (plist-get checkpoint :file-slices))
         (verify (plist-get checkpoint :verify-command))
         (rem (plist-get checkpoint :remaining-limits))
         (parts (delq nil
                      (list
                       (format "Task: %s (train %s, rev %s)"
                               (plist-get checkpoint :task-id)
                               (plist-get checkpoint :train-id)
                               (plist-get checkpoint :expected-revision))
                       (format "Objective: %s" (plist-get checkpoint :objective))
                       (format "Resource: %s" (plist-get checkpoint :resource))
                       (when links
                         (format "Context: %s"
                                 (mapconcat (lambda (id) (format "denote:%s" id))
                                            links ", ")))
                       (when slices
                         (format "Files: %s"
                                 (mapconcat (lambda (s) (format "%s" s))
                                            slices ", ")))
                       (when verify
                         (format "Verify: %s" verify))
                       (when rem
                         (format "Budget: turns=%s retries=%s duration=%ss"
                                 (plist-get rem :max-turns)
                                 (plist-get rem :max-retries)
                                 (plist-get rem :max-duration)))))))
    (string-join parts "\n")))

(defun agent-shell-workflow-train--checkpoint-digest (checkpoint)
  "Return deterministic SHA-256 hex digest over CHECKPOINT without `:digest'."
  (let ((copy (copy-sequence checkpoint)))
    (setq copy (plist-put copy :digest nil))
    (secure-hash 'sha256 (prin1-to-string copy))))

(defun agent-shell-workflow-train-save-checkpoint (checkpoint dir)
  "Atomically save CHECKPOINT with SHA-256 `:digest' under DIR.
Returns the saved file path."
  (make-directory dir t)
  (let* ((clean (plist-put (copy-sequence checkpoint) :digest nil))
         (digest (agent-shell-workflow-train--checkpoint-digest clean))
         (payload (plist-put (copy-sequence clean) :digest digest))
         (name (format "ckpt-%s-%s.el"
                       (plist-get checkpoint :train-id)
                       (plist-get checkpoint :task-id)))
         (path (expand-file-name name dir))
         (tmp (concat path ".tmp")))
    (with-temp-file tmp
      (let ((print-length nil)
            (print-level nil))
        (prin1 payload (current-buffer))))
    (rename-file tmp path t)
    path))

(defun agent-shell-workflow-train-resume-from-checkpoint (path)
  "Load and verify a saved handoff checkpoint from PATH.
Signals an error on schema mismatch or tampered digest."
  (let* ((raw (with-temp-buffer
                (insert-file-contents path)
                (read (current-buffer))))
         (stored-digest (plist-get raw :digest))
         (expected-digest (agent-shell-workflow-train--checkpoint-digest raw))
         (check (agent-shell-workflow-train-validate-handoff raw)))
    (unless (plist-get check :ok)
      (error "Invalid checkpoint schema in %s: %s"
             path (string-join (plist-get check :errors) "; ")))
    (unless (and (stringp stored-digest) (equal stored-digest expected-digest))
      (error "Checkpoint digest mismatch in %s" path))
    raw))

(cl-defun agent-shell-workflow-train-write-back-result
    (checkpoint result &key task-source checkpoint-dir)
  "Bridge structured RESULT submission back to TASK-SOURCE and CHECKPOINT-DIR.
Dispatches `succeeded', `blocked', `failed', and partial/interrupted outcomes."
  (let* ((task-ref (or (plist-get checkpoint :task-source-ref)
                       (plist-get checkpoint :task-id)))
         (outcome (plist-get result :outcome))
         (summary (or (plist-get result :summary) (format "%s" outcome)))
         (evidence (plist-get result :evidence))
         (final-p (if (plist-member result :final)
                      (plist-get result :final)
                    t))
         (saved-path (when (and checkpoint-dir (not final-p))
                       (agent-shell-workflow-train-save-checkpoint
                        (plist-put (copy-sequence checkpoint)
                                   :last-partial summary)
                        checkpoint-dir)))
         (wb-res nil))
    (when (and task-source (fboundp 'agent-shell-workflow-task-checkpoint))
      (setq wb-res
            (cond
             ((not final-p)
              (agent-shell-workflow-task-checkpoint
               task-source task-ref summary :note "partial: "))
             ((eq outcome 'succeeded)
              (agent-shell-workflow-task-complete
               task-source task-ref :summary summary :evidence evidence))
             ((memq outcome '(blocked failed))
              (agent-shell-workflow-task-block
               task-source task-ref summary :evidence evidence))
             (t
              (agent-shell-workflow-task-log-evidence
               task-source task-ref (or evidence summary))))))
    (list :ok t
          :task-ref task-ref
          :outcome outcome
          :final final-p
          :checkpoint-path saved-path
          :write-back wb-res)))

;;; Safe Pure-Data Plan-to-Template Compilation

(defun agent-shell-workflow-train--dag-cycle-p (tasks)
  "Return non-nil if TASKS list contains a dependency cycle."
  (let ((adj (mapcar (lambda (tk) (cons (plist-get tk :id) (plist-get tk :depends-on)))
                     tasks))
        (state (make-hash-table :test #'equal))
        (found nil))
    (cl-labels
        ((visit (node)
           (let ((st (map-elt state node)))
             (cond
              ((eq st 'visiting) (setq found t))
              ((eq st 'visited) nil)
              (t
               (setf (map-elt state node) 'visiting)
               (dolist (dep (cdr (assoc node adj)))
                 (unless found (visit dep)))
               (setf (map-elt state node) 'visited))))))
      (dolist (entry adj)
        (unless found (visit (car entry)))))
    found))

(defun agent-shell-workflow-train-template-preview (source-plan)
  "Compile plain-data SOURCE-PLAN into a validated template preview.
Never evaluates Lisp expressions or note text.  Preserves `:source-note-id'
and computes `:source-digest' for traceability."
  (let* ((id (plist-get source-plan :id))
         (ver (or (plist-get source-plan :version) 1))
         (tasks (plist-get source-plan :tasks))
         (effects (plist-get source-plan :permitted-effects))
         (note-id (plist-get source-plan :source-note-id))
         (digest (secure-hash 'sha256 (prin1-to-string source-plan))))
    (when (agent-shell-workflow-train--dag-cycle-p tasks)
      (user-error "Source plan task graph contains a dependency cycle"))
    (let* ((spec (list :id id
                       :version ver
                       :description (or (plist-get source-plan :description) "")
                       :task-types (mapcar (lambda (tk) (or (plist-get tk :type) 'task)) tasks)
                       :tasks (copy-tree tasks)
                       :permitted-effects effects
                       :declared-branches (or (plist-get source-plan :declared-branches)
                                              '(retry cancel))
                       :default-limits (plist-get source-plan :default-limits)
                       :context-policy (or (plist-get source-plan :context-policy) 'fresh)
                       :source-note-id note-id
                       :source-digest digest))
           (check (agent-shell-workflow-train-validate-template spec)))
      (unless (plist-get check :ok)
        (user-error "Plan preview validation failed: %s"
                    (string-join (plist-get check :errors) "; ")))
      (list :ok t :preview spec :source-digest digest))))

(defun agent-shell-workflow-train-template-register-preview (preview-result)
  "Register a previously reviewed PREVIEW-RESULT as a versioned template."
  (unless (and (listp preview-result) (plist-get preview-result :ok)
               (plist-get preview-result :preview))
    (user-error "Cannot register unvalidated template preview"))
  (agent-shell-workflow-train-register-template (plist-get preview-result :preview)))

(cl-defun agent-shell-workflow-train-compile-denote-plan
    (plan-id next-tasks &key version profile worktree limits)
  "Compile Denote PLAN-ID and NEXT-TASKS into a validated template preview.
VERSION defaults to 1.  PROFILE, WORKTREE, and LIMITS configure metadata
and default bounds on the compiled plain-data template."
  (unless (and (stringp plan-id) (not (string-empty-p plan-id)))
    (user-error "Denote plan-id must be a non-empty string"))
  (let* ((ready (seq-into (plist-get next-tasks :ready) 'list))
         (titles (plist-get next-tasks :titles))
         (sorted-rounds
          (thread-last (seq-into (plist-get next-tasks :rounds) 'list)
            (seq-filter (lambda (entry) (not (seq-empty-p (plist-get entry :ids)))))
            (seq-sort (lambda (a b)
                        (< (or (plist-get a :round) 0)
                           (or (plist-get b :round) 0))))))
         (prev-ids nil)
         (seen (make-hash-table :test #'equal))
         (tasks
          (seq-mapcat
           (lambda (round-entry)
             (let ((round-num (plist-get round-entry :round))
                   (ids (seq-into (plist-get round-entry :ids) 'list))
                   (deps (copy-sequence prev-ids)))
               (setq prev-ids ids)
               (seq-map
                (lambda (task-id)
                  (when (map-elt seen task-id)
                    (user-error "Denote plan %s contains duplicate task ID %s"
                                plan-id task-id))
                  (setf (map-elt seen task-id) t)
                  (let ((title (or (and titles (map-elt titles task-id))
                                   (plist-get
                                    (seq-find (lambda (entry)
                                                (equal (plist-get entry :id) task-id))
                                              ready)
                                    :title))))
                    (list :id task-id
                          :type 'implement
                          :depends-on (copy-sequence deps)
                          :round round-num
                          :title title
                          :shell-spec (list :strategy 'new
                                            :dir (or worktree default-directory)
                                            :providers (when profile (list (format "%s" profile)))
                                            :display :background
                                            :context-policy 'fresh)
                          :objective
                          (if (and (stringp title) (not (string-empty-p title)))
                              (format "Execute bounded task %s (%s) from Denote plan %s. Read only the plan, this task, and cited files; update task state and LOGBOOK; stop."
                                      task-id title plan-id)
                            (format "Execute bounded task %s from Denote plan %s. Read only the plan, this task, and cited files; update task state and LOGBOOK; stop."
                                    task-id plan-id)))))
                ids)))
           (or sorted-rounds
               (when ready
                 (list (list :round 1
                             :ids (seq-map (lambda (entry) (plist-get entry :id))
                                           ready))))))))
    (unless tasks
      (user-error "Denote plan %s has no tasks to compile" plan-id))
    (thread-first
      (agent-shell-workflow-train-template-preview
       (list :id (intern (format "execute-plan-%s" plan-id))
             :version (or version 1)
             :description (format "Execute Denote plan %s by round." plan-id)
             :tasks tasks
             :permitted-effects '(dispatch observe request-review publish-artifact)
             :declared-branches '(approve revise retry cancel)
             :context-policy 'fresh
             :source-note-id plan-id
             :default-limits (or limits
                                 '(:max-turns 4 :max-retries 2 :max-duration 3600))))
      (copy-sequence)
      (plist-put :inputs (list :plan-id plan-id
                               :profile profile
                               :worktree worktree))
      (plist-put :profile profile)
      (plist-put :worktree worktree))))

(cl-defun agent-shell-workflow-train-instantiate-denote-plan
    (plan-id next-tasks &key profile worktree limits authorization now state-dir)
  "Compile PLAN-ID from NEXT-TASKS, register its template, and stage a train.
PROFILE, WORKTREE, LIMITS, AUTHORIZATION, NOW, and STATE-DIR are forwarded
to compilation and `agent-shell-workflow-train-create'."
  (let* ((tpl-id (intern (format "execute-plan-%s" plan-id)))
         (existing (agent-shell-workflow-train-get-template tpl-id))
         (initial (agent-shell-workflow-train-compile-denote-plan
                   plan-id next-tasks
                   :version (if existing
                                (plist-get existing :version)
                              1)
                   :profile profile
                   :worktree worktree
                   :limits limits))
         (compiled
          (if (and existing
                   (not (equal (plist-get existing :source-digest)
                               (plist-get initial :source-digest))))
              (agent-shell-workflow-train-compile-denote-plan
               plan-id next-tasks
               :version (1+ (plist-get existing :version))
               :profile profile
               :worktree worktree
               :limits limits)
            initial))
         (tpl (agent-shell-workflow-train-template-register-preview compiled)))
    (agent-shell-workflow-train-create
     (plist-get tpl :id)
     :version (plist-get tpl :version)
     :resource (or worktree plan-id)
     :inputs (plist-get compiled :inputs)
     :limits limits
     :authorization authorization
     :now now
     :state-dir state-dir)))

;;; Frozen Train Instantiation

(defun agent-shell-workflow-train--resolve-limits (template caller-limits interactive-p)
  "Resolve finite limits from CALLER-LIMITS or TEMPLATE defaults.
If neither sets limits, prompts when INTERACTIVE-P else signals `user-error'."
  (or caller-limits
      (plist-get template :default-limits)
      (if interactive-p
          (list :max-turns (read-number "Max turns: " 6)
                :max-retries (read-number "Max retries: " 4)
                :max-duration (read-number "Max duration (seconds): " 7200))
        (user-error "Template %S defines no default limits; explicit :limits required"
                    (plist-get template :id)))))

(cl-defun agent-shell-workflow-train-create
    (template-id &key version resource inputs limits authorization
                 context-policy interactive-p now state-dir)
  "Instantiate TEMPLATE-ID (at VERSION or latest) into a staged durable train.
Freezes template version and task graph into plain data.  Authorization
defaults to nil (deny-by-default: nothing runs unattended unless granted)."
  (let ((tpl (agent-shell-workflow-train-get-template template-id version)))
    (unless tpl
      (user-error "Workflow template not found: %S (version %S)" template-id version))
    (let* ((eff-limits (agent-shell-workflow-train--resolve-limits tpl limits interactive-p))
           (tasks (copy-tree (or (plist-get tpl :tasks)
                                 (list (list :id "step-1" :depends-on nil
                                             :objective (or (plist-get tpl :description)
                                                            (symbol-name template-id)))))))
           (definition (list :template-id (plist-get tpl :id)
                             :template-version (plist-get tpl :version)
                             :inputs (copy-tree inputs)
                             :context-policy (or context-policy
                                                 (plist-get tpl :context-policy)
                                                 'fresh)
                             :declared-branches (copy-tree (plist-get tpl :declared-branches))
                             :source-note-id (plist-get tpl :source-note-id)
                             :source-digest (plist-get tpl :source-digest))))
      (if (fboundp 'agent-shell-queue-train-create)
          (agent-shell-queue-train-create
           :definition definition
           :resource resource
           :authorization authorization
           :limits eff-limits
           :tasks tasks
           :now now
           :state-dir state-dir)
        (list :outcome 'accepted
              :state 'staged
              :revision 1
              :definition definition
              :resource resource
              :authorization authorization
              :limits eff-limits
              :tasks tasks)))))

;;; Built-In Reusable Templates & MCP Prompt Bridge

(defun agent-shell-workflow-train-register-builtin-templates ()
  "Register built-in v1 workflow templates explicitly."
  (dolist (spec
           (list
            (list :id 'ci-repair :version 1
                  :description "Bounded CI repair, push verification, and strict SHA observation."
                  :task-types '(observe repair verify)
                  :tasks '((:id "observe-initial" :type observe :depends-on nil :read-only t)
                           (:id "repair" :type repair :depends-on ("observe-initial") :repair-p t)
                           (:id "observe-pushed" :type observe :depends-on ("repair") :read-only t))
                  :permitted-effects '(dispatch observe request-review publish-artifact)
                  :declared-branches '(retry revise escalate cancel)
                  :context-policy 'fresh
                  :prompt-arguments '((:name "repository" :description "owner/repo" :required t)
                                      (:name "branch" :description "Topic branch" :required t))
                  :prompt-template "Repair failing CI for {{repository}} on {{branch}}. Submit structured result and end turn."
                  :default-limits '(:max-turns 6 :max-retries 4 :max-duration 7200
                                    :max-repairs 3 :max-observations 240))
            (list :id 'pr-review-cycle :version 1
                  :description "Collect PR review batches, propose responses, and gate external publish."
                  :task-types '(observe plan revise review)
                  :tasks '((:id "collect-feedback" :type observe :depends-on nil :read-only t)
                           (:id "propose-response" :type plan :depends-on ("collect-feedback")))
                  :permitted-effects '(dispatch observe request-review publish-artifact)
                  :declared-branches '(approve revise defer cancel)
                  :context-policy 'fresh
                  :prompt-arguments '((:name "pull_request" :description "PR number" :required t))
                  :prompt-template "Prepare bounded response proposals for PR #{{pull_request}}. Do not publish without approval."
                  :default-limits '(:max-turns 6 :max-retries 3 :max-duration 7200))
            (list :id 'mail-triage :version 1
                  :description "Classify mail batches and extract actionable Org/reply proposals."
                  :task-types '(classify extract review)
                  :tasks '((:id "extract-actionables" :type extract :depends-on nil :read-only t))
                  :permitted-effects '(dispatch request-review publish-artifact)
                  :declared-branches '(approve revise defer cancel)
                  :context-policy 'fresh
                  :prompt-arguments '((:name "account" :description "Mail account root" :required t))
                  :prompt-template "Extract actionable proposals from mail account {{account}} into a reviewable manifest."
                  :default-limits '(:max-turns 4 :max-retries 2 :max-duration 3600))
            (list :id 'plan-review :version 1
                  :description "Review a Denote plan at a frozen content digest."
                  :task-types '(review)
                  :tasks '((:id "review-plan" :type review :depends-on nil :read-only t))
                  :permitted-effects '(dispatch request-review publish-artifact)
                  :declared-branches '(approve revise cancel)
                  :context-policy 'fresh
                  :prompt-arguments '((:name "note_id" :description "Denote note ID" :required t))
                  :prompt-template "Review Denote plan {{note_id}} and submit structured findings."
                  :default-limits '(:max-turns 2 :max-retries 1 :max-duration 1800))
            (list :id 'patch-implement :version 1
                  :description "Implement one bounded task in an isolated worktree."
                  :task-types '(implement)
                  :tasks '((:id "implement" :type implement :depends-on nil))
                  :permitted-effects '(dispatch publish-artifact request-review)
                  :declared-branches '(approve revise retry cancel)
                  :context-policy 'fresh
                  :prompt-arguments '((:name "objective" :description "Task objective" :required t))
                  :prompt-template "Implement bounded task: {{objective}}. Submit structured result and end turn."
                  :default-limits '(:max-turns 4 :max-retries 2 :max-duration 3600))
            (list :id 'independent-review :version 1
                  :description "Independent read-only review of an immutable patch snapshot."
                  :task-types '(review)
                  :tasks '((:id "independent-review" :type review :depends-on nil :read-only t))
                  :permitted-effects '(dispatch publish-artifact request-review)
                  :declared-branches '(approve revise cancel)
                  :context-policy 'fresh
                  :prompt-arguments '((:name "revision" :description "Target Git SHA" :required t))
                  :prompt-template "Perform independent read-only review of commit {{revision}}."
                  :default-limits '(:max-turns 2 :max-retries 1 :max-duration 1800))
            (list :id 'execute-plan :version 1
                  :description "Execute an approved Denote plan one bounded task per session by round."
                  :task-types '(implement verify)
                  :tasks '((:id "execute-task" :type implement :depends-on nil))
                  :permitted-effects '(dispatch observe request-review publish-artifact)
                  :declared-branches '(approve revise retry cancel)
                  :context-policy 'fresh
                  :prompt-arguments '((:name "plan_id" :description "Denote plan ID" :required t)
                                      (:name "task_id" :description "Task CUSTOM_ID" :required t))
                  :prompt-template "Execute bounded task {{task_id}} from Denote plan {{plan_id}}. Read only the plan, this task, and cited files; update task state and LOGBOOK; stop."
                  :default-limits '(:max-turns 4 :max-retries 2 :max-duration 3600))))
    (agent-shell-workflow-train-register-template spec)))

(defun agent-shell-workflow-train--render-prompt (template args)
  "Render simple {{key}} placeholders in TEMPLATE using ARGS plist."
  (replace-regexp-in-string
   "{{\\([a-zA-Z0-9_-]+\\)}}"
   (lambda (match)
     (let* ((key (match-string 1 match))
            (val (plist-get args (intern (concat ":" key)))))
       (if val (format "%s" val) match)))
   template t t))

;;;###autoload
(defun agent-shell-workflow-train-register-mcp-prompts (service)
  "Expose workflow train templates on MCP SERVICE via `mcpkit-register-prompt'."
  (unless (fboundp 'mcpkit-register-prompt)
    (user-error "mcpkit-register-prompt is not available"))
  (let ((count 0))
    (dolist (tpl (agent-shell-workflow-train-list-templates))
      (let* ((id (plist-get tpl :id))
             (ver (plist-get tpl :version))
             (desc (or (plist-get tpl :description) ""))
             (pargs (plist-get tpl :prompt-arguments))
             (ptpl (or (plist-get tpl :prompt-template) desc))
             (pname (format "asw_%s_v%d" (replace-regexp-in-string "-" "_" (symbol-name id)) ver)))
        (mcpkit-register-prompt
         pname service
         :title (format "ASW: %s (v%d)" id ver)
         :description desc
         :arguments pargs
         :handler (lambda (args)
                    (agent-shell-workflow-train--render-prompt ptpl args)))
        (cl-incf count)))
    count))

(provide 'agent-shell-workflow-train)
;;; agent-shell-workflow-train.el ends here
