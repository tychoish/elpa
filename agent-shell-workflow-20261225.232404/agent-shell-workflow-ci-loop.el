;;; agent-shell-workflow-ci-loop.el --- End-to-end bounded CI train -*- lexical-binding: t; -*-

;;; Commentary:
;; Composes the bounded fix/push/observe CI repair loop on top of durable
;; trains, strict exact-SHA CI observation, independent Git reconciliation,
;; worker release during waits, and actionable no-progress checkpoints.
;;
;; Load-time pure: starts no timers, daemons, or agent work on `require'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-workflow-train-contract)
(require 'agent-shell-workflow-train)
(require 'agent-shell-workflow-worker)

;;; Independent Git Reconciliation

(cl-defun agent-shell-workflow-ci-loop-reconcile-git
    (&key previous-sha local-head remote-sha dirty-p)
  "Independently reconcile Git state after a repair attempt.
Returns (:status SYM :new-sha STR-OR-NIL :reason STR) where status is
`advanced', `blocked-dirty', `blocked-unpushed', `blocked-external-move',
or `no-progress'."
  (cond
   (dirty-p
    (list :status 'blocked-dirty :new-sha nil :reason "working-tree-dirty"))
   ((and (not (equal remote-sha previous-sha))
         (not (equal remote-sha local-head)))
    (list :status 'blocked-external-move :new-sha nil
          :reason "remote-branch-moved-externally"))
   ((and (not (equal local-head previous-sha))
         (equal remote-sha previous-sha))
    (list :status 'blocked-unpushed :new-sha nil :reason "commit-not-pushed"))
   ((and (equal local-head remote-sha)
         (not (equal local-head previous-sha)))
    (list :status 'advanced :new-sha local-head :reason "pushed-new-sha"))
   (t
    (list :status 'no-progress :new-sha nil :reason "no-new-commit"))))

;;; Failure Fingerprinting

(defun agent-shell-workflow-ci-loop-failure-fingerprint (observation)
  "Compute deterministic failure fingerprint string from CI OBSERVATION plist."
  (let* ((failing (plist-get observation :failing-checks))
         (names (sort (mapcar (lambda (c)
                                (format "%s:%s"
                                        (plist-get c :name)
                                        (or (plist-get c :conclusion) "failed")))
                              failing)
                      #'string<)))
    (secure-hash 'sha256 (string-join names "|"))))

;;; Bounded CI Loop State Machine

(cl-defun agent-shell-workflow-ci-loop-stage
    (&key id repository branch expected-sha resource policy limits authorization now)
  "Stage a new bounded CI repair loop record (inactive until activated)."
  (let* ((ts (or now (float-time)))
         (eff-limits (or limits
                         '(:max-turns 6 :max-repairs 3 :max-retries 4
                           :max-observations 240 :max-duration 7200))))
    (list :schema-version agent-shell-workflow-train-contract-version
          :id (or id (format "ci-loop-%d-%04x" (floor ts) (random #xffff)))
          :state 'staged
          :revision 1
          :generation 1
          :repository repository
          :branch branch
          :expected-sha expected-sha
          :resource resource
          :policy (or policy 'all-at-head)
          :limits eff-limits
          :authorization authorization
          :usage '(:turns 0 :repairs 0 :observations 0)
          :deadline (+ ts (plist-get eff-limits :max-duration))
          :last-fingerprint nil
          :repeated-failures 0
          :active-attempt nil
          :checkpoint nil
          :history nil)))

(defun agent-shell-workflow-ci-loop-activate (loop &optional now)
  "Explicitly activate a staged CI LOOP."
  (unless (eq (plist-get loop :state) 'staged)
    (user-error "Cannot activate CI loop in state %S" (plist-get loop :state)))
  (thread-first (copy-sequence loop)
    (plist-put :state 'active)
    (plist-put :revision (1+ (plist-get loop :revision)))
    (plist-put :activated-at (or now (float-time)))))

(defun agent-shell-workflow-ci-loop-step-observation (loop observation &optional now)
  "Advance active CI LOOP given strict CI OBSERVATION at clock NOW.
Returns (:loop NEW-LOOP :action SYM :reason STR)."
  (let* ((ts (or now (float-time)))
         (state (plist-get loop :state))
         (expected (plist-get loop :expected-sha))
         (actual (plist-get observation :actual-sha))
         (verdict (plist-get observation :verdict))
         (limits (plist-get loop :limits))
         (usage (copy-sequence (plist-get loop :usage)))
         (obs-count (1+ (or (plist-get usage :observations) 0))))
    (cond
     ((not (eq state 'active))
      (list :loop loop :action 'noop :reason (format "not-active:%s" state)))
     ((> ts (plist-get loop :deadline))
      (let ((l2 (thread-first (copy-sequence loop)
                  (plist-put :state 'expired)
                  (plist-put :revision (1+ (plist-get loop :revision))))))
        (list :loop l2 :action 'expired :reason "deadline-exceeded")))
     ((and (plist-get limits :max-observations)
           (> obs-count (plist-get limits :max-observations)))
      (let ((l2 (thread-first (copy-sequence loop)
                  (plist-put :state 'blocked)
                  (plist-put :revision (1+ (plist-get loop :revision)))
                  (plist-put :checkpoint '(:reason "max-observations-exhausted")))))
        (list :loop l2 :action 'blocked :reason "max-observations-exhausted")))
     (t
      (setq usage (plist-put usage :observations obs-count))
      (let ((base (thread-first (copy-sequence loop)
                    (plist-put :usage usage)
                    (plist-put :revision (1+ (plist-get loop :revision))))))
        (pcase verdict
          ('succeeded
           (if (equal actual expected)
               (list :loop (plist-put base :state 'completed)
                     :action 'succeeded :reason "verified-at-expected-sha")
             (list :loop base :action 'wait :reason "wrong-sha-ignored")))
          ('pending
           (list :loop base :action 'wait :reason "ci-pending"))
          ('failed
           (let* ((fp (agent-shell-workflow-ci-loop-failure-fingerprint observation))
                  (same-fp (equal fp (plist-get loop :last-fingerprint)))
                  (rep-count (if same-fp (1+ (or (plist-get loop :repeated-failures) 0)) 0))
                  (repairs (or (plist-get usage :repairs) 0))
                  (max-rep (or (plist-get limits :max-repairs) 0)))
             (cond
              ((>= rep-count 2)
               (let ((blocked (thread-first base
                                (plist-put :state 'blocked)
                                (plist-put :last-fingerprint fp)
                                (plist-put :repeated-failures rep-count)
                                (plist-put :checkpoint
                                           (list :reason "repeated-failure-fingerprint"
                                                 :fingerprint fp
                                                 :expected-sha expected)))))
                 (list :loop blocked :action 'blocked :reason "repeated-failure-fingerprint")))
              ((>= repairs max-rep)
               (let ((blocked (thread-first base
                                (plist-put :state 'blocked)
                                (plist-put :checkpoint
                                           (list :reason "max-repairs-exhausted"
                                                 :expected-sha expected)))))
                 (list :loop blocked :action 'blocked :reason "max-repairs-exhausted")))
              (t
               (let* ((u2 (thread-first (copy-sequence usage)
                            (plist-put :repairs (1+ repairs))
                            (plist-put :turns (1+ (or (plist-get usage :turns) 0)))))
                      (att-id (format "rep-%s-%d" (plist-get loop :id) (1+ repairs)))
                      (next (thread-first base
                              (plist-put :usage u2)
                              (plist-put :last-fingerprint fp)
                              (plist-put :repeated-failures rep-count)
                              (plist-put :active-attempt att-id))))
                 (list :loop next :action 'dispatch-repair
                       :attempt-id att-id :reason "ci-failed-dispatch-repair"))))))
          (_
           (let ((blocked (thread-first base
                            (plist-put :state 'blocked)
                            (plist-put :checkpoint (list :reason (format "ci-verdict:%s" verdict))))))
             (list :loop blocked :action 'blocked
                   :reason (format "ci-verdict:%s" verdict))))))))))

(defun agent-shell-workflow-ci-loop-after-repair (loop git-state &optional worker-stopper)
  "Reconcile GIT-STATE after repair finishes and release worker for CI wait.
GIT-STATE is a plist (:local-head STR :remote-sha STR :dirty-p BOOL).
Returns (:loop NEW-LOOP :status SYM :reason STR)."
  (let* ((att (plist-get loop :active-attempt))
         (_ (when att
              (agent-shell-workflow-worker-release-for-wait att worker-stopper)))
         (rec (agent-shell-workflow-ci-loop-reconcile-git
               :previous-sha (plist-get loop :expected-sha)
               :local-head (plist-get git-state :local-head)
               :remote-sha (plist-get git-state :remote-sha)
               :dirty-p (plist-get git-state :dirty-p)))
         (st (plist-get rec :status))
         (base (thread-first (copy-sequence loop)
                 (plist-put :active-attempt nil)
                 (plist-put :revision (1+ (plist-get loop :revision))))))
    (if (eq st 'advanced)
        (list :loop (plist-put base :expected-sha (plist-get rec :new-sha))
              :status 'waiting-ci :reason "pushed-new-sha")
      (list :loop (thread-first base
                    (plist-put :state 'blocked)
                    (plist-put :checkpoint
                               (list :reason (plist-get rec :reason)
                                     :expected-sha (plist-get loop :expected-sha))))
            :status 'blocked :reason (plist-get rec :reason)))))

(declare-function agent-shell-queue-train-authorized-p
                  "agent-shell-queue-train-contract"
                  (auth effect-kind resource &optional now))
(declare-function agent-shell-queue-fleet-enable
                  "agent-shell-queue-fleet" (&optional dir &rest args))
(declare-function agent-shell-queue-fleet-disable
                  "agent-shell-queue-fleet" ())
(declare-function agent-shell-queue-dispatcher-schedule-wakeup
                  "agent-shell-queue-dispatcher" (&optional delay))
(declare-function agent-shell-queue-dispatcher-stop
                  "agent-shell-queue-dispatcher" ())
(declare-function agent-shell-queue-train-mcp-register
                  "agent-shell-queue-train-mcp" ())
(declare-function agent-shell-queue-fleet-mcp-register
                  "agent-shell-queue-train-mcp" ())
(declare-function hitl-ask "hitl" (&rest args))
(declare-function stax-add-entry "stax" (&rest args))

(defvar agent-shell-workflow-coordinator--running nil
  "Non-nil while the persistent coordinator daemon loop is active.")

;;; Outbound Authorization Gates

(cl-defun agent-shell-workflow-ci-loop-check-outbound-auth
    (loop action &key now)
  "Check whether LOOP authorizes outbound ACTION (`push' or `pr-comment').
Denies by default unless explicitly pre-authorized via `:auto-push',
`:allow-pr-comment', or a matching `:authorization' grant."
  (let ((auth (plist-get loop :authorization))
        (resource (plist-get loop :resource))
        (ts (or now (float-time))))
    (cond
     ((and (eq action 'push) (plist-get loop :auto-push))
      (list :authorized t :reason "opt-in-auto-push"))
     ((and (eq action 'pr-comment) (plist-get loop :allow-pr-comment))
      (list :authorized t :reason "opt-in-pr-comment"))
     ((and auth
           (fboundp 'agent-shell-queue-train-authorized-p)
           (agent-shell-queue-train-authorized-p
            auth 'apply-authorized-operation resource ts))
      (list :authorized t :reason "explicit-grant"))
     (t
      (list :authorized nil
            :reason (format "gate-required:%s" action))))))

(cl-defun agent-shell-workflow-ci-loop-park-gate
    (loop action payload &key stax-fn hitl-fn now)
  "Park unapproved outbound ACTION and PAYLOAD behind stax/hitl approval.
Transitions LOOP to `:state needs-human' with `:pending-gate'."
  (let* ((ts (or now (float-time)))
         (gate (list :action action
                     :payload payload
                     :parked-at ts
                     :status 'pending))
         (stax-res (when (functionp stax-fn)
                     (funcall stax-fn loop action payload)))
         (hitl-res (when (functionp hitl-fn)
                     (funcall hitl-fn loop action payload)))
         (updated (thread-first (copy-sequence loop)
                    (plist-put :state 'needs-human)
                    (plist-put :revision (1+ (or (plist-get loop :revision) 0)))
                    (plist-put :pending-gate
                               (thread-first gate
                                 (plist-put :stax stax-res)
                                 (plist-put :hitl hitl-res))))))
    (list :loop updated
          :status 'needs-human
          :action action
          :gate (plist-get updated :pending-gate))))

;;; Bounded PR-Review Observation Loop

(cl-defun agent-shell-workflow-pr-loop-stage
    (&key id repository pr-number branch resource limits authorization
          allow-pr-comment now)
  "Stage a bounded PR-review observation loop record."
  (let* ((ts (or now (float-time)))
         (eff-limits (or limits
                         '(:max-turns 6 :max-observations 240
                           :max-duration 7200))))
    (list :schema-version agent-shell-workflow-train-contract-version
          :kind 'pr-loop
          :id (or id (format "pr-loop-%d-%04x" (floor ts) (random #xffff)))
          :state 'staged
          :revision 1
          :repository repository
          :pr-number pr-number
          :branch branch
          :resource resource
          :limits eff-limits
          :authorization authorization
          :allow-pr-comment allow-pr-comment
          :usage '(:turns 0 :observations 0)
          :deadline (+ ts (plist-get eff-limits :max-duration))
          :seen-threads nil
          :active-attempt nil
          :pending-gate nil)))

(defun agent-shell-workflow-pr-loop-activate (loop &optional now)
  "Explicitly activate a staged PR LOOP."
  (unless (eq (plist-get loop :state) 'staged)
    (user-error "Cannot activate PR loop in state %S" (plist-get loop :state)))
  (thread-first (copy-sequence loop)
    (plist-put :state 'active)
    (plist-put :revision (1+ (plist-get loop :revision)))
    (plist-put :activated-at (or now (float-time)))))

(defun agent-shell-workflow-pr-loop-step-observation (loop observation &optional now)
  "Advance active PR LOOP given OBSERVATION of unresolved threads.
Wakes a worker only when new unseen thread IDs arrive."
  (let* ((ts (or now (float-time)))
         (state (plist-get loop :state))
         (limits (plist-get loop :limits))
         (usage (copy-sequence (plist-get loop :usage)))
         (obs-count (1+ (or (plist-get usage :observations) 0)))
         (threads (plist-get observation :unresolved-threads))
         (seen (plist-get loop :seen-threads))
         (fresh (seq-remove (lambda (th) (member (plist-get th :id) seen))
                            threads)))
    (cond
     ((not (eq state 'active))
      (list :loop loop :action 'noop :reason (format "not-active:%s" state)))
     ((> ts (plist-get loop :deadline))
      (list :loop (thread-first (copy-sequence loop)
                    (plist-put :state 'expired)
                    (plist-put :revision (1+ (plist-get loop :revision))))
            :action 'expired :reason "deadline-exceeded"))
     ((and (plist-get limits :max-observations)
           (> obs-count (plist-get limits :max-observations)))
      (list :loop (thread-first (copy-sequence loop)
                    (plist-put :state 'blocked)
                    (plist-put :revision (1+ (plist-get loop :revision))))
            :action 'blocked :reason "max-observations-exhausted"))
     (t
      (let* ((u1 (plist-put usage :observations obs-count))
             (base (thread-first (copy-sequence loop)
                     (plist-put :usage u1)
                     (plist-put :revision (1+ (plist-get loop :revision))))))
        (if (null fresh)
            (list :loop base :action 'wait :reason "no-new-threads")
          (let* ((turns (1+ (or (plist-get u1 :turns) 0)))
                 (att-id (format "pr-%s-%d" (plist-get loop :id) turns))
                 (new-seen (append (seq-map (lambda (th) (plist-get th :id))
                                            fresh)
                                   seen))
                 (u2 (plist-put (copy-sequence u1) :turns turns))
                 (next (thread-first base
                         (plist-put :usage u2)
                         (plist-put :seen-threads (seq-uniq new-seen))
                         (plist-put :active-attempt att-id))))
            (list :loop next
                  :action 'dispatch-triage
                  :attempt-id att-id
                  :threads fresh
                  :reason "new-unresolved-threads"))))))))

(cl-defun agent-shell-workflow-pr-loop-after-triage
    (loop drafts &key worker-stopper stax-fn hitl-fn now)
  "Release triage worker and gate outbound PR replies DRAFTS behind auth."
  (let* ((att (plist-get loop :active-attempt))
         (base (thread-first (copy-sequence loop)
                 (plist-put :active-attempt nil)
                 (plist-put :revision (1+ (plist-get loop :revision)))))
         (auth (agent-shell-workflow-ci-loop-check-outbound-auth
                base 'pr-comment :now now)))
    (when att
      (agent-shell-workflow-worker-release-for-wait att worker-stopper))
    (if (plist-get auth :authorized)
        (list :loop base :status 'ready-to-post :drafts drafts
              :reason (plist-get auth :reason))
      (agent-shell-workflow-ci-loop-park-gate
       base 'pr-comment drafts
       :stax-fn stax-fn :hitl-fn hitl-fn :now now))))

;;; Persistent Coordinator Daemon Entry Points

;;;###autoload
(cl-defun agent-shell-workflow-coordinator-start
    (&key fleet-dir target-id mcp-port (reconcile-interval 60)
          (register-mcp-p t))
  "Start persistent coordinator daemon services without blocking UI frames."
  (when (and fleet-dir (fboundp 'agent-shell-queue-fleet-enable))
    (agent-shell-queue-fleet-enable
     fleet-dir :role 'coordinator :target-id target-id :mcp-port mcp-port))
  (when (and register-mcp-p (fboundp 'agent-shell-queue-train-mcp-register))
    (ignore-errors (agent-shell-queue-train-mcp-register)))
  (when (and register-mcp-p (fboundp 'agent-shell-queue-fleet-mcp-register))
    (ignore-errors (agent-shell-queue-fleet-mcp-register)))
  (when (fboundp 'agent-shell-queue-dispatcher-schedule-wakeup)
    (agent-shell-queue-dispatcher-schedule-wakeup reconcile-interval))
  (setq agent-shell-workflow-coordinator--running t)
  (list :ok t
        :running t
        :fleet-dir fleet-dir
        :target-id target-id
        :reconcile-interval reconcile-interval))

;;;###autoload
(defun agent-shell-workflow-coordinator-stop ()
  "Stop persistent coordinator daemon timer and fleet attachment."
  (when (fboundp 'agent-shell-queue-dispatcher-stop)
    (agent-shell-queue-dispatcher-stop))
  (when (fboundp 'agent-shell-queue-fleet-disable)
    (ignore-errors (agent-shell-queue-fleet-disable)))
  (setq agent-shell-workflow-coordinator--running nil)
  (list :ok t :running nil))

(cl-defun agent-shell-workflow-coordinator-reconcile-loops
    (loops &key ci-observer pr-observer dispatcher-fn now)
  "Run one reconciliation sweep across active CI and PR LOOPS.
Wakes DISPATCHER-FN only on actionable transitions.
Returns plist (:loops LIST :actions LIST :woken INT)."
  (let ((ts (or now (float-time)))
        (updated nil)
        (actions nil)
        (woken 0))
    (seq-do
     (lambda (loop)
       (let ((kind (plist-get loop :kind)))
         (cond
          ((not (eq (plist-get loop :state) 'active))
           (push loop updated))
          ((and (eq kind 'pr-loop) (functionp pr-observer))
           (let* ((obs (funcall pr-observer loop))
                  (step (agent-shell-workflow-pr-loop-step-observation
                         loop obs ts))
                  (act (plist-get step :action)))
             (push (plist-get step :loop) updated)
             (push (list :id (plist-get loop :id) :action act) actions)
             (when (and (eq act 'dispatch-triage) (functionp dispatcher-fn))
               (funcall dispatcher-fn (plist-get step :loop) step)
               (setq woken (1+ woken)))))
          ((and (not (eq kind 'pr-loop)) (functionp ci-observer))
           (let* ((obs (funcall ci-observer loop))
                  (step (agent-shell-workflow-ci-loop-step-observation
                         loop obs ts))
                  (act (plist-get step :action)))
             (push (plist-get step :loop) updated)
             (push (list :id (plist-get loop :id) :action act) actions)
             (when (and (eq act 'dispatch-repair) (functionp dispatcher-fn))
               (funcall dispatcher-fn (plist-get step :loop) step)
               (setq woken (1+ woken)))))
          (t
           (push loop updated)))))
     loops)
    (list :loops (nreverse updated)
          :actions (nreverse actions)
          :woken woken)))

(provide 'agent-shell-workflow-ci-loop)
;;; agent-shell-workflow-ci-loop.el ends here
