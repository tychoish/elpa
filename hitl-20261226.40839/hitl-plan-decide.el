;;; hitl-plan-decide.el --- Persisted decisions for ordered plans -*- lexical-binding: t; -*-

;;; Commentary:
;; Decision targets and policies are data; execution never reads the minibuffer.

;;; Code:

(require 'hitl-plan)
(require 'logx)
(require 'seq)

(defun hitl-plan-decide-resolve (target policy)
  "Validate TARGET and resolve POLICY to (:value VALUE) or (:stop).
POLICY is `assume-default', `must-stop', or (set . VALUE)."
  (let ((options (plist-get target :options)))
    (unless (and (stringp (plist-get target :prompt))
                 (proper-list-p options) options
                 (seq-every-p (lambda (option)
                                (and (consp option) (stringp (cdr option))))
                              options)
                 (= (length options)
                    (length (seq-uniq (mapcar #'car options) #'equal)))
                 (plist-member target :default)
                 (assoc (plist-get target :default) options))
      (user-error "Decision needs a prompt, unique options and a valid default"))
    (hitl-plan--check-data target)
    (pcase policy
      ('must-stop '(:stop))
      ('assume-default (list :value (plist-get target :default)))
      (`(set . ,value)
       (unless (assoc value options)
         (user-error "Decision value is outside its options: %S" value))
       (list :value value))
      (_ (user-error "Unknown decision policy: %S" policy)))))

(defun hitl-plan-decide-policy (step)
  "Return STEP's saved policy, or its risk-based initial policy."
  (or (plist-get (hitl-plan-step-meta step) :policy)
      (if (plist-get (hitl-plan-step-target step) :risky)
          'must-stop
        'assume-default)))

(defun hitl-plan-decide-check-policy (plan step policy)
  "Validate POLICY for STEP of PLAN, including risky decision checks."
  (ignore plan)
  (hitl-plan-decide-resolve (hitl-plan-step-target step) policy)
  (when (and (plist-get (hitl-plan-step-target step) :risky)
             (not (eq policy 'must-stop)))
    (user-error "Risky decisions require a human answer")))

(defun hitl-plan-decide--answered-p (step)
  "Return non-nil when STEP has a recorded human resolution."
  (let ((meta (hitl-plan-step-meta step)))
    (or (plist-get meta :answered-by)
        (seq-some (lambda (ev)
                    (and (eq (plist-get ev :event) 'resolved)
                         (not (memq (plist-get ev :answerer) '(auto default)))))
                  (hitl-plan-step-history step)))))

(defun hitl-plan-decide--record (value policy)
  "Record the current decision's VALUE and log its effective POLICY."
  (let* ((meta (hitl-plan-step-meta hitl-plan-current-step))
         (who (plist-get meta :answered-by))
         (when-at (plist-get meta :answered-at)))
    (setf (hitl-plan-step-response hitl-plan-current-step) value)
    (logx-info :cat 'hitl-plan
               :msg (format "Decision %s step %s: %S (policy %S%s)"
                            (hitl-plan-id hitl-plan-current-plan)
                            (hitl-plan-step-id hitl-plan-current-step) value policy
                            (if who (format ", by %s at %s" who (or when-at "?")) "")))
    t))

(defun hitl-plan-decide--apply ()
  "Resolve or suspend the current decision without prompting."
  (let* ((plan hitl-plan-current-plan)
         (session (hitl-plan-async-session plan))
         (policy (if (or (plist-get (hitl-plan-metadata plan) :confirm-step)
                         (and session
                              (hitl-plan--async-session-confirm-step session)))
                     'must-stop
                   (hitl-plan-decide-policy hitl-plan-current-step))))
    (hitl-plan-decide-check-policy plan hitl-plan-current-step policy)
    (let ((result (hitl-plan-decide-resolve hitl-plan-current-target policy)))
      (if (plist-member result :stop)
          (hitl-plan-suspend (append (list :kind 'decision :policy policy)
                                     hitl-plan-current-target))
        (hitl-plan-decide--record (plist-get result :value) policy)))))

(defun hitl-plan-decide--resume (response)
  "Validate and record the human RESPONSE to the current decision."
  (when (and (plist-get hitl-plan-current-target :risky)
             (not (hitl-plan-decide--answered-p hitl-plan-current-step)))
    (user-error "Risky decision requires a recorded human answer"))
  (hitl-plan-decide-resolve hitl-plan-current-target (cons 'set response))
  (hitl-plan-decide--record
   response (or (plist-get (hitl-plan-step-request hitl-plan-current-step) :policy)
                'must-stop)))

(defun hitl-plan-decide-answer-step (plan step response &optional answerer)
  "Record a human RESPONSE on pending, waiting, or ready decision STEP.
Validates RESPONSE against STEP's options and rejects restricted callers.
Sets status to `ready', records `:answered-by' and `:answered-at' plus a
`resolved' history event, and saves PLAN.  Leaves `:policy' unchanged so
risky decisions retain `must-stop'."
  (when (hitl-plan-restricted-p)
    (user-error "Decision answers require human interaction"))
  (unless (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
    (user-error "Not a decision step: %s" (hitl-plan-step-id step)))
  (let ((status (hitl-plan-step-status step)))
    (unless (memq status '(pending waiting ready))
      (user-error "Only pending, waiting, or ready decisions can be answered"))
    (hitl-plan-decide-resolve (hitl-plan-step-target step) (cons 'set response))
    (if (eq status 'waiting)
        (hitl-plan-resolve-step plan (hitl-plan-step-id step) response answerer)
      (let ((who (format "%s" (or answerer user-login-name "user")))
            (now (hitl-plan--now)))
        (hitl-plan--check-data response)
        (setf (hitl-plan-step-response step) response
              (hitl-plan-step-status step) 'ready
              (hitl-plan-step-meta step)
              (thread-first (copy-sequence (hitl-plan-step-meta step))
                            (plist-put :answered-by who)
                            (plist-put :answered-at now)))
        (hitl-plan--record-event plan step 'resolved nil who)
        (hitl-plan--save-transition plan)))))

(defun hitl-plan-decide-register ()
  "Register the decision operation for every domain."
  (hitl-plan-register-op t 'decide
    :label "decide" :queueable t
    :schema '("target: {id, prompt, options: [{value, label}], default, context?, risky?}")
    :apply #'hitl-plan-decide--apply :resume #'hitl-plan-decide--resume
    :describe (lambda (&rest _) "decide")))

(hitl-plan-decide-register)

(provide 'hitl-plan-decide)
;;; hitl-plan-decide.el ends here
