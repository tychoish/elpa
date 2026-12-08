;;; hitl-plan-collect.el --- Plans whose first step collects their work -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, convenience, agent, ai
;; URL: https://github.com/tychoish/hitl

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Some operations cannot name their steps until they have gathered data:
;; which worktrees are merged, which pull requests are yours, what a chain of
;; branches looks like.  Gathering it before creating the plan blocks the
;; caller.  A collecting plan is created at once instead, and its first step,
;; `collect', runs a registered collector function and suspends meanwhile.
;; When the collector answers, the step resumes and appends the steps it
;; found, so the plan buffer shows work arriving while Emacs stays
;; responsive.  Collection stops after that resume: the appended steps stay
;; pending for review and are never executed automatically.
;;
;; Usage:
;;
;;   (hitl-plan-register-domain 'my-things :resolve-target #'identity
;;     :format-target #'my-things-format)
;;   (hitl-plan-register-op 'my-things 'tidy :apply #'my-things-tidy)
;;   (hitl-plan-register-collect 'my-things :collectors '(my-things-scan))
;;
;;   (let ((plan (hitl-plan-create-collecting
;;                :domain 'my-things :collector 'my-things-scan
;;                :feature 'my-things :args (list dir) :op 'tidy
;;                :label "scan for things")))
;;     (hitl-plan-collect-start plan))
;;
;; The collector is called with ARGS and returns a list of targets, each
;; becoming a step running OP.  It may instead return a plist with any of
;; `:targets' (as above), `:steps' (a list of (:op OP :target TARGET) for
;; mixed operations), `:description' and `:metadata' (merged into the plan's).
;; Signalling an error fails the step with the message.
;;
;; The collector runs through `hitl-plan-collect-runner', by default in this
;; Emacs from an idle timer.  Bind or set it to a function taking (FN ARGS
;; FEATURE ON-DONE ON-ERROR) to run FN elsewhere, for example in a worker
;; process; it must call ON-DONE with the result or ON-ERROR with a message
;; string, exactly once (the step is resumed from an idle timer, so a
;; synchronous call is safe).  A collect target stores only the
;; collector's name and readable ARGS, and the collector must be listed in
;; `hitl-plan-register-collect', so a saved plan cannot make a runner call an
;; arbitrary function.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'map)
(require 'hitl-plan)

(declare-function hitl-plan-ui-refresh-plan "hitl-plan-ui" (plan))

(defvar hitl-plan-collect-runner #'hitl-plan-collect-run-inline
  "Function that runs a collector: (FN ARGS FEATURE ON-DONE ON-ERROR).
It must call ON-DONE with FN's result, or ON-ERROR with an error message
string, exactly once.  Either callback may be called before the runner
returns; the step is resumed from an idle timer.")

(defvar hitl-plan-collect--allowed (make-hash-table :test #'eq)
  "Map of plan domain to the collector functions it may run.")

(defvar hitl-plan-collect--callbacks (make-hash-table :test #'eq)
  "Map of plan domain to its `:collected' callback.")

(defun hitl-plan-collect-run-inline (fn args _feature on-done on-error)
  "Call FN with ARGS in this Emacs from an idle timer.
Pass the result to ON-DONE, or the error message to ON-ERROR."
  (run-with-timer 0 nil #'hitl-plan-collect--call fn args on-done on-error))

(defun hitl-plan-collect--call (fn args on-done on-error)
  "Call FN with ARGS, then ON-DONE with its result or ON-ERROR with the error."
  (condition-case err
      (funcall on-done (apply fn args))
    (error (funcall on-error (error-message-string err)))))

(defun hitl-plan-collect--finish (plan step-id response)
  "Record RESPONSE for waiting STEP-ID of PLAN and run its resume handler once."
  (hitl-plan-resolve-step plan step-id response)
  (hitl-plan-execute plan nil 1)
  (when (featurep 'hitl-plan-ui)
    (hitl-plan-ui-refresh-plan plan)))

(defun hitl-plan-collect--apply ()
  "Start the current step's collector and suspend the step until it answers."
  (let* ((plan hitl-plan-current-plan)
         (step-id (hitl-plan-step-id hitl-plan-current-step))
         (target hitl-plan-current-target)
         (fn (plist-get target :collect)))
    (unless (memq fn (map-elt hitl-plan-collect--allowed (hitl-plan-domain plan)))
      (error "Collector %S is not registered for %s" fn (hitl-plan-domain plan)))
    (funcall hitl-plan-collect-runner
             fn (plist-get target :args) (plist-get target :feature)
             (lambda (response)
               (run-with-timer 0 nil #'hitl-plan-collect--finish plan step-id response))
             (lambda (message)
               (run-with-timer 0 nil #'hitl-plan-collect--finish
                               plan step-id (list :error message))))
    (hitl-plan-suspend (list :kind 'collect :label (plist-get target :label)))))

(defun hitl-plan-collect--steps (response op)
  "Return the (:op OP :target TARGET) entries that RESPONSE asks for, using OP."
  (if (and (consp response) (keywordp (car response)))
      (append (plist-get response :steps)
              (seq-map (lambda (target)
                         (list :op op :target target))
                       (plist-get response :targets)))
    (seq-map (lambda (target)
               (list :op op :target target))
             response)))

(defun hitl-plan-collect--resume (response)
  "Append the steps in RESPONSE to the plan; an `:error' RESPONSE fails the step."
  (let ((plan hitl-plan-current-plan)
        (target hitl-plan-current-target))
    (when (and (consp response) (plist-get response :error))
      (error "Collecting failed: %s" (plist-get response :error)))
    (when (and (consp response) (keywordp (car response)))
      (when-let* ((description (plist-get response :description)))
        (setf (hitl-plan-description plan) description))
      (map-do (lambda (key value)
                (setf (hitl-plan-metadata plan)
                      (plist-put (hitl-plan-metadata plan) key value)))
              (plist-get response :metadata)))
    (let ((steps (hitl-plan-collect--steps response (plist-get target :op))))
      (when steps
        (hitl-plan-insert-steps plan nil steps))
      (when-let* ((callback (map-elt hitl-plan-collect--callbacks (hitl-plan-domain plan))))
        (funcall callback plan response)))))

(cl-defun hitl-plan-register-collect (domain &key collectors collected)
  "Register the `collect' operation for DOMAIN.
COLLECTORS is the list of collector functions DOMAIN's plans may run.
COLLECTED, when non-nil, is called with (PLAN RESPONSE) after the collected
steps are appended and before the plan is saved."
  (setf (map-elt hitl-plan-collect--allowed domain) collectors)
  (setf (map-elt hitl-plan-collect--callbacks domain) collected)
  (hitl-plan-register-op domain 'collect
    :key ?c
    :label "collect"
    :apply #'hitl-plan-collect--apply
    :resume #'hitl-plan-collect--resume
    :describe (lambda (&rest _) "gather the work for this plan")
    :schema '("none: the target names its collector")))

(defun hitl-plan-collect-format-target (target)
  "Return (FILE . LABEL) columns for a collect TARGET, or nil for another kind.
Domains call this first from their `:format-target' function."
  (when (plist-get target :collect)
    (cons "" (or (plist-get target :label) "collect"))))

(cl-defun hitl-plan-create-collecting (&key domain collector feature args op label
                                            description directory metadata)
  "Create an ordered plan in DOMAIN whose first step runs COLLECTOR.
COLLECTOR is called with ARGS, after requiring FEATURE where it runs, and
returns the targets, each of which becomes a step running OP.  LABEL names
the collect step.  DESCRIPTION, DIRECTORY and METADATA are as for
`hitl-plan-create'.  DOMAIN must have been given `hitl-plan-register-collect'.
Return the plan; start it with `hitl-plan-collect-start'."
  (hitl-plan-create
   :domain domain
   :execution 'steps
   :directory directory
   :metadata metadata
   :description description
   :targets (list (list :collect collector :feature feature :args args
                        :op op :label label))
   :ops '(collect)))

(defun hitl-plan-collect-start (plan &optional runner)
  "Run only the collect step of PLAN, leaving the steps it adds for review.
RUNNER overrides `hitl-plan-collect-runner' for this plan's collection."
  (let ((hitl-plan-collect-runner (or runner hitl-plan-collect-runner)))
    (hitl-plan-execute plan nil 1)))

(provide 'hitl-plan-collect)
;;; hitl-plan-collect.el ends here
