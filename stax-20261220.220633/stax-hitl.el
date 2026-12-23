;;; stax-hitl.el --- HITL plan domain and action export for stax -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Keywords: tools, convenience
;; URL: https://github.com/tychoish/stax.el

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Registers the `stax' domain and queueable operations on `hitl-plan',
;; allowing curated stacks and attached entry `:actions' to be staged,
;; reviewed, persisted, interrupted, and executed as `hitl' plans.

;;; Code:

(require 'hitl-plan)
(require 'hitl-plan-decide)
(require 'cl-lib)
(require 'json)
(require 'map)
(require 'org)
(require 'org-element)
(require 'seq)
(require 'stax-model)
(require 'stax-plan)
(require 'stax-store)
(require 'subr-x)

(declare-function sprite-state-path "sprite" (subpath))
(declare-function stax-effective-stack-id "stax-ui" (&optional tree))
(declare-function hitl-plan-review "hitl-plan-ui" (plan-or-id &optional display))
(declare-function agent-shell-workflow-get "agent-shell-workflow" (id))
(declare-function agent-shell-workflow-spec-args "agent-shell-workflow" (spec))
(declare-function agent-shell-workflow-dispatch "agent-shell-workflow" (id &rest args))
(declare-function agent-shell-queue-enqueue-with-spec "agent-shell-queue-core" (&rest args))

(defvar agent-shell-workflow-busy-shell-behavior)
(defvar agent-shell-workflow-debounce-interval)

(defvar stax-hitl-plan-directory nil
  "Optional override directory for persisted `stax' HITL plans.")

(defun stax-hitl-plan-directory ()
  "Return the directory used to persist `stax' HITL plans."
  (or stax-hitl-plan-directory
      (if (fboundp 'sprite-state-path)
          (sprite-state-path "stax/plans/")
        (locate-user-emacs-file "stax-plans/"))))

(defun stax-hitl--capture-target (tree entry)
  "Capture authoritative plan context for ENTRY in TREE."
  (let ((stack (stax-require-stack tree (stax-entry-stack-id entry))))
    (list :entry-id (stax-entry-id entry)
          :stack-id (stax-stack-id stack)
          :stack-title (stax-stack-title stack)
          :label (stax-entry-label entry)
          :target (copy-tree (stax-entry-target entry))
          :actions (copy-tree (stax-entry-actions entry)))))

(defun stax-hitl--sanitize-target (target)
  "Capture TARGET's entry identity without accepting caller-supplied context."
  (unless (and (plistp target)
               (seq-every-p (lambda (key) (memq key '(:entry_id :entry-id)))
                            (map-keys target)))
    (user-error "Stax targets accept only entry_id"))
  (let* ((entry-id (or (plist-get target :entry_id)
                       (plist-get target :entry-id)))
         (tree (stax-ensure-loaded)))
    (unless (and (stringp entry-id) (not (string-empty-p entry-id)))
      (user-error "Stax entry_id must be a nonempty string"))
    (when (and (plist-member target :entry_id)
               (plist-member target :entry-id)
               (not (equal (plist-get target :entry_id)
                           (plist-get target :entry-id))))
      (user-error "Conflicting stax entry identities"))
    (stax-hitl--capture-target tree (stax-require-entry tree entry-id))))

(defun stax-hitl--place-identity (target)
  "Return TARGET's place identity without volatile cursor or bookmark context."
  (list (mapcar (lambda (key) (plist-get target key))
                '(:file :buffer-name :directory :agent-shell-dir
                  :org-id :org-heading :mailx-msgid :mailx-context))
        (when-let* ((bookmark (plist-get target :bookmark)))
          (cons (car bookmark)
                (seq-remove
                 (lambda (attribute)
                   (memq (car attribute)
                         '(position front-context-string rear-context-string)))
                 (cdr bookmark))))))

(defun stax-hitl--denote-target-p (target)
  "Return non-nil when TARGET represents a Denote plan file."
  (and (plistp target) (stringp (plist-get target :denote-file))))

(defun stax-hitl--resolve-target (target)
  "Resolve TARGET plist for `hitl-plan'.
Returns TARGET for readable Denote plan files, a marker when a stax
entry buffer resolves, TARGET when the entry is still in the tree, or
nil if missing or rebound."
  (if (stax-hitl--denote-target-p target)
      (when (file-readable-p (plist-get target :denote-file))
        target)
    (let* ((eid (plist-get target :entry-id))
           (tr (stax-ensure-loaded))
           (entry (and eid (stax-get-entry tr eid))))
      (when (and entry
                 (or (not (plist-member target :target))
                     (equal (stax-hitl--place-identity (plist-get target :target))
                            (stax-hitl--place-identity (stax-entry-target entry)))))
        (let ((res (stax-resolve-target (stax-entry-target entry))))
          (if (plist-get res :ok)
              (let* ((buf (plist-get res :buffer))
                     (pt (or (plist-get res :point)
                             (plist-get (stax-entry-target entry) :point))))
                (with-current-buffer buf
                  (let ((pos (if (integerp pt)
                                 (min (max (point-min) pt) (point-max))
                               (point))))
                    (set-marker (make-marker) pos buf))))
            target))))))

(defun stax-hitl--format-target (target)
  "Format TARGET as `(COLUMN . LABEL)' for `hitl-plan' review UI."
  (if (stax-hitl--denote-target-p target)
      (let ((file (plist-get target :denote-file)))
        (cons (abbreviate-file-name file)
              (or (plist-get target :title)
                  (plist-get target :denote-id)
                  (file-name-nondirectory file))))
    (cons (or (plist-get target :stack-title) "Root")
          (or (plist-get target :label)
              (plist-get target :entry-id)
              "stax-entry"))))

(defun stax-hitl--visit-target (target &optional other-window)
  "Visit the stax or Denote TARGET, optionally in OTHER-WINDOW."
  (if (stax-hitl--denote-target-p target)
      (when-let* ((file (plist-get target :denote-file))
                  ((file-exists-p file)))
        (if other-window
            (find-file-other-window file)
          (find-file file)))
    (when-let* ((eid (plist-get target :entry-id)))
      (stax-restore-entry (stax-ensure-loaded) eid
                          (and other-window #'switch-to-buffer-other-window)))))

(defun stax-hitl--op-key (op)
  "Return canonical `(NAME . ARGS)' key for `hitl-plan-op' OP."
  (cons (hitl-plan-op-name op)
        (hitl-plan-op-args op)))

(defun stax-hitl--after-steps-added (plan new-steps)
  "Mark steps in NEW-STEPS skipped when PLAN respects entry `:actions'."
  (when (plist-get (hitl-plan-metadata plan) :respect-entry-actions)
    (seq-do
     (lambda (step)
       (let* ((target (hitl-plan-step-target step))
              (actions (plist-get target :actions))
              (key (stax-hitl--op-key (hitl-plan-step-op step))))
         (when (and actions (not (member key actions)))
           (setf (hitl-plan-step-status step) 'skipped))))
     new-steps)))

(defun stax-hitl--current-target ()
  "Return the original target plist for `hitl-plan-current-step'."
  (hitl-plan-step-target hitl-plan-current-step))

(defun stax-hitl--apply-annotate (note)
  "Apply annotation NOTE to the current `hitl-plan' stax entry."
  (let* ((tr (stax-ensure-loaded))
         (eid (plist-get (stax-hitl--current-target) :entry-id)))
    (stax-annotate-entry-in-tree tr eid note)
    (stax-commit-change)))

(defun stax-hitl--apply-set-status (status-name)
  "Set status STATUS-NAME on the current `hitl-plan' stax entry."
  (let* ((tr (stax-ensure-loaded))
         (eid (plist-get (stax-hitl--current-target) :entry-id))
         (sym (if (symbolp status-name)
                  status-name
                (intern status-name))))
    (stax-set-entry-status tr eid sym)
    (stax-commit-change)))

(defun stax-hitl--apply-mark-done ()
  "Mark the current `hitl-plan' stax entry as `done'."
  (stax-hitl--apply-set-status 'done))

(defun stax-hitl--apply-remove ()
  "Remove the current `hitl-plan' stax entry from its stack."
  (let* ((tr (stax-ensure-loaded))
         (eid (plist-get (stax-hitl--current-target) :entry-id)))
    (stax-remove-entry tr eid)
    (stax-commit-change)))

(defun stax-hitl--target-directory (&optional agent)
  "Return the current target's directory, preferring its shell for AGENT."
  (let* ((cur (and hitl-plan-current-step (stax-hitl--current-target)))
         (target (plist-get cur :target)))
    (or (and agent (plist-get target :agent-shell-dir))
        (plist-get target :directory)
        (when-let* ((file (or (plist-get target :file)
                              (plist-get cur :denote-file))))
          (file-name-directory file))
        default-directory)))

(defun stax-hitl--target-profile ()
  "Return optional agent profile configured on the current target."
  (let* ((cur (and hitl-plan-current-step (stax-hitl--current-target)))
         (target (plist-get cur :target)))
    (or (plist-get target :profile)
        (plist-get cur :profile))))

(defun stax-hitl--apply-compile (command)
  "Run compilation COMMAND in the current target entry's directory."
  (let ((default-directory (stax-hitl--target-directory)))
    (compile command)))

(defun stax-hitl--agent-buffer (name)
  "Return the live agent shell named NAME or signal an error."
  (unless (and (stringp name) (not (string-empty-p name)))
    (user-error "An explicit agent-shell buffer name is required"))
  (let ((buffer (get-buffer name)))
    (unless (and buffer
                 (with-current-buffer buffer (derived-mode-p 'agent-shell-mode)))
      (user-error "Agent-shell buffer is unavailable: %s" name))
    buffer))

(defun stax-hitl--workflow-arguments (workflow arguments)
  "Validate WORKFLOW and return its fully supplied ARGUMENTS plist.
Missing required arguments fail instead of prompting during execution."
  (unless (and (stringp workflow) (not (string-empty-p workflow)))
    (user-error "A registered workflow name is required"))
  (unless (and (fboundp 'agent-shell-workflow-get)
               (fboundp 'agent-shell-workflow-dispatch))
    (user-error "Package agent-shell-workflow is not loaded"))
  (unless (plistp arguments)
    (user-error "Workflow arguments must be an object"))
  (let ((spec (agent-shell-workflow-get (intern workflow)))
        (normalized (copy-sequence arguments)))
    (unless spec (user-error "Unknown workflow: %s" workflow))
    (dolist (argument (agent-shell-workflow-spec-args spec))
      (let* ((name (car argument))
             (key (intern (concat ":" (string-remove-prefix ":" (symbol-name name)))))
             (options (cdr argument))
             (type (or (plist-get options :type) 'string))
             (value (plist-get normalized key)))
        (when (and (not (plist-get options :optional))
                   (not (plist-member normalized key)))
          (user-error "Missing workflow argument: %s" name))
        (when (plist-member normalized key)
          (unless (pcase type
                    ('integer (integerp value))
                    ('symbol (or (symbolp value) (stringp value)))
                    (_ (stringp value)))
            (user-error "Invalid workflow argument %s: expected %s" name type))
          (when (and (not (plist-get options :optional)) (equal value ""))
            (user-error "Workflow argument %s cannot be empty" name))
          (when (and (eq type 'symbol) (stringp value))
            (setq normalized (plist-put normalized key (intern value)))))))
    normalized))

(defun stax-hitl--apply-workflow (workflow buffer &optional arguments)
  "Dispatch WORKFLOW with ARGUMENTS in BUFFER or target directory/profile."
  (let* ((has-buf (and (stringp buffer) (not (string-empty-p buffer))))
         (dir (stax-hitl--target-directory t))
         (profile (stax-hitl--target-profile))
         (shell (if (or has-buf (null dir))
                    (stax-hitl--agent-buffer buffer)
                  nil))
         (values (stax-hitl--workflow-arguments workflow arguments))
         (agent-shell-workflow-busy-shell-behavior 'queue)
         (agent-shell-workflow-debounce-interval nil))
    (apply #'agent-shell-workflow-dispatch
           (intern workflow)
           :args values
           :target (or shell :queue)
           :submit t
           :context-dir dir
           :buffer-display :background
           (when profile
             (list :providers (list profile))))))

(defun stax-hitl--asq-available-p ()
  "Return non-nil when `agent-shell-queue' enqueue functions are bound."
  (or (fboundp 'agent-shell-queue-enqueue-with-spec)
      (fboundp 'agent-shell-queue-add)
      (fboundp 'agent-shell-queue-add-directory)
      (fboundp 'agent-shell-queue-add-unassigned)))

(defun stax-hitl--apply-prompt (prompt buffer)
  "Enqueue PROMPT for BUFFER via `stax-plan--enqueue-asq' with shell-spec."
  (unless (stax-hitl--asq-available-p)
    (user-error "Package agent-shell-queue is not loaded"))
  (unless (and (stringp prompt) (not (string-empty-p (string-trim prompt))))
    (user-error "Agent prompt cannot be empty"))
  (let* ((has-buf (and (stringp buffer) (not (string-empty-p buffer))))
         (dir (stax-hitl--target-directory t))
         (profile (stax-hitl--target-profile))
         (shell (if (or has-buf (null dir))
                    (stax-hitl--agent-buffer buffer)
                  nil))
         (shell-spec (append (list :strategy (if shell 'reuse 'new)
                                   :dir dir
                                   :display :background)
                             (when profile
                               (list :providers (list profile))))))
    (stax-plan--enqueue-asq prompt shell dir shell-spec)))

(defun stax-hitl--org-insert-logbook-here (entry-text)
  "Insert ENTRY-TEXT into the current Org subtree's :LOGBOOK: drawer."
  (save-restriction
    (org-narrow-to-subtree)
    (let ((log-drawer (org-element-map (org-element-parse-buffer) 'drawer
                        (lambda (d)
                          (when (equal (org-element-property :drawer-name d)
                                       "LOGBOOK")
                            d))
                        nil t)))
      (if log-drawer
          (progn
            (goto-char (org-element-property :contents-begin log-drawer))
            (insert entry-text))
        (org-end-of-meta-data nil)
        (unless (bolp)
          (insert "\n"))
        (insert ":LOGBOOK:\n" entry-text ":END:\n")))))

(defun stax-hitl--org-resolve-heading-at-point (note)
  "Transition the Org QUESTION heading at point to ANSWERED with NOTE."
  (save-excursion
    (if (member "ANSWERED" (and (boundp 'org-todo-keywords-1)
                                org-todo-keywords-1))
        (let ((mark-active nil))
          (org-todo "ANSWERED"))
      (beginning-of-line)
      (when (looking-at "^\\(\\*+ +\\)QUESTION\\b")
        (replace-match "\\1ANSWERED")))
    (stax-hitl--org-insert-logbook-here
     (format "- State \"ANSWERED\" from \"QUESTION\" %s \\\\\n  %s\n"
             (format-time-string "[%Y-%m-%d %a %H:%M]")
             note))))

(defun stax-hitl--question-match-p (target)
  "Return non-nil when Org heading at point matches decision TARGET."
  (when (or (equal (org-get-todo-state) "QUESTION")
            (looking-at-p "^\\*+ +QUESTION\\(?:[ \t]\\|$\\)"))
    (let* ((qid (plist-get target :question-id))
           (qtitle (plist-get target :question-title))
           (cur-id (or (org-entry-get (point) "CUSTOM_ID")
                       (org-entry-get (point) "ID")))
           (cur-title (replace-regexp-in-string
                       "\\`QUESTION[ \t]*" ""
                       (org-get-heading t t t t))))
      (if qid
          (equal cur-id qid)
        (equal cur-title qtitle)))))

(defun stax-hitl--decision-note (step)
  "Format the Org resolution note for completed decision STEP."
  (let ((resp (hitl-plan-step-response step))
        (def (plist-get (hitl-plan-step-target step) :default)))
    (cond
     ((eq resp 'defer) "Optional question deferred/accepted")
     ((eq resp 'answered) "Answered during HITL review")
     ((and (stringp resp) (equal resp def))
      (format "Accepted default: %s" resp))
     ((stringp resp) (format "Answered: %s" resp))
     (t (format "Resolved: %S" resp)))))

(defun stax-hitl-sync-denote-decisions (plan)
  "Write completed `decide' step responses from PLAN back to its Org file.
Returns the count of Org headings updated."
  (let* ((abs-file (plist-get (hitl-plan-metadata plan) :denote-file))
         (steps (seq-filter
                 (lambda (step)
                   (and (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
                        (eq (hitl-plan-step-status step) 'done)
                        (not (eq (hitl-plan-step-response step) 'keep-open))
                        (not (plist-get (hitl-plan-step-meta step) :synced))))
                 (hitl-plan-steps plan)))
         (updated 0))
    (when (and abs-file steps)
      (with-current-buffer (find-file-noselect abs-file)
        (save-excursion
          (save-restriction
            (widen)
            (dolist (step steps)
              (let ((target (hitl-plan-step-target step))
                    (matched-pos nil)
                    (qline (plist-get (hitl-plan-step-target step) :question-line)))
                (org-map-entries
                 (lambda ()
                   (when (stax-hitl--question-match-p target)
                     (when (or (null matched-pos)
                               (and qline (= (line-number-at-pos (point) t) qline)))
                       (setq matched-pos (point)))))
                 nil 'file)
                (when matched-pos
                  (goto-char matched-pos)
                  (stax-hitl--org-resolve-heading-at-point
                   (stax-hitl--decision-note step))
                  (setq updated (1+ updated)))
                (setf (hitl-plan-step-meta step)
                      (plist-put (copy-sequence (hitl-plan-step-meta step))
                                 :synced t))))))
        (when (buffer-modified-p)
          (let ((save-silently t))
            (save-buffer)))))
    updated))

(defun stax-hitl--org-log-signoff (file prev-status req-count)
  "Record a signoff LOGBOOK entry in Denote plan FILE.
PREV-STATUS is the previous `#+execution_status:' and REQ-COUNT is the
count of unresolved required questions overridden."
  (let* ((actor (or (and (stringp user-login-name)
                         (not (string-empty-p user-login-name))
                         user-login-name)
                    "human"))
         (log-note (if (> req-count 0)
                       (format "Signed off by %s (force override: %d required question(s) unresolved)"
                               actor req-count)
                     (format "Signed off by %s" actor)))
         (entry-text (format "- State \"approved\" from %S %s \\\\\n  %s\n"
                             prev-status
                             (format-time-string "[%Y-%m-%d %a %H:%M]")
                             log-note)))
    (with-current-buffer (find-file-noselect file)
      (save-excursion
        (save-restriction
          (widen)
          (let* ((tree (org-element-parse-buffer 'headline))
                 (exec-hl (org-element-map tree 'headline
                            (lambda (hl)
                              (when (and (= (org-element-property :level hl) 1)
                                         (equal (org-element-property :raw-value hl)
                                                "Execution Plan"))
                                hl))
                            nil t))
                 (first-hl (or exec-hl
                               (org-element-map tree 'headline #'identity nil t))))
            (if first-hl
                (progn
                  (goto-char (org-element-property :begin first-hl))
                  (stax-hitl--org-insert-logbook-here entry-text))
              (goto-char (point-max))
              (unless (bolp)
                (insert "\n"))
              (insert ":LOGBOOK:\n" entry-text ":END:\n")))))
      (when (buffer-modified-p)
        (let ((save-silently t))
          (save-buffer))))))

(defun stax-hitl--apply-plan-signoff ()
  "Sync HITL decisions to Denote Org file, approve status, and park entry."
  (when (or (hitl-plan-restricted-p)
            (hitl-plan-origin-mcp-p hitl-plan-current-plan))
    (user-error "MCP-origin plans cannot sign off Denote plans"))
  (let* ((target (stax-hitl--current-target))
         (abs-file (expand-file-name (plist-get target :denote-file)))
         (force (plist-get target :force)))
    (when-let* ((buf (find-buffer-visiting abs-file)))
      (when (buffer-modified-p buf)
        (user-error "Plan buffer %s has unsaved edits; save before signing off"
                    (buffer-name buf))))
    (stax-hitl-sync-denote-decisions hitl-plan-current-plan)
    (let* ((meta (stax-plan--read-metadata abs-file))
           (prev-status (or (plist-get meta :execution-status) "proposed"))
           (remaining (stax-plan--unresolved-questions abs-file))
           (required-list (seq-filter (lambda (q)
                                        (and (not (plist-get q :optional))
                                             (not (plist-get q :default))))
                                      remaining))
           (req-count (length required-list)))
      (when (and (> req-count 0) (not force))
        (user-error "Cannot sign off %s: %d required unresolved question(s) remain"
                    (file-name-nondirectory abs-file) req-count))
      (stax-plan--set-execution-status abs-file "approved")
      (stax-hitl--org-log-signoff abs-file prev-status req-count)
      (stax-plan-park abs-file :annotation "[approved]" :status 'finished))))

(defun stax-hitl--register-ops ()
  "Register `stax' operations on `hitl-plan'."
  (hitl-plan-register-op 'stax 'review
    :key ?r
    :label "review"
    :queueable t
    :apply #'ignore
    :describe (lambda () "review entry")
    :from-json (lambda (_args) nil))
  (hitl-plan-register-op 'stax 'annotate
    :key ?a
    :label "annotate"
    :queueable t
    :read-args (lambda () (list (read-string "Annotation: ")))
    :validate (lambda (note)
                (unless (stringp note)
                  "annotation must be a string"))
    :apply #'stax-hitl--apply-annotate
    :describe (lambda (note) (format "annotate: %s" note))
    :from-json (lambda (args) (list (or (map-elt args :note) "")))
    :schema '((:name "note" :type "string" :description "Entry annotation")))
  (hitl-plan-register-op 'stax 'set-status
    :key ?s
    :label "set-status"
    :queueable t
    :read-args (lambda ()
                 (list (completing-read "Status: "
                                        '("active" "finished" "failed" "done")
                                        nil t)))
    :validate (lambda (status)
                (let ((sym (if (symbolp status)
                               status
                             (intern status))))
                  (unless (memq sym stax-valid-entry-statuses)
                    (format "invalid status: %s" status))))
    :apply #'stax-hitl--apply-set-status
    :describe (lambda (status) (format "set status: %s" status))
    :from-json (lambda (args) (list (map-elt args :status)))
    :schema '((:name "status" :type "string" :description "New status")))
  (hitl-plan-register-op 'stax 'mark-done
    :key ?x
    :label "mark-done"
    :queueable t
    :apply #'stax-hitl--apply-mark-done
    :describe (lambda () "mark entry done")
    :from-json (lambda (_args) nil))
  (hitl-plan-register-op 'stax 'remove-entry
    :key ?d
    :label "remove-entry"
    :queueable nil
    :order-last t
    :apply #'stax-hitl--apply-remove
    :describe (lambda () "remove entry from stack")
    :from-json (lambda (_args) nil))
  (hitl-plan-register-op 'stax 'compile
    :key ?c
    :label "compile"
    :queueable t
    :read-args (lambda () (list (read-string "Compile command: ")))
    :validate (lambda (cmd)
                (when (or (not (stringp cmd)) (string-empty-p cmd))
                  "compile command cannot be empty"))
    :apply #'stax-hitl--apply-compile
    :describe (lambda (cmd) (format "compile: %s" cmd))
    :from-json (lambda (args) (list (map-elt args :command)))
    :schema '((:name "command" :type "string" :description "Shell command")))
  (hitl-plan-register-op 'stax 'workflow
    :key ?w
    :label "dispatch workflow"
    :queueable t
    :read-args (lambda ()
                 (list (read-string "Workflow: ")
                       (read-buffer "Agent shell: " nil t)
                       (json-parse-string (read-string "Arguments (JSON): " "{}")
                                          :object-type 'plist :array-type 'list)))
    :validate (lambda (workflow buffer &optional arguments)
                (condition-case problem
                    (progn
                      (stax-hitl--agent-buffer buffer)
                      (stax-hitl--workflow-arguments workflow arguments)
                      nil)
                  (error (error-message-string problem))))
    :apply #'stax-hitl--apply-workflow
    :describe (lambda (workflow buffer &optional arguments)
                (format "dispatch workflow %s in %s: %S" workflow buffer arguments))
    :from-json (lambda (args)
                 (list (map-elt args :workflow) (map-elt args :buffer)
                       (map-elt args :arguments)))
    :schema '((:name "workflow" :type "string" :description "Registered workflow ID")
              (:name "buffer" :type "string" :description "Destination agent shell")
              (:name "arguments" :type "object" :description "Workflow template values")))
  (hitl-plan-register-op 'stax 'prompt
    :key ?p
    :label "enqueue prompt"
    :queueable t
    :read-args (lambda ()
                 (list (read-string "Agent task: ")
                       (read-buffer "Agent shell: " nil t)))
    :validate (lambda (prompt buffer)
                (condition-case problem
                    (progn
                      (unless (stax-hitl--asq-available-p)
                        (user-error "Package agent-shell-queue is not loaded"))
                      (unless (and (stringp prompt)
                                   (not (string-empty-p (string-trim prompt))))
                        (user-error "Agent prompt cannot be empty"))
                      (stax-hitl--agent-buffer buffer)
                      nil)
                  (error (error-message-string problem))))
    :apply #'stax-hitl--apply-prompt
    :describe (lambda (prompt buffer) (format "enqueue in %s: %s" buffer prompt))
    :from-json (lambda (args) (list (map-elt args :prompt) (map-elt args :buffer)))
    :schema '((:name "prompt" :type "string" :description "Explicit task text")
              (:name "buffer" :type "string" :description "Destination agent shell")))
  (hitl-plan-register-op 'stax 'plan-signoff
    :key ?S
    :label "plan-signoff"
    :queueable nil
    :order-last t
    :apply #'stax-hitl--apply-plan-signoff
    :describe (lambda () "sign off Denote plan")
    :from-json (lambda (_args) nil)))

;;;###autoload
(defun stax-hitl-setup ()
  "Register the `stax' domain and operations on `hitl-plan'."
  (let ((domain (hitl-plan-register-domain 'stax
                  :label "Stax"
                  :resolve-target #'stax-hitl--resolve-target
                  :format-target #'stax-hitl--format-target
                  :visit-target #'stax-hitl--visit-target
                  :sanitize-target #'stax-hitl--sanitize-target
                  :directory #'stax-hitl-plan-directory
                  :unresolved-status 'missing
                  :unresolved-message "Entry removed or rebound; create a new plan"
                  :after-steps-added #'stax-hitl--after-steps-added)))
    (stax-hitl--register-ops)
    domain))

;;;###autoload
(defun stax-hitl-ensure-domain ()
  "Register the `stax' HITL domain unless already registered."
  (unless (hitl-plan-get-domain 'stax)
    (stax-hitl-setup)))

(defun stax-hitl--collect-entries (tree stack-id include-children)
  "Collect `(STACK . ENTRY)' pairs for STACK-ID in TREE.
When INCLUDE-CHILDREN is non-nil, traverses child stacks depth-first."
  (if (not include-children)
      (let ((stack (stax-require-stack tree stack-id)))
        (seq-map (lambda (entry) (cons stack entry))
                 (stax-stack-entries tree stack-id)))
    (let ((frontier (list stack-id))
          (pairs nil))
      (while frontier
        (let* ((sid (pop frontier))
               (stack (stax-require-stack tree sid)))
          (seq-do (lambda (entry)
                    (push (cons stack entry) pairs))
                  (stax-stack-entries tree sid))
          (setq frontier (append (stax-stack-child-ids stack) frontier))))
      (nreverse pairs))))

;;;###autoload
(cl-defun stax-export-hitl-plan
    (tree &optional stack-id &key include-children ops execution description directory
          review origin)
  "Stage entries from STACK-ID in TREE as a resumable `hitl-plan'.
When INCLUDE-CHILDREN is non-nil, includes descendant stacks.
OPS defaults to distinct attached entry `:actions', or `((review))'.
EXECUTION is `bulk' or `steps'.  When REVIEW is non-nil, opens the
review buffer.  ORIGIN records provenance, such as `mcp' for agent plans."
  (interactive
   (let ((tr (stax-ensure-loaded)))
     (list tr (stax-effective-stack-id tr)
           :include-children current-prefix-arg
           :review t)))
  (stax-hitl-ensure-domain)
  (let* ((tr (or tree (stax-ensure-loaded)))
         (sid (or stack-id (stax-tree-root-id tr)))
         (stack (stax-require-stack tr sid))
         (pairs (stax-hitl--collect-entries tr sid include-children)))
    (unless pairs
      (user-error "Stack %s has no active entries to export"
                  (stax-stack-title stack)))
    (let* ((targets
            (seq-map
             (lambda (pair)
               (stax-hitl--capture-target tr (cdr pair)))
             pairs))
           (attached-ops
            (seq-uniq (seq-mapcat (lambda (pair)
                                    (stax-entry-actions (cdr pair)))
                                  pairs)))
           (use-attached (and (null ops) attached-ops))
           (plan-ops (or ops attached-ops '((review))))
           (plan (hitl-plan-create
                  :domain 'stax
                  :description (or description
                                   (format "stax: %s" (stax-stack-title stack)))
                  :targets targets
                  :ops plan-ops
                  :execution (or execution 'bulk)
                  :directory directory
                  :metadata (list :stack-id sid :origin origin
                                  :respect-entry-actions (and use-attached t)))))
      (when (and review (fboundp 'hitl-plan-review))
        (hitl-plan-review plan))
      plan)))

(defun stax-hitl--question-step-spec (question)
  "Build a `decide' step spec plist from Denote QUESTION plist."
  (let* ((title (plist-get question :title))
         (qid (or (plist-get question :id)
                  (format "q-%d" (or (plist-get question :line) 0))))
         (def-val (plist-get question :default))
         (optional-p (plist-get question :optional))
         (required-p (and (not def-val) (not optional-p)))
         (options (cond
                   (def-val
                    (list (cons def-val (format "Accept default: %s" def-val))
                          (cons 'answered "Mark answered")
                          (cons 'keep-open "Leave unresolved")))
                   (optional-p
                    (list (cons 'defer "Defer optional question")
                          (cons 'answered "Mark answered")
                          (cons 'keep-open "Leave unresolved")))
                   (t
                    (list (cons 'answered "Mark question answered")
                          (cons 'keep-open "Leave unresolved")))))
         (default-key (cond
                       (def-val def-val)
                       (optional-p 'defer)
                       (t 'answered))))
    (list :op 'decide
          :target (list :id qid
                        :prompt title
                        :options options
                        :default default-key
                        :risky (and required-p t)
                        :question-id (plist-get question :id)
                        :question-title title
                        :question-line (plist-get question :line)
                        :optional (and optional-p t)))))

(defun stax-hitl-find-denote-plan (plan-file &optional directory)
  "Find an unfinished non-MCP `stax' HITL plan for PLAN-FILE in DIRECTORY."
  (let ((abs-file (expand-file-name plan-file))
        (dir (or directory (stax-hitl-plan-directory))))
    (seq-find
     (lambda (plan)
       (and (eq (hitl-plan-domain plan) 'stax)
            (not (hitl-plan-origin-mcp-p plan))
            (equal (plist-get (hitl-plan-metadata plan) :denote-file)
                   abs-file)
            (seq-some (lambda (step)
                        (and (eq (hitl-plan-op-name (hitl-plan-step-op step))
                                 'decide)
                             (memq (hitl-plan-step-status step)
                                   '(waiting ready done))))
                      (hitl-plan-steps plan))))
     (hitl-plan-list '(paused) dir 'stax))))

;;;###autoload
(cl-defun stax-hitl-plan-from-denote
    (plan-file &key (accept-defaults t) force directory origin review)
  "Project Denote PLAN-FILE questions and signoff into a `stax' `hitl-plan'.
Unresolved QUESTION headings become `decide' steps (`assume-default' when
defaulted/optional and ACCEPT-DEFAULTS is non-nil; `must-stop' when
required), followed by a `plan-signoff' step.  When FORCE is non-nil,
`must-stop' steps are marked skipped so signoff can proceed.  DIRECTORY
overrides the plan store directory.  Stores `:denote-id' and
`:denote-file' in plan metadata and preserves ORIGIN.  When REVIEW is
non-nil, opens the review buffer."
  (stax-hitl-ensure-domain)
  (let* ((abs-file (expand-file-name plan-file))
         (meta (stax-plan--read-metadata abs-file))
         (plan-id (plist-get meta :plan-id))
         (title (or (plist-get meta :title) (file-name-base abs-file)))
         (exec-status (or (plist-get meta :execution-status) "proposed"))
         (questions (stax-plan--unresolved-questions abs-file))
         (auto-specs nil)
         (stop-specs nil))
    (dolist (q questions)
      (let ((spec (stax-hitl--question-step-spec q)))
        (if (plist-get (plist-get spec :target) :risky)
            (push spec stop-specs)
          (push spec auto-specs))))
    (let* ((signoff-spec
            (list :op 'plan-signoff
                  :target (list :denote-id plan-id
                                :denote-file abs-file
                                :title title
                                :execution-status exec-status
                                :force (and force t))))
           (step-specs (append (nreverse auto-specs)
                               (nreverse stop-specs)
                               (list signoff-spec)))
           (plan (hitl-plan-create
                  :domain 'stax
                  :description (format "signoff: %s (%s)" title plan-id)
                  :execution 'steps
                  :directory directory
                  :metadata (list :denote-id plan-id
                                  :denote-file abs-file)
                  :targets nil
                  :ops nil
                  :save nil)))
      (hitl-plan-insert-steps plan nil step-specs)
      (dolist (step (hitl-plan-steps plan))
        (when (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
          (let ((risky (plist-get (hitl-plan-step-target step) :risky)))
            (when (and (not risky) (not accept-defaults))
              (setf (hitl-plan-step-meta step)
                    '(:policy (set . keep-open))))
            (when (and risky force)
              (setf (hitl-plan-step-status step) 'skipped
                    (hitl-plan-step-message step)
                    "Skipped via force signoff")))))
      (when origin
        (setf (hitl-plan-metadata plan)
              (plist-put (copy-sequence (hitl-plan-metadata plan))
                         :origin origin)))
      (hitl-plan-save plan)
      (when (and review (fboundp 'hitl-plan-review))
        (hitl-plan-review plan))
      plan)))

(provide 'stax-hitl)
;;; stax-hitl.el ends here
