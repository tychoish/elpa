;;; stax-adapters.el --- Completion source adapters for stax -*- lexical-binding: t; -*-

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

;; Normalized completion event ingestion and optional adapters for
;; compilation, `agent-shell-queue' item completion, and opt-in
;; `agent-shell' turn completion.
;;
;; Note on Magit Dash CI: `magit-dash-gh-ci' caches CI status in a
;; private hash table without a public per-run transition hook.  Rather
;; than polling unrelated repositories or coupling to private internals,
;; `stax-adapters' exposes `stax-register-completion-provider' and
;; `stax-record-completion' so verified upstream hooks can plug in.

;;; Code:

(require 'map)
(require 'seq)
(require 'stax-model)
(require 'stax-store)
(require 'subr-x)

(declare-function agent-shell-queue-item-id "agent-shell-queue-core" (item))
(declare-function agent-shell-queue-item-outcome "agent-shell-queue-core" (item))
(declare-function agent-shell-queue-enqueue "agent-shell-queue-ui" (prompt &optional buf background delay-before delay-after))
(declare-function agent-shell-workflow-dispatch "agent-shell-workflow" (id &rest keys))
(declare-function agent-shell-workflow-read "agent-shell-workflow" (&optional prompt))
(declare-function agent-shell-workflow-spec-id "agent-shell-workflow" (spec))
(declare-function agent-shell-subscribe-to "agent-shell" (&rest args))
(declare-function agent-shell-unsubscribe "agent-shell" (&rest args))
(declare-function stax-plan--on-diff-review-verdict "stax-plan" (&rest _args))

(defcustom stax-enable-compilation-adapter t
  "When non-nil, observe `compilation-finish-functions' when active."
  :type 'boolean
  :group 'stax)

(defcustom stax-enable-asq-adapter t
  "When non-nil, observe `agent-shell-queue-item-done-hook' when active."
  :type 'boolean
  :group 'stax)

(defcustom stax-enable-agent-turn-adapter nil
  "When non-nil, subscribe to `agent-shell' turn-complete events.
Disabled by default because a single agent turn is distinct from an
entire queued item or finished conversation."
  :type 'boolean
  :group 'stax)

(defcustom stax-enable-diff-review-adapter t
  "When non-nil, observe `diff-review--set-verdict' when active."
  :type 'boolean
  :group 'stax)

(defvar stax-completion-hook nil
  "Hook run when a new completion event updates a stax entry.
Functions receive `(ENTRY SOURCE RUN-ID STATUS)'.")

(defvar stax--adapters-active nil
  "Non-nil when stax completion adapters are currently installed.")

(defvar stax--completion-providers (make-hash-table :test #'equal)
  "Registry mapping provider names to `(:setup FN :teardown FN :active BOOL)'.")

(defvar stax--compilation-generations (make-hash-table :test #'eq)
  "Map from compilation buffer to current integer run generation.")

(defvar stax--agent-turn-subscriptions (make-hash-table :test #'eq)
  "Map from `agent-shell' buffer to plist `(:tokens LIST :seq INT)'.")

(defun stax-record-completion
    (tree entry-id source run-id status &optional time context)
  "Record a normalized completion event on ENTRY-ID in TREE.
SOURCE identifies the provider; RUN-ID identifies the run/generation.
STATUS must be `finished' or `failed'.  Duplicate reports matching the
same SOURCE, RUN-ID, and STATUS are ignored.  Returns the updated
`stax-entry' or nil when skipped."
  (unless (memq status '(finished failed))
    (user-error "Completion status must be `finished' or `failed', got %S"
                status))
  (when-let* ((entry (stax-get-entry tree entry-id)))
    (let ((run-key (format "%s" run-id)))
      (unless (and (equal (stax-entry-completion-source entry) source)
                   (equal (stax-entry-completion-run-id entry) run-key)
                   (eq (stax-entry-status entry) status))
        (let ((ts (or time (stax-now))))
          (setf (stax-entry-completion-source entry) source)
          (setf (stax-entry-completion-run-id entry) run-key)
          (setf (stax-entry-status entry) status)
          (setf (stax-entry-status-context entry) context)
          (setf (stax-entry-completed-at entry) ts)
          (stax-request-save)
          (run-hook-with-args 'stax-completion-hook entry source run-key status)
          entry)))))

(defun stax-reset-entry-run (tree entry-id &optional status)
  "Reset completion state on ENTRY-ID in TREE for a new run.
STATUS defaults to `active'."
  (when-let* ((entry (stax-get-entry tree entry-id)))
    (setf (stax-entry-status entry) (or status 'active))
    (setf (stax-entry-status-context entry) nil)
    (setf (stax-entry-completed-at entry) nil)
    (setf (stax-entry-completion-run-id entry) nil)
    (stax-request-save)
    entry))

(defun stax--on-compilation-start (_proc)
  "Bump compilation run generation and reset matching stax entries."
  (when (and stax--adapters-active stax--tree)
    (let* ((buf (current-buffer))
           (gen (1+ (or (map-elt stax--compilation-generations buf) 0))))
      (setf (map-elt stax--compilation-generations buf) gen)
      (seq-do (lambda (entry)
                (stax-reset-entry-run stax--tree (stax-entry-id entry)))
              (stax-find-entries-by-buffer stax--tree buf)))))

(defun stax--on-compilation-finish (buf status-str)
  "Record compilation completion for BUF with STATUS-STR."
  (when (and stax--adapters-active stax--tree (buffer-live-p buf))
    (let* ((trimmed (string-trim (or status-str "")))
           (status (if (string-prefix-p "finished" trimmed)
                       'finished
                     'failed))
           (gen (or (map-elt stax--compilation-generations buf) 1))
           (run-id (format "compile:%s:%d" (buffer-name buf) gen)))
      (seq-do (lambda (entry)
                (stax-record-completion
                 stax--tree (stax-entry-id entry)
                 'compilation run-id status nil trimmed))
              (stax-find-entries-by-buffer stax--tree buf)))))

(defun stax--on-asq-item-done (buf-name item)
  "Handle `agent-shell-queue-item-done-hook' for BUF-NAME and ITEM."
  (when (and stax--adapters-active stax--tree)
    (when-let* ((buf (get-buffer buf-name)))
      (let* ((item-id (if (fboundp 'agent-shell-queue-item-id)
                          (agent-shell-queue-item-id item)
                        (plist-get item :id)))
             (outcome (if (fboundp 'agent-shell-queue-item-outcome)
                          (agent-shell-queue-item-outcome item)
                        (plist-get item :outcome)))
             (status (if (memq outcome '(aborted interrupted error failed))
                         'failed
                       'finished))
             (run-id (format "asq:%s" (or item-id (stax-now))))
             (ctx (format "ASQ item %s" (or outcome 'done))))
        (seq-do (lambda (entry)
                  (stax-record-completion
                   stax--tree (stax-entry-id entry)
                   'asq run-id status nil ctx))
                (stax-find-entries-by-buffer stax--tree buf))))))

(defun stax-detach-agent-turn-buffer (buf)
  "Unsubscribe `agent-shell' turn listeners attached to BUF."
  (when-let* ((info (map-elt stax--agent-turn-subscriptions buf)))
    (when (fboundp 'agent-shell-unsubscribe)
      (seq-do (lambda (tok)
                (ignore-errors (agent-shell-unsubscribe :subscription tok)))
              (plist-get info :tokens)))
    (map-delete stax--agent-turn-subscriptions buf))
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (remove-hook 'kill-buffer-hook #'stax--on-agent-buffer-kill t))))

(defun stax--on-agent-buffer-kill ()
  "Clean up `agent-shell' turn subscriptions when a tracked buffer dies."
  (stax-detach-agent-turn-buffer (current-buffer)))

(defun stax--on-agent-turn-complete (buf _event)
  "Record an opt-in `agent-shell' turn-complete event for BUF."
  (when (and stax--adapters-active stax--tree (buffer-live-p buf))
    (let* ((info (map-elt stax--agent-turn-subscriptions buf))
           (next-seq (1+ (or (plist-get info :seq) 0)))
           (run-id (format "turn:%s:%d" (buffer-name buf) next-seq)))
      (when info
        (setf (map-elt stax--agent-turn-subscriptions buf)
              (plist-put (copy-sequence info) :seq next-seq)))
      (seq-do (lambda (entry)
                (stax-record-completion
                 stax--tree (stax-entry-id entry)
                 'agent-shell-turn run-id 'finished nil "Agent turn complete"))
              (stax-find-entries-by-buffer stax--tree buf)))))

(defun stax-attach-agent-turn-buffer (buf)
  "Subscribe to `agent-shell' turn-complete events for BUF.
Returns non-nil when a subscription is active."
  (when (and (buffer-live-p buf)
             (fboundp 'agent-shell-subscribe-to)
             (not (map-elt stax--agent-turn-subscriptions buf)))
    (let ((turn-tok
           (agent-shell-subscribe-to
            :shell-buffer buf
            :event 'turn-complete
            :on-event (lambda (event)
                        (stax--on-agent-turn-complete buf event))))
          (clean-tok
           (agent-shell-subscribe-to
            :shell-buffer buf
            :event 'clean-up
            :on-event (lambda (_event)
                        (stax-detach-agent-turn-buffer buf)))))
      (setf (map-elt stax--agent-turn-subscriptions buf)
            (list :tokens (delq nil (list turn-tok clean-tok)) :seq 0))
      (with-current-buffer buf
        (add-hook 'kill-buffer-hook #'stax--on-agent-buffer-kill nil t))
      t)))

(defun stax-adapters--provider-key (name)
  "Normalize provider NAME into a string lookup key."
  (if (symbolp name)
      (symbol-name name)
    name))

(defun stax-register-completion-provider (name setup-fn teardown-fn)
  "Register a named completion provider NAME with SETUP-FN and TEARDOWN-FN.
If adapters are currently active, invokes SETUP-FN immediately."
  (let ((key (stax-adapters--provider-key name)))
    (when-let* ((existing (map-elt stax--completion-providers key)))
      (when (plist-get existing :active)
        (funcall (plist-get existing :teardown))))
    (let ((rec (list :setup setup-fn :teardown teardown-fn :active nil)))
      (when stax--adapters-active
        (funcall setup-fn)
        (setq rec (plist-put rec :active t)))
      (setf (map-elt stax--completion-providers key) rec)
      rec)))

(defun stax-unregister-completion-provider (name)
  "Unregister completion provider NAME, running its teardown if active."
  (let ((key (stax-adapters--provider-key name)))
    (when-let* ((rec (map-elt stax--completion-providers key)))
      (when (plist-get rec :active)
        (funcall (plist-get rec :teardown)))
      (map-delete stax--completion-providers key)
      t)))

(defun stax--entry-context-prompt (entry &optional extra)
  "Build a concise prompt string describing ENTRY and optional EXTRA."
  (let* ((target (stax-entry-target entry))
         (file (plist-get target :file))
         (note (stax-entry-annotation entry))
         (parts (delq nil
                      (list (format "Context: %s" (stax-entry-label entry))
                            (when file (format "File: %s" file))
                            (when (and note (not (string-empty-p note)))
                              (format "Note: %s" note))
                            (when (and extra (not (string-empty-p extra)))
                              extra)))))
    (string-join parts "\n")))

(defun stax-enqueue-asq (tree entry-id &optional prompt buffer)
  "Enqueue a task for ENTRY-ID in TREE into `agent-shell-queue'.
PROMPT overrides the generated context prompt.  BUFFER overrides the
target shell buffer."
  (unless (fboundp 'agent-shell-queue-enqueue)
    (user-error "Package `agent-shell-queue' is not loaded"))
  (let* ((entry (stax-require-entry tree entry-id))
         (target (stax-entry-target entry))
         (buf (or buffer (stax-live-buffer-for-target target)))
         (text (or prompt (stax--entry-context-prompt entry))))
    (agent-shell-queue-enqueue text buf)))

(defun stax-dispatch-workflow (tree entry-id &optional workflow-id)
  "Dispatch an `agent-shell-workflow' for ENTRY-ID in TREE.
WORKFLOW-ID names a registered workflow; prompts via
`agent-shell-workflow-read' when nil."
  (unless (fboundp 'agent-shell-workflow-dispatch)
    (user-error "Package `agent-shell-workflow' is not loaded"))
  (let* ((entry (stax-require-entry tree entry-id))
         (target (stax-entry-target entry))
         (dir (or (plist-get target :agent-shell-dir)
                  (plist-get target :directory)
                  (when-let* ((f (plist-get target :file)))
                    (file-name-directory f))
                  default-directory))
         (id (or workflow-id
                 (when (and (fboundp 'agent-shell-workflow-read)
                            (fboundp 'agent-shell-workflow-spec-id))
                   (agent-shell-workflow-spec-id
                    (agent-shell-workflow-read))))))
    (unless id
      (user-error "No workflow specified"))
    (agent-shell-workflow-dispatch id :context-dir dir)))

(defun stax--on-diff-review-load (_file)
  "Install `diff-review--set-verdict' advice once `diff-review' loads."
  (when (and stax--adapters-active
             stax-enable-diff-review-adapter
             (fboundp 'diff-review--set-verdict))
    (advice-add 'diff-review--set-verdict
                :after #'stax-plan--on-diff-review-verdict)))

(defun stax-enable-adapters ()
  "Install enabled completion adapters and custom providers."
  (unless stax--adapters-active
    (setq stax--adapters-active t)
    (when stax-enable-compilation-adapter
      (add-hook 'compilation-start-hook #'stax--on-compilation-start)
      (add-hook 'compilation-finish-functions #'stax--on-compilation-finish))
    (when stax-enable-asq-adapter
      (add-hook 'agent-shell-queue-item-done-hook #'stax--on-asq-item-done))
    (when stax-enable-diff-review-adapter
      (add-hook 'after-load-functions #'stax--on-diff-review-load)
      (when (fboundp 'diff-review--set-verdict)
        (advice-add 'diff-review--set-verdict
                    :after #'stax-plan--on-diff-review-verdict)))
    (when (and stax-enable-agent-turn-adapter stax--tree)
      (seq-do (lambda (entry)
                (when-let* ((bname (plist-get (stax-entry-target entry) :buffer-name))
                            (buf (get-buffer bname)))
                  (when (with-current-buffer buf
                          (derived-mode-p 'agent-shell-mode))
                    (stax-attach-agent-turn-buffer buf))))
              (stax-tree-all-entries stax--tree)))
    (map-do (lambda (name rec)
              (unless (plist-get rec :active)
                (funcall (plist-get rec :setup))
                (setf (map-elt stax--completion-providers name)
                      (plist-put (copy-sequence rec) :active t))))
            stax--completion-providers)))

(defun stax-disable-adapters ()
  "Remove all installed completion hooks, subscriptions, and providers."
  (setq stax--adapters-active nil)
  (remove-hook 'compilation-start-hook #'stax--on-compilation-start)
  (remove-hook 'compilation-finish-functions #'stax--on-compilation-finish)
  (remove-hook 'agent-shell-queue-item-done-hook #'stax--on-asq-item-done)
  (remove-hook 'after-load-functions #'stax--on-diff-review-load)
  (advice-remove 'diff-review--set-verdict #'stax-plan--on-diff-review-verdict)
  (seq-do #'stax-detach-agent-turn-buffer
          (map-keys stax--agent-turn-subscriptions))
  (clrhash stax--compilation-generations)
  (map-do (lambda (name rec)
            (when (plist-get rec :active)
              (funcall (plist-get rec :teardown))
              (setf (map-elt stax--completion-providers name)
                    (plist-put (copy-sequence rec) :active nil))))
          stax--completion-providers))

(provide 'stax-adapters)
;;; stax-adapters.el ends here
