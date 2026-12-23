;;; telega-bot-agent.el --- Agent-shell, ASQ, and HITL bridge -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: comm, tools, telegram
;; URL: https://github.com/tychoish/telega-bot

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Bidirectional bridge between `telega-bot' and `agent-shell',
;; `agent-shell-queue' (ASQ), and `hitl' / `agent-shell-ask':
;;   - `/shells' (`/sh'): List and select active agent-shell buffers.
;;   - `/ask <prompt>': Enqueue and immediately dispatch on idle shells.
;;   - `/steer <text>' (`/interject'): Interrupt and steer active run.
;;   - `/queue' (`/q'): Inspect and manage ASQ items/sessions.
;;   - `/pipe' / `/done': Continuous forwarding mode into active shell.
;;   - Reply-to-message routing and ASQ completion pushback.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'map)
(require 'telega-bot)
(require 'telega-bot-context)

(declare-function agent-shell-buffers "agent-shell" ())
(declare-function agent-shell-queue-add "agent-shell-queue-core"
                  (prompt buf &optional background delay-before delay-after from-id))
(declare-function agent-shell-queue--send-next-for-buffer "agent-shell-queue-core" (buf))
(declare-function agent-shell-queue--buffer-busy-p "agent-shell-queue-core" (buf))
(declare-function agent-shell-queue-session-paused-p "agent-shell-queue-core" ())
(declare-function agent-shell-queue-session-pause "agent-shell-queue-core" (&optional buf))
(declare-function agent-shell-queue-session-resume "agent-shell-queue-core" (&optional buf))
(declare-function agent-shell-queue-list-items "agent-shell-queue-core"
                  (&optional buffer status))
(declare-function agent-shell-queue-interjection-begin "agent-shell-queue-core"
                  (&optional id force))
(declare-function agent-shell-queue-interjection-submit "agent-shell-queue-core"
                  (id text))
(declare-function agent-shell-queue-interjection-abort "agent-shell-queue-core"
                  (id &optional no-interrupt))
(declare-function agent-shell-queue-defer "agent-shell-queue-core" (id))
(declare-function agent-shell-queue-unblock "agent-shell-queue-core" (id))
(declare-function agent-shell-queue-cancel "agent-shell-queue-core" (id &optional force))
(declare-function agent-shell-queue--resurrect-shell "agent-shell-queue-core"
                  (target-shell &optional default-directory-override))
(declare-function agent-shell-queue-item-id "agent-shell-queue-core" (item))
(declare-function agent-shell-queue-item-status "agent-shell-queue-core" (item))
(declare-function agent-shell-queue-item-args "agent-shell-queue-core" (item))
(declare-function agent-shell-queue-item-response "agent-shell-queue-core" (item))
(declare-function agent-shell-queue-item-outcome "agent-shell-queue-core" (item))
(declare-function agent-shell-queue-item-directory "agent-shell-queue-core" (item))
(declare-function agent-shell-ask-answer "agent-shell-ask" (id response))
(declare-function agent-shell-ask-list-pending "agent-shell-ask" (&optional target-shell))
(declare-function hitl-answer "hitl" (id response))
(declare-function hitl-list-pending "hitl" (&optional target-filter))
(declare-function hitl-get "hitl" (id))
(declare-function hitl-cancel "hitl" (id &optional reason))
(declare-function hitl-question-id "hitl" (q))
(declare-function hitl-question-prompt "hitl" (q))
(declare-function hitl-question-kind "hitl" (q))
(declare-function hitl-question-options "hitl" (q))
(declare-function hitl-question-default-value "hitl" (q))
(declare-function hitl-question-status "hitl" (q))
(declare-function hitl-question-target "hitl" (q))

;;; Routing Tables

(defvar telega-bot--asq-item-origins (make-hash-table :test #'equal)
  "Hash table mapping ASQ item IDs to origin plists (:bot :chat-id :thread-id ...).")

(defvar telega-bot--shell-message-routes (make-hash-table :test #'equal)
  "Hash table mapping (chat-id . msg-id) to reply target metadata plists.")

(defvar telega-bot--hitl-messages (make-hash-table :test #'equal)
  "Hash table mapping HITL question IDs to sent (:bot :chat-id :message-id) list.")

(defvar telega-bot--hitl-multi-state (make-hash-table :test #'equal)
  "Hash table mapping HITL multi-choice question IDs to selected index lists.")

(defvar telega-bot-agent-hitl-targets nil
  "List of plists (:bot BOT :chat-id CID :thread-id TID) for HITL pushes.")

(defvar telega-bot-agent--hooks-installed nil
  "Non-nil once `telega-bot-agent' global ASQ/HITL hooks are registered.")

;;; Helpers

(defun telega-bot-agent--ensure-feature (feature &optional probe-fn)
  "Ensure optional FEATURE (or mocked PROBE-FN) is available."
  (unless (or (featurep feature)
              (and probe-fn (fboundp probe-fn)))
    (unless (locate-library (symbol-name feature))
      (error "Required integration `%s' is not installed" feature))
    (require feature)))

(defun telega-bot-agent--command-arg (text)
  "Return trimmed argument text after slash command in TEXT."
  (let ((trimmed (string-trim (or text ""))))
    (if (string-match "\\`/[[:graph:]]+[[:space:]]+\\([[:ascii:][:nonascii:]]+\\)\\'" trimmed)
        (string-trim (match-string 1 trimmed))
      "")))

(defun telega-bot-agent--assert-auth-bot (bot-or-name)
  "Resolve BOT-OR-NAME and enforce non-empty allowlists."
  (let ((bot (telega-bot-get bot-or-name)))
    (unless bot
      (error "Bot %s not found in registry" bot-or-name))
    (unless (or (telega-bot-allowed-users bot)
                (telega-bot-allowed-chats bot))
      (error "Agent routes require non-empty :allowed-users or :allowed-chats on %s"
             (telega-bot-name bot)))
    (setf (telega-bot-require-auth bot) t)
    bot))

(defun telega-bot-agent--record-route (chat-id msg-id route)
  "Associate Telegram (CHAT-ID . MSG-ID) with reply ROUTE plist."
  (when (and chat-id msg-id)
    (setf (map-elt telega-bot--shell-message-routes (cons chat-id msg-id)) route)))

(defun telega-bot-agent--dispatch-if-idle (buf)
  "Trigger `agent-shell-queue--send-next-for-buffer' on BUF if idle and unpaused."
  (when (and (buffer-live-p buf)
             (not (agent-shell-queue--buffer-busy-p buf))
             (not (with-current-buffer buf
                    (agent-shell-queue-session-paused-p))))
    (agent-shell-queue--send-next-for-buffer buf)))

(defun telega-bot-agent--enqueue (bot buf prompt user-id chat-id thread-id &optional from-id)
  "Enqueue PROMPT onto shell BUF and track completion delivery for BOT."
  (telega-bot-agent--ensure-feature 'agent-shell-queue-core #'agent-shell-queue-add)
  (let* ((item (agent-shell-queue-add prompt buf nil nil nil from-id))
         (item-id (agent-shell-queue-item-id item))
         (buf-name (buffer-name buf))
         (dir (buffer-local-value 'default-directory buf)))
    (setf (map-elt telega-bot--asq-item-origins item-id)
          (list :bot bot
                :chat-id chat-id
                :thread-id thread-id
                :user-id user-id
                :shell buf-name
                :directory dir))
    (telega-bot-agent--dispatch-if-idle buf)
    (telega-bot-send-response
     (format "Queued %s on %s" item-id buf-name)
     :bot bot :chat-id chat-id :thread-id thread-id
     :on-sent (lambda (msg)
                (telega-bot-agent--record-route
                 chat-id (map-elt msg :id)
                 (list :type 'shell :shell buf-name :item-id item-id :directory dir))))
    item))

;;; Shell Selection (/shells)

(defun telega-bot-agent--shell-status-line (buf active-shell)
  "Format one summary line for shell buffer BUF against ACTIVE-SHELL."
  (let* ((name (buffer-name buf))
         (dir (abbreviate-file-name
               (or (buffer-local-value 'default-directory buf) "")))
         (busy (agent-shell-queue--buffer-busy-p buf))
         (paused (with-current-buffer buf (agent-shell-queue-session-paused-p)))
         (queued (length (agent-shell-queue-list-items name 'active)))
         (mark (if (equal name active-shell) "* " ""))
         (state (cond (paused "paused") (busy "busy") (t "idle"))))
    (format "%s%s [%s, queued=%d] %s" mark name state queued dir)))

(defun telega-bot-agent--send-shells (bot user-id chat-id thread-id)
  "Send live `agent-shell' buffer list and selector keyboard."
  (telega-bot-agent--ensure-feature 'agent-shell #'agent-shell-buffers)
  (telega-bot-agent--ensure-feature 'agent-shell-queue-core #'agent-shell-queue-list-items)
  (let* ((bufs (agent-shell-buffers))
         (ctx (telega-bot-context-get user-id chat-id))
         (active (when ctx (telega-bot-context-shell ctx))))
    (if (null bufs)
        (telega-bot-send-response
         "No active agent-shell buffers."
         :bot bot :chat-id chat-id :thread-id thread-id)
      (let ((summary (string-join
                      (cons "Agent Shells:"
                            (mapcar (lambda (b)
                                      (telega-bot-agent--shell-status-line b active))
                                    bufs))
                      "\n"))
            (rows (telega-bot-paginate-keyboard
                   bufs
                   :page 0 :page-size 8 :columns 1
                   :item-fn (lambda (b)
                              (let ((name (buffer-name b)))
                                (cons (if (equal name active)
                                          (concat "* " name)
                                        name)
                                      (telega-bot-callback-register
                                       bot "as:s" name
                                       :user-id user-id :chat-id chat-id
                                       :fn (lambda (&rest args)
                                             (let* ((sname (map-elt args :payload))
                                                    (sbuf (get-buffer sname))
                                                    (cid (map-elt args :chat-id))
                                                    (uid (map-elt args :user-id))
                                                    (tid (map-elt args :thread-id))
                                                    (b2 (map-elt args :bot)))
                                               (if (not (buffer-live-p sbuf))
                                                   (telega-bot-send-response
                                                    (format "Shell %s is no longer live." sname)
                                                    :bot b2 :chat-id cid :thread-id tid)
                                                 (telega-bot-context-set
                                                  uid cid :thread-id tid :shell sbuf
                                                  :project (buffer-local-value 'default-directory sbuf))
                                                 (telega-bot-send-response
                                                  (format "Active shell set to %s" sname)
                                                  :bot b2 :chat-id cid :thread-id tid)))))))))))
        (telega-bot-send-keyboard
         summary rows :bot bot :chat-id chat-id :thread-id thread-id)))))

;;; /ask and /steer

(defun telega-bot-agent--resolve-target-shell (user-id chat-id)
  "Return live active shell buffer for USER-ID and CHAT-ID, or nil."
  (when-let* ((ctx (telega-bot-context-get user-id chat-id))
              (name (telega-bot-context-shell ctx))
              (buf (get-buffer name)))
    (when (buffer-live-p buf)
      buf)))

(defun telega-bot-agent--handle-ask (bot user-id chat-id thread-id prompt)
  "Handle `/ask PROMPT' by queueing on active shell or prompting `/shells'."
  (if (string-empty-p prompt)
      (telega-bot-send-response
       "Usage: /ask <prompt>" :bot bot :chat-id chat-id :thread-id thread-id)
    (if-let* ((buf (telega-bot-agent--resolve-target-shell user-id chat-id)))
        (telega-bot-agent--enqueue bot buf prompt user-id chat-id thread-id)
      (telega-bot-send-response
       "No active shell selected. Use /shells first."
       :bot bot :chat-id chat-id :thread-id thread-id)
      (telega-bot-agent--send-shells bot user-id chat-id thread-id))))

(defun telega-bot-agent--handle-steer (bot user-id chat-id thread-id text)
  "Handle `/steer TEXT' by interjecting on active running item."
  (telega-bot-agent--ensure-feature 'agent-shell-queue-core #'agent-shell-queue-list-items)
  (if (string-empty-p text)
      (telega-bot-send-response
       "Usage: /steer <text>" :bot bot :chat-id chat-id :thread-id thread-id)
    (let* ((ctx (telega-bot-context-get user-id chat-id))
           (shell-name (when ctx (telega-bot-context-shell ctx)))
           (running (or (and shell-name
                             (agent-shell-queue-list-items shell-name 'running))
                        (agent-shell-queue-list-items nil 'running)))
           (target (car running)))
      (if (null target)
          (telega-bot-send-response
           "No running queue item to steer."
           :bot bot :chat-id chat-id :thread-id thread-id)
        (let ((id (agent-shell-queue-item-id (cdr target))))
          (agent-shell-queue-interjection-begin id t)
          (condition-case err
              (progn
                (agent-shell-queue-interjection-submit id text)
                (telega-bot-send-response
                 (format "Interjected %s on %s" id (car target))
                 :bot bot :chat-id chat-id :thread-id thread-id))
            (error
             (ignore-errors (agent-shell-queue-interjection-abort id))
             (telega-bot-send-response
              (format "Interjection failed for %s: %s" id (error-message-string err))
              :bot bot :chat-id chat-id :thread-id thread-id))))))))

;;; Queue Management (/queue)

(defun telega-bot-agent--send-queue (bot user-id chat-id thread-id &optional arg)
  "Show ASQ queue items and action buttons."
  (telega-bot-agent--ensure-feature 'agent-shell-queue-core #'agent-shell-queue-list-items)
  (let* ((ctx (telega-bot-context-get user-id chat-id))
         (active-shell (when (and ctx (not (string-equal arg "all")))
                         (telega-bot-context-shell ctx)))
         (pairs (agent-shell-queue-list-items active-shell))
         (lines (mapcar (lambda (pair)
                          (let ((it (cdr pair)))
                            (format "- [%s] %s (%s): %s"
                                    (agent-shell-queue-item-status it)
                                    (agent-shell-queue-item-id it)
                                    (car pair)
                                    (truncate-string-to-width
                                     (or (agent-shell-queue-item-args it) "")
                                     60 nil nil "..."))))
                        pairs))
         (rows (cl-loop for pair in (seq-take pairs 6)
                        for bname = (car pair)
                        for it = (cdr pair)
                        for id = (agent-shell-queue-item-id it)
                        for st = (agent-shell-queue-item-status it)
                        collect
                        (delq nil
                              (list
                               (if (memq st '(blocked.skip blocked.task))
                                   (cons (format "Unblock %s" id)
                                         (telega-bot-callback-register
                                          bot "as:u" id :user-id user-id :chat-id chat-id
                                          :fn (lambda (&rest args)
                                                (agent-shell-queue-unblock (map-elt args :payload))
                                                (telega-bot-send-response
                                                 (format "Unblocked %s" (map-elt args :payload))
                                                 :bot (map-elt args :bot)
                                                 :chat-id (map-elt args :chat-id)
                                                 :thread-id (map-elt args :thread-id)))))
                                 (unless (eq st 'running)
                                   (cons (format "Defer %s" id)
                                         (telega-bot-callback-register
                                          bot "as:d" id :user-id user-id :chat-id chat-id
                                          :fn (lambda (&rest args)
                                                (agent-shell-queue-defer (map-elt args :payload))
                                                (telega-bot-send-response
                                                 (format "Toggled defer on %s" (map-elt args :payload))
                                                 :bot (map-elt args :bot)
                                                 :chat-id (map-elt args :chat-id)
                                                 :thread-id (map-elt args :thread-id)))))))
                               (cons (format "Cancel %s" id)
                                     (telega-bot-callback-register
                                      bot "as:c" id :user-id user-id :chat-id chat-id :single-use t
                                      :fn (lambda (&rest args)
                                            (let* ((b (map-elt args :bot))
                                                   (cid (map-elt args :chat-id))
                                                   (tid (map-elt args :thread-id))
                                                   (tid-item (map-elt args :payload))
                                                   (yes (telega-bot-callback-register
                                                         b "as:cc" tid-item :user-id user-id :chat-id cid :single-use t
                                                         :fn (lambda (&rest cargs)
                                                               (agent-shell-queue-cancel (map-elt cargs :payload) t)
                                                               (telega-bot-send-response
                                                                (format "Cancelled %s" (map-elt cargs :payload))
                                                                :bot (map-elt cargs :bot)
                                                                :chat-id (map-elt cargs :chat-id)
                                                                :thread-id (map-elt cargs :thread-id)))))
                                                   (no (telega-bot-callback-register
                                                        b "as:x" nil :user-id user-id :chat-id cid :single-use t
                                                        :fn (lambda (&rest cargs)
                                                              (telega-bot-send-response
                                                               "Cancel aborted."
                                                               :bot (map-elt cargs :bot)
                                                               :chat-id (map-elt cargs :chat-id)
                                                               :thread-id (map-elt cargs :thread-id))))))
                                              (telega-bot-send-keyboard
                                               (format "Confirm cancel of %s (%s)?" tid-item bname)
                                               (list (list (cons "Confirm Cancel" yes) (cons "Keep" no)))
                                               :bot b :chat-id cid :thread-id tid))))))))))
    (when-let* ((sbuf (and active-shell (get-buffer active-shell)))
                ((buffer-live-p sbuf)))
      (let ((paused (with-current-buffer sbuf (agent-shell-queue-session-paused-p))))
        (push (list (if paused
                        (cons "Resume Session"
                              (telega-bot-callback-register
                               bot "as:r" active-shell :user-id user-id :chat-id chat-id
                               :fn (lambda (&rest args)
                                     (when-let* ((b (get-buffer (map-elt args :payload))))
                                       (agent-shell-queue-session-resume b))
                                     (telega-bot-send-response
                                      (format "Resumed %s" (map-elt args :payload))
                                      :bot (map-elt args :bot)
                                      :chat-id (map-elt args :chat-id)
                                      :thread-id (map-elt args :thread-id)))))
                      (cons "Pause Session"
                            (telega-bot-callback-register
                             bot "as:p" active-shell :user-id user-id :chat-id chat-id
                             :fn (lambda (&rest args)
                                   (when-let* ((b (get-buffer (map-elt args :payload))))
                                     (agent-shell-queue-session-pause b))
                                   (telega-bot-send-response
                                    (format "Paused %s" (map-elt args :payload))
                                    :bot (map-elt args :bot)
                                    :chat-id (map-elt args :chat-id)
                                    :thread-id (map-elt args :thread-id)))))))
              rows)))
    (if (null pairs)
        (if rows
            (telega-bot-send-keyboard
             "Queue is empty." rows :bot bot :chat-id chat-id :thread-id thread-id)
          (telega-bot-send-response
           "Queue is empty." :bot bot :chat-id chat-id :thread-id thread-id))
      (telega-bot-send-keyboard
       (string-join (cons (format "Queue (%d):" (length pairs)) lines) "\n")
       rows :bot bot :chat-id chat-id :thread-id thread-id))))

;;; Completion Pushback & Reply Routing

(defun telega-bot-agent--on-item-done (buf-name item)
  "Hook for `agent-shell-queue-item-done-hook' delivering ITEM output."
  (let* ((item-id (agent-shell-queue-item-id item))
         (origin (map-elt telega-bot--asq-item-origins item-id)))
    (when origin
      (map-delete telega-bot--asq-item-origins item-id)
      (let* ((bot (plist-get origin :bot))
             (chat-id (plist-get origin :chat-id))
             (thread-id (plist-get origin :thread-id))
             (dir (or (agent-shell-queue-item-directory item)
                      (plist-get origin :directory)))
             (outcome (or (agent-shell-queue-item-outcome item)
                          (agent-shell-queue-item-status item)
                          'done))
             (resp (or (agent-shell-queue-item-response item)
                       "(no response captured)"))
             (msg-text (format "[%s] %s (%s)\n\n%s"
                               buf-name item-id outcome resp)))
        (telega-bot-send-long-response
         msg-text
         :bot bot :chat-id chat-id :thread-id thread-id
         :on-sent (lambda (sent-msg)
                    (telega-bot-agent--record-route
                     chat-id (map-elt sent-msg :id)
                     (list :type 'shell
                           :shell buf-name
                           :item-id item-id
                           :directory dir))))))))

(defun telega-bot-agent--on-message (bot event)
  "Intercept incoming reply-to messages matching tracked shell or HITL routes.
BOT is the receiving bot and EVENT is the parsed message plist."
  (let* ((chat-id (map-elt event :chat-id))
         (user-id (map-elt event :user-id))
         (thread-id (map-elt event :thread-id))
         (reply-id (map-elt event :reply-to-msg-id))
         (text (string-trim (or (map-elt event :text) "")))
         (route (when reply-id
                  (map-elt telega-bot--shell-message-routes
                           (cons chat-id reply-id)))))
    (when (and route (not (string-empty-p text))
               (not (string-prefix-p "/" text)))
      (pcase (plist-get route :type)
        ('hitl
         (let ((qid (plist-get route :qid))
               (kind (plist-get route :kind)))
           (telega-bot-with-headless-guard bot chat-id thread-id
             (let ((parsed (telega-bot-agent--parse-hitl-reply kind text)))
               (telega-bot-agent--answer-hitl qid parsed)
               (telega-bot-send-response
                (format "Answered %s." qid)
                :bot bot :chat-id chat-id :thread-id thread-id))))
         t)
        ('shell
         (telega-bot-with-headless-guard bot chat-id thread-id
           (telega-bot-agent--ensure-feature 'agent-shell-queue-core #'agent-shell-queue-add)
           (let* ((shell-name (plist-get route :shell))
                  (dir (plist-get route :directory))
                  (from-id (plist-get route :item-id))
                  (buf (or (get-buffer shell-name)
                           (and (fboundp 'agent-shell-queue--resurrect-shell)
                                (agent-shell-queue--resurrect-shell shell-name dir)))))
             (if (not (buffer-live-p buf))
                 (telega-bot-send-response
                  (format "Unable to resurrect shell %s." shell-name)
                  :bot bot :chat-id chat-id :thread-id thread-id)
               (telega-bot-context-set user-id chat-id :thread-id thread-id :shell buf)
               (telega-bot-agent--enqueue bot buf text user-id chat-id thread-id from-id))))
         t)))))

;;; HITL & Agent-Shell-Ask Bridge

;;;###autoload
(cl-defun telega-bot-agent-register-hitl-target (&key bot chat-id thread-id)
  "Register BOT, CHAT-ID, and optional THREAD-ID for pushed HITL questions."
  (unless (and bot chat-id)
    (error "telega-bot-agent-register-hitl-target requires :bot and :chat-id"))
  (let ((entry (list :bot bot :chat-id chat-id :thread-id thread-id)))
    (setq telega-bot-agent-hitl-targets
          (cons entry
                (seq-remove (lambda (e)
                              (and (equal (plist-get e :chat-id) chat-id)
                                   (equal (plist-get e :thread-id) thread-id)))
                            telega-bot-agent-hitl-targets)))
    entry))

(defun telega-bot-agent--hitl-field (q slot)
  "Extract SLOT from HITL or agent-shell-ask question Q."
  (pcase slot
    (:id (if (fboundp 'hitl-question-id)
             (hitl-question-id q)
           (plist-get q :id)))
    (:prompt (if (fboundp 'hitl-question-prompt)
                 (hitl-question-prompt q)
               (plist-get q :prompt)))
    (:kind (if (fboundp 'hitl-question-kind)
               (hitl-question-kind q)
             (plist-get q :kind)))
    (:options (if (fboundp 'hitl-question-options)
                  (hitl-question-options q)
                (plist-get q :options)))
    (:target (if (fboundp 'hitl-question-target)
                 (hitl-question-target q)
               (plist-get q :target)))))

(defun telega-bot-agent--normalize-hitl-kind (kind)
  "Normalize KIND symbol or string into a canonical keyword."
  (cond
   ((keywordp kind) kind)
   ((symbolp kind) (intern (concat ":" (symbol-name kind))))
   ((stringp kind) (intern (concat ":" (string-remove-prefix ":" kind))))
   (t :text)))

(defun telega-bot-agent--normalize-hitl-options (options)
  "Normalize OPTIONS into a list of (VALUE . LABEL) cons pairs."
  (mapcar (lambda (opt)
            (if (consp opt)
                (cons (car opt) (format "%s" (or (cdr opt) (car opt))))
              (cons opt (format "%s" opt))))
          options))

(defun telega-bot-agent--parse-hitl-reply (kind text)
  "Coerce reply TEXT according to HITL question KIND."
  (pcase (telega-bot-agent--normalize-hitl-kind kind)
    ((or :boolean :confirm)
     (let ((low (downcase (string-trim text))))
       (cond
        ((member low '("y" "yes" "true" "t" "1" "ok" "confirm")) t)
        ((member low '("n" "no" "false" "nil" "0" "cancel")) nil)
        (t (user-error "Expected yes/no response, got: %s" text)))))
    (:number
     (let ((trimmed (string-trim text)))
       (unless (string-match-p "\\`[-+]?[0-9]+\\(?:\\.[0-9]+\\)?\\'" trimmed)
         (user-error "Expected numeric response, got: %s" text))
       (string-to-number trimmed)))
    (_ text)))

(defun telega-bot-agent--answer-hitl (qid response)
  "Answer HITL question QID with RESPONSE."
  (map-delete telega-bot--hitl-multi-state qid)
  (if (fboundp 'agent-shell-ask-answer)
      (agent-shell-ask-answer qid response)
    (hitl-answer qid response)))

(defun telega-bot-agent--record-hitl-msg (qid bot chat-id msg-id kind)
  "Record sent Telegram message MSG-ID for HITL question QID."
  (when msg-id
    (push (list :bot bot :chat-id chat-id :message-id msg-id)
          (map-elt telega-bot--hitl-messages qid))
    (telega-bot-agent--record-route
     chat-id msg-id (list :type 'hitl :qid qid :kind kind))))

(defun telega-bot-agent--multi-choice-rows (bot qid prompt options user-id chat-id thread-id)
  "Build inline keyboard rows for multi-choice HITL question QID."
  (let* ((selected (map-elt telega-bot--hitl-multi-state qid))
         (idx -1)
         (opt-rows
          (mapcar
           (lambda (pair)
             (cl-incf idx)
             (let* ((cur-idx idx)
                    (checked (memq cur-idx selected))
                    (label (truncate-string-to-width
                            (format "%s %s" (if checked "[x]" "[ ]") (cdr pair))
                            44 nil nil "..."))
                    (tok (telega-bot-callback-register
                          bot "hq" (list :mode 'toggle :qid qid :idx cur-idx
                                         :prompt prompt :options options)
                          :user-id user-id :chat-id chat-id
                          :fn (lambda (&rest args)
                                (let* ((pl (map-elt args :payload))
                                       (b (map-elt args :bot))
                                       (uid (map-elt args :user-id))
                                       (cid (map-elt args :chat-id))
                                       (tid (map-elt args :thread-id))
                                       (i (plist-get pl :idx))
                                       (cur (map-elt telega-bot--hitl-multi-state qid)))
                                  (setf (map-elt telega-bot--hitl-multi-state qid)
                                        (if (memq i cur) (remq i cur) (cons i cur)))
                                  (telega-bot-send-keyboard
                                   (format "❓ %s\n(Toggle options, then Submit)"
                                           (plist-get pl :prompt))
                                   (telega-bot-agent--multi-choice-rows
                                    b qid (plist-get pl :prompt)
                                    (plist-get pl :options) uid cid tid)
                                   :bot b :chat-id cid :thread-id tid
                                   :on-sent (lambda (m)
                                              (telega-bot-agent--record-hitl-msg
                                               qid b cid (map-elt m :id) :multi-choice))))))))
               (list (cons label tok))))
           options))
         (submit-tok (telega-bot-callback-register
                      bot "hq" (list :mode 'submit :qid qid :options options)
                      :user-id user-id :chat-id chat-id :single-use t
                      :fn (lambda (&rest args)
                            (let* ((pl (map-elt args :payload))
                                   (b (map-elt args :bot))
                                   (cid (map-elt args :chat-id))
                                   (tid (or (map-elt args :thread-id) thread-id))
                                   (idxs (sort (copy-sequence
                                                (map-elt telega-bot--hitl-multi-state qid))
                                               #'<))
                                   (vals (mapcar (lambda (i) (car (nth i (plist-get pl :options))))
                                                 idxs)))
                              (telega-bot-agent--answer-hitl qid vals)
                              (telega-bot-send-response
                               (format "Submitted %s: %S" qid vals)
                               :bot b :chat-id cid :thread-id tid))))))
    (append opt-rows
            (list (list (cons (format "Submit (%d)" (length selected)) submit-tok))))))

(defun telega-bot-agent-send-question (bot chat-id q &optional thread-id user-id)
  "Render HITL question Q to CHAT-ID via BOT with <= 64-byte tokens."
  (let* ((qid (telega-bot-agent--hitl-field q :id))
         (prompt (telega-bot-agent--hitl-field q :prompt))
         (kind (telega-bot-agent--normalize-hitl-kind
                (telega-bot-agent--hitl-field q :kind)))
         (options (telega-bot-agent--normalize-hitl-options
                   (telega-bot-agent--hitl-field q :options)))
         (text (format "❓ [%s] %s" qid prompt)))
    (pcase kind
      ((or :boolean :confirm)
       (let* ((yes-lbl (if (eq kind :confirm) "Confirm" "Yes"))
              (no-lbl (if (eq kind :confirm) "Cancel" "No"))
              (yes-tok (telega-bot-callback-register
                        bot "hq" (list :qid qid :val t)
                        :user-id user-id :chat-id chat-id :single-use t
                        :fn (lambda (&rest args)
                              (let ((pl (map-elt args :payload)))
                                (telega-bot-agent--answer-hitl (plist-get pl :qid) t)
                                (telega-bot-send-response
                                 (format "Answered %s: %s" (plist-get pl :qid) yes-lbl)
                                 :bot (map-elt args :bot)
                                 :chat-id (map-elt args :chat-id)
                                 :thread-id (or (map-elt args :thread-id) thread-id))))))
              (no-tok (telega-bot-callback-register
                       bot "hq" (list :qid qid :val nil)
                       :user-id user-id :chat-id chat-id :single-use t
                       :fn (lambda (&rest args)
                             (let ((pl (map-elt args :payload)))
                               (telega-bot-agent--answer-hitl (plist-get pl :qid) nil)
                               (telega-bot-send-response
                                (format "Answered %s: %s" (plist-get pl :qid) no-lbl)
                                :bot (map-elt args :bot)
                                :chat-id (map-elt args :chat-id)
                                :thread-id (or (map-elt args :thread-id) thread-id)))))))
         (telega-bot-send-keyboard
          text (list (list (cons yes-lbl yes-tok) (cons no-lbl no-tok)))
          :bot bot :chat-id chat-id :thread-id thread-id
          :on-sent (lambda (m)
                     (telega-bot-agent--record-hitl-msg
                      qid bot chat-id (map-elt m :id) kind)))))
      (:single-choice
       (let ((rows (mapcar
                    (lambda (pair)
                      (list (cons (truncate-string-to-width (cdr pair) 48 nil nil "...")
                                  (telega-bot-callback-register
                                   bot "hq" (list :qid qid :val (car pair))
                                   :user-id user-id :chat-id chat-id :single-use t
                                   :fn (lambda (&rest args)
                                         (let ((pl (map-elt args :payload)))
                                           (telega-bot-agent--answer-hitl
                                            (plist-get pl :qid) (plist-get pl :val))
                                           (telega-bot-send-response
                                            (format "Answered %s: %s"
                                                    (plist-get pl :qid) (plist-get pl :val))
                                            :bot (map-elt args :bot)
                                            :chat-id (map-elt args :chat-id)
                                            :thread-id (or (map-elt args :thread-id) thread-id))))))))
                    options)))
         (telega-bot-send-keyboard
          text rows :bot bot :chat-id chat-id :thread-id thread-id
          :on-sent (lambda (m)
                     (telega-bot-agent--record-hitl-msg
                      qid bot chat-id (map-elt m :id) kind)))))
      (:multi-choice
       (let ((rows (telega-bot-agent--multi-choice-rows
                    bot qid prompt options user-id chat-id thread-id)))
         (telega-bot-send-keyboard
          (format "%s\n(Toggle options, then Submit)" text)
          rows :bot bot :chat-id chat-id :thread-id thread-id
          :on-sent (lambda (m)
                     (telega-bot-agent--record-hitl-msg
                      qid bot chat-id (map-elt m :id) kind)))))
      (_
       (telega-bot-send-response
        (format "%s\n(Reply to this message with %s)"
                text (substring (symbol-name kind) 1))
        :bot bot :chat-id chat-id :thread-id thread-id
        :on-sent (lambda (m)
                   (telega-bot-agent--record-hitl-msg
                    qid bot chat-id (map-elt m :id) kind)))))))

(defun telega-bot-agent--resolve-hitl-targets (q)
  "Resolve Telegram delivery targets for HITL question Q."
  (let ((target-shell (telega-bot-agent--hitl-field q :target))
        matches)
    (when target-shell
      (let ((sname (if (bufferp target-shell) (buffer-name target-shell) target-shell)))
        (map-do (lambda (_item-id origin)
                  (when (equal (plist-get origin :shell) sname)
                    (push origin matches)))
                telega-bot--asq-item-origins)))
    (or matches telega-bot-agent-hitl-targets)))

(defun telega-bot-agent--on-hitl-created (q)
  "Hook for `hitl-on-question-created-functions' pushing Q to Telegram."
  (dolist (tgt (telega-bot-agent--resolve-hitl-targets q))
    (when-let* ((bot (telega-bot-get (plist-get tgt :bot)))
                ((telega-bot-active bot)))
      (telega-bot-agent-send-question
       bot (plist-get tgt :chat-id) q
       (plist-get tgt :thread-id) (plist-get tgt :user-id)))))

(defun telega-bot-agent--on-hitl-resolved (q &rest _args)
  "Hook removing inline keyboards when HITL question Q is answered or cancelled."
  (let ((qid (telega-bot-agent--hitl-field q :id)))
    (map-delete telega-bot--hitl-multi-state qid)
    (when-let* ((sent-list (map-elt telega-bot--hitl-messages qid)))
      (map-delete telega-bot--hitl-messages qid)
      (dolist (entry sent-list)
        (telega-bot-remove-keyboard
         :bot (plist-get entry :bot)
         :chat-id (plist-get entry :chat-id)
         :message-id (plist-get entry :message-id))))))

(defun telega-bot-agent--handle-hitl (bot user-id chat-id thread-id)
  "List pending HITL questions and offer inline prompts."
  (let ((pending (cond
                  ((fboundp 'agent-shell-ask-list-pending)
                   (agent-shell-ask-list-pending))
                  ((fboundp 'hitl-list-pending)
                   (hitl-list-pending))
                  (t nil))))
    (if (null pending)
        (telega-bot-send-response
         "No pending HITL questions."
         :bot bot :chat-id chat-id :thread-id thread-id)
      (let ((rows (telega-bot-paginate-keyboard
                   pending :page 0 :page-size 6 :columns 1
                   :item-fn (lambda (q)
                              (let ((qid (telega-bot-agent--hitl-field q :id))
                                    (prompt (telega-bot-agent--hitl-field q :prompt)))
                                (cons (truncate-string-to-width
                                       (format "[%s] %s" qid prompt) 48 nil nil "...")
                                      (telega-bot-callback-register
                                       bot "hq" q :user-id user-id :chat-id chat-id
                                       :fn (lambda (&rest args)
                                             (telega-bot-agent-send-question
                                              (map-elt args :bot)
                                              (map-elt args :chat-id)
                                              (map-elt args :payload)
                                              (map-elt args :thread-id)
                                              (map-elt args :user-id))))))))))
        (telega-bot-send-keyboard
         (format "Pending HITL questions (%d):" (length pending))
         rows :bot bot :chat-id chat-id :thread-id thread-id)))))

;;; Route Registration

;;;###autoload
(defun telega-bot-agent-register-routes (bot-or-name)
  "Register `agent-shell', ASQ, and HITL routes on allowlisted BOT-OR-NAME."
  (let ((bot (telega-bot-agent--assert-auth-bot bot-or-name)))
    (telega-bot-callback-install-prefix bot "as:")
    (telega-bot-callback-install-prefix bot "hq:")

    (unless telega-bot-agent--hooks-installed
      (add-hook 'agent-shell-queue-item-done-hook #'telega-bot-agent--on-item-done)
      (add-hook 'telega-bot-message-interceptors #'telega-bot-agent--on-message)
      (add-hook 'hitl-on-question-created-functions #'telega-bot-agent--on-hitl-created)
      (add-hook 'hitl-on-question-answered-functions #'telega-bot-agent--on-hitl-resolved)
      (add-hook 'hitl-on-question-cancelled-functions #'telega-bot-agent--on-hitl-resolved)
      (setq telega-bot-agent--hooks-installed t))

    (dolist (pat '("/shells" "/sh"))
      (telega-bot--register-handler
       (intern (format "telega-bot-agent-%s" (substring pat 1)))
       bot
       :operation :command :pattern pat
       :fn (lambda (&rest args)
             (let ((b (or (map-elt args :bot) bot))
                   (uid (map-elt args :user-id))
                   (cid (map-elt args :chat-id))
                   (tid (map-elt args :thread-id)))
               (telega-bot-context-set uid cid :thread-id tid)
               (telega-bot-with-headless-guard b cid tid
                 (telega-bot-agent--send-shells b uid cid tid))))))

    (telega-bot--register-handler
     'telega-bot-agent-ask bot
     :operation :command :pattern "/ask"
     :fn (lambda (&rest args)
           (let ((b (or (map-elt args :bot) bot))
                 (uid (map-elt args :user-id))
                 (cid (map-elt args :chat-id))
                 (tid (map-elt args :thread-id))
                 (prompt (telega-bot-agent--command-arg (map-elt args :text))))
             (telega-bot-with-headless-guard b cid tid
               (telega-bot-agent--handle-ask b uid cid tid prompt)))))

    (dolist (pat '("/steer" "/interject"))
      (telega-bot--register-handler
       (intern (format "telega-bot-agent-%s" (substring pat 1)))
       bot
       :operation :command :pattern pat
       :fn (lambda (&rest args)
             (let ((b (or (map-elt args :bot) bot))
                   (uid (map-elt args :user-id))
                   (cid (map-elt args :chat-id))
                   (tid (map-elt args :thread-id))
                   (text (telega-bot-agent--command-arg (map-elt args :text))))
               (telega-bot-with-headless-guard b cid tid
                 (telega-bot-agent--handle-steer b uid cid tid text))))))

    (dolist (pat '("/queue" "/q"))
      (telega-bot--register-handler
       (intern (format "telega-bot-agent-%s" (substring pat 1)))
       bot
       :operation :command :pattern pat
       :fn (lambda (&rest args)
             (let ((b (or (map-elt args :bot) bot))
                   (uid (map-elt args :user-id))
                   (cid (map-elt args :chat-id))
                   (tid (map-elt args :thread-id))
                   (arg (telega-bot-agent--command-arg (map-elt args :text))))
               (telega-bot-with-headless-guard b cid tid
                 (telega-bot-agent--send-queue b uid cid tid arg))))))

    (telega-bot--register-handler
     'telega-bot-agent-pipe bot
     :operation :command :pattern "/pipe"
     :fn (lambda (&rest args)
           (let* ((b (or (map-elt args :bot) bot))
                  (uid (map-elt args :user-id))
                  (cid (map-elt args :chat-id))
                  (tid (map-elt args :thread-id))
                  (buf (telega-bot-agent--resolve-target-shell uid cid)))
             (telega-bot-with-headless-guard b cid tid
               (if (not buf)
                   (telega-bot-send-response
                    "No active shell selected. Use /shells first."
                    :bot b :chat-id cid :thread-id tid)
                 (telega-bot-set-state b uid cid 'agent-shell-pipe
                                     :data (list :shell (buffer-name buf)
                                                 :thread-id tid))
                 (telega-bot-send-response
                  (format "Pipe active -> %s. Send messages to enqueue; /done to exit."
                          (buffer-name buf))
                  :bot b :chat-id cid :thread-id tid))))))

    (telega-bot--register-handler
     'telega-bot-agent-done bot
     :operation :command :pattern "/done"
     :fn (lambda (&rest args)
           (let ((b (or (map-elt args :bot) bot))
                 (uid (map-elt args :user-id))
                 (cid (map-elt args :chat-id))
                 (tid (map-elt args :thread-id)))
             (telega-bot-clear-state b uid cid)
             (telega-bot-send-response
              "Pipe closed." :bot b :chat-id cid :thread-id tid))))

    (telega-bot--register-handler
     'telega-bot-agent-hitl bot
     :operation :command :pattern "/hitl"
     :fn (lambda (&rest args)
           (let ((b (or (map-elt args :bot) bot))
                 (uid (map-elt args :user-id))
                 (cid (map-elt args :chat-id))
                 (tid (map-elt args :thread-id)))
             (telega-bot-with-headless-guard b cid tid
               (telega-bot-agent--handle-hitl b uid cid tid)))))

    (telega-bot--register-handler
     'agent-shell-pipe bot
     :operation :step :state 'agent-shell-pipe
     :fn (lambda (&rest args)
           (let* ((b (or (map-elt args :bot) bot))
                  (uid (map-elt args :user-id))
                  (cid (map-elt args :chat-id))
                  (tid (map-elt args :thread-id))
                  (text (string-trim (or (map-elt args :text) "")))
                  (data (map-elt args :data)))
             (cond
              ((string-prefix-p "/done" text)
               (telega-bot-clear-state b uid cid)
               (telega-bot-send-response
                "Pipe closed." :bot b :chat-id cid :thread-id tid)
               t)
              ((string-prefix-p "/" text)
               'telega-bot-pass-through)
              (t
               (telega-bot-with-headless-guard b cid tid
                 (let ((buf (or (telega-bot-agent--resolve-target-shell uid cid)
                                (when-let* ((s (plist-get data :shell)))
                                  (get-buffer s)))))
                   (if (buffer-live-p buf)
                       (telega-bot-agent--enqueue b buf text uid cid tid)
                     (telega-bot-clear-state b uid cid)
                     (telega-bot-send-response
                      "Active pipe shell died; pipe closed. Select a shell with /shells."
                      :bot b :chat-id cid :thread-id tid))))
               t)))))
    bot))

(provide 'telega-bot-agent)
;; Local Variables:
;; package-lint-main-file: "telega-bot.el"
;; End:
;;; telega-bot-agent.el ends here
