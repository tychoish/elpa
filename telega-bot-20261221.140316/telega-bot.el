;;; telega-bot.el --- Bot engine in Emacs with Telega -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (telega "0.8.0") (alert "1.2"))
;; Keywords: comm, tools, telegram
;; URL: https://github.com/tychoish/telega-bot

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; This library provides a high-level, event-driven Telegram Bot engine
;; built on top of Emacs Telega (TDLib) and optional Bot HTTP API
;; long polling.
;;
;; Handler Operations Overview:
;; ----------------------------
;; All handlers are registered using `telega-bot-register-handler' via
;; the `:operation' keyword:
;;
;;   1. `:command' (Slash Commands):
;;      Use for standard Telegram slash commands (e.g. "/start", "/ping").
;;      Indexed in an O(1) hash map with bot-username suffix stripping
;;      (e.g. "/start@MyBot" matches "/start").
;;
;;   2. `:callback' (Inline Keyboard Clicks):
;;      Use for handling button presses from inline keyboards.  Matches
;;      exact data or prefix, stops the client spinner, and deletes the
;;      inline keyboard from the message.
;;
;;   3. `:fuzzymatch' / `:fuzzy' (Pattern & Regex Matching):
;;      Use for matching arbitrary incoming text messages or callback data
;;      that are not fixed slash commands.
;;
;;   4. `:step' / `:state' (FSM Conversation States):
;;      Use for multi-step interactive workflows via `cl-defgeneric' and
;;      `cl-defmethod' specialized on the bot and state symbol.
;;
;;   5. `:fallback':
;;      Catch-all handler when no command, callback, or FSM step matches.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'map)
(require 'json)
(require 'url)
(require 'telega)
(require 'telega-server)
(require 'telega-chat)

(declare-function telega-server--send "telega-server" (sexp &optional command))
(declare-function telega-server--call "telega-server" (sexp &optional callback command))
(declare-function telega-server-live-p "telega-server" ())
(declare-function telega--sendMessage "telega-tdlib"
                  (chat imc &optional input-reply-to options &key reply-markup callback sync-p))
(declare-function telega-chat-get "telega-chat" (chat-id &optional offline-p))
(declare-function agent-shell-ask-question-p "agent-shell-ask")
(declare-function agent-shell-ask-question-prompt "agent-shell-ask")
(declare-function agent-shell-ask-question-id "agent-shell-ask")
(declare-function agent-shell-ask-question-kind "agent-shell-ask")
(declare-function agent-shell-ask-question-options "agent-shell-ask")
(declare-function telega-bot-agent-send-question "telega-bot-agent"
                  (bot chat-id q &optional thread-id user-id))

(defvar url-http-end-of-headers)

;;; Customization & Registry

(defgroup telega-bot nil
  "Event-driven Telegram Bot engine for Emacs."
  :group 'comm
  :prefix "telega-bot-")

(defcustom telega-bot-document-threshold 16000
  "Character threshold above which long responses upload as a document."
  :type 'integer
  :group 'telega-bot)

(defvar telega-bot-registry nil
  "Alist of registered `telega-bot' instances, keyed by bot name.")

(defvar telega-bot-message-interceptors nil
  "Hook functions run with (BOT EVENT-PLIST) for non-command text replies.
Functions return non-nil when they consume the incoming message.")

(defvar telega-bot--prior-tdlib-callback-fn nil
  "Saved `telega--on-updateNewCallbackQuery' function before activation.")

(defvar telega-bot--tdlib-callback-installed nil
  "Non-nil when `telega-bot' installed TDLib callback dispatch.")

;;; Core Structure

(cl-defstruct (telega-bot
               (:constructor make-telega-bot--raw)
               (:conc-name telega-bot-))
  "Structure representing a Telegram bot instance."
  (name "Telega Bot" :type string
        :documentation "The name of the bot instance.")
  (token nil :type (or null string)
         :documentation "The Telegram bot API authentication token.")
  (transport 'tdlib :type symbol
             :documentation "Transport backend: `tdlib' or `bot-api'.")
  (allowed-users nil :type list
                 :documentation "List of authorized Telegram user IDs.")
  (allowed-chats nil :type list
                 :documentation "List of authorized Telegram chat IDs.")
  (require-auth nil :type boolean
                :documentation "When non-nil, fail closed if allowlists are empty.")
  (poll-offset 0 :type integer
               :documentation "Next Bot HTTP API update_id offset.")
  (poll-timer nil
              :documentation "Active timer for Bot HTTP API polling.")
  (polling-in-flight nil :type boolean
                     :documentation "Non-nil while a getUpdates request is active.")
  (poll-timeout 25 :type integer
                :documentation "Long-poll timeout in seconds for Bot HTTP API.")
  (poll-interval 1.0 :type number
                 :documentation "Timer interval in seconds between polls.")
  (api-base-url "https://api.telegram.org" :type string
                :documentation "Base URL for Telegram Bot HTTP API requests.")
  (commands (make-hash-table :test 'equal)
            :documentation "Hash table mapping slash commands to handlers.")
  (callbacks (make-hash-table :test 'equal)
             :documentation "Hash table mapping callback queries to handlers.")
  (fuzzy-handlers nil :type list
                  :documentation "List of fuzzy or pattern handlers.")
  (states (make-hash-table)
          :documentation "Hash table mapping FSM state symbols to handlers.")
  (user-states (make-hash-table :test 'equal)
               :documentation "Hash table mapping (user-id . chat-id) to (state . data).")
  (fallback nil :type (or null function)
            :documentation "Fallback handler called when nothing else matches.")
  (active nil :type boolean
          :documentation "Non-nil when the bot is active and accepting updates."))

;;;###autoload
(cl-defun telega-bot-create (&key (name "Telega Bot")
                                  token
                                  (transport 'tdlib)
                                  allowed-users
                                  allowed-chats
                                  require-auth
                                  (poll-timeout 25)
                                  (poll-interval 1.0)
                                  (api-base-url "https://api.telegram.org")
                                  fallback
                                  active)
  "Create a new `telega-bot' and register it in `telega-bot-registry'.
NAME identifies the bot, TOKEN holds the Bot API token, and TRANSPORT
is either `tdlib' or `bot-api'.  ALLOWED-USERS, ALLOWED-CHATS, and
REQUIRE-AUTH configure sender authorization.  POLL-TIMEOUT,
POLL-INTERVAL, and API-BASE-URL configure `bot-api' polling.  FALLBACK
and ACTIVE set the fallback handler and initial active state."
  (unless (memq transport '(tdlib bot-api))
    (error "Unsupported telega-bot transport: %s" transport))
  (let ((bot (make-telega-bot--raw
              :name name
              :token token
              :transport transport
              :allowed-users allowed-users
              :allowed-chats allowed-chats
              :require-auth require-auth
              :poll-timeout poll-timeout
              :poll-interval poll-interval
              :api-base-url api-base-url
              :fallback fallback
              :active active)))
    (telega-bot-register bot name)
    bot))

(defun telega-bot-register (bot &optional name)
  "Register BOT in `telega-bot-registry' under NAME (defaults to bot name)."
  (let ((key (or name (telega-bot-name bot))))
    (setf (map-elt telega-bot-registry
                   (if (symbolp key) (symbol-name key) key))
          bot)))

(defun telega-bot-get (name-or-bot)
  "Retrieve registered bot by NAME-OR-BOT or return the bot instance."
  (cond
   ((telega-bot-p name-or-bot) name-or-bot)
   ((symbolp name-or-bot)
    (or (map-elt telega-bot-registry (symbol-name name-or-bot))
        (and (boundp name-or-bot)
             (telega-bot-p (symbol-value name-or-bot))
             (symbol-value name-or-bot))))
   ((stringp name-or-bot) (map-elt telega-bot-registry name-or-bot))))

(defun telega-bot-unregister (name-or-bot)
  "Remove bot NAME-OR-BOT from `telega-bot-registry'."
  (let ((name (cond
               ((telega-bot-p name-or-bot) (telega-bot-name name-or-bot))
               ((symbolp name-or-bot) (symbol-name name-or-bot))
               (t name-or-bot))))
    (setq telega-bot-registry (map-delete telega-bot-registry name))))

(defun telega-bot--to-symbol (name-or-bot)
  "Normalize NAME-OR-BOT into an interned symbol for method specialization."
  (cond
   ((symbolp name-or-bot) (intern (symbol-name name-or-bot)))
   ((stringp name-or-bot) (intern name-or-bot))
   ((telega-bot-p name-or-bot) (intern (telega-bot-name name-or-bot)))
   (t (intern (format "%s" name-or-bot)))))

(defun telega-bot--macro-bot-expr (bot-or-name)
  "Generate runtime form evaluating BOT-OR-NAME."
  (cond
   ((stringp bot-or-name) bot-or-name)
   ((and (consp bot-or-name) (eq (car bot-or-name) 'quote)) bot-or-name)
   (t `(if (boundp ',bot-or-name) ,bot-or-name ',bot-or-name))))

(defun telega-bot--wrap-handler (fn)
  "Wrap FN so it accepts keyword arguments cleanly."
  (if (functionp fn)
      (lambda (&rest args)
        (let ((arity (func-arity fn)))
          (if (and (zerop (car arity)) (eql 0 (cdr arity)))
              (funcall fn)
            (apply fn args))))
    fn))

;;; Logging & Authorization

(defun telega-bot--log (bot format-string &rest args)
  "Log a message formatted with FORMAT-STRING and ARGS for BOT."
  (let ((buf-name (format "*telega-bot-%s*" (if bot (telega-bot-name bot) "default"))))
    (with-current-buffer (get-buffer-create buf-name)
      (save-excursion
        (goto-char (point-max))
        (insert (apply #'format format-string args) "\n")))))

(defun telega-bot-authorized-p (bot user-id chat-id)
  "Return non-nil when USER-ID and CHAT-ID are authorized for BOT.
When `require-auth' is non-nil on BOT and both allowlists are empty,
return nil (fail closed)."
  (let ((users (telega-bot-allowed-users bot))
        (chats (telega-bot-allowed-chats bot)))
    (cond
     ((and (telega-bot-require-auth bot) (null users) (null chats))
      nil)
     ((and users (not (cl-member user-id users :test #'equal)))
      nil)
     ((and chats (not (cl-member chat-id chats :test #'equal)))
      nil)
     (t t))))

;;; Bot HTTP API Transport

(defun telega-bot--http-url (bot method)
  "Return Bot HTTP API endpoint URL for BOT and METHOD."
  (let ((token (telega-bot-token bot)))
    (unless (and (stringp token) (not (string-empty-p token)))
      (error "Bot %s has no API token configured" (telega-bot-name bot)))
    (format "%s/bot%s/%s"
            (string-remove-suffix "/" (telega-bot-api-base-url bot))
            token
            method)))

(defun telega-bot--http-parse-response (bot method)
  "Parse Bot HTTP API JSON response in current buffer for BOT and METHOD."
  (goto-char (point-min))
  (when (re-search-forward "\r?\n\r?\n" nil t)
    (let* ((json-object-type 'plist)
           (resp (json-parse-buffer :object-type 'plist
                                    :null-object nil
                                    :false-object :false)))
      (if (eq (plist-get resp :ok) t)
          (plist-get resp :result)
        (telega-bot--log bot "Bot API %s error: %s"
                         method (or (plist-get resp :description) resp))
        nil))))

(defun telega-bot--http-request (bot method params &optional callback)
  "Send async JSON request METHOD with PARAMS to Bot HTTP API for BOT.
When CALLBACK is non-nil, call it with the decoded `:result' value."
  (let* ((url (telega-bot--http-url bot method))
         (url-request-method "POST")
         (url-request-extra-headers
          '(("Content-Type" . "application/json; charset=utf-8")))
         (url-request-data
          (encode-coding-string (json-encode (or params (make-hash-table))) 'utf-8)))
    (url-retrieve
     url
     (lambda (status)
       (let ((buf (current-buffer))
             result)
         (unwind-protect
             (if-let* ((err (plist-get status :error)))
                 (telega-bot--log bot "Bot API %s HTTP error: %S" method err)
               (condition-case parse-err
                   (setq result (telega-bot--http-parse-response bot method))
                 (error
                  (telega-bot--log bot "Bot API %s parse error: %S" method parse-err))))
           (when (buffer-live-p buf)
             (kill-buffer buf)))
         (when (and result callback)
           (funcall callback result))))
     nil t t)))

(defun telega-bot--http-send-multipart-document (bot chat-id file-path
                                                      &optional thread-id reply-to caption keyboard callback)
  "Upload FILE-PATH to CHAT-ID via Bot HTTP API sendDocument for BOT.
Optional THREAD-ID, REPLY-TO, CAPTION, KEYBOARD, and CALLBACK mirror
text message delivery."
  (let* ((boundary (format "----telega-bot-%d-%d" (time-convert nil 'integer) (random 1000000)))
         (url (telega-bot--http-url bot "sendDocument"))
         (fname (file-name-nondirectory file-path))
         (file-bytes (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally file-path)
                       (buffer-string)))
         (fields (delq nil
                       (list (cons "chat_id" (format "%s" chat-id))
                             (when thread-id
                               (cons "message_thread_id" (format "%s" thread-id)))
                             (when reply-to
                               (cons "reply_parameters"
                                     (json-encode `(:message_id ,reply-to))))
                             (when (and caption (not (string-empty-p caption)))
                               (cons "caption" caption))
                             (when keyboard
                               (cons "reply_markup"
                                     (json-encode (telega-bot--keyboard-to-bot-api keyboard)))))))
         (body (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (dolist (field fields)
                   (insert (format "--%s\r\n" boundary))
                   (insert (format "Content-Disposition: form-data; name=\"%s\"\r\n\r\n"
                                   (car field)))
                   (insert (encode-coding-string (cdr field) 'utf-8))
                   (insert "\r\n"))
                 (insert (format "--%s\r\n" boundary))
                 (insert (format "Content-Disposition: form-data; name=\"document\"; filename=\"%s\"\r\n"
                                 fname))
                 (insert "Content-Type: text/plain; charset=utf-8\r\n\r\n")
                 (insert file-bytes)
                 (insert (format "\r\n--%s--\r\n" boundary))
                 (buffer-string)))
         (url-request-method "POST")
         (url-request-extra-headers
          `(("Content-Type" . ,(format "multipart/form-data; boundary=%s" boundary))))
         (url-request-data body))
    (url-retrieve
     url
     (lambda (status)
       (let ((buf (current-buffer))
             result)
         (unwind-protect
             (if-let* ((err (plist-get status :error)))
                 (telega-bot--log bot "Bot API sendDocument HTTP error: %S" err)
               (condition-case parse-err
                   (setq result (telega-bot--http-parse-response bot "sendDocument"))
                 (error
                  (telega-bot--log bot "Bot API sendDocument parse error: %S" parse-err))))
           (when (buffer-live-p buf)
             (kill-buffer buf)))
         (when callback
           (funcall callback
                    (when result
                      (list :id (plist-get result :message_id)
                            :chat_id chat-id
                            :raw result))))))
     nil t t)))

(defun telega-bot--keyboard-to-bot-api (keyboard)
  "Convert TDLib KEYBOARD plist to Bot HTTP API inline_keyboard payload."
  (when keyboard
    (let ((rows (plist-get keyboard :rows)))
      (list :inline_keyboard
            (cl-map 'vector
                    (lambda (row)
                      (cl-map 'vector
                              (lambda (btn)
                                (let* ((text (plist-get btn :text))
                                       (btype (plist-get btn :type))
                                       (b64 (plist-get btype :data))
                                       (data (if b64
                                                 (decode-coding-string
                                                  (base64-decode-string b64) 'utf-8)
                                               "")))
                                  (list :text text :callback_data data)))
                              row))
                    rows)))))

(defun telega-bot--http-normalize-update (raw)
  "Normalize Bot HTTP API update RAW into a TDLib-shaped event plist."
  (cond
   ((plist-get raw :message)
    (let* ((msg (plist-get raw :message))
           (chat (plist-get msg :chat))
           (from (plist-get msg :from))
           (reply (plist-get msg :reply_to_message))
           (text (or (plist-get msg :text) (plist-get msg :caption) "")))
      `(:@type "updateNewMessage"
        :message
        (:id ,(plist-get msg :message_id)
         :chat_id ,(plist-get chat :id)
         :message_thread_id ,(plist-get msg :message_thread_id)
         :sender_id (:user_id ,(plist-get from :id))
         :is_outgoing nil
         ,@(when reply
             `(:reply_to (:@type "messageReplyToMessage"
                          :message_id ,(plist-get reply :message_id))))
         :content (:@type "messageText"
                   :text (:text ,text))))))
   ((plist-get raw :callback_query)
    (let* ((cq (plist-get raw :callback_query))
           (from (plist-get cq :from))
           (msg (plist-get cq :message))
           (chat-id (or (plist-get (plist-get msg :chat) :id)
                        (plist-get from :id)))
           (data (or (plist-get cq :data) "")))
      `(:@type "updateNewCallbackQuery"
        :id ,(plist-get cq :id)
        :chat_id ,chat-id
        :message_id ,(plist-get msg :message_id)
        :sender_user_id ,(plist-get from :id)
        :payload (:@type "callbackQueryPayloadData"
                  :data ,(base64-encode-string
                          (encode-coding-string data 'utf-8) t)))))))

(defun telega-bot--http-poll-tick (bot)
  "Poll Telegram Bot HTTP API getUpdates once for BOT if idle."
  (when (and (telega-bot-active bot)
             (eq (telega-bot-transport bot) 'bot-api)
             (not (telega-bot-polling-in-flight bot)))
    (setf (telega-bot-polling-in-flight bot) t)
    (condition-case err
        (telega-bot--http-request
         bot "getUpdates"
         `(:offset ,(telega-bot-poll-offset bot)
           :timeout ,(telega-bot-poll-timeout bot)
           :allowed_updates ["message" "callback_query"])
         (lambda (updates)
           (unwind-protect
               (when (telega-bot-active bot)
                 (let ((max-id (1- (telega-bot-poll-offset bot))))
                   (seq-do
                    (lambda (raw)
                      (when-let* ((uid (plist-get raw :update_id)))
                        (setq max-id (max max-id uid)))
                      (when-let* ((event (telega-bot--http-normalize-update raw)))
                        (telega-bot-dispatch bot event)))
                    updates)
                   (when (>= max-id (telega-bot-poll-offset bot))
                     (setf (telega-bot-poll-offset bot) (1+ max-id)))))
             (setf (telega-bot-polling-in-flight bot) nil))))
      (error
       (setf (telega-bot-polling-in-flight bot) nil)
       (telega-bot--log bot "Bot API poll error: %S" err)))))

(defun telega-bot--http-poll-start (bot)
  "Start Bot HTTP API polling timer for BOT."
  (telega-bot--http-poll-stop bot)
  (setf (telega-bot-active bot) t
        (telega-bot-polling-in-flight bot) nil
        (telega-bot-poll-timer bot)
        (run-with-timer 0 (telega-bot-poll-interval bot)
                        #'telega-bot--http-poll-tick bot)))

(defun telega-bot--http-poll-stop (bot)
  "Stop Bot HTTP API polling timer for BOT."
  (when-let* ((timer (telega-bot-poll-timer bot)))
    (cancel-timer timer)
    (setf (telega-bot-poll-timer bot) nil))
  (setf (telega-bot-polling-in-flight bot) nil))

;;; TDLib & Unified Outbound Transport

(defun telega-bot--resolve-bot (bot-or-name)
  "Resolve BOT-OR-NAME to a `telega-bot' instance or nil."
  (when bot-or-name
    (telega-bot-get bot-or-name)))

(cl-defun telega-bot--tdlib-send-message (chat-id text &key thread-id reply-to keyboard disable-notification on-sent)
  "Send TEXT to CHAT-ID via TDLib with optional THREAD-ID, REPLY-TO, KEYBOARD.
When DISABLE-NOTIFICATION is non-nil, sends silently.  Invokes ON-SENT
with the resulting message plist when available."
  (when (fboundp 'telega-chat-get)
    (telega-chat-get chat-id))
  (let* ((imc (list :@type "inputMessageText"
                    :text (list :@type "formattedText" :text text)))
         (payload (nconc (list :@type "sendMessage"
                               :chat_id chat-id
                               :input_message_content imc)
                         (when thread-id
                           (list :topic_id
                                 (list :@type "messageTopicThread"
                                       :message_thread_id thread-id)))
                         (when reply-to
                           (list :reply_to
                                 (list :@type "inputMessageReplyToMessage"
                                       :message_id reply-to)))
                         (when disable-notification
                           (list :options
                                 (list :@type "messageSendOptions"
                                       :disable_notification t)))
                         (when keyboard
                           (list :reply_markup keyboard)))))
    (telega-server--call payload (or on-sent #'ignore))))

(cl-defun telega-bot--http-send-message (bot chat-id text &key thread-id reply-to keyboard disable-notification on-sent)
  "Send TEXT to CHAT-ID via Bot HTTP API using BOT.
Optional THREAD-ID, REPLY-TO, KEYBOARD, DISABLE-NOTIFICATION, and
ON-SENT mirror TDLib sends."
  (let ((params (nconc (list :chat_id chat-id :text text)
                       (when thread-id
                         (list :message_thread_id thread-id))
                       (when reply-to
                         (list :reply_parameters (list :message_id reply-to)))
                       (when disable-notification
                         (list :disable_notification t))
                       (when keyboard
                         (list :reply_markup
                               (telega-bot--keyboard-to-bot-api keyboard))))))
    (telega-bot--http-request
     bot "sendMessage" params
     (when on-sent
       (lambda (res)
         (funcall on-sent
                  (list :id (plist-get res :message_id)
                        :chat_id chat-id
                        :raw res)))))))

(cl-defun telega-bot--send-message (text &key bot chat-id thread-id reply-to keyboard disable-notification on-sent)
  "Send single message TEXT to CHAT-ID via BOT transport."
  (let ((resolved (telega-bot--resolve-bot bot)))
    (when (and resolved chat-id)
      (telega-bot--log resolved "Sending reply to chat %s: %s" chat-id text))
    (condition-case err
        (pcase (if resolved (telega-bot-transport resolved) 'tdlib)
          ('bot-api
           (telega-bot--http-send-message
            resolved chat-id text
            :thread-id thread-id :reply-to reply-to
            :keyboard keyboard
            :disable-notification disable-notification
            :on-sent on-sent))
          (_
           (telega-bot--tdlib-send-message
            chat-id text
            :thread-id thread-id :reply-to reply-to
            :keyboard keyboard
            :disable-notification disable-notification
            :on-sent on-sent)))
      (error
       (if resolved
           (telega-bot--log resolved "Send failed for chat %s: %S" chat-id err)
         (message "telega-bot send failed for chat %s: %S" chat-id err))
       nil))))

(cl-defun telega-bot--send-document (file-path &key bot chat-id thread-id reply-to caption keyboard on-sent)
  "Send FILE-PATH as a Telegram document to CHAT-ID via BOT transport."
  (let ((resolved (telega-bot--resolve-bot bot)))
    (condition-case err
        (pcase (if resolved (telega-bot-transport resolved) 'tdlib)
          ('bot-api
           (telega-bot--http-send-multipart-document
            resolved chat-id file-path thread-id reply-to caption keyboard on-sent))
          (_
           (when (fboundp 'telega-chat-get)
             (telega-chat-get chat-id))
           (let* ((imc (list :@type "inputMessageDocument"
                             :document (list :@type "inputFileLocal" :path file-path)
                             :disable_content_type_detection :false
                             :caption (list :@type "formattedText"
                                            :text (or caption ""))))
                  (payload (nconc (list :@type "sendMessage"
                                        :chat_id chat-id
                                        :input_message_content imc)
                                  (when thread-id
                                    (list :topic_id
                                          (list :@type "messageTopicThread"
                                                :message_thread_id thread-id)))
                                  (when reply-to
                                    (list :reply_to
                                          (list :@type "inputMessageReplyToMessage"
                                                :message_id reply-to)))
                                  (when keyboard
                                    (list :reply_markup keyboard)))))
             (telega-server--call payload (or on-sent #'ignore)))))
      (error
       (if resolved
           (telega-bot--log resolved "Send document failed for chat %s: %S" chat-id err)
         (message "telega-bot send document failed for chat %s: %S" chat-id err))
       nil))))

;;; Chunking & Long Responses

(defun telega-bot--scan-open-fence (text initial-fence)
  "Scan TEXT starting from INITIAL-FENCE and return trailing unclosed fence."
  (let ((fence initial-fence))
    (dolist (line (split-string text "\n"))
      (let ((trimmed (string-trim-left line)))
        (when (string-prefix-p "```" trimmed)
          (if fence
              (setq fence nil)
            (setq fence trimmed)))))
    fence))

(defun telega-bot--find-split-pos (text limit)
  "Return split index <= LIMIT in TEXT preferring paragraph, line, or word."
  (if (<= (length text) limit)
      (length text)
    (let ((para (string-match-p "\n\n[^\n]" text))
          (best-para nil)
          (best-line nil)
          (best-space nil))
      (ignore para)
      (with-temp-buffer
        (insert (substring text 0 limit))
        (goto-char (point-max))
        (when (search-backward "\n\n" nil t)
          (setq best-para (1- (point))))
        (goto-char (point-max))
        (when (search-backward "\n" nil t)
          (setq best-line (1- (point))))
        (goto-char (point-max))
        (when (search-backward " " nil t)
          (setq best-space (1- (point)))))
      (cond
       ((and best-para (>= best-para (/ limit 3))) best-para)
       ((and best-line (>= best-line (/ limit 3))) best-line)
       ((and best-space (>= best-space (/ limit 3))) best-space)
       (t limit)))))

(defun telega-bot--chunk-text (text &optional limit)
  "Split TEXT into chunks at most LIMIT chars (default 3900).
Prefers paragraph, line, and word boundaries and reopens split
Markdown triple-backtick fences so every chunk stays <= 4096 chars."
  (let* ((max-len (min (or limit 3900) 4000))
         (remaining (or text ""))
         (open-fence nil)
         chunks)
    (if (string-empty-p remaining)
        (list "")
      (while (> (length remaining) 0)
        (if (<= (length remaining) max-len)
            (progn
              (push remaining chunks)
              (setq remaining ""))
          (let* ((split-at (telega-bot--find-split-pos remaining max-len))
                 (raw-piece (substring remaining 0 split-at))
                 (rest-raw (string-trim-left (substring remaining split-at) "[\n ]+"))
                 (next-fence (telega-bot--scan-open-fence raw-piece open-fence))
                 (piece (if next-fence
                            (if (string-suffix-p "\n" raw-piece)
                                (concat raw-piece "```")
                              (concat raw-piece "\n```"))
                          raw-piece)))
            (push piece chunks)
            (setq open-fence next-fence)
            (setq remaining
                  (if (and next-fence (not (string-empty-p rest-raw)))
                      (concat next-fence "\n" rest-raw)
                    rest-raw)))))
      (nreverse chunks))))

(cl-defun telega-bot-send-long-response
    (text &key bot chat-id thread-id reply-to keyboard disable-notification on-sent
          (chunk-limit 3900)
          (document-threshold telega-bot-document-threshold)
          filename
          caption)
  "Deliver TEXT to CHAT-ID, chunking <= 4096 chars or uploading document.
Uses BOT, THREAD-ID, REPLY-TO, KEYBOARD, DISABLE-NOTIFICATION, and
ON-SENT.  CHUNK-LIMIT caps each message chunk; TEXT longer than
DOCUMENT-THRESHOLD uploads as a temporary document with optional
FILENAME and CAPTION."
  (if (and document-threshold (> (length text) document-threshold))
      (let* ((tmp (make-temp-file (or filename "telega-bot-output-") nil ".txt"))
             (doc-caption (or caption
                              (format "Output (%d chars):\n%s"
                                      (length text)
                                      (truncate-string-to-width text 200 nil nil "...")))))
        (with-temp-file tmp
          (insert text))
        (telega-bot--send-document
         tmp
         :bot bot
         :chat-id chat-id
         :thread-id thread-id
         :reply-to reply-to
         :caption doc-caption
         :keyboard keyboard
         :on-sent (lambda (msg)
                    (when (file-exists-p tmp)
                      (ignore-errors (delete-file tmp)))
                    (when on-sent
                      (funcall on-sent msg)))))
    (let ((chunks (telega-bot--chunk-text text chunk-limit)))
      (cl-labels ((send-next (idx remaining)
                    (when remaining
                      (let* ((chunk (car remaining))
                             (more (cdr remaining))
                             (is-last (null more)))
                        (telega-bot--send-message
                         chunk
                         :bot bot
                         :chat-id chat-id
                         :thread-id thread-id
                         :reply-to (when (zerop idx) reply-to)
                         :keyboard (when is-last keyboard)
                         :disable-notification disable-notification
                         :on-sent (lambda (msg)
                                    (if more
                                        (send-next (1+ idx) more)
                                      (when on-sent
                                        (funcall on-sent msg)))))))))
        (send-next 0 chunks)))))

;;; Scoped Context Helpers for Implementors

(cl-defun telega-bot-send-response (text &key bot chat-id thread-id reply-to keyboard disable-notification on-sent)
  "Send response TEXT to CHAT-ID with optional THREAD-ID, REPLY-TO, KEYBOARD.
BOT selects the bot instance and transport; DISABLE-NOTIFICATION sends
silently; ON-SENT receives the sent message object.  Automatically chunks
messages exceeding 4096 chars."
  (if (> (length text) 4096)
      (telega-bot-send-long-response
       text
       :bot bot :chat-id chat-id :thread-id thread-id
       :reply-to reply-to :keyboard keyboard
       :disable-notification disable-notification :on-sent on-sent)
    (telega-bot--send-message
     text
     :bot bot :chat-id chat-id :thread-id thread-id
     :reply-to reply-to :keyboard keyboard
     :disable-notification disable-notification :on-sent on-sent)))

(defun telega-bot--generate-callback-id ()
  "Generate a unique short callback data string (<= 64 bytes)."
  (format "kb_%x_%x" (time-convert nil 'integer) (random 1000000)))

(defun telega-bot--register-inline-callback (bot fn)
  "Register FN as a one-off callback handler on BOT, returning callback data."
  (unless bot
    (error "Inline function buttons require :bot"))
  (let ((data (telega-bot--generate-callback-id)))
    (setf (map-elt (telega-bot-callbacks bot) data) (telega-bot--wrap-handler fn))
    data))

(cl-defun telega-bot-keyboard-rows (rows &key bot)
  "Build inline keyboard ROWS, auto-registering function responses on BOT.
ROWS is a list of button rows; each row is a list of (TEXT . RESPONSE)
buttons where RESPONSE is a callback data string or function."
  (let ((resolved-bot (telega-bot-get bot)))
    (seq-map
     (lambda (row)
       (seq-map
        (lambda (spec)
          (let ((text (car spec))
                (response (cdr spec)))
            (cons text
                  (if (functionp response)
                      (telega-bot--register-inline-callback resolved-bot response)
                    response))))
        row))
     rows)))

(cl-defun telega-bot-send-keyboard (text rows &key bot thread-id chat-id reply-to on-sent)
  "Send TEXT with inline keyboard button ROWS.
Supports BOT, THREAD-ID, CHAT-ID, REPLY-TO, and ON-SENT."
  (telega-bot-send-response
   text
   :bot bot
   :keyboard (telega-bot-make-inline-keyboard
              (telega-bot-keyboard-rows rows :bot bot))
   :thread-id thread-id
   :reply-to reply-to
   :chat-id chat-id
   :on-sent on-sent))

(cl-defun telega-bot-remove-keyboard (&key bot chat-id message-id)
  "Remove inline keyboard markup from CHAT-ID and MESSAGE-ID via BOT."
  (when (and chat-id message-id)
    (let ((resolved (telega-bot--resolve-bot bot)))
      (condition-case err
          (pcase (if resolved (telega-bot-transport resolved) 'tdlib)
            ('bot-api
             (telega-bot--http-request
              resolved "editMessageReplyMarkup"
              `(:chat_id ,chat-id
                :message_id ,message-id
                :reply_markup (:inline_keyboard []))))
            (_
             (telega-server--send
              `(:@type "editMessageReplyMarkup"
                :chat_id ,chat-id
                :message_id ,message-id
                :reply_markup nil))))
        (error
         (when resolved
           (telega-bot--log resolved "Remove keyboard failed: %S" err))
         nil)))))

(cl-defun telega-bot-answer-callback (query-id text &key bot alert)
  "Answer callback query QUERY-ID with TEXT and optional ALERT toast via BOT."
  (when query-id
    (let ((resolved (telega-bot--resolve-bot bot)))
      (when resolved
        (telega-bot--log resolved "Answering callback %s (alert=%s): %s"
                         query-id alert text))
      (condition-case err
          (pcase (if resolved (telega-bot-transport resolved) 'tdlib)
            ('bot-api
             (telega-bot--http-request
              resolved "answerCallbackQuery"
              `(:callback_query_id ,query-id
                :text ,(or text "")
                :show_alert ,(if alert t :false))))
            (_
             (telega-server--send
              `(:@type "answerCallbackQuery"
                :callback_query_id ,query-id
                :text ,(or text "")
                :show_alert ,(if alert t :false)))))
        (error
         (when resolved
           (telega-bot--log resolved "Answer callback failed: %S" err))
         nil)))))

(cl-defun telega-bot-ask-yes-or-no (question &key
                                             on-yes on-no
                                             (yes-label "Yes")
                                             (no-label "No")
                                             bot
                                             chat-id
                                             thread-id)
  "Send a Yes/No QUESTION with interactive buttons to CHAT-ID via BOT."
  (telega-bot-send-keyboard
   question
   `((,(cons yes-label (lambda (&rest _args) (when on-yes (funcall on-yes))))
      ,(cons no-label (lambda (&rest _args) (when on-no (funcall on-no))))))
   :bot bot
   :chat-id chat-id
   :thread-id thread-id))

;;; Functional Handler Registration

(cl-defun telega-bot--register-handler (symbol bot-or-name &key (operation :command) pattern state fn &allow-other-keys)
  "Internal functional dispatcher for registering SYMBOL on BOT-OR-NAME."
  (let ((bot (telega-bot-get bot-or-name)))
    (unless bot
      (error "Bot %s not found in registry" bot-or-name))
    (let ((wrapped-fn (telega-bot--wrap-handler fn))
          (op (cond
               ((memq operation '(:command command)) :command)
               ((memq operation '(:callback callback)) :callback)
               ((memq operation '(:fuzzymatch fuzzymatch :fuzzy fuzzy)) :fuzzy)
               ((memq operation '(:step step :state state)) :step)
               ((memq operation '(:fallback fallback)) :fallback)
               (t (error "Unknown handler operation: %s" operation)))))
      (pcase op
        (:command
         (let ((cmd (or pattern (concat "/" (symbol-name symbol)))))
           (setf (map-elt (telega-bot-commands bot) cmd) wrapped-fn)))
        (:callback
         (let ((cb (or pattern (symbol-name symbol))))
           (setf (map-elt (telega-bot-callbacks bot) cb) wrapped-fn)))
        (:fuzzy
         (let ((pat (or pattern (symbol-name symbol))))
           (push (list :id symbol :type :msg :pattern pat :fn wrapped-fn)
                 (telega-bot-fuzzy-handlers bot))))
        (:step
         (let ((st (or state symbol)))
           (setf (map-elt (telega-bot-states bot) st) wrapped-fn)))
        (:fallback
         (setf (telega-bot-fallback bot) wrapped-fn))))))

;;; Macro Handler Registration

(defun telega-bot--parse-macro-args (args)
  "Parse ARGS into (has-bot-pos . key-bindings)."
  (let* ((first (car args))
         (has-bot (and first (not (eq first '&key)) (symbolp first)))
         (keys-start (if has-bot (cdr args) args))
         keys seen-key)
    (dolist (item keys-start)
      (cond
       ((eq item '&key) (setq seen-key t))
       (seen-key (push item keys))))
    (cons has-bot (nreverse keys))))

(defun telega-bot--wrap-body (body bot-expr rest-args-var has-bot bot-arg-name keys)
  "Wrap BODY in a lexical environment providing context variables and helpers."
  (let ((bot-var (gensym "bot"))
        (chat-var (gensym "chat-id"))
        (user-var (gensym "user-id"))
        (thread-var (gensym "thread-id"))
        (msg-var (gensym "msg-id"))
        (query-var (gensym "query-id"))
        (m-var (gensym "msg"))
        (u-var (gensym "update"))
        (t-var (gensym "text"))
        (d-var (gensym "data")))
    `(let* ((,bot-var (or (map-elt ,rest-args-var :bot) ,bot-expr))
            (,chat-var (map-elt ,rest-args-var :chat-id))
            (,user-var (map-elt ,rest-args-var :user-id))
            (,thread-var (map-elt ,rest-args-var :thread-id))
            (,msg-var (map-elt ,rest-args-var :msg-id))
            (,query-var (map-elt ,rest-args-var :query-id))
            (,m-var (map-elt ,rest-args-var :msg))
            (,u-var (map-elt ,rest-args-var :update))
            (,t-var (or (map-elt ,rest-args-var :text) ""))
            (,d-var (map-elt ,rest-args-var :data))
            (bot ,bot-var)
            (chat-id ,chat-var)
            (user-id ,user-var)
            (thread-id ,thread-var)
            (msg-id ,msg-var)
            (query-id ,query-var)
            (msg ,m-var)
            (update ,u-var)
            (text ,t-var)
            (data ,d-var)
            ,@(when (and has-bot bot-arg-name (not (eq bot-arg-name 'bot)))
                `((,bot-arg-name ,bot-var)))
            ,@(mapcar (lambda (k)
                        `(,k (map-elt ,rest-args-var ,(intern (concat ":" (symbol-name k))))))
                      (if has-bot (remq bot-arg-name keys) keys)))
       (cl-flet ((send-response (text-arg &key keyboard (bot ,bot-var) (thread-id ,thread-var) (chat-id ,chat-var) reply-to on-sent &allow-other-keys)
                   (telega-bot-send-response text-arg :bot bot :chat-id chat-id :thread-id thread-id :reply-to reply-to :keyboard keyboard :on-sent on-sent))
                 (send-keyboard (text-arg rows-arg &key (bot ,bot-var) (thread-id ,thread-var) (chat-id ,chat-var) reply-to on-sent &allow-other-keys)
                   (telega-bot-send-keyboard text-arg rows-arg :bot bot :thread-id thread-id :chat-id chat-id :reply-to reply-to :on-sent on-sent))
                 (remove-keyboard (&key (bot ,bot-var) (chat-id ,chat-var) (message-id ,msg-var) &allow-other-keys)
                   (telega-bot-remove-keyboard :bot bot :chat-id chat-id :message-id message-id))
                 (answer-callback (text-arg &key alert (bot ,bot-var) (query-id ,query-var) &allow-other-keys)
                   (telega-bot-answer-callback query-id text-arg :bot bot :alert alert))
                 (set-state (st-arg &key data (bot ,bot-var) (user-id ,user-var) (chat-id ,chat-var) &allow-other-keys)
                   (telega-bot-set-state bot user-id chat-id st-arg :data data))
                 (get-state (&optional (b ,bot-var) (u ,user-var) (c ,chat-var))
                   (telega-bot-get-state b u c))
                 (clear-state (&optional (b ,bot-var) (u ,user-var) (c ,chat-var))
                   (telega-bot-clear-state b u c))
                 (ask-yes-or-no (q-arg &key on-yes on-no (yes-label "Yes") (no-label "No") (bot ,bot-var) (chat-id ,chat-var) (thread-id ,thread-var) &allow-other-keys)
                   (telega-bot-ask-yes-or-no q-arg :on-yes on-yes :on-no on-no :yes-label yes-label :no-label no-label :bot bot :chat-id chat-id :thread-id thread-id)))
         ,@body))))

;;;###autoload
(cl-defmacro telega-bot-register-handler (name bot-or-name &rest spec &key (operation :command) pattern state args &allow-other-keys)
  "Register handler NAME for BOT-OR-NAME according to SPEC."
  (declare (indent 2))
  (let* ((body (cl-loop for item on spec by #'cddr
                        while (keywordp (car item))
                        finally return item))
         (parsed (telega-bot--parse-macro-args args))
         (has-bot (car parsed))
         (keys (cdr parsed))
         (bot-arg-name (when has-bot (car args)))
         (bot-expr (telega-bot--macro-bot-expr bot-or-name))
         (rest-var (gensym "rest-args"))
         (wrapped-body (telega-bot--wrap-body body bot-expr rest-var has-bot bot-arg-name keys))
         (lambda-form `(lambda (&rest ,rest-var)
                         ,wrapped-body))
         (clean-op (cond
                    ((memq operation '(:step step :state state)) :step)
                    ((memq operation '(:callback callback)) :callback)
                    ((memq operation '(:fuzzymatch fuzzymatch :fuzzy fuzzy)) :fuzzy)
                    ((memq operation '(:fallback fallback)) :fallback)
                    (t :command))))
    (if (eq clean-op :step)
        (let* ((clean-state (if (and (consp (or state name)) (eq (car (or state name)) 'quote))
                                (cadr (or state name))
                              (or state name)))
               (bot-sym (cond
                         ((and (consp bot-or-name) (eq (car bot-or-name) 'quote)) (cadr bot-or-name))
                         ((symbolp bot-or-name) (intern (symbol-name bot-or-name)))
                         ((stringp bot-or-name) (intern bot-or-name))
                         (t (intern (format "%s" bot-or-name))))))
          `(progn
             (telega-bot--register-handler ',name ,bot-expr
                                           :operation :step
                                           :state ',clean-state
                                           :fn ,lambda-form)
             (cl-defmethod telega-bot-handle-state ((_bot-id (eql ,bot-sym))
                                                     (_state (eql ,clean-state))
                                                     _text
                                                     &rest ,rest-var)
               ,wrapped-body)))
      `(telega-bot--register-handler ',name ,bot-expr
                                     :operation ',clean-op
                                     :pattern ,pattern
                                     :fn ,lambda-form))))

;;; FSM State Management

(cl-defun telega-bot-set-state (bot user-id chat-id state &key data)
  "Set active conversation STATE for USER-ID in CHAT-ID with optional DATA."
  (setf (map-elt (telega-bot-user-states bot) (cons user-id chat-id))
        (cons state data)))

(defun telega-bot-get-state (bot user-id chat-id)
  "Get active state (state-sym . data) for USER-ID in CHAT-ID on BOT."
  (map-elt (telega-bot-user-states bot) (cons user-id chat-id)))

(defun telega-bot-clear-state (bot user-id chat-id)
  "Clear active FSM state for USER-ID in CHAT-ID on BOT."
  (map-delete (telega-bot-user-states bot) (cons user-id chat-id)))

;;; Messaging, Keyboards & Authentication

(cl-defun telega-bot-reply (chat-id text &key bot thread-id reply-to keyboard on-sent)
  "Send TEXT to CHAT-ID with optional BOT, THREAD-ID, REPLY-TO, KEYBOARD."
  (telega-bot-send-response text
                            :bot bot
                            :chat-id chat-id
                            :thread-id thread-id
                            :reply-to reply-to
                            :keyboard keyboard
                            :on-sent on-sent))

(defun telega-bot-make-inline-keyboard (rows)
  "Build TDLib `replyMarkupInlineKeyboard' plist from button ROWS.
ROWS is a list of rows of (TEXT . CALLBACK-DATA) pairs.  Enforces the
64-byte Telegram limit on each button's UTF-8 callback payload."
  `(:@type "replyMarkupInlineKeyboard"
    :rows ,(cl-map 'vector
                   (lambda (row)
                     (cl-map 'vector
                             (lambda (btn)
                               (let ((data (cdr btn)))
                                 (when (> (string-bytes data) 64)
                                   (error "Callback data exceeds 64 UTF-8 bytes: %s"
                                          data))
                                 `(:@type "inlineKeyboardButton"
                                   :text ,(car btn)
                                   :type (:@type "inlineKeyboardButtonTypeCallback"
                                          :data ,(base64-encode-string
                                                  (encode-coding-string data 'utf-8)
                                                  t)))))
                             row))
                   rows)))

(cl-defun telega-bot-login (bot &key token)
  "Authenticate active TDLib session for BOT using TOKEN."
  (when-let* ((auth-token (or token (telega-bot-token bot))))
    (setf (telega-bot-token bot) auth-token)
    (telega-bot--log bot "Logging in TDLib bot session for %s"
                     (telega-bot-name bot))
    (telega-server--send
     `(:@type "checkAuthenticationBotToken"
       :token ,auth-token))))

;;; Generic FSM State Handler

(cl-defgeneric telega-bot-handle-state (bot-id state text &key bot data msg thread-id &allow-other-keys)
  "Generic FSM state method handler for BOT-ID in STATE with input TEXT.")

(cl-defmethod telega-bot-handle-state (_bot-id _state _text &key &allow-other-keys)
  "Default FSM state handler when no specialized method matches."
  nil)

;;; Fast Dispatch Engine & Fuzzy Matching

(defun telega-bot--extract-command (text)
  "Extract slash command from TEXT, stripping bot username suffix."
  (when (and text (string-prefix-p "/" text))
    (let* ((first-word (car (split-string text " " t)))
           (at-pos (string-match-p "@" first-word)))
      (if at-pos
          (substring first-word 0 at-pos)
        first-word))))

(defun telega-bot--find-message-handler (bot text)
  "Find handler on BOT for TEXT via slash command or fuzzy lookup."
  (or
   (when-let* ((cmd (telega-bot--extract-command text)))
     (or
      (map-elt (telega-bot-commands bot) cmd)
      (map-elt (telega-bot-commands bot) (downcase cmd))
      (catch 'found
        (map-do (lambda (registered-cmd fn)
                  (when (or (string-prefix-p registered-cmd text t)
                            (string-prefix-p (downcase registered-cmd) (downcase text)))
                    (throw 'found fn)))
                (telega-bot-commands bot)))))
   (catch 'found
     (dolist (handler (telega-bot-fuzzy-handlers bot))
       (when (and (eq (map-elt handler :type) :msg)
                  (or (string-prefix-p (map-elt handler :pattern) text t)
                      (string-match-p (map-elt handler :pattern) text)))
         (throw 'found (map-elt handler :fn)))))))

(defun telega-bot--find-callback-handler (bot data)
  "Find callback handler on BOT for DATA via exact or prefix/fuzzy match."
  (or
   (map-elt (telega-bot-callbacks bot) data)
   (catch 'found
     (map-do (lambda (prefix fn)
               (when (string-prefix-p prefix data)
                 (throw 'found fn)))
             (telega-bot-callbacks bot))
     (dolist (handler (telega-bot-fuzzy-handlers bot))
       (when (and (eq (map-elt handler :type) :cb)
                  (or (string-prefix-p (map-elt handler :pattern) data)
                      (string-match-p (map-elt handler :pattern) data)))
         (throw 'found (map-elt handler :fn)))))))

(defun telega-bot--message-reply-to-id (msg)
  "Return the replied-to message ID from TDLib message MSG, or nil."
  (or (map-elt (map-elt msg :reply_to) :message_id)
      (map-elt msg :reply_to_message_id)))

(defun telega-bot--dispatch-message (bot update)
  "Route incoming messages on BOT from UPDATE to FSM, commands, or fallback."
  (when-let* ((msg (map-elt update :message))
              ((not (map-elt msg :is_outgoing)))
              (content (map-elt msg :content))
              ((string-equal (map-elt content :@type) "messageText"))
              (text (map-elt (map-elt content :text) :text))
              (chat-id (map-elt msg :chat_id))
              (user-id (map-elt (map-elt msg :sender_id) :user_id)))
    (if (not (telega-bot-authorized-p bot user-id chat-id))
        (progn
          (telega-bot--log bot "Unauthorized message rejected (chat %s, user %s)"
                           chat-id user-id)
          nil)
      (let* ((thread-id (map-elt msg :message_thread_id))
             (msg-id (map-elt msg :id))
             (reply-to-msg-id (telega-bot--message-reply-to-id msg))
             (bot-sym (telega-bot--to-symbol bot)))
        (telega-bot--log bot "Received message: %s (chat %s, user %s)"
                         text chat-id user-id)
        (cond
         ;; 1. Optional FSM Intercept via Generics or states table
         ((when-let* ((user-st (telega-bot-get-state bot user-id chat-id)))
            (let* ((state-sym (car user-st))
                   (res (or
                         (telega-bot-handle-state
                          bot-sym state-sym text
                          :text text
                          :bot bot
                          :data (cdr user-st)
                          :thread-id thread-id
                          :msg-id msg-id
                          :reply-to-msg-id reply-to-msg-id
                          :msg msg
                          :chat-id chat-id
                          :user-id user-id)
                         (when-let* ((fn (map-elt (telega-bot-states bot) state-sym)))
                           (or (funcall fn
                                        :bot bot :text text :data (cdr user-st)
                                        :thread-id thread-id :msg-id msg-id
                                        :reply-to-msg-id reply-to-msg-id
                                        :msg msg :chat-id chat-id :user-id user-id)
                               t)))))
              (not (eq res 'telega-bot-pass-through)))))
         ;; 2. Command Matcher via Hash Table & Fuzzy Search
         ((when-let* ((handler (telega-bot--find-message-handler bot text)))
            (funcall handler
                     :bot bot :text text
                     :thread-id thread-id :msg-id msg-id
                     :reply-to-msg-id reply-to-msg-id
                     :msg msg :chat-id chat-id :user-id user-id)
            t))
         ;; 3. Post-command reply/thread interceptors
         ((run-hook-with-args-until-success
           'telega-bot-message-interceptors
           bot
           (list :bot bot :text text
                 :thread-id thread-id :msg-id msg-id
                 :reply-to-msg-id reply-to-msg-id
                 :msg msg :chat-id chat-id :user-id user-id)))
         ;; 4. Fallback
         ((telega-bot-fallback bot)
          (funcall (telega-bot-fallback bot)
                   :bot bot :text text
                   :thread-id thread-id :msg-id msg-id
                   :reply-to-msg-id reply-to-msg-id
                   :msg msg :chat-id chat-id :user-id user-id)))))))

(defun telega-bot--dispatch-callback (bot update)
  "Route inline keyboard callback UPDATE on BOT."
  (when-let* ((query-id (map-elt update :id))
              (chat-id (map-elt update :chat_id))
              (user-id (map-elt update :sender_user_id))
              (msg-id (map-elt update :message_id))
              (payload (map-elt update :payload))
              ((string-equal (map-elt payload :@type) "callbackQueryPayloadData"))
              (data (decode-coding-string (base64-decode-string (map-elt payload :data)) 'utf-8)))
    (if (not (telega-bot-authorized-p bot user-id chat-id))
        (progn
          (telega-bot--log bot "Unauthorized callback rejected (chat %s, user %s)"
                           chat-id user-id)
          (telega-bot-answer-callback query-id "Unauthorized" :bot bot :alert t)
          nil)
      (when-let* ((handler (telega-bot--find-callback-handler bot data)))
        (telega-bot--log bot "Received callback: %s (query %s, chat %s, user %s)"
                         data query-id chat-id user-id)
        (telega-bot-answer-callback query-id "" :bot bot)
        (telega-bot-remove-keyboard :bot bot :chat-id chat-id :message-id msg-id)
        (funcall handler
                 :bot bot :data data :query-id query-id
                 :chat-id chat-id :user-id user-id
                 :msg-id msg-id :update update)))))

(defun telega-bot-dispatch (bot update)
  "Main event router for BOT on incoming UPDATE."
  (when-let* (((telega-bot-active bot))
              (type (map-elt update :@type)))
    (cond
     ((string-equal type "updateNewMessage")
      (telega-bot--dispatch-message bot update))
     ((string-equal type "updateNewCallbackQuery")
      (telega-bot--dispatch-callback bot update)))))

;;; Hook & Registry Management

(defun telega-bot--tdlib-bots ()
  "Return all registered bots using the `tdlib' transport."
  (seq-filter (lambda (bot)
                (eq (telega-bot-transport bot) 'tdlib))
              (map-values telega-bot-registry)))

(defun telega-bot--ready-handler ()
  "Callback for `telega-ready-hook' to mark TDLib bots active."
  (dolist (bot (telega-bot--tdlib-bots))
    (setf (telega-bot-active bot) t)))

(defun telega-bot--tdlib-on-pre-message (msg)
  "Hook for `telega-chat-pre-message-hook' dispatching TDLib MSG."
  (let ((update (list :@type "updateNewMessage" :message msg)))
    (dolist (bot (telega-bot--tdlib-bots))
      (telega-bot-dispatch bot update))))

(defun telega-bot--tdlib-on-callback-query (event)
  "Dispatch TDLib `updateNewCallbackQuery' EVENT to active TDLib bots."
  (when telega-bot--prior-tdlib-callback-fn
    (funcall telega-bot--prior-tdlib-callback-fn event))
  (dolist (bot (telega-bot--tdlib-bots))
    (telega-bot-dispatch bot event)))

(defun telega-bot--install-tdlib-hooks ()
  "Install TDLib message and callback hooks if not already installed."
  (add-hook 'telega-chat-pre-message-hook #'telega-bot--tdlib-on-pre-message)
  (unless telega-bot--tdlib-callback-installed
    (setq telega-bot--prior-tdlib-callback-fn
          (and (fboundp 'telega--on-updateNewCallbackQuery)
               (symbol-function 'telega--on-updateNewCallbackQuery)))
    (fset 'telega--on-updateNewCallbackQuery
          #'telega-bot--tdlib-on-callback-query)
    (setq telega-bot--tdlib-callback-installed t)))

(defun telega-bot--uninstall-tdlib-hooks ()
  "Remove TDLib message and callback hooks when no TDLib bots remain."
  (remove-hook 'telega-chat-pre-message-hook #'telega-bot--tdlib-on-pre-message)
  (remove-hook 'telega-ready-hook #'telega-bot--ready-handler)
  (when telega-bot--tdlib-callback-installed
    (if telega-bot--prior-tdlib-callback-fn
        (fset 'telega--on-updateNewCallbackQuery
              telega-bot--prior-tdlib-callback-fn)
      (fmakunbound 'telega--on-updateNewCallbackQuery))
    (setq telega-bot--prior-tdlib-callback-fn nil
          telega-bot--tdlib-callback-installed nil)))

;;;###autoload
(defun telega-bot-activate (bot-or-name)
  "Activate BOT-OR-NAME and attach its configured transport hooks."
  (let ((bot (telega-bot-get bot-or-name)))
    (unless bot
      (error "Bot %s not found in registry" bot-or-name))
    (telega-bot-register bot)
    (pcase (telega-bot-transport bot)
      ('bot-api
       (telega-bot--http-poll-start bot))
      (_
       (telega-bot--install-tdlib-hooks)
       (if (telega-server-live-p)
           (setf (telega-bot-active bot) t)
         (add-hook 'telega-ready-hook #'telega-bot--ready-handler))))))

;;;###autoload
(defun telega-bot-deactivate (bot-or-name)
  "Deactivate BOT-OR-NAME and detach transport hooks when idle."
  (let ((bot (telega-bot-get bot-or-name)))
    (when bot
      (setf (telega-bot-active bot) nil)
      (when (eq (telega-bot-transport bot) 'bot-api)
        (telega-bot--http-poll-stop bot))
      (telega-bot-unregister bot)
      (unless (telega-bot--tdlib-bots)
        (telega-bot--uninstall-tdlib-hooks)))))

;;; Agent Shell Ask Telega Integration

(defun telega-bot-ask-question (bot chat-id q &optional thread-id)
  "Send HITL question Q to Telegram CHAT-ID using BOT and optional THREAD-ID.
Delegates to `telega-bot-agent-send-question' for all HITL kinds."
  (when (and (not (fboundp 'telega-bot-agent-send-question))
             (locate-library "telega-bot-agent"))
    (require 'telega-bot-agent))
  (cond
   ((fboundp 'telega-bot-agent-send-question)
    (telega-bot-agent-send-question bot chat-id q thread-id))
   ((and bot (fboundp 'agent-shell-ask-question-p))
    (telega-bot-send-response
     (format "❓ [%s] %s"
             (agent-shell-ask-question-id q)
             (agent-shell-ask-question-prompt q))
     :bot bot :chat-id chat-id :thread-id thread-id))))

(provide 'telega-bot)
;;; telega-bot.el ends here
