;;; telega-bot-context.el --- Context, callback tokens, and headless guard -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: comm, tools, telegram
;; URL: https://github.com/tychoish/telega-bot

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Shared infrastructure for Emacs and agent-shell route handlers in
;; `telega-bot':
;;   - TTL-scoped per-(user-id . chat-id) context store with buffer and
;;     directory liveness pruning.
;;   - Bounded, owner-scoped, <= 64-byte callback token registry.
;;   - Headless execution guard (`telega-bot-with-headless-guard') that
;;     forbids blocking minibuffer prompts and modal dialogs.
;;   - Reusable paginated inline-keyboard builder.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'map)
(require 'telega-bot)

(defvar magit-save-repository-buffers)
(defvar compilation-ask-about-save)
(defvar elpaish-async-local-fallback)

;;; Customization

(defcustom telega-bot-context-ttl 3600
  "Time-to-live in seconds for per-chat `telega-bot-context' entries."
  :type 'integer
  :group 'telega-bot)

(defcustom telega-bot-callback-token-max 1024
  "Maximum number of entries retained in `telega-bot--callback-tokens'."
  :type 'integer
  :group 'telega-bot)

(defcustom telega-bot-callback-token-ttl 900
  "Default time-to-live in seconds for callback tokens."
  :type 'integer
  :group 'telega-bot)

;;; Context Store

(cl-defstruct (telega-bot-context
               (:constructor telega-bot-context--make))
  "Active working context for a Telegram (user-id . chat-id) session."
  (user-id nil :documentation "Telegram user ID.")
  (chat-id nil :documentation "Telegram chat ID.")
  (thread-id nil :documentation "Optional Telegram forum thread ID.")
  (repo nil :type (or null string)
        :documentation "Canonical repository directory path.")
  (project nil :type (or null string)
           :documentation "Canonical project root directory path.")
  (buffer nil :type (or null string)
          :documentation "Active Emacs buffer name.")
  (shell nil :type (or null string)
         :documentation "Active agent-shell buffer name.")
  (updated-at 0.0 :type float
              :documentation "Last update timestamp via `float-time'."))

(defvar telega-bot--contexts (make-hash-table :test #'equal)
  "Hash table mapping (user-id . chat-id) to `telega-bot-context'.")

(defun telega-bot-context--prune (ctx)
  "Clear dead buffer or directory slots in CTX and return CTX."
  (when (and (telega-bot-context-repo ctx)
             (not (file-directory-p (telega-bot-context-repo ctx))))
    (setf (telega-bot-context-repo ctx) nil))
  (when (and (telega-bot-context-project ctx)
             (not (file-directory-p (telega-bot-context-project ctx))))
    (setf (telega-bot-context-project ctx) nil))
  (when (and (telega-bot-context-buffer ctx)
             (not (buffer-live-p (get-buffer (telega-bot-context-buffer ctx)))))
    (setf (telega-bot-context-buffer ctx) nil))
  (when (and (telega-bot-context-shell ctx)
             (not (buffer-live-p (get-buffer (telega-bot-context-shell ctx)))))
    (setf (telega-bot-context-shell ctx) nil))
  ctx)

(defun telega-bot-context-get (user-id chat-id)
  "Return live `telega-bot-context' for USER-ID and CHAT-ID, or nil.
Evicts expired entries exceeding `telega-bot-context-ttl' and prunes
missing directories or killed buffers."
  (let* ((key (cons user-id chat-id))
         (ctx (map-elt telega-bot--contexts key)))
    (when ctx
      (if (> (- (float-time) (telega-bot-context-updated-at ctx))
             telega-bot-context-ttl)
          (progn
            (map-delete telega-bot--contexts key)
            nil)
        (telega-bot-context--prune ctx)))))

(defun telega-bot-context--normalize-dir (dir)
  "Canonicalize directory string DIR or return nil."
  (when (and (stringp dir) (not (string-empty-p dir)))
    (expand-file-name dir)))

(defun telega-bot-context--normalize-buf (buf)
  "Normalize buffer or name BUF into a buffer name string or nil."
  (cond
   ((bufferp buf) (buffer-name buf))
   ((and (stringp buf) (not (string-empty-p buf))) buf)
   (t nil)))

(cl-defun telega-bot-context-set (user-id chat-id &rest args
                                          &key thread-id repo project buffer shell)
  "Update and return `telega-bot-context' for USER-ID and CHAT-ID.
Keyword arguments THREAD-ID, REPO, PROJECT, BUFFER, and SHELL update
only the keys explicitly supplied in ARGS."
  (ignore thread-id repo project buffer shell)
  (let* ((key (cons user-id chat-id))
         (ctx (or (telega-bot-context-get user-id chat-id)
                  (telega-bot-context--make :user-id user-id :chat-id chat-id))))
    (when (plist-member args :thread-id)
      (setf (telega-bot-context-thread-id ctx) (plist-get args :thread-id)))
    (when (plist-member args :repo)
      (setf (telega-bot-context-repo ctx)
            (telega-bot-context--normalize-dir (plist-get args :repo))))
    (when (plist-member args :project)
      (setf (telega-bot-context-project ctx)
            (telega-bot-context--normalize-dir (plist-get args :project))))
    (when (plist-member args :buffer)
      (setf (telega-bot-context-buffer ctx)
            (telega-bot-context--normalize-buf (plist-get args :buffer))))
    (when (plist-member args :shell)
      (setf (telega-bot-context-shell ctx)
            (telega-bot-context--normalize-buf (plist-get args :shell))))
    (setf (telega-bot-context-updated-at ctx) (float-time))
    (setf (map-elt telega-bot--contexts key) ctx)
    (telega-bot-context--prune ctx)))

(defun telega-bot-context-clear (user-id chat-id)
  "Remove stored context for USER-ID and CHAT-ID."
  (map-delete telega-bot--contexts (cons user-id chat-id)))

;;; 64-Byte Callback Token Registry

(defvar telega-bot--callback-tokens (make-hash-table :test #'equal)
  "Hash table mapping compact callback token strings to token metadata.")

(defvar telega-bot--callback-seq 0
  "Monotonic sequence counter for compact callback token generation.")

(defun telega-bot--int-to-base36 (n)
  "Format non-negative integer N in compact lowercase base36."
  (if (zerop n)
      "0"
    (let ((digits "0123456789abcdefghijklmnopqrstuvwxyz")
          (val n)
          chars)
      (while (> val 0)
        (push (aref digits (% val 36)) chars)
        (setq val (/ val 36)))
      (apply #'string chars))))

(defun telega-bot-callback-sweep ()
  "Evict expired or excess entries from `telega-bot--callback-tokens'."
  (let ((now (float-time))
        expired
        live)
    (map-do (lambda (tok entry)
              (if (> now (plist-get entry :expires-at))
                  (push tok expired)
                (push (cons tok (or (plist-get entry :created-at) 0.0)) live)))
            telega-bot--callback-tokens)
    (dolist (tok expired)
      (map-delete telega-bot--callback-tokens tok))
    (when (> (length live) telega-bot-callback-token-max)
      (let* ((sorted (sort live (lambda (a b) (< (cdr a) (cdr b)))))
             (excess (- (length sorted) telega-bot-callback-token-max)))
        (dotimes (i excess)
          (map-delete telega-bot--callback-tokens (car (nth i sorted))))))))

(cl-defun telega-bot-callback-register (bot ns payload &key user-id chat-id ttl single-use fn)
  "Mint a compact <= 64-byte callback token under namespace NS on BOT.
PAYLOAD is arbitrary Elisp data associated with the button.  USER-ID and
CHAT-ID bind ownership when non-nil.  TTL overrides
`telega-bot-callback-token-ttl'.  When SINGLE-USE is non-nil, the token
is deleted atomically on first resolution.  Optional FN runs when
dispatched."
  (cl-incf telega-bot--callback-seq)
  (let* ((now (float-time))
         (id (telega-bot--int-to-base36
              (+ (* telega-bot--callback-seq 1296) (random 1296))))
         (token (format "%s:%s" ns id)))
    (when (> (string-bytes token) 64)
      (error "Generated callback token exceeds 64 bytes: %s" token))
    (setf (map-elt telega-bot--callback-tokens token)
          (list :bot bot
                :ns ns
                :payload payload
                :user-id user-id
                :chat-id chat-id
                :created-at now
                :expires-at (+ now (or ttl telega-bot-callback-token-ttl))
                :single-use single-use
                :fn fn))
    (telega-bot-callback-sweep)
    token))

(cl-defun telega-bot-callback-resolve (token &key user-id chat-id)
  "Resolve callback TOKEN for USER-ID and CHAT-ID.
Returns `(:ok ENTRY)' on success, `(:error expired)' when missing or
past TTL, or `(:error unauthorized)' on owner mismatch."
  (let ((entry (map-elt telega-bot--callback-tokens token)))
    (cond
     ((null entry)
      '(:error expired))
     ((> (float-time) (plist-get entry :expires-at))
      (map-delete telega-bot--callback-tokens token)
      '(:error expired))
     ((or (and (plist-get entry :user-id)
               (not (equal (plist-get entry :user-id) user-id)))
          (and (plist-get entry :chat-id)
               (not (equal (plist-get entry :chat-id) chat-id))))
      '(:error unauthorized))
     (t
      (when (plist-get entry :single-use)
        (map-delete telega-bot--callback-tokens token))
      (list :ok entry)))))

;;; Headless Guard Macro

(defun telega-bot-context--report-error (bot chat-id thread-id kind err)
  "Log KIND error ERR for BOT and send concise feedback to CHAT-ID."
  (let ((msg (format "%s: %s" kind (error-message-string err))))
    (when bot
      (telega-bot--log bot "%s (chat %s): %S" kind chat-id err))
    (when (and bot chat-id)
      (telega-bot-send-response msg :bot bot :chat-id chat-id :thread-id thread-id))))

(defun telega-bot-context--call-with-headless-guard (bot chat-id thread-id fn)
  "Invoke FN without blocking on minibuffer prompts or dialogs.
BOT, CHAT-ID, and THREAD-ID receive concise error messages if FN
signals an interaction error or another error."
  (let ((inhibit-interaction t)
        (use-dialog-box nil)
        (use-short-answers t)
        (enable-recursive-minibuffers nil)
        (magit-save-repository-buffers nil)
        (compilation-ask-about-save nil)
        (elpaish-async-local-fallback 'never))
    (condition-case err
        (save-window-excursion
          (funcall fn))
      (inhibit-interaction
       (telega-bot-context--report-error
        bot chat-id thread-id "Blocked interactive prompt" err)
       nil)
      (error
       (telega-bot-context--report-error
        bot chat-id thread-id
        (if (string-match-p "User interaction while inhibited"
                            (error-message-string err))
            "Blocked interactive prompt"
          "Command failed")
        err)
       nil))))

(defmacro telega-bot-with-headless-guard (bot chat-id thread-id &rest body)
  "Execute BODY without blocking on minibuffer prompts or dialogs.
BOT, CHAT-ID, and THREAD-ID receive concise error messages if BODY
signals `inhibit-interaction' or another error."
  (declare (indent 3) (debug t))
  `(telega-bot-context--call-with-headless-guard
    ,bot ,chat-id ,thread-id (lambda () ,@body)))

(defun telega-bot-callback-install-prefix (bot prefix &optional handler-fn)
  "Register a token-resolving callback handler on BOT for PREFIX.
Resolves tokens via `telega-bot-callback-resolve', enforces owner and
expiration checks, and runs the token `:fn' or HANDLER-FN inside
`telega-bot-with-headless-guard'."
  (telega-bot--register-handler
   (intern (format "cb-%s" prefix))
   bot
   :operation :callback
   :pattern prefix
   :fn (lambda (&rest args)
         (let* ((resolved-bot (or (map-elt args :bot) bot))
                (data (map-elt args :data))
                (chat-id (map-elt args :chat-id))
                (user-id (map-elt args :user-id))
                (thread-id (or (map-elt args :thread-id)
                               (when-let* ((ctx (telega-bot-context-get user-id chat-id)))
                                 (telega-bot-context-thread-id ctx))))
                (res (telega-bot-callback-resolve data :user-id user-id :chat-id chat-id)))
           (pcase res
             ('(:error expired)
              (telega-bot-send-response
               "This button has expired. Please run the command again to refresh."
               :bot resolved-bot :chat-id chat-id :thread-id thread-id))
             ('(:error unauthorized)
              (when resolved-bot
                (telega-bot--log resolved-bot
                                 "Rejected callback %s for user %s in chat %s"
                                 data user-id chat-id))
              (telega-bot-send-response
               "That button belongs to another user or chat."
               :bot resolved-bot :chat-id chat-id :thread-id thread-id))
             (`(:ok ,entry)
              (let ((fn (or (plist-get entry :fn) handler-fn)))
                (when fn
                  (telega-bot-with-headless-guard resolved-bot chat-id thread-id
                    (apply fn
                           :payload (plist-get entry :payload)
                           :entry entry
                           :thread-id thread-id
                           args))))))))))

;;; Paginated Keyboard Helper

(defun telega-bot--validate-button-rows (rows)
  "Verify every button callback in ROWS fits within 64 UTF-8 bytes."
  (dolist (row rows)
    (dolist (btn row)
      (when (> (string-bytes (cdr btn)) 64)
        (error "Callback data exceeds 64 UTF-8 bytes: %s" (cdr btn)))))
  rows)

(cl-defun telega-bot-paginate-keyboard (items &key (page 0) (page-size 8) (columns 1)
                                              item-fn page-cb-fn extra-rows)
  "Build paginated inline keyboard rows over ITEMS.
PAGE is the 0-based page index and PAGE-SIZE defaults to 8.  COLUMNS
sets buttons per row (default 1).  ITEM-FN maps each item to
\(LABEL . CALLBACK-DATA).  PAGE-CB-FN maps a target page number to
callback data.  EXTRA-ROWS appends footer button rows."
  (let* ((total (length items))
         (size (max 1 page-size))
         (total-pages (max 1 (ceiling (/ (float total) size))))
         (cur-page (max 0 (min page (1- total-pages))))
         (start (* cur-page size))
         (slice (seq-take (seq-drop items start) size))
         (buttons (mapcar item-fn slice))
         (cols (max 1 columns))
         rows)
    (while buttons
      (push (seq-take buttons cols) rows)
      (setq buttons (seq-drop buttons cols)))
    (setq rows (nreverse rows))
    (when (and (> total-pages 1) page-cb-fn)
      (let (nav)
        (when (> cur-page 0)
          (push (cons "« Prev" (funcall page-cb-fn (1- cur-page))) nav))
        (push (cons (format "%d/%d" (1+ cur-page) total-pages)
                    (funcall page-cb-fn cur-page))
              nav)
        (when (< (1+ cur-page) total-pages)
          (push (cons "Next »" (funcall page-cb-fn (1+ cur-page))) nav))
        (setq rows (append rows (list (nreverse nav))))))
    (when extra-rows
      (setq rows (append rows extra-rows)))
    (telega-bot--validate-button-rows rows)))

(provide 'telega-bot-context)
;; Local Variables:
;; package-lint-main-file: "telega-bot.el"
;; End:
;;; telega-bot-context.el ends here
