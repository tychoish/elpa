;;; telega-bot-alert.el --- Alert.el backend that delivers via telega-bot -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (alert "1.2"))
;; Keywords: comm, tools, telegram, alert
;; URL: https://github.com/tychoish/telega-bot

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Registers a `telega-bot' output target for `alert.el': an alert style
;; that delivers notifications as Telegram messages through one or more
;; configured (bot, chat-id) targets.  Multiple targets can be registered
;; at once, each combining a bot instance/name with the user or chat id
;; that should receive the alert.
;;
;; Usage:
;;
;;   (require 'telega-bot-alert)
;;
;;   (telega-bot-alert-register-target
;;    :name "personal"
;;    :bot 'my-bot
;;    :chat-id 12345678)
;;
;;   (telega-bot-alert-install-rule :category 'builder)
;;
;;   ;; Send directly to every registered target:
;;   (alert "Build finished" :style 'telega-bot :title "CI")

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'alert)
(require 'telega-bot)

(defcustom telega-bot-alert-min-severity 'normal
  "Minimum `alert' severity delivered by the `telega-bot' style.
Alerts below this severity threshold are silently ignored."
  :type '(choice (const trivial)
                 (const low)
                 (const normal)
                 (const moderate)
                 (const high)
                 (const urgent))
  :group 'telega-bot)

(cl-defstruct (telega-bot-alert-target
               (:constructor telega-bot-alert--make-target))
  "A single telega-bot delivery target for alert.el notifications."
  (name nil :type string :documentation "Unique name identifying this target.")
  (bot nil :documentation "Bot name/symbol/instance registered via `telega-bot'.")
  (chat-id nil :documentation "Telegram chat id notifications are delivered to.")
  (thread-id nil :documentation "Optional forum thread id."))

(defvar telega-bot-alert-targets nil
  "Alist of registered `telega-bot-alert-target' instances, keyed by name.")

(defvar telega-bot-alert-default-targets nil
  "List of target names used when an alert does not request specific targets.
When nil, alerts without an explicit `:targets' selection are delivered to
every target in `telega-bot-alert-targets'.")

(defvar telega-bot-alert--in-progress nil
  "Non-nil while `telega-bot-alert--notify' is delivering, avoiding recursion.")

;;;###autoload
(cl-defun telega-bot-alert-register-target (&key name bot chat-id thread-id)
  "Register a telega-bot alert target NAME for BOT, CHAT-ID, and THREAD-ID."
  (unless (and name bot chat-id)
    (error "telega-bot-alert-register-target requires :name, :bot and :chat-id"))
  (let ((target (telega-bot-alert--make-target
                 :name name :bot bot :chat-id chat-id :thread-id thread-id)))
    (setf (map-elt telega-bot-alert-targets name) target)
    target))

(defun telega-bot-alert-unregister-target (name)
  "Remove the telega-bot alert target NAME."
  (setq telega-bot-alert-targets (map-delete telega-bot-alert-targets name)))

(defun telega-bot-alert-get-target (name)
  "Return the registered telega-bot alert target NAME, or nil."
  (map-elt telega-bot-alert-targets name))

(defun telega-bot-alert--target-names (info)
  "Resolve the target names an alert described by INFO should be sent to."
  (or (map-elt (map-elt info :data) :targets)
      telega-bot-alert-default-targets
      (map-keys telega-bot-alert-targets)))

(defun telega-bot-alert--severity-rank (severity)
  "Return numeric rank for alert SEVERITY symbol."
  (pcase severity
    ('trivial 0)
    ('low 1)
    ('normal 2)
    ('moderate 3)
    ('high 4)
    ('urgent 5)
    (_ 2)))

(defun telega-bot-alert--severity-allowed-p (severity)
  "Return non-nil if SEVERITY meets `telega-bot-alert-min-severity'."
  (>= (telega-bot-alert--severity-rank (or severity 'normal))
      (telega-bot-alert--severity-rank telega-bot-alert-min-severity)))

(defun telega-bot-alert--severity-badge (severity)
  "Return human-readable prefix badge for SEVERITY."
  (pcase severity
    ('urgent "[URGENT] ")
    ('high "[HIGH] ")
    ('moderate "[MOD] ")
    ('low "[LOW] ")
    (_ "")))

(defun telega-bot-alert--format-message (info)
  "Format plain-text Telegram message for alert INFO.
Avoids raw Markdown asterisks so buffer names like `*compilation*' do not
break formatting."
  (let* ((title (map-elt info :title))
         (category (map-elt info :category))
         (severity (map-elt info :severity))
         (badge (telega-bot-alert--severity-badge severity))
         (message (or (map-elt info :message) ""))
         (cat-tag (if category (format " (%s)" category) ""))
         (header (cond
                  (title (format "%s%s%s" badge title cat-tag))
                  ((not (string-empty-p badge))
                   (string-trim-right (format "%s%s" badge cat-tag)))
                  (category (format "[%s]" category))
                  (t nil))))
    (if header
        (format "%s\n%s" header message)
      message)))

(defun telega-bot-alert--target-ready-p (target)
  "Return resolved active bot for TARGET, or nil when inactive/unavailable."
  (let* ((bot-ref (telega-bot-alert-target-bot target))
         (bot (telega-bot-get bot-ref)))
    (cond
     ((null bot)
      (message "telega-bot-alert: bot %S is not registered; skipping target %s"
               bot-ref (telega-bot-alert-target-name target))
      nil)
     ((not (telega-bot-active bot))
      (telega-bot--log bot "telega-bot-alert: bot %s inactive; skipping target %s"
                       (telega-bot-name bot)
                       (telega-bot-alert-target-name target))
      nil)
     (t bot))))

(defun telega-bot-alert--notify (info)
  "Deliver alert.el notification INFO to all resolved telega-bot targets."
  (let ((severity (or (map-elt info :severity) 'normal))
        (targets (telega-bot-alert--target-names info)))
    (when (and (not telega-bot-alert--in-progress)
               (telega-bot-alert--severity-allowed-p severity))
      (if (null targets)
          (message "telega-bot-alert: no targets configured; skipping alert")
        (let ((telega-bot-alert--in-progress t)
              (text (telega-bot-alert--format-message info))
              (silent (and (memq severity '(low trivial)) t)))
          (seq-do
           (lambda (name)
             (when-let* ((target (telega-bot-alert-get-target name))
                         (bot (telega-bot-alert--target-ready-p target)))
               (telega-bot-send-long-response
                text
                :bot bot
                :chat-id (telega-bot-alert-target-chat-id target)
                :thread-id (telega-bot-alert-target-thread-id target)
                :disable-notification silent)))
           targets))))))

(alert-define-style 'telega-bot :title "Deliver via telega-bot"
                    :notifier #'telega-bot-alert--notify)

;;;###autoload
(cl-defun telega-bot-alert-install-rule (&key severity status mode category title
                                                message predicate targets
                                                (continue t) append)
  "Install an `alert-add-rule' delivering matching alerts via `telega-bot'.
SEVERITY, STATUS, MODE, CATEGORY, TITLE, MESSAGE, and PREDICATE filter
alerts.  TARGETS restricts delivery to named targets.  CONTINUE defaults
to t so local desktop styles continue running; APPEND appends the rule."
  (let ((style (if targets
                   (let ((sym (intern (format "telega-bot:%s"
                                              (mapconcat #'identity targets ",")))))
                     (alert-define-style
                      sym
                      :title (format "Deliver via telega-bot (%s)"
                                     (mapconcat #'identity targets ", "))
                      :notifier (lambda (info)
                                  (let ((telega-bot-alert-default-targets targets))
                                    (telega-bot-alert--notify info))))
                     sym)
                 'telega-bot)))
    (apply #'alert-add-rule
           :style style
           :continue continue
           :append append
           (append
            (when severity (list :severity severity))
            (when status (list :status status))
            (when mode (list :mode mode))
            (when category (list :category category))
            (when title (list :title title))
            (when message (list :message message))
            (when predicate (list :predicate predicate))))))

;;;###autoload
(cl-defun telega-bot-alert (message &key title severity category targets)
  "Send MESSAGE as a telega-bot alert, optionally restricted to TARGETS.
TITLE, SEVERITY, and CATEGORY pass through to `alert'."
  (alert message
         :title title
         :severity (or severity 'normal)
         :category category
         :style 'telega-bot
         :data (when targets (list :targets targets))))

(provide 'telega-bot-alert)
;; Local Variables:
;; package-lint-main-file: "telega-bot.el"
;; End:
;;; telega-bot-alert.el ends here
