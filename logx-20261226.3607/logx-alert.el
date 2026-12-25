;;; logx-alert.el --- Alert.el integration sink for logx -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, convenience, logging
;; URL: https://github.com/tychoish/logx

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Provides optional `alert.el' frontend integration for `logx'.
;; Emits alert notifications directly into the `logx' structured logging pipeline.

;;; Code:

(require 'logx)

(defvar alert-styles)
(declare-function alert-define-style "alert" (name &rest args))

(defun logx-alert--format-message (info)
  "Format alert INFO plist into a single display message string."
  (let ((title (plist-get info :title))
        (msg (plist-get info :message)))
    (cond
     ((and title msg) (format "[%s] %s" title msg))
     (title (format "[%s]" title))
     (msg (format "%s" msg))
     (t "Alert notification"))))

;;;###autoload
(defun logx-alert-sink (info)
  "Route `alert' notification INFO plist into `logx' structured logging."
  (let* ((sev (or (plist-get info :severity) 'normal))
         (level (pcase sev
                  ('emergency 'fatal)
                  ('urgent    'alert)
                  ('high      'critical)
                  ('moderate  'warn)
                  ('low       'debug)
                  (_          'info)))
         (cat (or (plist-get info :category) 'alert)))
    (logx--emit-event level
                      (intern (format "%s" cat))
                      (logx-alert--format-message info)
                      nil
                      info)))

;;;###autoload
(defun logx-alert-echo-sink (info)
  "Display `alert' notification INFO plist in the echo area only.
Does not append to `*Messages*' unless `logx-echo-log-to-messages' is
non-nil."
  (logx--echo-display (logx-alert--format-message info)))

;;;###autoload
(defun logx-alert-echo-remove (_info)
  "Clear the echo area without writing to `*Messages*'."
  (let ((message-log-max nil))
    (message nil)))

;;;###autoload
(defun logx-alert-register ()
  "Register `logx' style with `alert' if loaded."
  (when (fboundp 'alert-define-style)
    (alert-define-style 'logx
                        :title "Logx Structured Logger"
                        :notifier #'logx-alert-sink)))

;;;###autoload
(defun logx-alert-deregister ()
  "Deregister `logx' style from `alert'."
  (when (boundp 'alert-styles)
    (setq alert-styles (assoc-delete-all 'logx alert-styles))))

;;;###autoload
(defun logx-alert-echo-register ()
  "Register `echo-area-only' style with `alert' if loaded."
  (when (fboundp 'alert-define-style)
    (alert-define-style 'echo-area-only
                        :title "Echo Area Only (no *Messages*)"
                        :notifier #'logx-alert-echo-sink
                        :remover #'logx-alert-echo-remove)))

;;;###autoload
(defun logx-alert-echo-deregister ()
  "Deregister `echo-area-only' style from `alert'."
  (when (boundp 'alert-styles)
    (setq alert-styles (assoc-delete-all 'echo-area-only alert-styles))))

(defun logx-alert--after-load (&rest _)
  "Register `logx' style once `alert' is loaded."
  (when (featurep 'alert)
    (logx-alert-register)
    (remove-hook 'after-load-functions #'logx-alert--after-load)))

(defun logx-alert-echo--after-load (&rest _)
  "Register `echo-area-only' style once `alert' is loaded."
  (when (featurep 'alert)
    (logx-alert-echo-register)
    (remove-hook 'after-load-functions #'logx-alert-echo--after-load)))

;;;###autoload
(define-minor-mode logx-alert-mode
  "Global minor mode to integrate `logx' structured logging with `alert'."
  :global t
  :group 'logx
  (if logx-alert-mode
      (if (featurep 'alert)
          (logx-alert-register)
        (add-hook 'after-load-functions #'logx-alert--after-load))
    (remove-hook 'after-load-functions #'logx-alert--after-load)
    (logx-alert-deregister)))

;;;###autoload
(define-minor-mode logx-alert-echo-mode
  "Global minor mode registering the `echo-area-only' style with `alert'."
  :global t
  :group 'logx
  (if logx-alert-echo-mode
      (if (featurep 'alert)
          (logx-alert-echo-register)
        (add-hook 'after-load-functions #'logx-alert-echo--after-load))
    (remove-hook 'after-load-functions #'logx-alert-echo--after-load)
    (logx-alert-echo-deregister)))

(provide 'logx-alert)
;;; logx-alert.el ends here
