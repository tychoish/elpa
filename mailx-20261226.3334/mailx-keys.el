;;; mailx-keys.el --- Keymaps and minor modes holding mailx bindings -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: mail, convenience
;; URL: https://github.com/tychoish/mailx

;; This file is not part of GNU Emacs.

;;; Commentary:
;; mailx owns its bindings.  This file defines `mailx-command-map'
;; (bound beneath the C-c m prefix), and two buffer-local minor modes
;; that carry the compose and headers bindings inside mu4e and message
;; buffers.  It must not require mailx.el: mailx.el requires this file,
;; and commands are referenced as autoloaded symbols.

;;; Code:

(autoload 'mu4e "mu4e" nil t)
(autoload 'mu4e-search-maildir "mu4e" nil t)
(autoload 'mu4e-search-bookmark "mu4e" nil t)
(autoload 'mu4e-compose-new "mu4e" nil t)
(autoload 'mu4e-headers-mark-for-unread "mu4e-headers" nil t)
(autoload 'mu4e-mark-resolve-deferred-marks "mu4e-mark" nil t)
(autoload 'mu4e-compose-context-switch "mu4e-compose" nil t)

(autoload 'mailx-select-account "mailx" nil t)
(autoload 'mailx-jump-to-tier "mailx-views" nil t)
(autoload 'mailx-bulk-stage-current-view "mailx-bulk" nil t)
(autoload 'mailx-headers-menu "mailx" nil t)
(autoload 'mailx-rules-list "mailx-rules-view" nil t)
(autoload 'mailx-discover-rules "mailx-discover" nil t)
(autoload 'mailx-generate-refile-rule "mailx" nil t)
(autoload 'mu4e-update-mail-and-index "mu4e" nil t)
(autoload 'mailx-compose-reply "mailx" nil t)
(autoload 'mailx-capture-task "mailx-org" nil t)

(defun mailx--mail-command-p (command _buffer)
  "Return non-nil when COMMAND has a mu4e or mailx prefix."
  (or (string-prefix-p "mu4e-" (symbol-name command))
      (string-prefix-p "mailx-" (symbol-name command))))

;;;###autoload
(defun mailx-execute-extended-command (prefixarg)
  "Execute a mu4e or mailx command, passing PREFIXARG to it.
Use the standard extended-command reader, restricted to mail commands.
Load mu4e's command definitions without starting its server."
  (interactive "P")
  (require 'mu4e)
  (let ((read-extended-command-predicate #'mailx--mail-command-p))
    (with-suppressed-warnings ((interactive-only execute-extended-command))
      (execute-extended-command prefixarg))))

(defvar-keymap mailx-command-map
  :doc "Prefix keymap bound beneath the C-c m prefix.

Holds the mailx triage commands and the raw mu4e entry points, so
mailx owns the whole mail prefix."
  "x" #'mailx-execute-extended-command
  "a" #'mailx-select-account
  "v" #'mailx-jump-to-tier
  "s" #'mailx-bulk-stage-current-view
  "r" #'mailx-generate-refile-rule
  "h" #'mailx-headers-menu
  "l" #'mailx-rules-list
  "i" #'mailx-discover-rules
  "u" #'mu4e-update-mail-and-index
  "m" #'mu4e
  "d" #'mu4e-search-maildir
  "b" #'mu4e-search-bookmark
  "c" #'mu4e-compose-new)

(defvar-keymap mailx-compose-mode-map
  :doc "Bindings active in message and mu4e compose buffers."
  "M-q" #'ignore
  "<remap> <mu4e-context-switch>" #'mu4e-compose-context-switch)

;;;###autoload
(define-minor-mode mailx-compose-mode
  "Mailx compose bindings in message and mu4e compose buffers."
  :init-value nil
  :lighter nil
  :group 'mailx)

(defvar-keymap mailx-headers-mode-map
  :doc "Bindings active in mu4e headers buffers."
  "C-r" #'mailx-compose-reply
  "C-c b" #'mailx-bulk-stage-current-view
  "c" #'mailx-capture-task
  "o" #'mu4e-headers-mark-for-unread
  "u" #'mu4e-headers-mark-for-unread
  ";" #'mu4e-mark-resolve-deferred-marks)

;;;###autoload
(define-minor-mode mailx-headers-mode
  "Mailx bindings in mu4e headers buffers."
  :init-value nil
  :lighter nil
  :group 'mailx)

(defun mailx-keys--enable ()
  "Install hooks enabling mailx minor modes in mail buffers."
  (add-hook 'mu4e-headers-mode-hook #'mailx-headers-mode)
  (add-hook 'mu4e-compose-mode-hook #'mailx-compose-mode)
  (add-hook 'message-mode-hook #'mailx-compose-mode))

(defun mailx-keys--disable ()
  "Remove the mailx minor-mode hooks and disable the modes live."
  (dolist (hook '(mu4e-headers-mode-hook mu4e-compose-mode-hook message-mode-hook))
    (remove-hook hook #'mailx-headers-mode)
    (remove-hook hook #'mailx-compose-mode))
  (dolist (mode '(mailx-headers-mode mailx-compose-mode))
    (seq-do (lambda (buffer)
              (with-current-buffer buffer
                (when (and (boundp mode) (symbol-value mode))
                  (funcall mode -1))))
            (buffer-list))))

(provide 'mailx-keys)
;;; mailx-keys.el ends here
