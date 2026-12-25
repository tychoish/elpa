;;; mailx-rules-view.el --- Browse saved rules in evaluation order -*- lexical-binding: t; -*-

;;; Commentary:
;; Show saved conditions and outcomes without editing or applying mail rules.

;;; Code:

(require 'mailx-rules)
(require 'tabulated-list)
(require 'seq)
(require 'pp)

(declare-function mailx-current-maildir "mailx" ())

(defvar-local mailx-rules-view--root nil
  "Mail root shown in this rules buffer.")

(defun mailx-rules-view--entries (rules)
  "Return table rows for RULES, preserving first-match evaluation order."
  (let ((order 0))
    (seq-map
     (lambda (rule)
       (setq order (1+ order))
       (list (mailx-rule-id rule)
             (vector (number-to-string order)
                     (symbol-name (mailx-rule-id rule))
                     (prin1-to-string (mailx-rule-match rule))
                     (if (mailx-rule-tier rule)
                         (symbol-name (mailx-rule-tier rule))
                       "")
                     (or (mailx-rule-folder rule) "")
                     (mapconcat #'identity (mailx-rule-tags rule) ", ")
                     (format "%s" (mailx-rule-source rule)))))
     rules)))

(defun mailx-rules-view--refresh (&rest _)
  "Reload the rules table from its saved rules file."
  (setq tabulated-list-entries
        (mailx-rules-view--entries (mailx-rules-load mailx-rules-view--root t)))
  (tabulated-list-print t)
  (setq mode-line-process
        (format " [%d saved rules; first match wins]" (length tabulated-list-entries))))

(defun mailx-rules-view-show-rule ()
  "Show the complete saved condition and outcome of the rule at point."
  (interactive)
  (let* ((id (or (tabulated-list-get-id) (user-error "No rule on this line")))
         (rule (or (seq-find (lambda (rule) (eq id (mailx-rule-id rule)))
                             (mailx-rules-load mailx-rules-view--root t))
                   (user-error "Rule no longer exists; press g to refresh"))))
    (with-help-window "*mailx rule details*"
      (princ (format "Saved rule %s\n\n" id))
      (princ "Rules are evaluated in file order; the first match wins.\n\n")
      (princ (pp-to-string (mailx--rule-plist rule))))))

(defun mailx-rules-view-edit ()
  "Open this buffer's rules file for explicit editing."
  (interactive)
  (mailx-rules-find-file mailx-rules-view--root))

(defvar-keymap mailx-rules-view-mode-map
  :parent tabulated-list-mode-map
  "RET" #'mailx-rules-view-show-rule
  "e" #'mailx-rules-view-edit)

(define-derived-mode mailx-rules-view-mode tabulated-list-mode "Mailx-Rules"
  "Browse saved mail rules; display order is evaluation order."
  (setq tabulated-list-format
        [("Order" 6 nil) ("Rule" 30 nil) ("Condition" 55 nil)
         ("Tier" 9 nil) ("Folder" 20 nil) ("Tags" 20 nil) ("Source" 10 nil)])
  (setq tabulated-list-sort-key nil)
  (setq-local revert-buffer-function #'mailx-rules-view--refresh)
  (tabulated-list-init-header))

;;;###autoload
(defun mailx-rules-list (&optional root)
  "Render saved rules for ROOT, defaulting to the active mail root.
Show actual match conditions and outcomes in first-match evaluation order.
Use RET for full details, e to edit the rules file, and g to reload it."
  (interactive)
  (let* ((root (expand-file-name (or root (mailx-current-maildir))))
         (buffer (get-buffer-create (format "*mailx rules: %s*" (abbreviate-file-name root)))))
    (with-current-buffer buffer
      (mailx-rules-view-mode)
      (setq mailx-rules-view--root root)
      (mailx-rules-view--refresh))
    (display-buffer buffer)
    buffer))

(provide 'mailx-rules-view)
;;; mailx-rules-view.el ends here
