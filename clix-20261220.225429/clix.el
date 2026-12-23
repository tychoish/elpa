;;; clix.el --- Command-line interface extensions for Emacs -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: convenience, tools, processes
;; URL: https://github.com/tychoish/clix

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Register options and subcommands handled by `command-line-functions'.
;; Emacs handles --help before loading the init file; use --clix-help or help
;; for clix's help during normal startup.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;; `argi' is dynamically bound by `command-line-functions'.
(with-no-warnings (defvar argi))
(defvar command-line-args-left)
(defvar clix--entries nil "Registered entries for `clix-help'.")
(defvar clix--autoload-handlers nil
  "Alist of (NAME FLAG CONSUME FN) for autoloaded CLI flags.")

(defun clix--flag-match-p (flag consume)
  "Return non-nil when `argi' matches FLAG.
When CONSUME is non-nil and FLAG starts with \"--\", also match \"FLAG=VALUE\"."
  (or (equal argi flag)
      (and consume
           (string-prefix-p "--" flag)
           (string-prefix-p (concat flag "=") argi))))

;;;###autoload
(defun clix-dispatch ()
  "Dispatch `argi' to a matching autoloaded `clix' flag handler."
  (when-let* ((entry (seq-find (lambda (it)
                                 (clix--flag-match-p (nth 1 it) (nth 2 it)))
                               clix--autoload-handlers)))
    (funcall (nth 3 entry))))

;;;###autoload
(defun clix-register-autoload (name flag doc consume fn)
  "Register CLI entry NAME with FLAG, DOC, CONSUME, and handler FN.
When FN is still an autoload, defer loading its defining library via
`clix-dispatch' until FLAG is actually passed on the command line."
  (setq clix--entries (assq-delete-all name clix--entries))
  (push (list name flag doc consume) clix--entries)
  (setq clix--autoload-handlers (assq-delete-all name clix--autoload-handlers))
  (when (autoloadp (symbol-function fn))
    (push (list name flag consume fn) clix--autoload-handlers)
    (add-to-list 'command-line-functions #'clix-dispatch)))

;;;###autoload
(cl-defmacro register-clix-flag (name &key flag doc var (consume t) handler action hook final)
  "Register command-line entry NAME.
FLAG defaults to --NAME; a FLAG without a leading dash is a subcommand.
DOC describes the entry.  With CONSUME (default t), store its value in
VAR, or in `clix-arg-NAME' when VAR is omitted.  Options accept both
--FLAG VALUE and --FLAG=VALUE.  HANDLER runs during parsing.  ACTION
runs immediately, or on HOOK if specified.  FINAL is evaluated after
ACTION and, if non-nil, exits Emacs with status zero.  An error in
ACTION prevents the exit."
  (let* ((name-str (symbol-name name))
         (fn-name (intern (format "cli/%s" name-str)))
         (run-fn-name (intern (format "cli/%s-run" name-str)))
         (seen-sym (intern (format "clix--%s-seen" name-str)))
         (flag-str (or flag (format "--%s" name-str)))
         (var-sym (cond ((and var (not (eq var t))) var)
                        (consume (intern (format "clix-arg-%s" name-str)))))
         (hook-sym (if (and (consp hook) (eq (car hook) 'quote))
                       (cadr hook)
                     hook)))
    `(progn
       ,@(when (and hook-sym (or action final)) `((defvar ,seen-sym nil)))
       ,@(when var-sym `((defvar ,var-sym nil ,doc)))
       (defun ,fn-name ()
         ,doc
         (when (clix--flag-match-p ,flag-str ,consume)
           ,@(when consume
               `((setq ,var-sym
                       (if (equal argi ,flag-str)
                           (or (pop command-line-args-left)
                               (user-error "%s requires a value" ,flag-str))
                         (substring argi (1+ (length ,flag-str)))))))
           ,@(when (and hook-sym (or action final)) `((setq ,seen-sym t)))
           ,@(when handler (list handler))
           ,@(when (and action (null hook-sym)) (list action))
           ,@(when (and final (null hook-sym)) `((when ,final (kill-emacs 0))))
           t))
       (clix-register-autoload ',name ,flag-str ,doc ,consume #',fn-name)
       :autoload-end
       ,@(when (and (or action final) hook-sym)
           `((defun ,run-fn-name ()
               (when ,seen-sym
                 (setq ,seen-sym nil)
                 ,@(when action (list action))
                 ,@(when final `((when ,final (kill-emacs 0))))))
             (add-hook ',hook-sym #',run-fn-name)))
       (add-to-list 'command-line-functions #',fn-name))))

(function-put 'register-clix-flag 'autoload-macro 'expand)

;;;###autoload
(defalias 'clix-register-flag #'register-clix-flag)

;;;###autoload
(defun clix-help ()
  "Print registered clix options and subcommands."
  (princ "Clix options and subcommands:\n")
  (seq-do (lambda (entry)
            (princ (format "  %s%s\n      %s\n" (nth 1 entry)
                           (if (nth 3 entry) " VALUE" "")
                           (or (nth 2 entry) ""))))
          (reverse clix--entries)))

(register-clix-flag help
  :flag "--clix-help" :doc "Show clix help." :consume nil
  :action (clix-help) :final t)

(register-clix-flag help-command
  :flag "help" :doc "Show clix help." :consume nil
  :action (clix-help) :final t)

(provide 'clix)
;;; clix.el ends here
