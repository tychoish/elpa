;;; stax-global.el --- Global minor mode and wiring for stax -*- lexical-binding: t; -*-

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

;; Lightweight global wiring, keymaps, managed settings, hooks, and
;; optional ecosystem integrations (`cmdr' and `mcpkit') for `stax'.
;; Enabling `stax-global-mode' installs `stax-global-mode-map' under
;; `C-c x' without forcing eager loads unless configured, and activates
;; `stax-mode' cleanly once `stax' initializes.  Loading this library
;; alone performs no global side effects.

;;; Code:

(require 'map)
(require 'seq)
(require 'subr-x)

(autoload 'stax-add-current "stax" nil t)
(autoload 'stax-pick "stax" nil t)
(autoload 'stax-pick-anywhere "stax" nil t)
(autoload 'stax-dashboard "stax" nil t)
(autoload 'stax-select-stack "stax" nil t)
(autoload 'stax-create-stack "stax" nil t)
(autoload 'stax-annotate "stax" nil t)
(autoload 'stax-remove "stax" nil t)
(autoload 'stax-configure-reminder "stax" nil t)
(autoload 'stax-snooze "stax" nil t)
(autoload 'stax-enqueue-entry-asq "stax" nil t)
(autoload 'stax-run-entry-workflow "stax" nil t)
(autoload 'stax-export "stax" nil t)
(autoload 'stax-export-capture "stax-export" nil t)
(autoload 'stax-export-hitl-plan "stax-export" nil t)
(autoload 'stax-dispatch "stax-ui" nil t)
(autoload 'stax-mode "stax" nil t)
(autoload 'stax-mcp-register "stax-mcp" nil t)

(declare-function stax-mode "stax" (&optional arg))
(declare-function stax-mcp-register "stax-mcp" ())
(declare-function cmdr-register-command "cmdr" (&rest args))
(declare-function cmdr-cycle-register "cmdr-cycle" (&rest args))

(defvar stax-mode)

(defcustom stax-global-eager-activate nil
  "When non-nil, `stax-global-mode' loads `stax' and enables `stax-mode' at once.
When nil, `stax' initialization stays deferred until the first stax
command runs or the `stax' feature loads."
  :type 'boolean
  :group 'stax)

(defcustom stax-global-integrate-cmdr t
  "When non-nil, register stax commands and cycle group when `cmdr' is loaded."
  :type 'boolean
  :group 'stax)

(defcustom stax-global-register-mcp t
  "When non-nil, register the `stax' MCPkit service when `mcpkit' is loaded."
  :type 'boolean
  :group 'stax)

(defcustom stax-global-managed-settings nil
  "Alist of `(SYMBOL . VALUE)' defaults installed by `stax-global-mode'.
Previous default values are recorded and restored when `stax-global-mode'
is disabled."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'stax)

;;;###autoload
(defvar-keymap stax-command-map
  :name "stax"
  :doc "Prefix keymap for stax commands."
  "a" #'stax-add-current
  "p" #'stax-pick
  "f" #'stax-pick-anywhere
  "d" #'stax-dashboard
  "c" #'stax-create-stack
  "s" #'stax-select-stack
  "n" #'stax-annotate
  "r" #'stax-remove
  "e" #'stax-export-capture
  "h" #'stax-export-hitl-plan
  "m" #'stax-mode
  "?" #'stax-dispatch)

;;;###autoload
(defvar-keymap stax-global-mode-map
  :doc "Keymap active when `stax-global-mode' is enabled."
  "C-c x" (cons "stax" stax-command-map))

(defconst stax-global--trigger-commands
  '(stax-add-current
    stax-pick
    stax-pick-anywhere
    stax-dashboard
    stax-select-stack
    stax-create-stack
    stax-annotate
    stax-remove
    stax-configure-reminder
    stax-snooze
    stax-enqueue-entry-asq
    stax-run-entry-workflow
    stax-export
    stax-export-capture
    stax-export-hitl-plan
    stax-dispatch)
  "Interactive commands that trigger full `stax' setup when invoked.")

(defvar stax-global--initialized nil
  "Non-nil once `stax-global-mode' has activated core `stax'.")

(defvar stax-global--saved-settings nil
  "Alist of `(SYMBOL BOUNDP . VALUE)' saved before applying settings.")

(defvar stax-global--cmdr-registered nil
  "Non-nil once `cmdr' commands have been registered for `stax'.")

(defvar stax-global--cmdr-cycle-registered nil
  "Non-nil once the `cmdr-cycle' group has been registered for `stax'.")

(defvar stax-global--mcp-registered nil
  "Non-nil once `stax-mcp-register' has run for the current session.")

(defun stax-global--apply-settings ()
  "Save current defaults and apply `stax-global-managed-settings'."
  (unless stax-global--saved-settings
    (seq-do (lambda (pair)
              (let ((sym (car pair)))
                (push (cons sym (if (default-boundp sym)
                                    (cons t (default-value sym))
                                  (cons nil nil)))
                      stax-global--saved-settings)
                (set-default sym (cdr pair))))
            stax-global-managed-settings)))

(defun stax-global--restore-settings ()
  "Restore defaults recorded before `stax-global-mode' applied settings."
  (seq-do (lambda (entry)
            (let ((sym (car entry))
                  (bound (cadr entry))
                  (val (cddr entry)))
              (cond
               (bound
                (set-default sym val))
               ((custom-variable-p sym)
                (custom-reevaluate-setting sym))
               (t
                (makunbound sym)))))
          stax-global--saved-settings)
  (setq stax-global--saved-settings nil))

(defun stax-global--sync-cmdr ()
  "Register `stax' commands and cycle group with `cmdr' when available."
  (when stax-global-integrate-cmdr
    (when (and (not stax-global--cmdr-registered)
               (featurep 'cmdr)
               (fboundp 'cmdr-register-command))
      (setq stax-global--cmdr-registered t)
      (cmdr-register-command :category 'stax
                             :command 'stax-add-current
                             :description "park current buffer"
                             :transient-key "xa")
      (cmdr-register-command :category 'stax
                             :command 'stax-pick
                             :description "pick from current stack"
                             :transient-key "xp")
      (cmdr-register-command :category 'stax
                             :command 'stax-pick-anywhere
                             :description "pick across all stacks"
                             :transient-key "xf")
      (cmdr-register-command :category 'stax
                             :command 'stax-dashboard
                             :description "stax dashboard"
                             :transient-key "xd")
      (cmdr-register-command :category 'stax
                             :command 'stax-dispatch
                             :description "stax dispatch menu"
                             :transient-key "xx"))
    (when (and (not stax-global--cmdr-cycle-registered)
               (featurep 'cmdr-cycle)
               (fboundp 'cmdr-cycle-register))
      (setq stax-global--cmdr-cycle-registered t)
      (cmdr-cycle-register :name 'stax
                           :label "stax"
                           :modes '(stax-dashboard-mode)))))

(defun stax-global--sync-mcp ()
  "Register the `stax' MCPkit service when `mcpkit' is loaded."
  (when (and stax-global-register-mcp
             (not stax-global--mcp-registered)
             (featurep 'mcpkit))
    (setq stax-global--mcp-registered t)
    (stax-mcp-register)))

(defun stax-global--sync-integrations ()
  "Synchronize optional `cmdr' and `mcpkit' integrations when available."
  (stax-global--sync-cmdr)
  (stax-global--sync-mcp))

(defun stax-global--remove-command-triggers ()
  "Remove advice triggers installed on `stax' commands."
  (seq-do (lambda (cmd)
            (advice-remove cmd #'stax-global--ensure-setup))
          stax-global--trigger-commands))

(defun stax-global--ensure-setup (&rest _)
  "Load `stax' and enable `stax-mode' on first command or trigger."
  (stax-global--remove-command-triggers)
  (unless stax-global--initialized
    (require 'stax)
    (setq stax-global--initialized t)
    (when (and (bound-and-true-p stax-global-mode)
               (not (bound-and-true-p stax-mode)))
      (condition-case err
          (stax-mode 1)
        (error
         (stax-global-mode -1)
         (signal (car err) (cdr err)))))
    (stax-global--sync-integrations)))

(defun stax-global--on-after-load (_file)
  "React to feature loads while `stax-global-mode' is active."
  (when (bound-and-true-p stax-global-mode)
    (when (and (not stax-global--initialized) (featurep 'stax))
      (stax-global--ensure-setup))
    (stax-global--sync-integrations)))

;;;###autoload
(define-minor-mode stax-global-mode
  "Global minor mode managing `stax' keybindings, lifecycle, and wiring."
  :global t
  :keymap stax-global-mode-map
  :group 'stax
  (cond
   (stax-global-mode
    (stax-global--apply-settings)
    (add-hook 'after-load-functions #'stax-global--on-after-load)
    (if (or stax-global-eager-activate (featurep 'stax))
        (stax-global--ensure-setup)
      (seq-do (lambda (cmd)
                (advice-add cmd :before #'stax-global--ensure-setup))
              stax-global--trigger-commands)
      (stax-global--sync-integrations)))
   (t
    (remove-hook 'after-load-functions #'stax-global--on-after-load)
    (stax-global--remove-command-triggers)
    (when (and stax-global--initialized (bound-and-true-p stax-mode))
      (stax-mode -1))
    (setq stax-global--initialized nil)
    (setq stax-global--cmdr-registered nil)
    (setq stax-global--cmdr-cycle-registered nil)
    (setq stax-global--mcp-registered nil)
    (stax-global--restore-settings))))

(provide 'stax-global)
;;; stax-global.el ends here
