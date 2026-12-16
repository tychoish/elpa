;;; eglox-global.el --- Lightweight Eglox global mode -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, tools, lsp, eglot
;; URL: https://github.com/tychoish/eglox

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Lightweight global bindings, `auto-mode-alist' entries, and lazy setup
;; triggers for `eglox-global-mode', deferring heavy `eglox' initialization
;; until a programming/YAML buffer opens or an Eglox/Eglot command runs.

;;; Code:

(require 'seq)
(require 'map)

(declare-function eglox--enable-global "eglox")
(declare-function eglox--disable-global "eglox")
(declare-function eglox--yaml-setup "eglox")
(declare-function eglox-ensure "eglox")
(declare-function eglox-describe-symbol-dwim "eglox")
(declare-function eglox-code-action-inline "eglox")
(declare-function eglox-organize-imports-for-hook "eglox")
(declare-function eglox-update-workspace "eglox")
(declare-function execute-extended-eglot-command "eglox")
(declare-function execute-extended-xref-command "eglox")
(declare-function execute-extended-slime-command "eglox")
(declare-function consult-eglot-symbols "consult-eglot")
(declare-function projectile-save-project-buffers-picker "projectile")
(declare-function eglot "eglot")
(declare-function eglot-ensure "eglot")
(declare-function eglot-reconnect "eglot")
(declare-function eglot-shutdown "eglot")
(declare-function eglot-list-connections "eglot")
(declare-function eglot-forget-pending-continuations "eglot")
(declare-function eglot-code-actions "eglot")
(declare-function eglot-format-buffer "eglot")
(declare-function eglot-code-action-quickfix "eglot")
(declare-function eglot-rename "eglot")
(declare-function eglot-code-action-rewrite "eglot")
(declare-function eglot-test-at-point "eglot-test-at-point")
(declare-function dape "dape")
(declare-function dape-breakpoint-toggle "dape")
(declare-function dape-breakpoint-remove-all "dape")
(declare-function dape-continue "dape")
(declare-function dape-next "dape")
(declare-function dape-step-in "dape")
(declare-function dape-step-out "dape")
(declare-function dape-pause "dape")
(declare-function dape-restart "dape")
(declare-function dape-quit "dape")
(declare-function dape-repl "dape")
(declare-function dape-evaluate-expression "dape")
(declare-function dape-watch-dwim "dape")
(declare-function dape-info "dape")
(declare-function dape-memory "dape")

(autoload 'eglox-describe-symbol-dwim "eglox" nil t)
(autoload 'eglox-code-action-inline "eglox" nil t)
(autoload 'eglox-organize-imports-for-hook "eglox" nil t)
(autoload 'eglox-update-workspace "eglox" nil t)
(autoload 'execute-extended-eglot-command "eglox" nil t)
(autoload 'execute-extended-xref-command "eglox" nil t)
(autoload 'execute-extended-slime-command "eglox" nil t)
(autoload 'eglox-warm-project "eglox" nil t)
(autoload 'eglox-mode "eglox" nil t)

(defvar eglox--global-active)
(defvar eglox-global--initialized nil
  "Non-nil once `eglox' core has been initialized by `eglox-global-mode'.")
(defvar eglox-global-mode)
(defvar treesit-auto-langs)

(defcustom eglox-prefer-legacy-yaml-mode t
  "When non-nil, prefer `yaml-mode' over `yaml-ts-mode'.
When `eglox-global-mode' is enabled, remap `yaml-ts-mode' to `yaml-mode'
in `major-mode-remap-alist' and remove `yaml' from `treesit-auto-langs'."
  :type 'boolean
  :group 'eglot)

(defvar eglox-global--added-yaml-remap nil
  "Non-nil when `eglox-global-mode' added `yaml-ts-mode' remap.")

(defvar eglox-global--removed-treesit-yaml nil
  "Non-nil when `eglox-global-mode' removed `yaml' from `treesit-auto-langs'.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Keymaps

(defvar-keymap eglox-ide-map
  :name "ide"
  :doc "IDE/language navigation commands, attached to `eglox-command-map' at \"x\"."
  "m" #'imenu
  "c" #'xref-find-references
  "d" #'xref-find-definitions
  "p" #'xref-go-back
  "n" #'xref-go-forward
  "o" #'xref-find-definitions-other-window
  "x" #'execute-extended-xref-command
  "s" #'execute-extended-slime-command)

(defvaralias 'eglox-server-map 'eglox-global-map)
(defvar-keymap eglox-global-map
  :name "eglot-server"
  :doc "Eglot global server management commands."
  "s" #'eglot
  "r" #'eglot-reconnect
  "k" #'eglot-shutdown
  "l" #'eglot-list-connections
  "c" #'execute-extended-eglot-command
  "g" #'eglot-forget-pending-continuations)

(defvar-keymap eglox-dape-map
  :name "dape"
  :doc "Dape debugging commands attached to `eglox-command-map' at \"d\"."
  "d" #'dape
  "b" #'dape-breakpoint-toggle
  "B" #'dape-breakpoint-remove-all
  "c" #'dape-continue
  "n" #'dape-next
  "s" #'dape-step-in
  "o" #'dape-step-out
  "p" #'dape-pause
  "r" #'dape-restart
  "q" #'dape-quit
  "R" #'dape-repl
  "e" #'dape-evaluate-expression
  "w" #'dape-watch-dwim
  "i" #'dape-info
  "m" #'dape-memory)

(defvar-keymap eglox-command-map
  :name "eglot"
  :doc "Eglot buffer and server commands prefix map."
  "a" #'eglot-code-actions
  "d" (cons "dape" eglox-dape-map)
  "e" #'execute-extended-eglot-command
  "f" #'eglot-format-buffer
  "i" #'eglox-code-action-inline
  "o" #'eglox-organize-imports-for-hook
  "q" #'eglot-code-action-quickfix
  "r" #'eglot-rename
  "s" #'consult-eglot-symbols
  "t" #'eglot-test-at-point
  "u" #'eglox-update-workspace
  "w" #'eglot-code-action-rewrite
  "x" (cons "ide" eglox-ide-map)
  "l" eglox-global-map)

(defvaralias 'eglox-minor-mode-map 'eglox-mode-map)
(defvar-keymap eglox-mode-map
  :doc "Keymap active when `eglox-mode' is enabled."
  "C-c l" (cons "eglot" eglox-command-map))

(defvar-keymap eglox-global-mode-map
  :doc "Keymap active when `eglox-global-mode' is enabled.

Holds the global eglot-ecosystem bindings: `eglox-describe-symbol-dwim'
and `consult-eglot-symbols' (a no-op key press unless consult-eglot is
installed), plus eglox's project buffer saver."
  "C-c l" (cons "eglot" eglox-command-map)
  "C-c h s" #'eglox-describe-symbol-dwim
  "C-c h a" 'consult-eglot-symbols
  "C-x C-b s" 'projectile-save-project-buffers-picker)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Mode alist

(defcustom eglox-auto-mode-alist
  '(("\\(?:^\\|/\\)[Mm]akefile\\'" . makefile-mode)
    ("\\.mk\\'" . makefile-mode)
    ("PKGBUILD\\'" . pkgbuild-mode)
    ("\\.proto\\'" . protobuf-mode)
    ("\\.ninja\\'" . ninja-mode)
    ("\\.tf\\'" . terraform-mode)
    ("\\.tfvars\\'" . terraform-mode)
    ("\\.tfvars\\.example\\'" . terraform-mode)
    ("\\.sh\\'" . bash-ts-mode)
    ("\\.bash\\'" . bash-ts-mode)
    ("\\.bashrc\\'" . bash-ts-mode)
    ("Dockerfile" . dockerfile-ts-mode)
    ("\\.ya?ml\\'" . yaml-mode)
    ("\\.go\\'" . go-ts-mode)
    ("/go\\.work\\'" . go-mod-ts-mode)
    ("/go\\.mod\\'" . go-mod-ts-mode)
    ("\\.rs\\'" . rustic-mode)
    ("/Cargo\\.lock\\'" . toml-ts-mode)
    ("\\.py\\'" . python-ts-mode)
    ("\\.html\\'" . web-mode)
    ("\\.htm\\'" . web-mode)
    ("\\.as[cp]x\\'" . web-mode)
    ("\\.djhtml\\'" . web-mode)
    ("\\.erb\\'" . web-mode)
    ("\\.jsp\\'" . web-mode)
    ("\\.mustache\\'" . web-mode)
    ("\\.phtml\\'" . web-mode)
    ("\\.tpl\\.php\\'" . web-mode)
    ("\\.ts\\'" . typescript-ts-mode)
    ("\\.js\\'" . js-ts-mode)
    ("\\.tsx\\'" . tsx-ts-mode)
    ("\\.css\\'" . css-ts-mode)
    ("\\.json\\'" . json-ts-mode)
    ("\\.toml\\'" . toml-ts-mode)
    ("CMakeLists.txt" . cmake-ts-mode)
    ("\\.lisp\\'" . lisp-mode)
    ("\\.h\\'" . c-or-c++-mode)
    ("\\.c\\'" . c-ts-mode)
    ("\\.cpp\\'" . c++-ts-mode)
    ("\\.cc\\'" . c++-ts-mode)
    ("\\.hh\\'" . c++-ts-mode)
    ("\\.cxx\\'" . c++-ts-mode)
    ("\\.java\\'" . java-ts-mode))
  "Alist of `(REGEXP . MODE)' associations merged into `auto-mode-alist'."
  :type '(alist :key-type regexp :value-type symbol)
  :group 'eglot)

;;;###autoload
(defun eglox-modes-merge-alist (current new-entries)
  "Merge NEW-ENTRIES into CURRENT alist, overriding existing keys."
  (let ((seen (make-hash-table :test #'equal)))
    (seq-filter (lambda (entry)
                  (unless (map-elt seen (car entry))
                    (setf (map-elt seen (car entry)) t)))
                (append new-entries current))))

;;;###autoload
(defun eglox-modes-initialize ()
  "Merge `eglox-auto-mode-alist' into `auto-mode-alist'."
  (let ((entries (if eglox-prefer-legacy-yaml-mode
                     eglox-auto-mode-alist
                   (seq-remove (lambda (entry)
                                 (eq (cdr entry) 'yaml-mode))
                               eglox-auto-mode-alist))))
    (setq auto-mode-alist
          (eglox-modes-merge-alist auto-mode-alist entries))))

(defun eglox-global--configure-treesit-auto (&optional _file)
  "Remove `yaml' from `treesit-auto-langs' when preferring legacy YAML."
  (when (and eglox-global-mode
             eglox-prefer-legacy-yaml-mode
             (boundp 'treesit-auto-langs))
    (when (memq 'yaml treesit-auto-langs)
      (setq eglox-global--removed-treesit-yaml t)
      (setq treesit-auto-langs
            (delq 'yaml (copy-sequence treesit-auto-langs))))
    (remove-hook 'after-load-functions #'eglox-global--configure-treesit-auto)))

(defun eglox-global--apply-yaml-preference ()
  "Apply `eglox-prefer-legacy-yaml-mode' remapping and `treesit-auto' config."
  (when eglox-prefer-legacy-yaml-mode
    (unless (assq 'yaml-ts-mode major-mode-remap-alist)
      (push '(yaml-ts-mode . yaml-mode) major-mode-remap-alist)
      (setq eglox-global--added-yaml-remap t))
    (if (boundp 'treesit-auto-langs)
        (eglox-global--configure-treesit-auto)
      (add-hook 'after-load-functions #'eglox-global--configure-treesit-auto))))

(defun eglox-global--restore-yaml-preference ()
  "Restore YAML remapping and `treesit-auto-langs' modified by `eglox'."
  (remove-hook 'after-load-functions #'eglox-global--configure-treesit-auto)
  (when eglox-global--added-yaml-remap
    (setq major-mode-remap-alist
          (delete '(yaml-ts-mode . yaml-mode) major-mode-remap-alist))
    (setq eglox-global--added-yaml-remap nil))
  (when eglox-global--removed-treesit-yaml
    (when (and (boundp 'treesit-auto-langs)
               (not (memq 'yaml treesit-auto-langs)))
      (setq treesit-auto-langs (cons 'yaml treesit-auto-langs)))
    (setq eglox-global--removed-treesit-yaml nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Deferred initialization

(defconst eglox-global--trigger-commands
  '(eglox-describe-symbol-dwim
    consult-eglot-symbols
    projectile-save-project-buffers-picker
    eglot
    eglot-ensure
    eglox-warm-project
    eglox-mode)
  "Commands that trigger loading full `eglox' on first invocation.")

(defun eglox-global--remove-triggers ()
  "Remove all lazy `eglox' initialization hooks and advice."
  (remove-hook 'prog-mode-hook #'eglox-global--mode-setup)
  (remove-hook 'yaml-mode-hook #'eglox-global--mode-setup)
  (remove-hook 'after-load-functions #'eglox-global--after-eglot-load)
  (dolist (cmd eglox-global--trigger-commands)
    (advice-remove cmd #'eglox-global--ensure-setup)))

(defun eglox-global--ensure-setup (&rest _)
  "Initialize full `eglox' setup when a code buffer or command triggers it."
  (eglox-global--remove-triggers)
  (unless eglox-global--initialized
    (require 'eglox)
    (setq eglox-global--initialized t)
    (when (and eglox-global-mode (not eglox--global-active))
      (setq eglox--global-active t)
      (condition-case err
          (eglox--enable-global)
        (error
         (eglox-global-mode -1)
         (signal (car err) (cdr err)))))))

(defun eglox-global--mode-setup ()
  "Initialize `eglox' on the first programming or YAML buffer."
  (eglox-global--ensure-setup)
  (when (derived-mode-p 'yaml-mode)
    (eglox--yaml-setup)
    (eglox-ensure)))

(defun eglox-global--after-eglot-load (&rest _)
  "Initialize `eglox' once `eglot' has loaded."
  (when (featurep 'eglot)
    (eglox-global--ensure-setup)))

;;;###autoload
(define-minor-mode eglox-global-mode
  "Global minor mode bundling Eglot enhancements and stability protections."
  :global t
  :keymap eglox-global-mode-map
  :group 'eglot
  (cond
   (eglox-global-mode
    (eglox-modes-initialize)
    (eglox-global--apply-yaml-preference)
    (if (featurep 'eglox)
        (eglox-global--ensure-setup)
      (add-hook 'prog-mode-hook #'eglox-global--mode-setup)
      (add-hook 'yaml-mode-hook #'eglox-global--mode-setup)
      (add-hook 'after-load-functions #'eglox-global--after-eglot-load)
      (dolist (cmd eglox-global--trigger-commands)
        (advice-add cmd :before #'eglox-global--ensure-setup))))
   (t
    (eglox-global--remove-triggers)
    (eglox-global--restore-yaml-preference)
    (setq eglox-global--initialized nil)
    (when (and (featurep 'eglox) eglox--global-active)
      (eglox--disable-global)
      (setq eglox--global-active nil)))))

(provide 'eglox-global)
;;; eglox-global.el ends here
