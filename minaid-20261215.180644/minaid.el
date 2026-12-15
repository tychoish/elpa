;;; minaid.el --- Unified minad completion and selection stack -*- lexical-binding: t; -*-

;; Author: Tycho Garen
;; URL: https://github.com/tychoish/minaid
;; Keywords: convenience, completion, matching, tools
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (vertico "1.0") (marginalia "1.0") (orderless "1.0") (corfu "1.0") (cape "1.0") (tempel "1.0") (consult "1.0") (embark "1.0"))

;;; Commentary:
;;
;; Consolidated configuration and unified lifecycle management for the "minad"
;; completion ecosystem:
;;   - Vertico: vertical minibuffer completion UI with multiform views
;;   - Marginalia: rich annotations for minibuffer completion candidates
;;   - Orderless: space-separated component completion style
;;   - Corfu: in-buffer popup completion overlay with history, quick jump, and indexing
;;   - Cape: completion-at-point function extensions and composition wrappers
;;   - Consult: practical search and navigation commands (lazily loaded)
;;   - Embark: contextual minibuffer and in-buffer actions (lazily loaded)
;;   - Grepx: preferred search engine for live and persistent grep/ripgrep operations
;;
;; Architectural principles:
;; 1. Unified lifecycle: `minaid-mode' coordinates activation, buffer hooks,
;;    and teardown across all component packages in a single switch.
;; 2. Eager Corfu, lazy Vertico/Marginalia/Multiform: Corfu activates early
;;    for in-buffer completion; Vertico activates on first minibuffer access,
;;    Vertico-Multiform on first Vertico use, and Marginalia on first Vertico
;;    or Corfu activation (each via one-shot self-removing triggers).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'map)
(require 'subr-x)

;; Forward declarations for functions and variables from lazily loaded packages
(declare-function corfu-mode "corfu")
(declare-function global-corfu-mode "corfu")
(declare-function corfu--in-region "corfu")
(declare-function corfu-complete "corfu")
(declare-function corfu-insert "corfu")
(declare-function corfu-insert-separator "corfu")
(declare-function vertico-mode "vertico")
(declare-function vertico--advice "vertico")
(declare-function vertico-multiform-mode "vertico-multiform")
(declare-function marginalia-mode "marginalia")
(declare-function grepx-live "grepx")
(declare-function grepx-live-pwd "grepx")
(declare-function grepx-project "grepx")
(declare-function grepx-directory "grepx")
(declare-function grepx-menu "grepx")
(defvar vertico-resize)
(defvar vertico-count)
(defvar vertico-cycle)
(defvar vertico-multiform-commands)
(defvar vertico-multiform-categories)
(defvar marginalia-command-categories)
(declare-function consult-find "consult")
(declare-function consult-info "consult")
(declare-function consult-man "consult")
(declare-function consult-eglot-symbols "consult-eglot")
(declare-function consult-complex-command "consult")
(declare-function consult-completion-in-region "consult")
(declare-function consult-line "consult")
(declare-function consult-line-multi "consult")
(declare-function consult-history "consult")
(declare-function consult-isearch-history "consult")
(declare-function consult-flyspell "consult-flyspell")
(declare-function consult-flycheck "consult-flycheck")
(declare-function nerd-icons-corfu-formatter "nerd-icons-corfu")
(declare-function anzu-mode "anzu")
(declare-function nerd-icons-xref-mode "nerd-icons-xref")
(defvar nerd-icons-completion-mode)
(defvar nerd-icons-completion-mode-hook)
(defvar nerd-icons-xref-mode)
(declare-function eglot-completion-at-point "eglot")
(declare-function mu4e--compose-complete-contact-field "mu4e-compose")
(defvar mu4e-compose-complete-addresses)
(declare-function which-key-show-keymap "which-key")
(declare-function which-key--popup-showing-p "which-key")
(declare-function corfu-history-mode "corfu-history")
(declare-function corfu-indexed-mode "corfu-indexed")
(declare-function corfu-popupinfo-mode "corfu-popupinfo")
(declare-function corfu-popupinfo-toggle "corfu-popupinfo")
(declare-function corfu-quick-jump "corfu-quick")
(declare-function corfu-quick-complete "corfu-quick")
(declare-function corfu-quick-insert "corfu-quick")
(declare-function cape-capf-inside-comment "cape")
(declare-function cape-capf-inside-string "cape")
(declare-function cape-capf-inside-code "cape")
(declare-function cape-capf-prefix-length "cape")
(declare-function cape-capf-super "cape")
(declare-function cape-capf-buster "cape")
(declare-function cape-dict "cape")
(declare-function cape-file "cape")
(declare-function cape-dabbrev "cape")
(declare-function cape-elisp-symbol "cape")
(declare-function cape-elisp-block "cape")
(declare-function cape-abbrev "cape")
(declare-function cape-line "cape")
(declare-function cape-history "cape")
(declare-function cape-tex "cape-char")
(declare-function cape-rfc1345 "cape-char")
(declare-function cape-sgml "cape-char")
(declare-function cape-emoji "cape-char")
(declare-function cape-keyword "cape-keyword")
(declare-function tempel-insert "tempel")
(declare-function tempel-complete "tempel")
(declare-function tempel-expand "tempel")
(declare-function tempel-next "tempel")
(declare-function tempel-previous "tempel")
(declare-function tempel-done "tempel")
(declare-function dabbrev-expand "dabbrev")
(declare-function dabbrev-completion "dabbrev")
(defvar cape-dict-file)
(defvar tempel-path)
(defvar orderless-matching-styles)
(defvar corfu-popupinfo-delay)
(defvar corfu-indexed-start)
(declare-function project-current "project")
(declare-function project-root "project")
(declare-function projectile-project-root "projectile")
(declare-function annotated-completing-read-directory "annotated-completing-read")
(declare-function flyspell-mode "flyspell")
(defvar flyspell-generic-check-word-predicate)
(defvar comint-last-prompt)

(defvar embark-prompter)
(defvar embark-quit-after-action)
(defvar consult-preview-key)
(defvar consult-narrow-key)
(defvar consult-async-split-style)
(defvar consult-async-min-input)
(defvar consult-async-input-debounce)
(defvar consult-async-input-throttle)
(defvar consult-async-refresh-delay)
(defvar consult-project-function)
(defvar register-preview-delay)
(defvar xref-show-xrefs-function)
(defvar xref-show-definitions-function)
(defvar completion-preview-sort-function)
(defvar corfu-auto-prefix)
(defvar corfu-auto-delay)
(defvar corfu-auto)
(defvar corfu-cycle)
(defvar corfu-quit-at-boundary)
(defvar corfu-quit-no-match)
(defvar corfu-preview-current)
(defvar corfu-preselect)
(defvar corfu-on-exact-match)
(defvar corfu-margin-formatters)
(defvar corfu-mode-hook)
(defvar corfu-map)
(defvar global-corfu-minibuffer)
(defvar global-corfu-mode)
(defvar eglot--managed-mode)

(defun minaid--install-nerd-icons-completion-advice (&rest _)
  "Install buffer liveness guard on `nerd-icons-completion-get-icon'."
  (when (featurep 'nerd-icons-completion)
    (cl-defmethod nerd-icons-completion-get-icon :around (candidate (_category (eql buffer)))
      "Skip icon lookup when CANDIDATE names a killed buffer."
      (if (buffer-live-p (get-buffer candidate))
          (cl-call-next-method)
        ""))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Customization

(defgroup minaid nil
  "Consolidated completion and selection suite."
  :group 'convenience
  :group 'completion
  :prefix "minaid-")

(defcustom minaid-corfu-text-auto-prefix 2
  "Number of characters before Corfu popup triggers in text modes."
  :type 'integer
  :group 'minaid)

(defcustom minaid-corfu-prog-auto-prefix 3
  "Number of characters before Corfu popup triggers in programming modes."
  :type 'integer
  :group 'minaid)

(defcustom minaid-corfu-auto-delay 0.15
  "Idle delay in seconds before Corfu popup appears."
  :type 'number
  :group 'minaid)

(defcustom minaid-defer-corfu t
  "When non-nil, defer loading and enabling Corfu until first buffer or command.
In frameless daemons, waits for a buffer mode change, `corfu-mode'
invocation, or first frame."
  :type 'boolean
  :group 'minaid)

;;;###autoload
(defcustom minaid-tempel-directory
  (expand-file-name "templates" user-emacs-directory)
  "Directory of Tempel templates.
Used for `tempel-path' while `minaid-mode' is enabled and by
`minaid-open-custom-template-file'."
  :type 'directory
  :group 'minaid)

(defcustom minaid-vertico-count 25
  "Maximum candidate count shown in Vertico minibuffer."
  :type 'integer
  :group 'minaid)

(defcustom minaid-enable-recursive-minibuffers t
  "Whether `minaid-mode' enables recursive minibuffers."
  :type 'boolean
  :group 'minaid)

(defcustom minaid-minibuffer-prompt-properties
  '(read-only t cursor-intangible t face minibuffer-prompt)
  "Minibuffer prompt properties applied while `minaid-mode' is active."
  :type '(repeat sexp)
  :group 'minaid)

(defcustom minaid-text-mode-ispell-word-completion nil
  "Value of `text-mode-ispell-word-completion' applied in `minaid-mode'."
  :type 'boolean
  :group 'minaid)

(defcustom minaid-completion-cycle-threshold 2
  "Number of candidates below which TAB cycles completion."
  :type '(choice (const :tag "Never cycle" nil)
                 (const :tag "Always cycle" t)
                 (integer :tag "Cycle if candidates <= N"))
  :group 'minaid)

(defcustom minaid-completion-ignore-case t
  "Whether minibuffer completion ignores case in `minaid-mode'."
  :type 'boolean
  :group 'minaid)

(defcustom minaid-read-buffer-completion-ignore-case t
  "Whether `read-buffer' completion ignores case in `minaid-mode'."
  :type 'boolean
  :group 'minaid)

(defcustom minaid-read-file-name-completion-ignore-case t
  "Whether `read-file-name' completion ignores case in `minaid-mode'."
  :type 'boolean
  :group 'minaid)

(defcustom minaid-read-extended-command-predicate
  #'command-completion-default-include-p
  "Predicate to filter commands in `execute-extended-command'."
  :type '(choice (const :tag "All commands" nil)
                 (function :tag "Predicate function"))
  :group 'minaid)

(defcustom minaid-reject-empty-kill-ring t
  "Whether `minaid-mode' filters empty strings out of `kill-ring'.
Uses `kill-transform-function' to reject empty additions."
  :type 'boolean
  :group 'minaid)

(defcustom minaid-dabbrev-ignored-buffer-regexps '("\\` ")
  "List of regexps matching names of buffers that Dabbrev should ignore."
  :type '(repeat regexp)
  :group 'minaid)

(defcustom minaid-dabbrev-ignored-buffer-modes
  '(authinfo-mode doc-view-mode pdf-view-mode tags-table-mode)
  "List of major modes that Dabbrev should ignore."
  :type '(repeat symbol)
  :group 'minaid)

;;;###autoload
(defcustom minaid-abbrev-directory
  (expand-file-name "abbrev" user-emacs-directory)
  "Directory of abbrev definition files loaded by `minaid-load-abbrev-files'."
  :type 'directory
  :group 'minaid)

(eval-and-compile
  (defun minaid--compile-key (key)
    "Parse KEY string at compile time into a key vector."
    (unless (and (stringp key) (key-valid-p key))
      (error "Invalid key sequence in minaid: %S" key))
    (key-parse key)))

(defmacro minaid--define-keys (map &rest pairs)
  "Bind alternating KEY DEF PAIRS in MAP, parsing KEY at compile time."
  (declare (indent 1))
  (let (forms)
    (while pairs
      (let ((key (pop pairs))
            (def (pop pairs)))
        (push `(define-key ,map ,(minaid--compile-key key) ,def) forms)))
    `(progn ,@(nreverse forms))))

(defvaralias 'minaid-map 'minaid-completion-map
  "Alias for `minaid-completion-map', container for completion-at-point shortcuts.")

(defvar-keymap minaid-completion-map
  :doc "Completion and template commands under C-c .")

(minaid--define-keys minaid-completion-map
  "TAB" #'completion-at-point
  "." #'completion-at-point
  "p" #'completion-at-point
  "/" #'dabbrev-expand
  "c" #'dabbrev-completion
  "i" #'tempel-insert
  "t" #'tempel-insert
  "s" #'tempel-complete
  "x" #'tempel-expand
  "]" #'tempel-next
  "[" #'tempel-previous
  "RET" #'tempel-done
  "v" #'minaid-open-custom-template-file
  "d" #'cape-dabbrev
  "h" #'cape-history
  "f" #'cape-file
  "n" #'cape-elisp-symbol
  "b" #'cape-elisp-block
  "a" #'cape-abbrev
  "l" #'cape-line
  "w" #'cape-dict
  "k" #'cape-keyword
  ":" #'cape-emoji
  "e" #'cape-emoji
  "m" #'cape-sgml
  "u" #'cape-rfc1345
  ";" #'minaid-corfu-at-point
  "\\" #'cape-tex)

(defvar-keymap minaid-consult-search-map
  :doc "Search and grep commands under C-c C-; s (preferring grepx)")

(minaid--define-keys minaid-consult-search-map
  "l" 'consult-line
  "m" 'consult-line-multi
  "k" 'consult-keep-lines
  "f" 'consult-focus-lines
  "r" #'grepx-live
  "g" #'grepx-project
  "d" #'grepx-directory
  "s" #'grepx-live-pwd
  "?" #'grepx-menu)

(defvar-keymap minaid-consult-map
  :doc "Consult and Grepx search commands under C-c C-;")

(minaid--define-keys minaid-consult-map
  "s" (cons "search" minaid-consult-search-map)
  "t" 'tempel-insert
  "h" 'consult-history
  "d" #'grepx-live-pwd
  "r" #'grepx-live
  "g" #'grepx-project
  "m" #'grepx-menu
  "k" 'consult-kmacro
  "f" #'consult-flyspell
  "c" #'consult-flycheck)

(defvaralias 'minaid-mode-map 'minaid-global-map
  "Alias for `minaid-global-map' matching conventional minor-mode keymap name.")

(defvar-keymap minaid-global-map
  :doc "Global keybindings managed by `minaid-mode'.")

(minaid--define-keys minaid-global-map
  "C-c ." (cons "completion" minaid-completion-map)
  "C-c C-;" (cons "consult" minaid-consult-map)
  "M-/" #'dabbrev-completion
  "C-M-/" #'dabbrev-expand
  "C-<tab>" #'completion-at-point
  "C-." 'embark-act
  "C-c H" 'embark-bindings
  "M-;" 'embark-dwim
  "<remap> <Info-search>" 'consult-info
  "C-x :" 'consult-complex-command
  "C-x b" 'consult-buffer
  "C-x 4 b" 'consult-buffer-other-window
  "C-x 5 b" 'consult-buffer-other-frame
  "C-x t b" 'consult-buffer-other-tab
  "C-x r b" 'consult-bookmark
  "C-x p b" 'consult-project-buffer
  "C-x C-r" 'consult-recent-file
  "C-c C-x r r" 'consult-register
  "M-'" 'consult-register-store
  "M-#" 'consult-register-load
  "C-M-#" 'consult-register
  "M-y" 'consult-yank-from-kill-ring
  "C-M-I" 'consult-imenu-multi
  "M-g e" 'consult-compile-error
  "M-g g" 'consult-goto-line
  "M-g M-g" 'consult-goto-line
  "M-g m" 'consult-mark
  "M-g k" 'consult-global-mark
  "M-g i" 'consult-imenu
  "M-g s" 'consult-line
  "M-g r" #'grepx-live
  "M-i" 'consult-imenu
  "M-s r" #'grepx-live
  "M-s g" #'grepx-project
  "M-s d" #'grepx-directory
  "M-s f" #'minaid-consult-find-at-point
  "M-s c" 'consult-locate
  "M-s e" 'consult-isearch-history
  "M-s l" 'consult-line
  "M-s L" 'consult-line-multi
  "M-s m" #'grepx-menu)

;; Isearch integration (built-in map)
(minaid--define-keys isearch-mode-map
  "M-e" #'consult-isearch-history
  "M-s e" #'consult-isearch-history
  "M-s l" #'consult-line
  "M-s L" #'consult-line-multi)

;; Minibuffer integration (built-in map), installed by `minaid-mode' only.
(defconst minaid-minibuffer-bindings
  '(("M-s" . consult-history)
    ("M-r" . consult-history)
    ("C-c a" . marginalia-cycle)
    ("C-g" . minibuffer-keyboard-quit)
    ("C-l" . backward-kill-word))
  "Alist of key and command installed in `minibuffer-local-map' by `minaid-mode'.")

(defvar minaid--saved-minibuffer-bindings nil
  "Alist of key to prior `minibuffer-local-map' definition (or `none').
Non-nil only while `minaid-mode' owns the minibuffer bindings.")

;; State tracking for clean mode reversals
(defvar minaid--saved-completion-styles nil
  "Saved `completion-styles' prior to enabling `minaid-mode'.")

(defvar minaid--saved-category-overrides nil
  "Saved `completion-category-overrides' prior to enabling `minaid-mode'.")

(defvar minaid--saved-xref-show-xrefs-function nil
  "Saved `xref-show-xrefs-function' prior to enabling `minaid-mode'.")

(defvar minaid--saved-xref-show-definitions-function nil
  "Saved `xref-show-definitions-function' prior to enabling `minaid-mode'.")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Cape Capf Infrastructure & Composition

(defun minaid-cape-capf-wrapper (wrapper inner)
  "Wrap INNER Capf using Cape WRAPPER function without defining synthetic symbols."
  (funcall wrapper inner))

(defvar minaid--dictionary-cache nil
  "Cached `(KEY . AVAILABLE-P)' pair for `minaid--dictionary-available-p'.")

(defun minaid--dictionary-available-p ()
  "Return non-nil when Cape's dictionary can be used."
  (let* ((bound (boundp 'cape-dict-file))
         (dict (if bound cape-dict-file "/usr/share/dict/words"))
         (key (cons bound dict)))
    (if (and minaid--dictionary-cache
             (equal key (car minaid--dictionary-cache)))
        (cdr minaid--dictionary-cache)
      (let ((avail (and dict
                        (or (functionp dict)
                            (and (stringp dict) (file-exists-p dict))
                            (and (listp dict) (seq-some #'file-exists-p dict))))))
        (setq minaid--dictionary-cache (cons key avail))
        avail))))

(defun minaid--word-capfs ()
  "Return available word completion backends wrapped for comments and strings."
  (when (minaid--dictionary-available-p)
    (list (cape-capf-inside-comment #'cape-dict)
          (cape-capf-inside-string #'cape-dict))))

(defun minaid-prog-mode-capf-setup ()
  "Configure buffer-local `completion-at-point-functions' for programming modes."
  (setq-local completion-at-point-functions
              (thread-last
                (list #'tempel-complete
                      #'cape-file
                      #'cape-rfc1345
                      #'cape-emoji
                      #'cape-dabbrev
                      (and (minaid--dictionary-available-p) #'cape-dict))
                (seq-filter #'identity))))

(defun minaid-text-mode-capf-setup ()
  "Configure buffer-local `completion-at-point-functions' for text modes."
  (setq-local completion-at-point-functions
              (thread-last
                (list #'tempel-complete
                      #'cape-rfc1345
                      #'cape-emoji
                      #'cape-file
                      #'cape-dabbrev
                      (and (minaid--dictionary-available-p) #'cape-dict))
                (seq-filter #'identity))))

(defun minaid-mu4e-capf-setup ()
  "Configure mail completion and optional mu4e address completion."
  (minaid-text-mode-capf-setup)
  (when mu4e-compose-complete-addresses
    (add-hook 'completion-at-point-functions
              (cape-capf-prefix-length #'mu4e--compose-complete-contact-field 4)
              -10 t)))

(defun minaid-elisp-capf-setup ()
  "Configure buffer-local `completion-at-point-functions' for Emacs Lisp mode."
  (setq-local completion-at-point-functions
              (thread-last
                (list #'cape-elisp-symbol
                      (cape-capf-inside-code #'cape-elisp-block)
                      #'tempel-complete
                      #'cape-dabbrev
                      (cape-capf-inside-code #'cape-keyword)
                      (minaid--word-capfs)
                      #'cape-emoji)
                (flatten-tree)
                (seq-filter #'identity)
                (seq-uniq))))

(defun minaid--tempel-legend-update ()
  "Display Tempel field bindings until the active template ends."
  (if (and (bound-and-true-p minaid-mode)
           (bound-and-true-p tempel--active)
           (bound-and-true-p which-key-mode)
           (fboundp 'which-key-show-keymap))
      (unless (and (fboundp 'which-key--popup-showing-p)
                   (which-key--popup-showing-p))
        (which-key-show-keymap 'tempel-map t))
    (remove-hook 'post-command-hook #'minaid--tempel-legend-update t)))

(defun minaid--tempel-legend-start (&rest _args)
  "Start showing the Tempel field legend after template insertion."
  (when (and (bound-and-true-p minaid-mode)
             (bound-and-true-p tempel--active)
             (bound-and-true-p which-key-mode)
             (fboundp 'which-key-show-keymap))
    (add-hook 'post-command-hook #'minaid--tempel-legend-update nil t)
    (minaid--tempel-legend-update)))

(defun minaid-eglot-capf-setup ()
  "Configure Capf for Eglot-managed buffers."
  (setq-local completion-category-defaults nil)
  (setq-local completion-at-point-functions
              (thread-last
                (list (cape-capf-super (cape-capf-buster #'eglot-completion-at-point)
                                       :with #'tempel-complete)
                      (minaid--word-capfs)
                      #'tempel-complete
                      #'cape-dabbrev
                      #'cape-emoji
                      #'cape-file)
                (flatten-tree)
                (seq-filter #'identity)
                (seq-uniq))))

;;;###autoload
(defun minaid-setup-capfs ()
  "Configure local `completion-at-point-functions' for the current buffer."
  (interactive)
  (cond
   ((derived-mode-p 'mu4e-compose-mode) (minaid-mu4e-capf-setup))
   ((derived-mode-p 'message-mode) (minaid-text-mode-capf-setup))
   ((derived-mode-p 'orgx-capture-shell-mode) (minaid-corfu-orgx-capture-shell-setup))
   ((derived-mode-p 'agent-shell-mode) (minaid-corfu-agent-shell-setup))
   ((bound-and-true-p eglot--managed-mode) (minaid-eglot-capf-setup))
   ((derived-mode-p 'emacs-lisp-mode) (minaid-elisp-capf-setup))
   ((derived-mode-p 'prog-mode) (minaid-prog-mode-capf-setup))
   ((derived-mode-p 'text-mode 'telega-chat-mode) (minaid-text-mode-capf-setup))
   ((not (buffer-file-name)) (user-error "Buffer '%s' is not visiting a file" (buffer-name)))
   (t (message "No Capf configuration for %s [%s]: %s"
               (buffer-name) major-mode completion-at-point-functions))))

;;;###autoload
(defun minaid-setup-all-capfs ()
  "Set local `completion-at-point-functions' for all open file-visiting buffers."
  (interactive)
  (thread-last (buffer-list)
               (seq-filter #'buffer-file-name)
               (seq-map (lambda (buf) (with-current-buffer buf (minaid-setup-capfs))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Corfu In-Buffer Completion

(defun minaid-corfu-text-mode-setup ()
  "Enable `corfu-mode' in text buffers with appropriate prefix length."
  (corfu-mode 1)
  (setq-local corfu-auto-prefix minaid-corfu-text-auto-prefix))

(defun minaid-corfu-prog-mode-setup ()
  "Enable `corfu-mode' in programming and shell buffers."
  (corfu-mode 1)
  (setq-local corfu-auto-prefix minaid-corfu-prog-auto-prefix))

(defun minaid--agent-shell-flyspell-verify ()
  "Verification predicate for `flyspell-mode' in `agent-shell-mode'.
Returns non-nil if the word at point should be spellchecked.
Ignores prompts, output before input start, slash commands, and `@' mentions."
  (save-excursion
    (let* ((proc (get-buffer-process (current-buffer)))
           (pmark (and proc (process-mark proc)))
           (input-start (cond
                         ((and (boundp 'comint-last-prompt) comint-last-prompt)
                          (marker-position (cdr comint-last-prompt)))
                         (pmark (marker-position pmark))
                         (t (point-min))))
           (word-beg (progn (backward-word 1) (point))))
      (and
       (>= word-beg input-start)
       (not (memq (char-before word-beg) '(?/ ?@)))
       (not (looking-at-p "[/@][a-zA-Z0-9_.-]+"))
       (save-excursion
         (skip-chars-backward "^ \t\n\r")
         (not (memq (char-after (point)) '(?@ ?/))))))))

(put 'agent-shell-mode 'flyspell-mode-predicate #'minaid--agent-shell-flyspell-verify)

(defun minaid-corfu-agent-shell-setup ()
  "Configure Corfu and text-mode features for `agent-shell-mode' buffers.
Ensures prompt typing is not hijacked by ambient auto-completion while
preserving explicit `@' file, `/' command, dabbrev, dictionary, tempel,
file, and TAB completion."
  (corfu-mode 1)
  (setq-local corfu-auto nil)
  (setq-local corfu-quit-no-match t)
  (setq-local corfu-quit-at-boundary t)
  (setq-local corfu-auto-prefix minaid-corfu-text-auto-prefix)
  (setq-local completion-at-point-functions
              (thread-last
                (append completion-at-point-functions
                        (list #'cape-dabbrev
                              (and (minaid--dictionary-available-p) #'cape-dict)
                              #'tempel-complete
                              #'cape-file))
                (remq t)
                (seq-filter #'identity)
                (seq-uniq)))
  (abbrev-mode 1)
  (when (fboundp 'flyspell-mode)
    (setq-local flyspell-generic-check-word-predicate
                #'minaid--agent-shell-flyspell-verify)
    (flyspell-mode 1))
  (visual-line-mode 1))

(defun minaid-corfu-orgx-capture-shell-setup ()
  "Configure Corfu, Capfs, and text-mode features for `orgx-capture-shell-mode'."
  (corfu-mode 1)
  (setq-local corfu-auto t)
  (setq-local corfu-auto-prefix 1)
  (setq-local completion-at-point-functions
              (thread-last
                (append completion-at-point-functions
                        (list #'cape-dabbrev
                              (and (minaid--dictionary-available-p) #'cape-dict)
                              #'tempel-complete
                              #'cape-file))
                (remq t)
                (seq-filter #'identity)
                (seq-uniq)))
  (abbrev-mode 1)
  (visual-line-mode 1))

;;;###autoload
(defun minaid-corfu-at-point ()
  "Run `completion-at-point' forcing Corfu in-region completion UI."
  (interactive)
  (require 'corfu)
  (let ((completion-in-region-function #'corfu--in-region))
    (completion-at-point)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Consult Custom Commands & Project Helpers

;;;###autoload
(defun minaid-consult-at-point ()
  "Run `completion-at-point' forcing Consult in-region completion UI."
  (interactive)
  (let ((completion-in-region-function #'consult-completion-in-region))
    (completion-at-point)))

;;;###autoload
(defun minaid-open-custom-template-file ()
  "Open the user Tempel templates file."
  (interactive)
  (find-file minaid-tempel-directory))

(defun minaid--project-root (&optional may-prompt)
  "Return the project root directory.
If MAY-PROMPT is non-nil and no project is found, prompt using ACR.
Prefers Projectile root, falling back to `project.el' and `default-directory'."
  (or (when (fboundp 'projectile-project-root)
        (projectile-project-root))
      (when-let* ((pr (and (fboundp 'project-current) (project-current))))
        (if (fboundp 'project-root)
            (project-root pr)
          (with-no-warnings (car (project-roots pr)))))
      (if (and may-prompt (not noninteractive) (fboundp 'annotated-completing-read-directory))
          (annotated-completing-read-directory :prompt "Project directory: ")
        default-directory)))

;;;###autoload
(defun minaid-consult-find-at-point (&optional dir initial)
  "Run `consult-find' in DIR, defaulting INITIAL input to symbol/filename at point."
  (interactive)
  (let ((init (or initial
                  (thing-at-point 'existing-filename)
                  (thing-at-point 'filename)
                  "./")))
    (consult-find dir init)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Configuration & Keymap Wiring Helpers

(defun minaid--configure-vertico ()
  "Configure Vertico display variables."
  (setq vertico-resize t)
  (setq vertico-count minaid-vertico-count)
  (setq vertico-cycle t))

(defun minaid--configure-vertico-multiform ()
  "Configure Vertico multiform command and category overrides."
  (add-to-list 'vertico-multiform-commands '(yank (vertico-sort-function . nil) (vertico-sort-override-function . nil)))
  (add-to-list 'vertico-multiform-commands '(yank-from-kill-ring (vertico-sort-function . nil) (vertico-sort-override-function . nil)))
  (add-to-list 'vertico-multiform-commands '(consult-yank-from-kill-ring (vertico-sort-function . nil) (vertico-sort-override-function . nil)))
  (add-to-list 'vertico-multiform-commands '(consult-yank-pop (vertico-sort-function . nil) (vertico-sort-override-function . nil)))
  (add-to-list 'vertico-multiform-commands '("\\`execute-extended-command" (vertico-flat-annotate . t) (marginalia-annotators (command marginalia-annotate-command marginalia-annotate-binding))))
  (add-to-list 'vertico-multiform-categories '(embark-keybinding grid)))

(defun minaid--configure-orderless ()
  "Configure Orderless completion styles and category overrides."
  (setq minaid--saved-completion-styles (or minaid--saved-completion-styles completion-styles 'empty))
  (setq minaid--saved-category-overrides (or minaid--saved-category-overrides completion-category-overrides 'empty))
  (setq completion-styles '(orderless basic))
  (setq completion-category-overrides '((file (styles orderless basic partial-completion))
                                        (consult-grep (styles basic))
                                        (buffer (styles orderless basic))
                                        (command (styles orderless basic))
                                        (symbol (styles orderless basic))))
  (setq completion-preview-sort-function nil)
  (setq orderless-matching-styles '(orderless-literal orderless-prefixes orderless-initialism orderless-regexp)))

(defun minaid--configure-corfu ()
  "Configure Corfu variables and sub-modes."
  (setq corfu-cycle t)
  (setq corfu-quit-at-boundary t)
  (setq corfu-quit-no-match t)
  (setq corfu-preview-current t)
  (setq corfu-preselect nil)
  (setq corfu-on-exact-match nil)
  (setq corfu-auto t)
  (setq corfu-auto-delay minaid-corfu-auto-delay)
  (setq corfu-auto-prefix minaid-corfu-prog-auto-prefix)
  (setq corfu-popupinfo-delay 0.125)
  (setq corfu-indexed-start 1)
  (setq global-corfu-minibuffer nil)
  (add-hook 'corfu-mode-hook #'corfu-history-mode)
  (add-hook 'corfu-mode-hook #'corfu-indexed-mode)
  (add-hook 'corfu-mode-hook #'corfu-popupinfo-mode)
  (when (fboundp 'nerd-icons-corfu-formatter)
    (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))
  (minaid--define-keys corfu-map
    "C-<tab>" #'corfu-quick-complete
    "<tab>" #'corfu-complete
    "<return>" #'corfu-insert
    "C-<return>" #'corfu-quick-insert
    "M-SPC" #'corfu-insert-separator
    "C-SPC" #'corfu-insert-separator
    "<backtab>" #'corfu-insert-separator
    "C-j" #'corfu-quick-jump
    "M-d" #'corfu-popupinfo-toggle))

(defun minaid--configure-embark ()
  "Configure Embark prompter and buffer display rules."
  (setq embark-prompter 'embark-keymap-prompter)
  (setq embark-quit-after-action '((kill-buffer . nil)))
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(defun minaid--configure-consult ()
  "Configure Consult variables, xref hooks, and deferred customizations."
  (setq register-preview-delay 0.1)
  (setq xref-show-xrefs-function 'consult-xref)
  (setq xref-show-definitions-function 'consult-xref)
  (setq consult-narrow-key "C-+")
  (setq consult-async-split-style 'semicolon)
  (setq consult-async-min-input 2)
  (setq consult-async-input-debounce 0.05)
  (setq consult-async-input-throttle 0.125)
  (setq consult-async-refresh-delay 0.05)
  (setq consult-project-function #'minaid--project-root)
  (setq consult-preview-key 'any)
  (advice-add 'register-preview :override 'consult-register-window))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Mode Lifecycle (Enablement / Teardown)

(defvar minaid--saved-minibuffer-settings nil
  "Prior boundness, value and installed kill transform, when managed.")

(defvar dabbrev-ignored-buffer-regexps)
(defvar dabbrev-ignored-buffer-modes)

(defvar minaid--saved-dabbrev-settings nil
  "Saved dabbrev ignore lists before enabling `minaid-mode'.")

(defun minaid--apply-dabbrev-settings ()
  "Apply `minaid' ignore lists to loaded `dabbrev' variables."
  (unless minaid--saved-dabbrev-settings
    (setq minaid--saved-dabbrev-settings
          (list (copy-sequence dabbrev-ignored-buffer-regexps)
                (copy-sequence dabbrev-ignored-buffer-modes)))
    (dolist (re minaid-dabbrev-ignored-buffer-regexps)
      (add-to-list 'dabbrev-ignored-buffer-regexps re))
    (dolist (mode minaid-dabbrev-ignored-buffer-modes)
      (add-to-list 'dabbrev-ignored-buffer-modes mode))))

(defun minaid--before-dabbrev (&rest _)
  "Lazily configure `dabbrev' before its first use and unhook."
  (require 'dabbrev)
  (minaid--apply-dabbrev-settings)
  (advice-remove 'dabbrev-expand #'minaid--before-dabbrev)
  (advice-remove 'dabbrev-completion #'minaid--before-dabbrev)
  (advice-remove 'cape-dabbrev #'minaid--before-dabbrev))

(defun minaid--configure-dabbrev ()
  "Configure Dabbrev buffer and mode ignore filters, deferring until use."
  (if (featurep 'dabbrev)
      (minaid--apply-dabbrev-settings)
    (advice-add 'dabbrev-expand :before #'minaid--before-dabbrev)
    (advice-add 'dabbrev-completion :before #'minaid--before-dabbrev)
    (advice-add 'cape-dabbrev :before #'minaid--before-dabbrev)))

(defun minaid--restore-dabbrev ()
  "Restore Dabbrev buffer and mode ignore filters."
  (advice-remove 'dabbrev-expand #'minaid--before-dabbrev)
  (advice-remove 'dabbrev-completion #'minaid--before-dabbrev)
  (advice-remove 'cape-dabbrev #'minaid--before-dabbrev)
  (when minaid--saved-dabbrev-settings
    (setq dabbrev-ignored-buffer-regexps (nth 0 minaid--saved-dabbrev-settings))
    (setq dabbrev-ignored-buffer-modes (nth 1 minaid--saved-dabbrev-settings))
    (setq minaid--saved-dabbrev-settings nil)))

(defvar minaid-abbrev-files-cache (make-hash-table :test #'equal)
  "Cache mapping file paths to modification times to avoid redundant loading.")

(defvar minaid--abbrev-dir-mtime-cache (make-hash-table :test #'equal)
  "Cache mapping abbrev directories to last scanned modification time.")

(defun minaid-should-read-abbrev-file-p (path)
  "Return non-nil if abbrev file at PATH needs to be (re-)loaded."
  (when-let* ((attrs (file-attributes path))
              (mtime (file-attribute-modification-time attrs)))
    (or (not (map-contains-key minaid-abbrev-files-cache path))
        (time-less-p (map-elt minaid-abbrev-files-cache path) mtime))))

;;;###autoload
(defun minaid-load-abbrev-files (&optional directory)
  "Load all abbrev definitions from DIRECTORY (`minaid-abbrev-directory').
Only loads files whose modification time is newer than cache."
  (interactive)
  (let* ((dir (or directory minaid-abbrev-directory))
         (attrs (and dir (file-attributes dir)))
         (dir-mtime (and attrs (file-attribute-modification-time attrs)))
         (cached-mtime (and dir (map-elt minaid--abbrev-dir-mtime-cache dir))))
    (when (and dir attrs (file-directory-p dir)
               (or (called-interactively-p 'any)
                   (not cached-mtime)
                   (time-less-p cached-mtime dir-mtime)))
      (thread-last
        (directory-files dir t "\\.el\\(?:\\.gz\\)?\\'" :nosort)
        (seq-filter #'minaid-should-read-abbrev-file-p)
        (seq-map (lambda (path)
                   (let ((quietly t))
                     (read-abbrev-file path quietly)
                     path)))
        (mapc (lambda (it)
                (when-let* ((fattrs (file-attributes it)))
                  (setf (map-elt minaid-abbrev-files-cache it)
                        (file-attribute-modification-time fattrs))))))
      (setf (map-elt minaid--abbrev-dir-mtime-cache dir) dir-mtime))))

(defun minaid--before-cape-abbrev (&rest _)
  "Load abbrev files on first `cape-abbrev' invocation and unhook."
  (minaid-load-abbrev-files)
  (advice-remove 'cape-abbrev #'minaid--before-cape-abbrev))

(defun minaid--kill-transform-reject-empty (string)
  "Transform STRING for `kill-transform-function', rejecting empty strings.
Returns STRING when non-empty, or nil to discard it from the kill ring."
  (unless (string-empty-p string)
    string))

(defcustom minaid-settings
  `((use-dialog-box . nil)
    (use-short-answers . t)
    (tooltip-resize-echo-area . t)
    (find-file-visit-truename . t)
    (enable-recursive-minibuffers . ,minaid-enable-recursive-minibuffers)
    (minibuffer-prompt-properties . ,minaid-minibuffer-prompt-properties)
    (text-mode-ispell-word-completion . ,minaid-text-mode-ispell-word-completion)
    (completion-cycle-threshold . ,minaid-completion-cycle-threshold)
    (completion-ignore-case . ,minaid-completion-ignore-case)
    (read-buffer-completion-ignore-case . ,minaid-read-buffer-completion-ignore-case)
    (read-file-name-completion-ignore-case . ,minaid-read-file-name-completion-ignore-case)
    (read-extended-command-predicate . ,minaid-read-extended-command-predicate))
  "Alist of `(SYMBOL . VALUE)' settings managed by `minaid-mode'."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'minaid)

(defvar minaid--saved-settings nil
  "Saved prior settings recorded by `minaid--apply-settings'.")

(defun minaid--apply-settings ()
  "Apply `minaid-settings' and record prior default values."
  (unless minaid--saved-settings
    (seq-do (lambda (entry)
              (let ((symbol (car entry))
                    (value (cdr entry)))
                (push (cons symbol
                            (cons (default-boundp symbol)
                                  (and (default-boundp symbol)
                                       (default-value symbol))))
                      minaid--saved-settings)
                (set-default symbol value)))
            minaid-settings)))

(defun minaid--restore-settings ()
  "Restore settings saved by `minaid--apply-settings'."
  (seq-do (lambda (entry)
            (let ((symbol (car entry))
                  (bound (cadr entry))
                  (value (cddr entry)))
              (if bound
                  (set-default symbol value)
                (makunbound symbol))))
          minaid--saved-settings)
  (setq minaid--saved-settings nil))

(defun minaid--configure-minibuffer ()
  "Configure standard Emacs minibuffer, completion, and kill-ring settings."
  (unless minaid--saved-minibuffer-settings
    (setq minaid--saved-settings nil)
    (minaid--apply-settings)
    (when minaid-reject-empty-kill-ring
      (let* ((bound (default-boundp 'kill-transform-function))
             (original (and bound (default-value 'kill-transform-function))))
        (setq minaid--saved-minibuffer-settings (cons bound original))
        (set-default 'kill-transform-function
                     (if original
                         (lambda (str)
                           (when-let* ((value (funcall original str)))
                             (minaid--kill-transform-reject-empty value)))
                       #'minaid--kill-transform-reject-empty))))))

(defun minaid--restore-minibuffer ()
  "Restore standard Emacs minibuffer, completion, and kill-ring settings."
  (when minaid--saved-minibuffer-settings
    (if (car minaid--saved-minibuffer-settings)
        (set-default 'kill-transform-function (cdr minaid--saved-minibuffer-settings))
      (makunbound 'kill-transform-function))
    (setq minaid--saved-minibuffer-settings nil))
  (minaid--restore-settings))

(defun minaid--install-minibuffer-bindings ()
  "Bind `minaid-minibuffer-bindings', saving prior definitions once."
  (unless minaid--saved-minibuffer-bindings
    (setq minaid--saved-minibuffer-bindings
          (seq-map (lambda (binding)
                     (cons (car binding)
                           (or (keymap-lookup minibuffer-local-map (car binding)) 'none)))
                   minaid-minibuffer-bindings))
    (seq-do (lambda (binding)
              (keymap-set minibuffer-local-map (car binding) (cdr binding)))
            minaid-minibuffer-bindings)))

(defun minaid--restore-minibuffer-bindings ()
  "Restore the `minibuffer-local-map' definitions saved on enable."
  (seq-do (lambda (saved)
            (if (eq (cdr saved) 'none)
                (keymap-unset minibuffer-local-map (car saved) t)
              (keymap-set minibuffer-local-map (car saved) (cdr saved))))
          minaid--saved-minibuffer-bindings)
  (setq minaid--saved-minibuffer-bindings nil))

(defvar minaid--xref-icons-prior nil
  "Previous xref icon mode state, wrapped in a list when managed.")

(defvar minaid--xref-icons-last nil
  "Last xref icon mode state applied by Minaid.")

(defun minaid--configure-anzu-state ()
  "Keep Anzu's search caches separate between buffers."
  (seq-do #'make-variable-buffer-local
          '(anzu--total-matched anzu--current-position anzu--state
            anzu--cached-count anzu--cached-positions anzu--last-command
            anzu--last-isearch-string anzu--last-search-state anzu--overflow-p)))

(when (bound-and-true-p minaid-mode)
  (minaid--configure-anzu-state))

(defun minaid--isearch-enable-anzu ()
  "Enable Anzu for the current search when it is available."
  (if (fboundp 'anzu-mode)
      (anzu-mode 1)
    (message "Minaid: Anzu is not installed; search match counts are unavailable")))

(defun minaid--sync-nerd-icons-xref ()
  "Synchronize xref icons with `nerd-icons-completion-mode'."
  (when (and (boundp 'nerd-icons-completion-mode)
             (fboundp 'nerd-icons-xref-mode))
    (unless minaid--xref-icons-prior
      (setq minaid--xref-icons-prior (list (bound-and-true-p nerd-icons-xref-mode))))
    (setq minaid--xref-icons-last (and nerd-icons-completion-mode t))
    (when (or minaid--xref-icons-last (bound-and-true-p nerd-icons-xref-mode))
      (nerd-icons-xref-mode (if minaid--xref-icons-last 1 -1)))))

(defun minaid--restore-nerd-icons-xref ()
  "Restore xref icon state unless it was independently changed."
  (when (and minaid--xref-icons-prior
             (fboundp 'nerd-icons-xref-mode)
             (not (eq (and (car minaid--xref-icons-prior) t) minaid--xref-icons-last))
             (eq (and (bound-and-true-p nerd-icons-xref-mode) t)
                 minaid--xref-icons-last))
    (nerd-icons-xref-mode (if (car minaid--xref-icons-prior) 1 -1)))
  (setq minaid--xref-icons-prior nil)
  (setq minaid--xref-icons-last nil))

(defvar minaid--saved-completing-read-function nil
  "Saved `completing-read-function' prior to enabling `minaid-mode'.")

(defun minaid--restore-completing-read-function ()
  "Restore `completing-read-function' saved when enabling `minaid-mode'."
  (when minaid--saved-completing-read-function
    (when (eq completing-read-function #'minaid--completing-read-init)
      (setq completing-read-function (cdr minaid--saved-completing-read-function)))
    (setq minaid--saved-completing-read-function nil)))

(defun minaid--activate-marginalia (&rest _)
  "Enable and configure Marginalia once on first Vertico or Corfu use."
  (advice-remove 'corfu--in-region #'minaid--activate-marginalia)
  (when (fboundp 'vertico--advice)
    (advice-remove 'vertico--advice #'minaid--activate-marginalia))
  (when (bound-and-true-p minaid-mode)
    (let ((gc-cons-threshold most-positive-fixnum)
          (gc-cons-percentage 1.0))
      (require 'marginalia)
      (unless (bound-and-true-p marginalia-mode)
        (marginalia-mode 1))
      (add-to-list 'marginalia-command-categories
                   '(consult-completion-in-region . imenu)))))

(defun minaid--activate-vertico-multiform (&rest _)
  "Enable and configure Vertico multiform once on first Vertico use."
  (when (fboundp 'vertico--advice)
    (advice-remove 'vertico--advice #'minaid--activate-vertico-multiform))
  (when (bound-and-true-p minaid-mode)
    (let ((gc-cons-threshold most-positive-fixnum)
          (gc-cons-percentage 1.0))
      (require 'vertico-multiform)
      (minaid--configure-vertico-multiform)
      (unless (bound-and-true-p vertico-multiform-mode)
        (vertico-multiform-mode 1)))))

(defun minaid--activate-vertico (&rest _)
  "Enable and configure Vertico once on first minibuffer access."
  (minaid--restore-completing-read-function)
  (advice-remove 'completing-read-multiple #'minaid--activate-vertico)
  (remove-hook 'minibuffer-setup-hook #'minaid--activate-vertico)
  (when (bound-and-true-p minaid-mode)
    (let ((gc-cons-threshold most-positive-fixnum)
          (gc-cons-percentage 1.0))
      (require 'vertico)
      (minaid--configure-vertico)
      (unless (bound-and-true-p vertico-mode)
        (vertico-mode 1))
      (if (bound-and-true-p vertico-multiform-mode)
          (minaid--configure-vertico-multiform)
        (advice-add 'vertico--advice :before #'minaid--activate-vertico-multiform))
      (unless (bound-and-true-p marginalia-mode)
        (advice-add 'vertico--advice :before #'minaid--activate-marginalia)))))

(defun minaid--completing-read-init (prompt collection &optional predicate require-match initial-input hist def inherit-input-method)
  "Activate Vertico on first `completing-read' and forward to the prior reader."
  (let ((prior (and minaid--saved-completing-read-function
                    (cdr minaid--saved-completing-read-function))))
    (minaid--activate-vertico)
    (funcall (if (or (null prior) (eq prior #'minaid--completing-read-init))
                 #'completing-read-default
               prior)
             prompt collection predicate require-match initial-input hist def inherit-input-method)))

(defvar minaid--corfu-timer nil
  "Pending idle timer for deferred Corfu activation.")

(defun minaid--cancel-corfu-deferral ()
  "Cancel pending deferred Corfu activation triggers."
  (remove-hook 'after-change-major-mode-hook #'minaid--activate-corfu)
  (remove-hook 'pre-command-hook #'minaid--activate-corfu)
  (remove-hook 'after-make-frame-functions #'minaid--activate-corfu)
  (advice-remove 'minaid-corfu-at-point #'minaid--activate-corfu)
  (advice-remove 'corfu-mode #'minaid--activate-corfu)
  (when (timerp minaid--corfu-timer)
    (cancel-timer minaid--corfu-timer)
    (setq minaid--corfu-timer nil)))

(defun minaid--activate-corfu (&rest _)
  "Load, configure, and enable Corfu once on first buffer or command use."
  (minaid--cancel-corfu-deferral)
  (when (bound-and-true-p minaid-mode)
    (let ((gc-cons-threshold most-positive-fixnum)
          (gc-cons-percentage 1.0))
      (require 'corfu)
      (minaid--configure-corfu)
      (unless (bound-and-true-p global-corfu-mode)
        (global-corfu-mode 1)))))

(defun minaid--enable ()
  "Perform enablement of all minad completion components."
  (let ((gc-cons-threshold most-positive-fixnum)
        (gc-cons-percentage 1.0))
    (setq minaid--saved-xref-show-xrefs-function
          (and (boundp 'xref-show-xrefs-function) xref-show-xrefs-function))
    (setq minaid--saved-xref-show-definitions-function
          (and (boundp 'xref-show-definitions-function)
               xref-show-definitions-function))
    (add-hook 'nerd-icons-completion-mode-hook
              #'minaid--install-nerd-icons-completion-advice)
    (minaid--install-nerd-icons-completion-advice)
    (minaid--install-minibuffer-bindings)
    (minaid--configure-minibuffer)
    (minaid--configure-dabbrev)
    (minaid--configure-orderless)
    (minaid--configure-embark)
    (minaid--configure-consult)

    ;; Activate Corfu lazily unless already active or deferral is disabled;
    ;; defer Vertico, Multiform, and Marginalia via one-shot triggers.
    (cond
     ((bound-and-true-p global-corfu-mode)
      (minaid--configure-corfu))
     (minaid-defer-corfu
      (add-hook 'after-change-major-mode-hook #'minaid--activate-corfu -90)
      (add-hook 'pre-command-hook #'minaid--activate-corfu)
      (advice-add 'minaid-corfu-at-point :before #'minaid--activate-corfu)
      (advice-add 'corfu-mode :before #'minaid--activate-corfu)
      (if (and (daemonp) (not (cdr (frame-list))))
          (add-hook 'after-make-frame-functions #'minaid--activate-corfu)
        (unless noninteractive
          (setq minaid--corfu-timer
                (run-with-idle-timer 0.5 nil #'minaid--activate-corfu)))))
     (t
      (require 'corfu)
      (minaid--configure-corfu)
      (global-corfu-mode 1)))
    (if (bound-and-true-p vertico-mode)
        (progn
          (minaid--configure-vertico)
          (if (bound-and-true-p vertico-multiform-mode)
              (minaid--configure-vertico-multiform)
            (advice-add 'vertico--advice :before #'minaid--activate-vertico-multiform))
          (unless (bound-and-true-p marginalia-mode)
            (advice-add 'vertico--advice :before #'minaid--activate-marginalia)))
      (unless minaid--saved-completing-read-function
        (setq minaid--saved-completing-read-function (cons t completing-read-function)))
      (setq completing-read-function #'minaid--completing-read-init)
      (advice-add 'completing-read-multiple :before #'minaid--activate-vertico)
      (add-hook 'minibuffer-setup-hook #'minaid--activate-vertico -90))
    (if (bound-and-true-p marginalia-mode)
        (add-to-list 'marginalia-command-categories
                     '(consult-completion-in-region . imenu))
      (advice-add 'corfu--in-region :before #'minaid--activate-marginalia))

    ;; Search and xref integrations
    (minaid--configure-anzu-state)
    (add-hook 'isearch-mode-hook #'minaid--isearch-enable-anzu)
    (add-hook 'nerd-icons-completion-mode-hook #'minaid--sync-nerd-icons-xref)
    (minaid--sync-nerd-icons-xref)

    ;; Capf major mode hooks
    (advice-add 'tempel--insert :after #'minaid--tempel-legend-start)
    (add-hook 'eglot-managed-mode-hook #'minaid-eglot-capf-setup)
    (add-hook 'emacs-lisp-mode-hook #'minaid-elisp-capf-setup)
    (add-hook 'telega-chat-mode-hook #'minaid-text-mode-capf-setup)
    (add-hook 'text-mode-hook #'minaid-text-mode-capf-setup)
    (add-hook 'message-mode-hook #'minaid-text-mode-capf-setup)
    (add-hook 'mu4e-compose-mode-hook #'minaid-mu4e-capf-setup)
    (add-hook 'prog-mode-hook #'minaid-prog-mode-capf-setup)

    ;; Corfu buffer hooks (add-hook works even before modes load)
    (add-hook 'text-mode-hook #'minaid-corfu-text-mode-setup)
    (add-hook 'prog-mode-hook #'minaid-corfu-prog-mode-setup)
    (add-hook 'comint-mode-hook #'minaid-corfu-prog-mode-setup)
    (add-hook 'eat-mode-hook #'minaid-corfu-prog-mode-setup)
    (add-hook 'eshell-mode-hook #'minaid-corfu-prog-mode-setup)
    (add-hook 'shell-mode-hook #'minaid-corfu-prog-mode-setup)
    (add-hook 'agent-shell-mode-hook #'minaid-corfu-agent-shell-setup)
    (add-hook 'agent-shell-queue-capture-mode-hook #'minaid-corfu-text-mode-setup)
    (add-hook 'orgx-capture-shell-mode-hook #'minaid-corfu-orgx-capture-shell-setup)

    (setq tempel-path minaid-tempel-directory)

    ;; Abbrev definitions loader (deferred until abbrev-mode or cape-abbrev)
    (add-hook 'abbrev-mode-hook #'minaid-load-abbrev-files)
    (advice-add 'cape-abbrev :before #'minaid--before-cape-abbrev)
    (when (seq-some (lambda (buf)
                      (buffer-local-value 'abbrev-mode buf))
                    (buffer-list))
      (minaid-load-abbrev-files))))

(defun minaid--disable ()
  "Tear down all minad completion components and restore original state."
  (minaid--cancel-corfu-deferral)
  (minaid--restore-completing-read-function)
  (advice-remove 'completing-read-multiple #'minaid--activate-vertico)
  (remove-hook 'minibuffer-setup-hook #'minaid--activate-vertico)
  (advice-remove 'corfu--in-region #'minaid--activate-marginalia)
  (when (fboundp 'vertico--advice)
    (advice-remove 'vertico--advice #'minaid--activate-vertico-multiform)
    (advice-remove 'vertico--advice #'minaid--activate-marginalia))

  (minaid--restore-minibuffer-bindings)
  (minaid--restore-minibuffer)
  (minaid--restore-dabbrev)
  (remove-hook 'abbrev-mode-hook #'minaid-load-abbrev-files)
  (advice-remove 'cape-abbrev #'minaid--before-cape-abbrev)

  (remove-hook 'isearch-mode-hook #'minaid--isearch-enable-anzu)
  (remove-hook 'nerd-icons-completion-mode-hook #'minaid--sync-nerd-icons-xref)
  (remove-hook 'nerd-icons-completion-mode-hook
               #'minaid--install-nerd-icons-completion-advice)
  (minaid--restore-nerd-icons-xref)

  ;; Remove Consult advice
  (advice-remove 'register-preview 'consult-register-window)

  ;; Deactivate Vertico, Marginalia, & Corfu
  (when (bound-and-true-p vertico-mode)
    (vertico-mode -1))
  (when (bound-and-true-p vertico-multiform-mode)
    (vertico-multiform-mode -1))
  (when (bound-and-true-p marginalia-mode)
    (marginalia-mode -1))
  (when (bound-and-true-p global-corfu-mode)
    (global-corfu-mode -1))

  ;; Restore completion styles
  (when minaid--saved-completion-styles
    (setq completion-styles (if (eq minaid--saved-completion-styles 'empty) nil minaid--saved-completion-styles))
    (setq minaid--saved-completion-styles nil))
  (when minaid--saved-category-overrides
    (setq completion-category-overrides (if (eq minaid--saved-category-overrides 'empty) nil minaid--saved-category-overrides))
    (setq minaid--saved-category-overrides nil))

  ;; Restore Xref functions
  (when (boundp 'xref-show-xrefs-function)
    (setq xref-show-xrefs-function minaid--saved-xref-show-xrefs-function)
    (setq minaid--saved-xref-show-xrefs-function nil))
  (when (boundp 'xref-show-definitions-function)
    (setq xref-show-definitions-function minaid--saved-xref-show-definitions-function)
    (setq minaid--saved-xref-show-definitions-function nil))

  ;; Remove Capf hooks
  (advice-remove 'tempel--insert #'minaid--tempel-legend-start)
  (remove-hook 'eglot-managed-mode-hook #'minaid-eglot-capf-setup)
  (remove-hook 'emacs-lisp-mode-hook #'minaid-elisp-capf-setup)
  (remove-hook 'telega-chat-mode-hook #'minaid-text-mode-capf-setup)
  (remove-hook 'text-mode-hook #'minaid-text-mode-capf-setup)
  (remove-hook 'message-mode-hook #'minaid-text-mode-capf-setup)
  (remove-hook 'mu4e-compose-mode-hook #'minaid-mu4e-capf-setup)
  (remove-hook 'prog-mode-hook #'minaid-prog-mode-capf-setup)

  ;; Remove Corfu sub-mode hooks
  (remove-hook 'corfu-mode-hook #'corfu-history-mode)
  (remove-hook 'corfu-mode-hook #'corfu-indexed-mode)
  (remove-hook 'corfu-mode-hook #'corfu-popupinfo-mode)

  ;; Remove Corfu buffer hooks
  (remove-hook 'text-mode-hook #'minaid-corfu-text-mode-setup)
  (remove-hook 'prog-mode-hook #'minaid-corfu-prog-mode-setup)
  (remove-hook 'comint-mode-hook #'minaid-corfu-prog-mode-setup)
  (remove-hook 'eat-mode-hook #'minaid-corfu-prog-mode-setup)
  (remove-hook 'eshell-mode-hook #'minaid-corfu-prog-mode-setup)
  (remove-hook 'shell-mode-hook #'minaid-corfu-prog-mode-setup)
  (remove-hook 'agent-shell-mode-hook #'minaid-corfu-agent-shell-setup)
  (remove-hook 'agent-shell-queue-capture-mode-hook #'minaid-corfu-text-mode-setup)
  (remove-hook 'orgx-capture-shell-mode-hook #'minaid-corfu-orgx-capture-shell-setup))

(defvar minaid--active (bound-and-true-p minaid-mode)
  "Non-nil after Minaid has initialized its managed components.")

;;;###autoload
(define-minor-mode minaid-mode
  "Global minor mode coordinating the consolidated Minad completion suite.
Activates and manages Vertico, Marginalia, Orderless, Corfu, Cape, Consult,
and Embark integrations."
  :global t
  :keymap minaid-global-map
  :group 'minaid
  :lighter nil
  (cond
   ((and minaid-mode (not minaid--active))
    (setq minaid--active t)
    (condition-case err
        (minaid--enable)
      (error
       (minaid-mode -1)
       (signal (car err) (cdr err)))))
   ((and (not minaid-mode) minaid--active)
    (minaid--disable)
    (setq minaid--active nil))))

(provide 'minaid)
;;; minaid.el ends here
