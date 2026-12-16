;;; cmdr-frame.el --- Frame and display management minor mode -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: convenience, frames
;; URL: https://github.com/tychoish/cmdr.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Opt-in global minor mode for frame transparency, contextual menubars,
;; buffer navigation predicates, read-only window reuse, and terminal display
;; defaults.

;;; Code:

(require 'seq)
(require 'cmdr-ops)

(declare-function modus-themes-get-current-theme "modus-themes" ())
(declare-function modus-themes-get-color-value "modus-themes"
                  (color &optional with-overrides theme))
(declare-function cmdr-theme-get-color "cmdr-theme" (color &optional theme))
(autoload 'cmdr-theme-sync-lucid-menu "cmdr-theme" nil t)

(defvar use-system-tooltips)
(defvar x-gtk-use-system-tooltips)

(defgroup cmdr-frame nil
  "Frame and display configuration for cmdr."
  :group 'convenience)

(defcustom cmdr-frame-opacity 95
  "Default frame opacity percentage when graphical."
  :type 'integer
  :group 'cmdr-frame)

(defcustom cmdr-frame-contextual-menubar (eq system-type 'darwin)
  "When non-nil, show menubar on graphical frames and hide on TTY frames."
  :type 'boolean
  :group 'cmdr-frame)

(defcustom cmdr-frame-tty-transparent t
  "When non-nil, unset default face background/foreground on TTY frames."
  :type 'boolean
  :group 'cmdr-frame)

(defcustom cmdr-frame-buffer-predicate t
  "When non-nil, install unified buffer predicate on frames."
  :type 'boolean
  :group 'cmdr-frame)

(defcustom cmdr-frame-reuse-readonly-windows t
  "When non-nil, configure `display-buffer-alist' to reuse read-only file windows."
  :type 'boolean
  :group 'cmdr-frame)

(defcustom cmdr-frame-high-contrast-tooltips t
  "When non-nil, apply high-contrast tooltip styling and disable system ones."
  :type 'boolean
  :group 'cmdr-frame)

(defcustom cmdr-frame-lucid-menu-colors t
  "When non-nil, sync Lucid menu Xresources with the active Modus palette."
  :type 'boolean
  :group 'cmdr-frame)

(defcustom cmdr-frame-managed-settings
  '((window-sides-vertical . t)
    (cursor-in-non-selected-windows . nil)
    (ring-bell-function . ignore))
  "Alist of `(SYMBOL . VALUE)' settings managed by `cmdr-frame-mode'."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'cmdr-frame)

(defcustom cmdr-frame-term-file-aliases
  '(("alacritty" . "xterm")
    ("ghostty" . "xterm-ghostty"))
  "Alist of `(TERM . ALIAS)' entries merged into `term-file-aliases'.
Applied when `cmdr-frame-mode' is enabled and restored when disabled.
Set to nil to leave `term-file-aliases' untouched."
  :type '(alist :key-type string :value-type string)
  :group 'cmdr-frame)

(defcustom cmdr-frame-silent-startup nil
  "When non-nil, configure silent startup when `cmdr-frame-mode' enables.
Sets `initial-major-mode' to `fundamental-mode', `initial-scratch-message'
to nil, `inhibit-startup-message' to t, and overrides
`display-startup-echo-area-message' with `ignore'.

Emacs reads these values after `after-init-hook' and before
`emacs-startup-hook', so call `cmdr-frame-apply-silent-startup' from
`after-init-hook' when `cmdr-frame-mode' is enabled later."
  :type 'boolean
  :group 'cmdr-frame)

(defcustom cmdr-frame-window-divider ?┃
  "Character for the vertical window divider, or nil to leave unchanged."
  :type '(choice (const :tag "Disabled" nil)
                 (character :tag "Divider character"))
  :group 'cmdr-frame)

(defvar cmdr-frame--saved-tooltip-override nil
  "Cons (t . SPEC) holding saved `tooltip' `face-override-spec', or nil.")

(defvar cmdr-frame--saved-system-tooltips nil
  "Alist of (VAR . VALUE) saved before disabling system tooltips.")

(defvar cmdr-frame--saved-silent-startup nil
  "Plist of silent startup state saved before applying silent startup.")

(defvar cmdr-frame--saved-settings nil
  "Alist of `(SYMBOL . (BOUNDP . VALUE))' saved by `cmdr-frame--apply-settings'.")

(defvar cmdr-frame--saved-term-file-aliases nil
  "Saved `(BOUNDP . ALIST)' state of `term-file-aliases', or nil.")

(defvar cmdr-frame--saved-window-divider nil
  "Saved `(TABLE-BOUNDP . SLOT-VALUE)' for `standard-display-table', or nil.")

;;; Buffer home frame and frame buffer predicate

(defvar-local cmdr-frame--buffer-home-frame nil
  "Frame where this buffer was first shown; nil means no frame restriction.")

;;;###autoload
(defun cmdr-frame-record-home-frame ()
  "Record the selected frame as this buffer's home frame (first visit only)."
  (unless cmdr-frame--buffer-home-frame
    (setq-local cmdr-frame--buffer-home-frame (selected-frame))))

(defun cmdr-frame-buffer-predicate (buf)
  "Unified predicate controlling next-buffer and switch-to-buffer candidates."
  (let* ((current (current-buffer))
         (current-file (buffer-file-name current))
         (current-readonly (buffer-local-value 'buffer-read-only current)))
    (with-current-buffer buf
      (and
       ;; Rule 1: frame-sticky buffers stay on their home frame
       (or (null cmdr-frame--buffer-home-frame)
           (eq cmdr-frame--buffer-home-frame (selected-frame)))
       ;; Rules 2 & 3: file-based navigation restrictions
       (cond
        ;; Not in a file buffer -- no restriction
        ((null current-file) t)
        ;; In a read-only file (reference buffer) -- only writable files
        (current-readonly (and (buffer-file-name) (not buffer-read-only)))
        ;; In a writable file -- only file buffers (any)
        (t (buffer-file-name)))))))

(defun cmdr-frame-install-buffer-predicate (frame)
  "Install the unified buffer predicate on FRAME."
  (set-frame-parameter frame 'buffer-predicate #'cmdr-frame-buffer-predicate))

;;; Read-only window reuse display policy

(defun cmdr-frame-readonly-file-buffer-p (buf _action)
  "Return non-nil if BUF is a read-only file-visiting buffer."
  (with-current-buffer buf
    (and buffer-read-only (buffer-file-name))))

(defun cmdr-frame-reuse-readonly-file-window (buffer _alist)
  "Action: display BUFFER in an existing read-only file window if one exists."
  (when-let* ((win (seq-find
                    (lambda (w)
                      (and (not (eq w (selected-window)))
                           (with-current-buffer (window-buffer w)
                             (and buffer-read-only (buffer-file-name)))))
                    (window-list nil 'nomini))))
    (set-window-buffer win buffer)
    win))

(defconst cmdr-frame-readonly-display-buffer-entry
  '(cmdr-frame-readonly-file-buffer-p
    (cmdr-frame-reuse-readonly-file-window
     display-buffer-use-some-window))
  "`display-buffer-alist' entry for read-only file buffers.")

;;; Frame setup and theme hooks

(defun cmdr-frame--disable-system-tooltips ()
  "Disable toolkit system tooltips, saving prior values once."
  (unless cmdr-frame--saved-system-tooltips
    (let (saved)
      (dolist (var (seq-uniq (mapcar #'indirect-variable
                                     '(use-system-tooltips
                                       x-gtk-use-system-tooltips))))
        (when (boundp var)
          (push (cons var (symbol-value var)) saved)
          (set var nil)))
      (setq cmdr-frame--saved-system-tooltips (nreverse saved)))))

(defun cmdr-frame--restore-system-tooltips ()
  "Restore toolkit system tooltip settings saved when mode was enabled."
  (dolist (entry cmdr-frame--saved-system-tooltips)
    (when (boundp (car entry))
      (set (car entry) (cdr entry))))
  (setq cmdr-frame--saved-system-tooltips nil))

(defun cmdr-frame--apply-tooltip-face (&rest _)
  "Style the `tooltip' face for high contrast against the active theme."
  (unless cmdr-frame--saved-tooltip-override
    (setq cmdr-frame--saved-tooltip-override
          (cons t (get 'tooltip 'face-override-spec))))
  (let* ((theme (and (featurep 'modus-themes)
                     (fboundp 'modus-themes-get-current-theme)
                     (modus-themes-get-current-theme)))
         (dark-p (eq (or (and theme
                              (plist-get (get theme 'theme-properties)
                                         :background-mode))
                         (frame-parameter nil 'background-mode))
                     'dark))
         (modus-colors (or (and theme
                                (fboundp 'modus-themes-get-color-value)
                                (seq-map (lambda (key)
                                           (let ((val (modus-themes-get-color-value
                                                       key t theme)))
                                             (and (stringp val) val)))
                                         '(bg-main fg-dim)))
                           (and (fboundp 'cmdr-theme-get-color)
                                (let ((bg-m (cmdr-theme-get-color 'bg-main))
                                      (fg-d (cmdr-theme-get-color 'fg-dim)))
                                  (when (or bg-m fg-d)
                                    (list bg-m fg-d))))))
         (bg (if dark-p "#f2f2f2" "#1e1e1e"))
         (fg (or (nth 0 modus-colors)
                 (if dark-p "#000000" "#ffffff")))
         (border (or (nth 1 modus-colors)
                     (if dark-p "#989898" "#595959"))))
    (face-spec-set
     'tooltip
     `((t :background ,bg
          :foreground ,fg
          :box (:line-width 1 :color ,border))))))

(defun cmdr-frame--restore-tooltip-face ()
  "Restore the `tooltip' `face-override-spec' saved before mode enable."
  (when cmdr-frame--saved-tooltip-override
    (put 'tooltip 'face-override-spec (cdr cmdr-frame--saved-tooltip-override))
    (face-spec-recalc 'tooltip nil)
    (dolist (frame (frame-list))
      (face-spec-recalc 'tooltip frame))
    (setq cmdr-frame--saved-tooltip-override nil)))

(defun cmdr-frame--maybe-sync-lucid-menu (&optional frame)
  "Sync Lucid menu Xresources lazily when Modus and X11 frames are active."
  (when (and cmdr-frame-lucid-menu-colors
             (featurep 'modus-themes)
             (if frame
                 (and (display-graphic-p frame)
                      (eq (window-system frame) 'x))
               (seq-some (lambda (f)
                           (and (display-graphic-p f)
                                (eq (window-system f) 'x)))
                         (frame-list))))
    (cmdr-theme-sync-lucid-menu frame)))

(defun cmdr-frame-change-window-divider ()
  "Set the vertical window divider on the selected window's display table."
  (when cmdr-frame-window-divider
    (let ((display-table (or buffer-display-table
                             standard-display-table
                             (setq standard-display-table
                                   (make-display-table))))
          (char (if (characterp cmdr-frame-window-divider)
                    cmdr-frame-window-divider
                  ?┃)))
      (set-display-table-slot display-table 'vertical-border char)
      (set-window-display-table (selected-window) display-table))))

(defun cmdr-frame--save-window-divider ()
  "Save `standard-display-table' vertical-border state once."
  (unless cmdr-frame--saved-window-divider
    (setq cmdr-frame--saved-window-divider
          (if standard-display-table
              (cons t (display-table-slot standard-display-table
                                          'vertical-border))
            (cons nil nil)))))

(defun cmdr-frame--restore-window-divider ()
  "Restore `standard-display-table' vertical-border state."
  (when cmdr-frame--saved-window-divider
    (let ((had-table (car cmdr-frame--saved-window-divider))
          (prev-slot (cdr cmdr-frame--saved-window-divider))
          (table standard-display-table))
      (when table
        (set-display-table-slot table 'vertical-border prev-slot)
        (unless had-table
          (dolist (frame (frame-list))
            (when (frame-live-p frame)
              (dolist (win (window-list frame 'nomini))
                (when (eq (window-display-table win) table)
                  (set-window-display-table win nil)))))
          (setq standard-display-table nil))))
    (setq cmdr-frame--saved-window-divider nil)))

(defun cmdr-frame--setup-frame (frame)
  "Apply frame settings to FRAME."
  (when (and cmdr-frame-opacity (display-graphic-p frame))
    (ensure-frame-opacity cmdr-frame-opacity frame))
  (when cmdr-frame-contextual-menubar
    (contextual-menubar frame))
  (when cmdr-frame-tty-transparent
    (frame-unset-background-for-tty frame))
  (when cmdr-frame-buffer-predicate
    (cmdr-frame-install-buffer-predicate frame))
  (when cmdr-frame-high-contrast-tooltips
    (cmdr-frame--apply-tooltip-face))
  (when (and cmdr-frame-window-divider (frame-live-p frame))
    (dolist (win (window-list frame 'nomini))
      (with-selected-window win
        (with-current-buffer (window-buffer win)
          (cmdr-frame-change-window-divider)))))
  (cmdr-frame--maybe-sync-lucid-menu frame))

(defun cmdr-frame--reapply-after-theme (&rest theme)
  "Re-apply frame display, opacity, and tooltip styling after THEME loads."
  (when cmdr-frame-tty-transparent
    (seq-do #'frame-unset-background-for-tty (frame-list)))
  (when cmdr-frame-opacity
    (dolist (f (frame-list))
      (when (display-graphic-p f)
        (ensure-frame-opacity cmdr-frame-opacity f))))
  (when cmdr-frame-high-contrast-tooltips
    (cmdr-frame--apply-tooltip-face))
  (unless (eq (car theme) 'user)
    (cmdr-frame--maybe-sync-lucid-menu)))

;;;###autoload
(defun cmdr-frame-apply-silent-startup ()
  "Apply silent startup defaults when `cmdr-frame-silent-startup' is non-nil.
Safe to run from `after-init-hook' (at negative depth) before Emacs
processes `*scratch*' and the startup screen, as well as from
`cmdr-frame-mode'."
  (when (and cmdr-frame-silent-startup
             (not cmdr-frame--saved-silent-startup))
    (let ((vars (seq-uniq (seq-map #'indirect-variable
                                   '(initial-major-mode
                                     initial-scratch-message
                                     inhibit-startup-message))))
          (had-advice (and (advice-member-p #'ignore
                                            'display-startup-echo-area-message)
                           t)))
      (setq cmdr-frame--saved-silent-startup
            (list :vars (seq-map (lambda (var)
                                   (if (default-boundp var)
                                       (list var t (default-value var))
                                     (list var nil nil)))
                                 vars)
                  :advice-added (not had-advice)))
      (set-default 'initial-major-mode 'fundamental-mode)
      (set-default 'initial-scratch-message nil)
      (set-default (indirect-variable 'inhibit-startup-message) t)
      (unless had-advice
        (advice-add 'display-startup-echo-area-message :override #'ignore)))))

(defun cmdr-frame--restore-silent-startup ()
  "Restore silent startup variables and advice saved before activation."
  (when cmdr-frame--saved-silent-startup
    (seq-do (pcase-lambda (`(,var ,bound ,val))
              (if bound
                  (set-default var val)
                (makunbound var)))
            (plist-get cmdr-frame--saved-silent-startup :vars))
    (when (plist-get cmdr-frame--saved-silent-startup :advice-added)
      (advice-remove 'display-startup-echo-area-message #'ignore))
    (setq cmdr-frame--saved-silent-startup nil)))

(defun cmdr-frame--apply-settings ()
  "Save default values and apply `cmdr-frame-managed-settings'."
  (unless cmdr-frame--saved-settings
    (setq cmdr-frame--saved-settings
          (seq-map (lambda (entry)
                     (let ((sym (car entry)))
                       (cons sym (if (default-boundp sym)
                                     (cons t (default-value sym))
                                   (cons nil nil)))))
                   cmdr-frame-managed-settings))
    (seq-do (lambda (entry)
              (set-default (car entry) (cdr entry)))
            cmdr-frame-managed-settings)))

(defun cmdr-frame--restore-settings ()
  "Restore settings saved by `cmdr-frame--apply-settings'."
  (when cmdr-frame--saved-settings
    (seq-do (lambda (entry)
              (let ((sym (car entry))
                    (status (cdr entry)))
                (if (car status)
                    (set-default sym (cdr status))
                  (makunbound sym))))
            cmdr-frame--saved-settings)
    (setq cmdr-frame--saved-settings nil)))

(defun cmdr-frame--apply-term-file-aliases ()
  "Merge `cmdr-frame-term-file-aliases' into `term-file-aliases'."
  (when (and cmdr-frame-term-file-aliases
             (not cmdr-frame--saved-term-file-aliases))
    (setq cmdr-frame--saved-term-file-aliases
          (if (default-boundp 'term-file-aliases)
              (cons t (copy-alist (default-value 'term-file-aliases)))
            (cons nil nil)))
    (unless (default-boundp 'term-file-aliases)
      (set-default 'term-file-aliases nil))
    (seq-do (lambda (entry)
              (add-to-list 'term-file-aliases entry))
            cmdr-frame-term-file-aliases)))

(defun cmdr-frame--restore-term-file-aliases ()
  "Restore `term-file-aliases' saved before `cmdr-frame-mode' enabled."
  (when cmdr-frame--saved-term-file-aliases
    (if (car cmdr-frame--saved-term-file-aliases)
        (set-default 'term-file-aliases (cdr cmdr-frame--saved-term-file-aliases))
      (makunbound 'term-file-aliases))
    (setq cmdr-frame--saved-term-file-aliases nil)))

;;;###autoload
(define-minor-mode cmdr-frame-mode
  "Global minor mode managing frame transparency, buffer navigation, and display."
  :global t
  :group 'cmdr-frame
  (if cmdr-frame-mode
      (progn
        (cmdr-frame-apply-silent-startup)
        (cmdr-frame--apply-settings)
        (cmdr-frame--apply-term-file-aliases)
        (when cmdr-frame-reuse-readonly-windows
          (add-to-list 'display-buffer-alist cmdr-frame-readonly-display-buffer-entry))
        (when cmdr-frame-high-contrast-tooltips
          (cmdr-frame--disable-system-tooltips))
        (when cmdr-frame-window-divider
          (cmdr-frame--save-window-divider)
          (add-hook 'window-configuration-change-hook
                    #'cmdr-frame-change-window-divider))
        (xterm-mouse-mode 1)
        (add-hook 'after-make-frame-functions #'cmdr-frame--setup-frame)
        (add-hook 'enable-theme-functions #'cmdr-frame--reapply-after-theme)
        (seq-do #'cmdr-frame--setup-frame (frame-list)))
    (remove-hook 'after-make-frame-functions #'cmdr-frame--setup-frame)
    (remove-hook 'enable-theme-functions #'cmdr-frame--reapply-after-theme)
    (remove-hook 'window-configuration-change-hook
                 #'cmdr-frame-change-window-divider)
    (cmdr-frame--restore-window-divider)
    (cmdr-frame--restore-term-file-aliases)
    (cmdr-frame--restore-settings)
    (cmdr-frame--restore-silent-startup)
    (cmdr-frame--restore-tooltip-face)
    (cmdr-frame--restore-system-tooltips)
    (setq display-buffer-alist
          (delete cmdr-frame-readonly-display-buffer-entry display-buffer-alist))))

(provide 'cmdr-frame)
;;; cmdr-frame.el ends here
