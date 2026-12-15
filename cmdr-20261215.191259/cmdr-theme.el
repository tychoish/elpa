;;; cmdr-theme.el --- Theme, font, and Lucid menu appearance management -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: convenience, faces, frames
;; URL: https://github.com/tychoish/cmdr.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Opt-in global minor mode for default theme loading, Modus theme palette
;; overrides, Lucid Xresources menu color synchronization, frame/display
;; tuning variables, and instance/system/toolkit font mapping.
;;
;; Loading this library produces no side effects and never eagerly loads
;; `modus-themes'.  Enable `cmdr-theme-mode' or call individual entry points
;; such as `cmdr-theme-sync-lucid-menu', `cmdr-theme-apply-default-theme',
;; or `cmdr-theme-apply-font'.

;;; Code:

(require 'seq)
(require 'subr-x)

(declare-function modus-themes-get-current-theme "modus-themes" ())
(declare-function modus-themes-get-color-value "modus-themes"
                  (color &optional with-overrides theme))
(declare-function modus-themes-select "modus-themes" (theme))
(declare-function sprite-instance-name "sprite" ())
(declare-function sprite-system-name "sprite" ())

(defvar cmdr-theme-mode)
(defvar modus-themes-deuteranopia)
(defvar modus-themes-common-palette-overrides)
(defvar sprite-cli-instance-id)
(defvar sprite-instance-id)

(defgroup cmdr-theme nil
  "Theme, font, and appearance management for cmdr."
  :group 'convenience)

(defcustom cmdr-theme-default-theme 'modus-operandi
  "Default theme loaded when `cmdr-theme-mode' is enabled.
When nil, no theme is loaded automatically."
  :type '(choice (const :tag "None" nil) symbol)
  :group 'cmdr-theme)

(defcustom cmdr-theme-modus-deuteranopia t
  "Value for `modus-themes-deuteranopia' when applying a Modus theme."
  :type 'boolean
  :group 'cmdr-theme)

(defcustom cmdr-theme-modus-palette-overrides
  '((border-mode-line-active bg-mode-line-active)
    (border-mode-line-inactive bg-mode-line-inactive)
    (message-separator bg-main))
  "Overrides assigned to `modus-themes-common-palette-overrides'.
When nil, existing user overrides are left unchanged."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'cmdr-theme)

(defcustom cmdr-theme-managed-settings
  '((frame-resize-pixelwise . t)
    (frame-inhibit-implied-resize . t)
    (jit-lock-defer-time . 0.2)
    (fringe-mode . (4 . 4))
    (emojify-display-style . unicode))
  "Alist of (SYMBOL . VALUE) settings managed by `cmdr-theme-mode'."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'cmdr-theme)

(defcustom cmdr-theme-lucid-menu-colors t
  "When non-nil, sync Lucid menu Xresources with the active Modus palette."
  :type 'boolean
  :group 'cmdr-theme)

(defcustom cmdr-theme-lucid-xrdb-mode 'async
  "How `cmdr-theme-sync-lucid-menu' runs xrdb on Lucid builds.
`async' starts xrdb as a background process and does not block; `sync'
waits for it to finish.  Has no effect on non-Lucid toolkits, where no
Xresources are merged."
  :type '(choice (const :tag "Background process" async)
                 (const :tag "Wait for xrdb" sync))
  :group 'cmdr-theme)

(defcustom cmdr-theme-defer-in-daemon t
  "When non-nil, defer applying `cmdr-theme-default-theme' in daemon mode.
When enabled in a daemon that has no client frames yet, applying the
default theme waits until the first frame is created."
  :type 'boolean
  :group 'cmdr-theme)

(defcustom cmdr-theme-default-font nil
  "Fallback font when no entry in `cmdr-theme-font-mappings' matches.
May be a font string like \"Source Code Pro-16\", a (FAMILY . SIZE)
cons, a plist (:family FAMILY :size SIZE), or nil to leave fonts unset."
  :type '(choice (const :tag "Unset" nil)
                 string
                 (cons string number)
                 (plist :key-type symbol :value-type sexp))
  :group 'cmdr-theme)

(defcustom cmdr-theme-default-font-family nil
  "Default font family used when a font mapping specifies only a numeric size.
Falls back to the family in `cmdr-theme-default-font' when nil."
  :type '(choice (const :tag "Inherit from default font" nil) string)
  :group 'cmdr-theme)

(defcustom cmdr-theme-font-mappings nil
  "Alist mapping instance, system, or toolkit selectors to font specs.
Keys are evaluated by specificity tier regardless of order:
  0. `(host-instance SYSTEM INSTANCE)' or `(:host-instance SYSTEM INSTANCE)'
  1. `(instance . NAME)', `(:instance . NAME)', or bare string matching
     the Emacs instance name
  2. `(system . NAME)', `(:system . NAME)', or bare string matching the
     system name
  3. `(toolkit . SYM)', `(:toolkit . SYM)', or bare symbol matching the
     GUI toolkit (`lucid', `gtk', `pgtk', `ns', `w32', `x')
  4. `default' or t as an explicit fallback

Values may be a number (font size), a (FAMILY . SIZE) cons, a plist
\(:family FAMILY :size SIZE), or a font string."
  :type '(alist :key-type sexp :value-type sexp)
  :group 'cmdr-theme)

(defvar cmdr-theme--active (bound-and-true-p cmdr-theme-mode)
  "Non-nil after `cmdr-theme-mode' has initialized its managed state.")

(defvar cmdr-theme--saved-settings nil
  "Alist of (SYMBOL . (BOUNDP . VALUE)) saved before `cmdr-theme-mode'.")

(defvar cmdr-theme--synced-xresources nil
  "Alist mapping X display strings to the last merged Xresources payload.")

;;;; Managed variables

(defun cmdr-theme--apply-setting (symbol value)
  "Apply VALUE to managed setting SYMBOL."
  (pcase symbol
    ('fringe-mode
     (if (fboundp 'set-fringe-mode)
         (set-fringe-mode value)
       (set-default symbol value)))
    (_ (set-default symbol value))))

(defun cmdr-theme--save-and-set (symbol value)
  "Record SYMBOL's current binding and set it to VALUE.
Previous bindings are saved only while `cmdr-theme--active' is non-nil."
  (when cmdr-theme--active
    (unless (assq symbol cmdr-theme--saved-settings)
      (push (cons symbol (if (boundp symbol)
                             (cons t (symbol-value symbol))
                           (cons nil nil)))
            cmdr-theme--saved-settings)))
  (cmdr-theme--apply-setting symbol value))

(defun cmdr-theme--revert-settings ()
  "Restore variables saved when `cmdr-theme-mode' was enabled."
  (seq-do (lambda (entry)
            (let ((sym (car entry))
                  (status (cdr entry)))
              (if (car status)
                  (cmdr-theme--apply-setting sym (cdr status))
                (when (and (eq sym 'fringe-mode) (fboundp 'set-fringe-mode))
                  (set-fringe-mode nil))
                (makunbound sym))))
          cmdr-theme--saved-settings)
  (setq cmdr-theme--saved-settings nil))

;;;; System, instance, and toolkit detection

(defun cmdr-theme--instance-name ()
  "Return the current Emacs instance name."
  (cond
   ((fboundp 'sprite-instance-name) (sprite-instance-name))
   ((eq (daemonp) t) "primary")
   ((stringp (daemonp)) (daemonp))
   ((bound-and-true-p sprite-cli-instance-id))
   ((bound-and-true-p sprite-instance-id))
   (t "solo")))

(defun cmdr-theme--system-name ()
  "Return the current system hostname."
  (if (fboundp 'sprite-system-name)
      (sprite-system-name)
    (system-name)))

(defun cmdr-theme--toolkit ()
  "Return the GUI toolkit symbol for this Emacs build, or nil."
  (let ((features (or system-configuration-features ""))
        (options (or system-configuration-options "")))
    (cond
     ((or (string-match-p "\\bLUCID\\b" features)
          (string-match-p "--with-x-toolkit=lucid\\b" options)
          (string-match-p "\\blucid\\b" options))
      'lucid)
     ((or (string-match-p "\\bPGTK\\b" features)
          (string-match-p "--with-pgtk\\b" options))
      'pgtk)
     ((or (string-match-p "\\bGTK[0-9]*\\b" features)
          (string-match-p "--with-x-toolkit=gtk" options)
          (string-match-p "\\bgtk\\b" options))
      'gtk)
     ((or (string-match-p "\\bNS\\b" features)
          (eq system-type 'darwin))
      'ns)
     ((eq system-type 'windows-nt) 'w32)
     ((string-match-p "\\bX11\\b" features) 'x))))

;;;; Font mapping and application

(defun cmdr-theme--spec-family (spec)
  "Extract the font family name from font SPEC, or return nil."
  (cond
   ((and (consp spec) (stringp (car spec))) (car spec))
   ((and (listp spec) (stringp (plist-get spec :family)))
    (plist-get spec :family))
   ((and (stringp spec) (string-match "\\`\\(.+\\)-[0-9.]+\\'" spec))
    (match-string 1 spec))))

(defun cmdr-theme--format-font (spec)
  "Format font SPEC into a font string suitable for `set-frame-font'."
  (cond
   ((null spec) nil)
   ((stringp spec) spec)
   ((numberp spec)
    (let ((family (or cmdr-theme-default-font-family
                      (cmdr-theme--spec-family cmdr-theme-default-font))))
      (unless (and (stringp family) (not (string-empty-p family)))
        (user-error "Cannot resolve font size %s without a default font family" spec))
      (format "%s-%s" family spec)))
   ((and (consp spec) (stringp (car spec)) (numberp (cdr spec)))
    (format "%s-%s" (car spec) (cdr spec)))
   ((and (listp spec) (stringp (plist-get spec :family)) (numberp (plist-get spec :size)))
    (format "%s-%s" (plist-get spec :family) (plist-get spec :size)))
   (t (user-error "Invalid cmdr-theme font spec: %S" spec))))

(defun cmdr-theme--entry-tier (key instance system toolkit)
  "Return specificity tier (0..4) when KEY matches INSTANCE, SYSTEM, or TOOLKIT."
  (pcase key
    ((or 't 'default) 4)
    ((pred stringp)
     (cond ((string-equal key instance) 1)
           ((string-equal key system) 2)))
    ((pred symbolp)
     (when (eq key toolkit) 3))
    (`(,(or 'instance :instance) . ,val)
     (when (equal val instance) 1))
    (`(,(or 'system :system) . ,val)
     (when (equal val system) 2))
    (`(,(or 'toolkit :toolkit) . ,val)
     (when (eq val toolkit) 3))
    (`(,(or 'host-instance :host-instance) ,sys ,inst)
     (when (and (equal sys system) (equal inst instance)) 0))))

(defun cmdr-theme-resolve-font (&optional instance system toolkit)
  "Resolve the configured font string for INSTANCE, SYSTEM, and TOOLKIT.
Defaults to the current Emacs instance, system name, and GUI toolkit.
Returns nil if neither `cmdr-theme-font-mappings' nor
`cmdr-theme-default-font' yields a font."
  (let* ((inst (or instance (cmdr-theme--instance-name)))
         (sys (or system (cmdr-theme--system-name)))
         (tk (or toolkit (cmdr-theme--toolkit)))
         (best-tier nil)
         (best-spec nil))
    (dolist (entry cmdr-theme-font-mappings)
      (when-let* ((tier (cmdr-theme--entry-tier (car entry) inst sys tk)))
        (when (or (null best-tier) (< tier best-tier))
          (setq best-tier tier
                best-spec (cdr entry)))))
    (cmdr-theme--format-font (or best-spec cmdr-theme-default-font))))

(defun cmdr-theme--set-default-frame-font (font)
  "Record FONT as the default font in `default-frame-alist'."
  (let ((cell (assq 'font default-frame-alist)))
    (if cell
        (setcdr cell font)
      (push (cons 'font font) default-frame-alist))))

;;;###autoload
(defun cmdr-theme-apply-font (&optional frame)
  "Apply the resolved `cmdr-theme' font to `default-frame-alist' and FRAME.
When FRAME is nil, apply to all existing graphical frames.  Returns the
applied font string, or nil when no font mapping is configured."
  (interactive)
  (when-let* ((font (cmdr-theme-resolve-font)))
    (cmdr-theme--set-default-frame-font font)
    (if frame
        (when (display-graphic-p frame)
          (set-frame-font font nil (list frame) t))
      (dolist (f (frame-list))
        (when (display-graphic-p f)
          (set-frame-font font nil (list f) t))))
    font))

;;;; Default theme loading

(defun cmdr-theme--modus-theme-p (theme)
  "Return non-nil when THEME is a Modus theme symbol."
  (and (symbolp theme)
       (string-prefix-p "modus-" (symbol-name theme))))

;;;###autoload
(defun cmdr-theme-apply-default-theme ()
  "Apply Modus options and load `cmdr-theme-default-theme'.
Lazy-loads `modus-themes' only when `cmdr-theme-default-theme' is a
Modus theme.  When `cmdr-theme-default-theme' is nil, do nothing."
  (interactive)
  (when-let* ((theme cmdr-theme-default-theme))
    (if (and (cmdr-theme--modus-theme-p theme)
             (require 'modus-themes nil t)
             (fboundp 'modus-themes-select))
        (progn
          (cmdr-theme--save-and-set 'modus-themes-deuteranopia
                                    cmdr-theme-modus-deuteranopia)
          (when cmdr-theme-modus-palette-overrides
            (cmdr-theme--save-and-set 'modus-themes-common-palette-overrides
                                      cmdr-theme-modus-palette-overrides))
          (modus-themes-select theme))
      (load-theme theme t))))

;;;; Lucid Xresources synchronization

(defun cmdr-theme--x11-graphic-frame-p (frame)
  "Return non-nil when FRAME is a live graphical X11 frame."
  (and (frame-live-p frame)
       (display-graphic-p frame)
       (eq (window-system frame) 'x)))

(defun cmdr-theme--lucid-xresources (theme)
  "Build Lucid menu Xresources string from Modus THEME, or nil."
  (when (and (fboundp 'modus-themes-get-color-value)
             theme)
    (let ((colors (seq-map (lambda (key)
                             (let ((val (modus-themes-get-color-value
                                         key t theme)))
                               (and (stringp val) val)))
                           '(bg-mode-line-active fg-mode-line-active
                             bg-hover fg-main fg-dim blue-intense
                             bg-dim))))
      (when (seq-every-p #'stringp colors)
        (pcase-let ((`(,mb-bg ,mb-fg ,hover-bg ,fg ,dim ,blue ,pop-bg) colors))
          (format
           "Emacs*menubar*background: %s
Emacs*menubar*foreground: %s
Emacs*menubar*highlightBackground: %s
Emacs*menubar*highlightForeground: %s
Emacs*menubar*disabledForeground: %s
Emacs*menubar*buttonForeground: %s
Emacs*menubar*shadowThickness: 1
Emacs*popup*background: %s
Emacs*popup*foreground: %s
Emacs*popup*highlightBackground: %s
Emacs*popup*highlightForeground: %s
Emacs*popup*disabledForeground: %s
Emacs*popup*buttonForeground: %s
Emacs*popup*shadowThickness: 1\n"
           mb-bg mb-fg hover-bg fg dim blue
           pop-bg fg hover-bg fg dim blue))))))

(defun cmdr-theme--frame-display (frame)
  "Return the X display string for FRAME, or nil."
  (let ((dpy (or (and (frame-live-p frame) (frame-parameter frame 'display))
                 (getenv "DISPLAY"))))
    (when (and (stringp dpy) (not (string-empty-p dpy)))
      dpy)))

(defun cmdr-theme--merge-xresources (xrdb dpy xresources)
  "Merge XRESOURCES into X display DPY using XRDB executable."
  (let ((args (if dpy (list "-display" dpy "-merge") (list "-merge"))))
    (with-temp-buffer
      (insert xresources)
      (apply #'call-process-region
             (point-min) (point-max) xrdb nil nil nil args))))

;; Records the payload when xrdb starts, so a second call cannot launch a
;; duplicate; the sentinel clears it again if xrdb fails.
(defun cmdr-theme--merge-xresources-async (xrdb dpy xresources key)
  "Start XRDB in the background to merge XRESOURCES into display DPY.
KEY identifies the display in `cmdr-theme--synced-xresources'.  Return
non-nil when the process started."
  (let ((args (if dpy (list "-display" dpy "-merge") (list "-merge"))))
    (condition-case nil
        (let ((proc (make-process
                     :name "cmdr-xrdb"
                     :command (cons xrdb args)
                     :connection-type 'pipe
                     :noquery t
                     :sentinel
                     (lambda (process _event)
                       (when (and (memq (process-status process) '(exit signal))
                                  (not (eql 0 (process-exit-status process))))
                         (setf (alist-get key cmdr-theme--synced-xresources
                                          nil t #'equal)
                               nil))))))
          (process-send-string proc xresources)
          (process-send-eof proc)
          (setf (alist-get key cmdr-theme--synced-xresources nil nil #'equal)
                xresources)
          t)
      (error nil))))

;;;###autoload
(defun cmdr-theme-sync-lucid-menu (&optional frame force)
  "Update Xresources for Lucid menus using the active Modus theme palette.
Only acts on Lucid builds when `modus-themes' is already loaded and an
X11 graphical frame is active (either FRAME, or any live frame when
FRAME is nil).  Does not load `modus-themes'.  When FORCE is non-nil (or
when called interactively), re-merges even if the Xresources payload for
the display is unchanged."
  (interactive (list nil t))
  (when (and cmdr-theme-lucid-menu-colors
             (eq (cmdr-theme--toolkit) 'lucid)
             (featurep 'modus-themes)
             (fboundp 'modus-themes-get-current-theme))
    (let* ((frames (if frame
                       (when (cmdr-theme--x11-graphic-frame-p frame)
                         (list frame))
                     (seq-filter #'cmdr-theme--x11-graphic-frame-p (frame-list))))
           (theme (and frames (modus-themes-get-current-theme)))
           (xresources (and theme (cmdr-theme--lucid-xresources theme)))
           (xrdb (and xresources (executable-find "xrdb"))))
      (when xrdb
        (let ((displays (seq-uniq (seq-map #'cmdr-theme--frame-display frames)))
              (merged nil))
          (dolist (dpy displays)
            (let ((key (or dpy :default)))
              (when (or force
                        (not (equal (cdr (assoc key cmdr-theme--synced-xresources))
                                    xresources)))
                (if (eq cmdr-theme-lucid-xrdb-mode 'sync)
                    (when (eql 0 (cmdr-theme--merge-xresources xrdb dpy xresources))
                      (setf (alist-get key cmdr-theme--synced-xresources nil nil #'equal)
                            xresources)
                      (setq merged t))
                  (when (cmdr-theme--merge-xresources-async xrdb dpy xresources key)
                    (setq merged t))))))
          merged)))))

;;;; Mode hooks and lifecycle

(defun cmdr-theme--daemon-without-frame-p ()
  "Return non-nil when running in a daemon with only the initial frame."
  (and (daemonp) (not (cdr (frame-list)))))

(defun cmdr-theme--apply-default-theme-on-frame (&optional _frame)
  "Apply `cmdr-theme-default-theme' once when the first frame is created."
  (remove-hook 'after-make-frame-functions
               #'cmdr-theme--apply-default-theme-on-frame)
  (when cmdr-theme-mode
    (cmdr-theme-apply-default-theme)))

(defun cmdr-theme--setup-frame (frame)
  "Apply `cmdr-theme' font and Lucid menu colors to FRAME."
  (when (display-graphic-p frame)
    (cmdr-theme-apply-font frame))
  (when cmdr-theme-lucid-menu-colors
    (cmdr-theme-sync-lucid-menu frame)))

(defun cmdr-theme--after-enable-theme (&optional theme)
  "Sync Lucid menu colors after THEME is enabled."
  (when (and cmdr-theme-lucid-menu-colors
             (not (eq theme 'user)))
    (cmdr-theme-sync-lucid-menu)))

;;;###autoload
(define-minor-mode cmdr-theme-mode
  "Global minor mode managing theme defaults, frame tuning, and fonts."
  :global t
  :group 'cmdr-theme
  (cond
   ((and cmdr-theme-mode (not cmdr-theme--active))
    (setq cmdr-theme--active t)
    (condition-case err
        (progn
          (seq-do (lambda (pair)
                    (cmdr-theme--save-and-set (car pair) (cdr pair)))
                  cmdr-theme-managed-settings)
          (add-hook 'after-make-frame-functions #'cmdr-theme--setup-frame)
          (add-hook 'enable-theme-functions #'cmdr-theme--after-enable-theme)
          (if (and cmdr-theme-defer-in-daemon
                   (cmdr-theme--daemon-without-frame-p))
              (add-hook 'after-make-frame-functions
                        #'cmdr-theme--apply-default-theme-on-frame -10)
            (cmdr-theme-apply-default-theme))
          (cmdr-theme-apply-font)
          (when cmdr-theme-lucid-menu-colors
            (cmdr-theme-sync-lucid-menu)))
      (error
       (cmdr-theme-mode -1)
       (signal (car err) (cdr err)))))
   ((and (not cmdr-theme-mode) cmdr-theme--active)
    (remove-hook 'after-make-frame-functions
                 #'cmdr-theme--apply-default-theme-on-frame)
    (remove-hook 'after-make-frame-functions #'cmdr-theme--setup-frame)
    (remove-hook 'enable-theme-functions #'cmdr-theme--after-enable-theme)
    (cmdr-theme--revert-settings)
    (setq cmdr-theme--synced-xresources nil)
    (setq cmdr-theme--active nil))))

(provide 'cmdr-theme)
;;; cmdr-theme.el ends here
