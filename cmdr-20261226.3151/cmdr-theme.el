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

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function modus-themes-get-current-theme "modus-themes" ())
(declare-function modus-themes-get-color-value "modus-themes"
                  (color &optional with-overrides theme))
(declare-function modus-themes--get-theme-palette-subr "modus-themes"
                  (theme with-overrides with-user-palette))
(declare-function modus-themes-select "modus-themes" (theme))
(declare-function sprite-state-root "sprite" ())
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
  "When non-nil, sync Lucid X widgets with the active Modus palette."
  :type 'boolean
  :group 'cmdr-theme)

(defcustom cmdr-theme-lucid-widget-font "Source Code Pro-13"
  "Fontconfig font name for Lucid menus and widget Xresources.
Independent of buffer fonts selected by `cmdr-theme-font-mappings'."
  :type 'string
  :group 'cmdr-theme)

(defcustom cmdr-theme-lucid-xrdb-mode 'async
  "How `cmdr-theme-sync-lucid-menu' runs xrdb on Lucid builds.
`async' starts xrdb as a background process and does not block; `sync'
waits for it to finish.  Has no effect on non-Lucid toolkits, where no
Xresources are merged."
  :type '(choice (const :tag "Background process" async)
                 (const :tag "Wait for xrdb" sync))
  :group 'cmdr-theme)

;;;###autoload
(defcustom cmdr-theme-compile nil
  "When non-nil, load a compiled copy of `cmdr-theme-default-theme'.
The copy holds the resolved face and variable specs as literals, plus the
Lucid Xresources payload, so enabling the theme neither loads
`modus-themes' nor evaluates its face specs.  A missing or stale copy
falls back to building the theme normally and is regenerated in the
background, like `package-quickstart'.  See `cmdr-theme-compile-now'."
  :type 'boolean
  :group 'cmdr-theme)

(defcustom cmdr-theme-compile-directory
  (if (fboundp 'sprite-state-root)
      (sprite-state-root)
    (expand-file-name "state/" user-emacs-directory))
  "Directory holding the compiled theme written by `cmdr-theme-compile-now'.
By default it is the state directory under `user-emacs-directory', next
to the package quickstart file, as named by `sprite-state-root' when
sprite is available."
  :type 'directory
  :group 'cmdr-theme)

(defcustom cmdr-theme-compile-delay 20
  "Idle seconds before a missing or stale compiled theme is regenerated."
  :type 'number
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

(defcustom cmdr-theme-bold-comint-input t
  "When non-nil, style `comint-highlight-input' as bold.
Modus themes inherit `comint-highlight-input' from
`modus-themes-bold', which drops bold weight unless
`modus-themes-bold-constructs' is enabled."
  :type 'boolean
  :group 'cmdr-theme)

(defcustom cmdr-theme-style-buttons t
  "When non-nil, apply Modus-inspired flat styling to button faces.
Styles `button', `custom-button', `custom-button-mouse', and
`custom-button-pressed' using colors from the active Modus palette (or
semantic face fallbacks when no Modus palette is available), avoiding
underlined link styling and 3D bevels while keeping line height stable."
  :type 'boolean
  :group 'cmdr-theme)

(defvar cmdr-theme--active (bound-and-true-p cmdr-theme-mode)
  "Non-nil after `cmdr-theme-mode' has initialized its managed state.")

(defvar cmdr-theme--saved-settings nil
  "Alist of (SYMBOL . (BOUNDP . VALUE)) saved before `cmdr-theme-mode'.")

(defvar cmdr-theme--saved-comint-input-override nil
  "Cons (t . SPEC) holding saved `comint-highlight-input' override, or nil.")

(defvar cmdr-theme--saved-button-overrides nil
  "Alist of (FACE . SPEC) holding saved button `face-override-spec' values.")

(defvar cmdr-theme--saved-menu-override nil
  "Cons (t . SPEC) holding saved `menu' `face-override-spec', or nil.")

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

;;;; Compiled theme

(defconst cmdr-theme--compiled-format 5
  "Version of the compiled theme layout, part of its staleness key.")

(defvar cmdr-theme--compile-timer nil
  "Pending idle timer that regenerates the compiled theme.")

(defvar cmdr-theme--compile-process nil
  "Background process generating the compiled theme, if any.")

(defun cmdr-theme--compiled-name (theme)
  "Return the symbol naming the compiled copy of THEME."
  (intern (format "cmdr-compiled-%s" theme)))

(defun cmdr-theme--compiled-file (theme &optional compiled)
  "Return the source file of THEME's compiled copy, or its .elc if COMPILED."
  (expand-file-name (format "%s-theme.el%s" (cmdr-theme--compiled-name theme)
                            (if compiled "c" ""))
                    cmdr-theme-compile-directory))

(defun cmdr-theme--modus-version ()
  "Return a string identifying the installed `modus-themes'."
  (or (when-let* ((lib (locate-library "modus-themes")))
        (file-name-directory (file-truename lib)))
      (if-let* (((bound-and-true-p package-alist))
                (desc (cadr (assq 'modus-themes package-alist)))
                ((fboundp 'package-desc-version)))
          (format "%S" (package-desc-version desc))
        emacs-version)))

(defun cmdr-theme--compiled-key (theme)
  "Return the staleness key of THEME's compiled copy.
It covers everything that changes the resolved faces."
  (list cmdr-theme--compiled-format theme
        cmdr-theme-modus-deuteranopia
        cmdr-theme-modus-palette-overrides
        (when (cmdr-theme--modus-theme-p theme)
          (cmdr-theme--modus-version))))

(defun cmdr-theme--apply-modus-options ()
  "Apply Modus theme options so interactive theme reloads keep overrides."
  (cmdr-theme--save-and-set 'modus-themes-deuteranopia
                            cmdr-theme-modus-deuteranopia)
  (when cmdr-theme-modus-palette-overrides
    (cmdr-theme--save-and-set 'modus-themes-common-palette-overrides
                              cmdr-theme-modus-palette-overrides)))

(defun cmdr-theme--build-theme (theme)
  "Build THEME the normal way, loading `modus-themes' for a Modus theme."
  (if (and (cmdr-theme--modus-theme-p theme)
           (require 'modus-themes nil t)
           (fboundp 'modus-themes-select))
      (progn
        (cmdr-theme--apply-modus-options)
        (modus-themes-select theme))
    (load-theme theme t)))

(defun cmdr-theme--compiled-deffaces (face-specs)
  "Return `custom-declare-face' forms for theme-defined faces in FACE-SPECS.
Built-in Emacs faces under `lisp/' are omitted because they already exist;
helper faces defined by the theme library itself (such as `modus-themes-*')
must exist before `custom-theme-set-faces' so `:inherit' resolves without
loading the theme library."
  (let ((lisp-dir (file-truename (expand-file-name "../lisp/" data-directory))))
    (thread-last
      face-specs
      (seq-map (lambda (form) (car (cadr form))))
      (seq-filter (lambda (face)
                    (and (facep face)
                         (let ((file (symbol-file face 'defface)))
                           (not (and file
                                     (string-prefix-p lisp-dir
                                                      (file-truename file))))))))
      (seq-map (lambda (face)
                 `(unless (facep ',face)
                    (custom-declare-face
                     ',face nil "Face defined by compiled theme."
                     :group 'faces)))))))

(defun cmdr-theme--compiled-palette (theme)
  "Return resolved (KEY . COLOR) palette alist for Modus THEME, or nil."
  (when (and (cmdr-theme--modus-theme-p theme)
             (fboundp 'modus-themes--get-theme-palette-subr)
             (fboundp 'modus-themes-get-color-value))
    (let ((palette (modus-themes--get-theme-palette-subr theme :with-overrides :with-user-palette))
          (result nil))
      (dolist (entry palette)
        (let ((key (car entry)))
          (when (symbolp key)
            (let ((val (modus-themes-get-color-value key t theme)))
              (when (stringp val)
                (push (cons key val) result))))))
      (nreverse result))))

;;;###autoload
(defun cmdr-theme-get-color (color &optional theme)
  "Return hex color string for semantic COLOR from active or compiled theme.
Checks the compiled theme's embedded palette first so callers need not load
`modus-themes', then falls back to `modus-themes-get-color-value' when loaded.
Optional THEME names a Modus theme; otherwise uses the active theme."
  (let ((palette (if theme
                     (get (cmdr-theme--compiled-name theme) 'cmdr-theme-palette)
                   (seq-some (lambda (th) (get th 'cmdr-theme-palette))
                             custom-enabled-themes))))
    (or (cdr (assq color palette))
        (when (and (featurep 'modus-themes)
                   (fboundp 'modus-themes-get-color-value))
          (let ((val (modus-themes-get-color-value color t theme)))
            (and (stringp val) val))))))

(defun cmdr-theme--compiled-forms (theme)
  "Return the forms of THEME's compiled copy, from its loaded settings."
  (let* ((name (cmdr-theme--compiled-name theme))
         (settings (reverse (get theme 'theme-settings)))
         (specs (lambda (kind)
                  (thread-last settings
                               (seq-filter (lambda (entry) (eq (car entry) kind)))
                               (seq-map (lambda (entry)
                                          (list 'quote (list (nth 1 entry)
                                                             (nth 3 entry))))))))
         (face-specs (funcall specs 'theme-face)))
    `((deftheme ,name ,(format "Compiled copy of `%s' made by cmdr-theme." theme))
      ,@(cmdr-theme--compiled-deffaces face-specs)
      (custom-theme-set-faces ',name ,@face-specs)
      (custom-theme-set-variables ',name ,@(funcall specs 'theme-value))
      (put ',name 'cmdr-theme-key ',(cmdr-theme--compiled-key theme))
      (put ',name 'cmdr-theme-palette ',(cmdr-theme--compiled-palette theme))
      (put ',name 'cmdr-theme-xresources
           ,(cmdr-theme--lucid-xresources theme))
      (provide-theme ',name))))

;;;###autoload
(defun cmdr-theme-compile-theme (&optional theme)
  "Build THEME and write its compiled copy to `cmdr-theme-compile-directory'.
THEME defaults to `cmdr-theme-default-theme'.  Run in this Emacs, so this
loads `modus-themes' here; `cmdr-theme-compile-now' does it in a
subprocess instead.  Files are written to a temporary directory and moved
into place, so a reader never sees a partial theme.  Return the path of
the compiled file."
  (interactive)
  (require 'bytecomp)
  (let ((theme (or theme cmdr-theme-default-theme)))
    (unless theme
      (user-error "No `cmdr-theme-default-theme' to compile"))
    (let* ((dir (file-name-as-directory cmdr-theme-compile-directory))
           (tmp (progn (make-directory dir t)
                       (make-temp-file (expand-file-name ".build-" dir) t)))
           (source (expand-file-name (file-name-nondirectory
                                      (cmdr-theme--compiled-file theme))
                                     tmp)))
      (unwind-protect
          (progn
            (cmdr-theme--build-theme theme)
            (with-temp-file source
              (insert (format ";;; %s --- generated by cmdr-theme -*- lexical-binding: t; -*-\n"
                              (file-name-nondirectory source))
                      ";;; Code:\n")
              (let ((print-length nil)
                    (print-level nil))
                (seq-do (lambda (form) (prin1 form (current-buffer)) (insert "\n"))
                        (cmdr-theme--compiled-forms theme))))
            (let ((byte-compile-warnings nil)
                  (byte-compile-verbose nil))
              (unless (byte-compile-file source)
                (error "Could not compile %s" source)))
            (rename-file source (cmdr-theme--compiled-file theme) t)
            (rename-file (concat source "c") (cmdr-theme--compiled-file theme t) t)
            (cmdr-theme--compiled-file theme t))
        (delete-directory tmp t)))))

(defun cmdr-theme--compile-form (theme)
  "Return the form a subprocess evaluates to compile THEME."
  `(progn
     (setq load-path ',load-path)
     (setq cmdr-theme-default-theme ',theme)
     (setq cmdr-theme-compile-directory ,cmdr-theme-compile-directory)
     (setq cmdr-theme-modus-deuteranopia ,cmdr-theme-modus-deuteranopia)
     (setq cmdr-theme-modus-palette-overrides
           ',cmdr-theme-modus-palette-overrides)
     (require 'cmdr-theme)
     (cmdr-theme-compile-theme ',theme)))

(defun cmdr-theme--compile-sentinel (process _event)
  "Report the result of the compile PROCESS once it exits."
  (unless (process-live-p process)
    (setq cmdr-theme--compile-process nil)
    (message (if (eql 0 (process-exit-status process))
                 "cmdr-theme: compiled theme updated"
               "cmdr-theme: compiling theme failed; see *cmdr-theme-compile*"))))

;;;###autoload
(defun cmdr-theme-compile-now (&optional synchronously)
  "Regenerate the compiled copy of `cmdr-theme-default-theme'.
It runs in a background Emacs subprocess so the session never blocks;
with prefix argument SYNCHRONOUSLY, run in this Emacs and wait.  Do
nothing when a compile is already running."
  (interactive "P")
  (when-let* ((theme cmdr-theme-default-theme))
    (cond
     (synchronously
      (cmdr-theme-compile-theme theme))
     ((process-live-p cmdr-theme--compile-process)
      nil)
     (t
      (setq cmdr-theme--compile-process
            (make-process
             :name "cmdr-theme-compile"
             :buffer (get-buffer-create "*cmdr-theme-compile*")
             :command (list (expand-file-name invocation-name invocation-directory)
                            "-Q" "--batch" "--eval"
                            (prin1-to-string (cmdr-theme--compile-form theme)))
             :noquery t
             :sentinel #'cmdr-theme--compile-sentinel))))))

(defun cmdr-theme--schedule-compile ()
  "Regenerate the compiled theme once Emacs has been idle for a while."
  (unless (or (timerp cmdr-theme--compile-timer)
              (process-live-p cmdr-theme--compile-process))
    (setq cmdr-theme--compile-timer
          (run-with-idle-timer cmdr-theme-compile-delay nil
                               #'cmdr-theme--run-scheduled-compile))))

(defun cmdr-theme--run-scheduled-compile ()
  "Clear the compile timer and start `cmdr-theme-compile-now'."
  (setq cmdr-theme--compile-timer nil)
  (cmdr-theme-compile-now))

(defun cmdr-theme--load-compiled (theme)
  "Enable the compiled copy of THEME and return non-nil, or return nil.
The copy is rejected when it is missing, unreadable, or its key no longer
matches `cmdr-theme--compiled-key'; a rejected copy is forgotten."
  (let ((name (cmdr-theme--compiled-name theme))
        (elc (cmdr-theme--compiled-file theme t)))
    (when (file-exists-p elc)
      (condition-case err
          (progn
            (load elc nil t t)
            (cond
             ((equal (get name 'cmdr-theme-key) (cmdr-theme--compiled-key theme))
              (seq-do #'disable-theme (remq name (copy-sequence custom-enabled-themes)))
              (enable-theme name)
              (when (boundp 'modus-themes-after-load-theme-hook)
                (run-hooks 'modus-themes-after-load-theme-hook))
              t)
             (t
              (setq custom-known-themes (delq name custom-known-themes))
              (put name 'theme-settings nil)
              nil)))
        (error
         (message "cmdr-theme: ignoring compiled theme: %s" (error-message-string err))
         nil)))))

;;;###autoload
(defun cmdr-theme-apply-default-theme ()
  "Apply Modus options and load `cmdr-theme-default-theme'.
Lazy-loads `modus-themes' only when `cmdr-theme-default-theme' is a
Modus theme.  With `cmdr-theme-compile', prefer a fresh compiled copy,
which needs no `modus-themes' at all; otherwise build the theme and
schedule the copy to be regenerated.  When `cmdr-theme-default-theme' is
nil, do nothing."
  (interactive)
  (when-let* ((theme cmdr-theme-default-theme))
    (when (cmdr-theme--modus-theme-p theme)
      (cmdr-theme--apply-modus-options))
    (unless (and cmdr-theme-compile (cmdr-theme--load-compiled theme))
      (cmdr-theme--build-theme theme)
      (when cmdr-theme-compile
        (cmdr-theme--schedule-compile)))))

;;;; Lucid Xresources synchronization

(defun cmdr-theme--x11-graphic-frame-p (frame)
  "Return non-nil when FRAME is a live graphical X11 frame."
  (and (frame-live-p frame)
       (display-graphic-p frame)
       (eq (window-system frame) 'x)))

(defun cmdr-theme--lucid-xresources (theme)
  "Build Lucid widget Xresources string from Modus THEME, or nil.
Covers menubar, pop-up/drop-down menus (`XlwMenu'), dialogs, dialog
buttons, and scrollbars (`Xaw3d') using Modus palette colors aligned
with `corfu' and flat button styling."
  (when (and (fboundp 'modus-themes-get-color-value) theme)
    (let* ((keys '(bg-popup bg-dim bg-completion bg-active
                   fg-main fg-dim fg-alt))
           (colors (seq-map (lambda (key)
                              (let ((val (modus-themes-get-color-value
                                          key t theme)))
                                (and (stringp val) val)))
                            keys)))
      (when (seq-every-p #'stringp colors)
        (pcase-let ((`(,pop-bg ,dim-bg ,sel-bg ,border
                       ,fg ,dim ,alt-fg)
                     colors))
          (let* ((menu-props
                  `(("background" . ,pop-bg)
                    ("foreground" . ,fg)
                    ("highlightBackground" . ,sel-bg)
                    ("highlightForeground" . ,fg)
                    ("disabledForeground" . ,dim)
                    ("buttonForeground" . ,alt-fg)
                    ("borderColor" . ,border)
                    ("topShadowColor" . ,border)
                    ("bottomShadowColor" . ,border)
                    ("borderThickness" . "1")
                    ("horizontalSpacing" . "4")
                    ("verticalSpacing" . "3")
                    ("shadowThickness" . "0")))
                 (dialog-props
                  `(("background" . ,pop-bg)
                    ("foreground" . ,fg)
                    ("borderColor" . ,border)
                    ("topShadowPixel" . ,border)
                    ("bottomShadowPixel" . ,border)
                    ("shadowWidth" . "0")
                    ("beNiceToColormap" . "false")))
                 (command-props
                  `(("background" . ,dim-bg)
                    ("foreground" . ,fg)
                    ("borderColor" . ,border)
                    ("topShadowPixel" . ,border)
                    ("bottomShadowPixel" . ,border)
                    ("shadowWidth" . "0")
                    ("highlightThickness" . "1")))
                 (scrollbar-props
                  `(("background" . ,dim-bg)
                    ("foreground" . ,dim)
                    ("borderColor" . ,border)
                    ("topShadowPixel" . ,border)
                    ("bottomShadowPixel" . ,border)
                    ("shadowWidth" . "1")
                    ("beNiceToColormap" . "false")))
                 (blocks
                  `(("Emacs.pane.menubar." . ,menu-props)
                    ("Emacs*menubar*" . ,menu-props)
                    ("Emacs.menu.popup." . ,menu-props)
                    ("Emacs*menu*" . ,menu-props)
                    ("Emacs*popup*" . ,menu-props)
                    ("Emacs*XlwMenu*" . ,menu-props)
                    ("Emacs*dialog*" . ,dialog-props)
                    ("Emacs*dialog*Command*" . ,command-props)
                    ("Emacs*Scrollbar*" . ,scrollbar-props)
                    ("Emacs." . (("scrollBarBackground" . ,dim-bg)
                                 ("scrollBarForeground" . ,dim))))))
            (mapconcat
             (lambda (block)
               (let ((prefix (car block)))
                 (mapconcat
                  (lambda (prop)
                    (format "%s%s: %s\n" prefix (car prop) (cdr prop)))
                  (cdr block) "")))
             blocks "")))))))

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

(defun cmdr-theme--lucid-font-xresources ()
  "Build Lucid font Xresources using `cmdr-theme-lucid-widget-font'."
  (mapconcat (lambda (prefix)
               (format "%sfont: %s\n" prefix cmdr-theme-lucid-widget-font))
             '("Emacs.pane.menubar." "Emacs*menubar*"
               "Emacs.menu.popup." "Emacs*menu*"
               "Emacs*popup*" "Emacs*XlwMenu*"
               "Emacs*dialog*")
             ""))

(defun cmdr-theme--lucid-payload ()
  "Return the Xresources string for the active theme, or nil.
A compiled theme carries its own payload, so `modus-themes' is not needed;
otherwise use it only when it is already loaded.  Appends widget font
rules dynamically so compiled themes respect the current setting."
  (when-let* ((base (or (seq-some (lambda (theme)
                                    (get theme 'cmdr-theme-xresources))
                                  custom-enabled-themes)
                        (when (and (featurep 'modus-themes)
                                   (fboundp 'modus-themes-get-current-theme))
                          (cmdr-theme--lucid-xresources
                           (modus-themes-get-current-theme))))))
    (if-let* ((font-rules (cmdr-theme--lucid-font-xresources)))
        (concat base font-rules)
      base)))

;;;###autoload
(defun cmdr-theme-sync-lucid-menu (&optional frame force)
  "Update Xresources for Lucid menus using the active Modus theme palette.
Only acts on Lucid builds when an X11 graphical frame is active (either
FRAME, or any live frame when FRAME is nil) and a palette is available: a
compiled theme's own, or that of `modus-themes' when already loaded.  Does
not load `modus-themes'.  When FORCE is non-nil (or
when called interactively), re-merges even if the Xresources payload for
the display is unchanged."
  (interactive (list nil t))
  (when (and cmdr-theme-lucid-menu-colors
             (eq (cmdr-theme--toolkit) 'lucid))
    (let* ((frames (if frame
                       (when (cmdr-theme--x11-graphic-frame-p frame)
                         (list frame))
                     (seq-filter #'cmdr-theme--x11-graphic-frame-p (frame-list))))
           (xresources (and frames (cmdr-theme--lucid-payload)))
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

(defun cmdr-theme--set-face-override (face spec)
  "Set FACE's `face-override-spec' to SPEC and recalculate on live frames."
  (put face 'face-override-spec spec)
  (when (facep face)
    (face-spec-recalc face nil)
    (dolist (frame (frame-list))
      (when (frame-live-p frame)
        (face-spec-recalc face frame)))))

(defun cmdr-theme--apply-comint-input-face ()
  "Override `comint-highlight-input' to use bold weight when configured."
  (when cmdr-theme-bold-comint-input
    (unless cmdr-theme--saved-comint-input-override
      (setq cmdr-theme--saved-comint-input-override
            (cons t (get 'comint-highlight-input 'face-override-spec))))
    (cmdr-theme--set-face-override 'comint-highlight-input '((t :weight bold)))))

(defun cmdr-theme--restore-comint-input-face ()
  "Restore `comint-highlight-input' `face-override-spec' saved on enable."
  (when cmdr-theme--saved-comint-input-override
    (cmdr-theme--set-face-override
     'comint-highlight-input
     (cdr cmdr-theme--saved-comint-input-override))
    (setq cmdr-theme--saved-comint-input-override nil)))

(cl-defun cmdr-theme--flat-button-spec (&key background foreground border-color inherit)
  "Build a flat button face override spec with optional palette colors.
Uses BACKGROUND, FOREGROUND, and BORDER-COLOR when given, or INHERIT for
semantic fallback faces."
  (let ((box (if border-color
                 (list :line-width '(-1 . -1) :color border-color :style 'flat-button)
               '(:line-width (-1 . -1) :style flat-button)))
        (attrs nil))
    (when inherit
      (setq attrs (append attrs (list :inherit inherit))))
    (when background
      (setq attrs (append attrs (list :background background))))
    (when foreground
      (setq attrs (append attrs (list :foreground foreground))))
    (list (append '(t) attrs (list :box box :underline nil)))))

(defun cmdr-theme--button-face-specs ()
  "Build Modus-inspired `face-override-spec' alist for button faces.
Uses colors from `cmdr-theme-get-color' when a Modus palette is available,
otherwise falls back to semantic faces with zero hardcoded hex colors."
  (let ((bg (or (cmdr-theme-get-color 'bg-dim)
                (cmdr-theme-get-color 'bg-inactive)))
        (fg (or (cmdr-theme-get-color 'blue-intense)
                (cmdr-theme-get-color 'fg-main)))
        (fg-main (cmdr-theme-get-color 'fg-main))
        (border (or (cmdr-theme-get-color 'border)
                    (cmdr-theme-get-color 'fg-dim)))
        (hover-bg (cmdr-theme-get-color 'bg-hover))
        (active-bg (cmdr-theme-get-color 'bg-active)))
    (if (and bg fg border)
        `((button . ,(cmdr-theme--flat-button-spec
                      :background bg :foreground fg :border-color border))
          (custom-button . ,(cmdr-theme--flat-button-spec
                             :background bg :foreground (or fg-main fg)
                             :border-color border))
          (custom-button-mouse . ,(cmdr-theme--flat-button-spec
                                   :background (or hover-bg bg)
                                   :foreground (or fg-main fg)
                                   :border-color fg))
          (custom-button-pressed . ,(cmdr-theme--flat-button-spec
                                     :background (or active-bg hover-bg bg)
                                     :foreground (or fg-main fg)
                                     :border-color fg)))
      `((button . ,(cmdr-theme--flat-button-spec :inherit 'mode-line-inactive))
        (custom-button . ,(cmdr-theme--flat-button-spec :inherit 'mode-line-inactive))
        (custom-button-mouse . ,(cmdr-theme--flat-button-spec :inherit 'highlight))
        (custom-button-pressed . ,(cmdr-theme--flat-button-spec
                                   :inherit 'mode-line-active))))))

(defun cmdr-theme--apply-button-faces ()
  "Apply Modus-inspired flat button face overrides when configured."
  (when cmdr-theme-style-buttons
    (seq-do (lambda (entry)
              (let ((face (car entry))
                    (spec (cdr entry)))
                (unless (assq face cmdr-theme--saved-button-overrides)
                  (push (cons face (get face 'face-override-spec))
                        cmdr-theme--saved-button-overrides))
                (cmdr-theme--set-face-override face spec)))
            (cmdr-theme--button-face-specs))))

(defun cmdr-theme--restore-button-faces ()
  "Restore button `face-override-spec' values saved on enable."
  (seq-do (lambda (entry)
            (cmdr-theme--set-face-override (car entry) (cdr entry)))
          cmdr-theme--saved-button-overrides)
  (setq cmdr-theme--saved-button-overrides nil))

(defun cmdr-theme--apply-menu-face ()
  "Align the `menu' face with `bg-popup'/`fg-main' on Lucid builds.
Emacs writes the `menu' face into the in-process X resource database
under the instance name, which overrides class-based `Emacs*' rules.
Matching `bg-popup' and `fg-main' keeps popup menus aligned with
`corfu-default' even in already-running sessions."
  (when (and cmdr-theme-lucid-menu-colors
             (eq (cmdr-theme--toolkit) 'lucid))
    (when-let* ((bg (cmdr-theme-get-color 'bg-popup))
                (fg (cmdr-theme-get-color 'fg-main)))
      (unless cmdr-theme--saved-menu-override
        (setq cmdr-theme--saved-menu-override
              (cons t (get 'menu 'face-override-spec))))
      (cmdr-theme--set-face-override
       'menu
       `((t :background ,bg :foreground ,fg :inverse-video unspecified
            :font ,cmdr-theme-lucid-widget-font)))
      ;; `face-spec-recalc' alone does not refresh Emacs's in-process
      ;; Xrm database for `pane.menubar' / `menu.popup'; calling
      ;; `set-face-attribute' per live X11 frame does.
      (when (facep 'menu)
        (seq-do
         (lambda (frame)
           (when (cmdr-theme--x11-graphic-frame-p frame)
             (set-face-attribute 'menu frame
                                 :background bg
                                 :foreground fg
                                 :font cmdr-theme-lucid-widget-font
                                 :inverse-video 'unspecified)))
         (frame-list))))))

(defun cmdr-theme--restore-menu-face ()
  "Restore `menu' `face-override-spec' saved on enable."
  (when cmdr-theme--saved-menu-override
    (cmdr-theme--set-face-override
     'menu
     (cdr cmdr-theme--saved-menu-override))
    (setq cmdr-theme--saved-menu-override nil)))

(defun cmdr-theme--after-enable-theme (&optional theme)
  "Sync button styling and Lucid menu colors after THEME is enabled."
  (when (and cmdr-theme-mode (not (eq theme 'user)))
    (cmdr-theme--apply-button-faces)
    (when cmdr-theme-lucid-menu-colors
      (cmdr-theme--apply-menu-face)
      (cmdr-theme-sync-lucid-menu))))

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
          (cmdr-theme--apply-comint-input-face)
          (cmdr-theme--apply-button-faces)
          (cmdr-theme-apply-font)
          (when cmdr-theme-lucid-menu-colors
            (cmdr-theme--apply-menu-face)
            (cmdr-theme-sync-lucid-menu)))
      (error
       (cmdr-theme-mode -1)
       (signal (car err) (cdr err)))))
   ((and (not cmdr-theme-mode) cmdr-theme--active)
    (remove-hook 'after-make-frame-functions
                 #'cmdr-theme--apply-default-theme-on-frame)
    (remove-hook 'after-make-frame-functions #'cmdr-theme--setup-frame)
    (remove-hook 'enable-theme-functions #'cmdr-theme--after-enable-theme)
    (cmdr-theme--restore-menu-face)
    (cmdr-theme--restore-button-faces)
    (cmdr-theme--restore-comint-input-face)
    (cmdr-theme--revert-settings)
    (setq cmdr-theme--synced-xresources nil)
    (setq cmdr-theme--active nil))))

(provide 'cmdr-theme)
;;; cmdr-theme.el ends here
