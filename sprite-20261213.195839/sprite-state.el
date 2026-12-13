;;; sprite-state.el --- Opt-in instance state and desktop lifecycle -*- lexical-binding: t; -*-

;; Author: Sam Kleinman
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; URL: https://github.com/tychoish/sprite
;; Keywords: convenience

;;; Commentary:
;; Configure selected state paths and file locks early with
;; `sprite-state-configure'.  Independently opt into desktop persistence with
;; `sprite-state-desktop-enabled' and enable `sprite-state-global-mode' at the
;; desired restore point.  No optional package is required by these mappings.

;;; Code:

(require 'sprite)
(require 'seq)
(require 'cl-lib)

;;;###autoload
(cl-defun sprite-state-load-site-conf
    (&key name (directory (expand-file-name "user" user-emacs-directory)))
  "Require the configuration feature NAME from DIRECTORY.
NAME is a nonempty string naming a feature and its file, without extension.
DIRECTORY defaults to user/ under `user-emacs-directory' and is added to
`load-path'.  Return the feature symbol.  Already provided features are
not loaded again.  Missing files and errors in configuration are reported."
  (unless (and (stringp name) (not (equal name ""))
               (equal name (file-name-nondirectory name)))
    (user-error "Configuration name must be a nonempty file basename"))
  (let ((directory (expand-file-name directory)))
    (add-to-list 'load-path directory)
    (require (intern name) (expand-file-name name directory))))

;;;###autoload
(defun sprite-state-load-site-conf-from-directory (&optional directory)
  "Require every .el configuration feature in DIRECTORY, in filename order.
DIRECTORY defaults to user/ under `user-emacs-directory'.  Each file must
provide the feature matching its basename.  Add DIRECTORY to `load-path'
and skip already provided features.  Report missing directories and errors
in configuration to the caller."
  (let ((directory (expand-file-name
                    (or directory (expand-file-name "user" user-emacs-directory)))))
    (add-to-list 'load-path directory)
    (seq-do (lambda (file)
              (sprite-state-load-site-conf
               :name (file-name-sans-extension (file-name-nondirectory file))
               :directory directory))
            (directory-files directory t "\\.el\\'"))))

(defgroup sprite-state nil
  "Opt-in state persistence for sprite instances."
  :group 'convenience)

(defcustom sprite-state-mappings nil
  "Alist mapping state variable symbols to instance-scoped relative names.
Call `sprite-state-configure' before the relevant packages initialize.
No mappings are enabled by default; selecting one does not load its package."
  :type '(alist :key-type symbol :value-type string)
  :group 'sprite-state)

(defcustom sprite-state-locks-enabled nil
  "When non-nil, `sprite-state-configure' sets up instance file locks."
  :type 'boolean
  :group 'sprite-state)

(defcustom sprite-state-auto-save-enabled nil
  "When non-nil, `sprite-state-configure' sets up instance auto-save.
This also sets up instance backup paths."
  :type 'boolean
  :group 'sprite-state)

(defcustom sprite-state-desktop-enabled nil
  "When non-nil, `sprite-state-global-mode' persists named instance desktops.
Set this before enabling the mode.  Solo instances never restore or save."
  :type 'boolean
  :group 'sprite-state)

(defcustom sprite-state-desktop-deferred nil
  "When non-nil, start desktop explicitly with `sprite-state-start-desktop'.
The state mode may then start history before restoring the desktop."
  :type 'boolean :group 'sprite-state)

(defcustom sprite-state-desktop-restore-style 'eager
  "Style used to restore desktop sessions.
When `eager', restore all buffers synchronously using `desktop-read'.
When `staged', restore eager set first and stage the rest asynchronously
with `sprite-desktop-read'."
  :type '(choice (const :tag "Eager (synchronous)" eager)
                 (const :tag "Staged (asynchronous)" staged))
  :group 'sprite-state)

(defcustom sprite-state-desktop-idle-interval 120
  "Idle seconds between desktop save checks.
Set before enabling `sprite-state-global-mode'; changes take effect when
it is next enabled."
  :type 'natnum
  :group 'sprite-state)

(defcustom sprite-state-recentf-enabled nil
  "When non-nil, manage Recentf while the state mode is enabled."
  :type 'boolean :group 'sprite-state)

(defvaralias 'sprite-state-managed-settings 'sprite-state-settings)

(defcustom sprite-state-settings
  '((recentf-auto-cleanup . never)
    (recentf-keep file-remote-p file-readable-p)
    (recentf-max-menu-items . 100)
    (bookmark-save-flag . 1)
    (create-lockfiles . nil)
    (auto-revert-verbose . nil)
    (auto-revert-avoid-polling . t)
    (auto-revert-interval . 60)
    (backup-by-copying . t)
    (delete-old-versions . t)
    (savehist-coding-system . utf-8-emacs)
    (agent-shell-dot-subdir-function . sprite-state-agent-shell-state-path))
  "Alist of `(SYMBOL . VALUE)' settings managed by `sprite-state-global-mode'."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'sprite-state)

(defcustom sprite-state-desktop-settings
  '((desktop-save . t)
    (desktop-restore-frames . nil)
    (desktop-restore-in-current-display . nil)
    (desktop-restore-eager . t))
  "Alist of `(SYMBOL . VALUE)' settings managed by `sprite-state-start-desktop'."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'sprite-state)

(defcustom sprite-state-desktop-modes-not-to-save
  '(dired-mode Info-mode org-mode eww-mode info-lookup-mode fundamental-mode)
  "Modes excluded from saved desktops, in addition to Desktop defaults."
  :type '(repeat symbol)
  :group 'sprite-state)

(defcustom sprite-state-desktop-buffers-not-to-save
  (concat "\\` \\|\\("
          "^nn\\.a[0-9]+\\|\\.log\\|(ftp)\\|^tags\\|^TAGS\\|"
          "\\.emacs.*\\|\\.diary\\|\\.newsrc-dribble\\|\\.bbdb"
          "\\)$")
  "Regexp matching buffer names excluded from saved desktops, or nil."
  :type '(choice regexp (const nil))
  :group 'sprite-state)

(defcustom sprite-state-desktop-files-not-to-save
  (concat "\\(\\`/[^/:]*:\\|(ftp)\\'\\)\\|"
          "^/usr/lib/go/.*\\|"
          "^/usr/lib/rustlib/.*\\|"
          "^/usr/\\(local/\\)?share/emacs/.*\\|"
          "^/home.+go/pkg/mod\\|"
          "^/home.+\\.cargo")
  "Regexp matching files excluded from saved desktops, or nil."
  :type '(choice regexp (const nil))
  :group 'sprite-state)

(defcustom sprite-state-auto-mode-alist nil
  "Alist of `(REGEXP . MODE)' associations merged into `auto-mode-alist'."
  :type '(alist :key-type regexp :value-type symbol)
  :group 'sprite-state)

(defcustom sprite-state-mode-hooks nil
  "Alist mapping hook variables to a function or list of functions.
Each entry has the form `(HOOK . FUNCTION)' or `(HOOK . (FUNCTION ...))'.
Functions are registered when `sprite-state-global-mode' is enabled and
removed when it is disabled."
  :type '(alist :key-type symbol
                :value-type (choice function (repeat function)))
  :group 'sprite-state)

(defcustom sprite-state-enabled-commands nil
  "List of command symbols to enable when `sprite-state-global-mode' is enabled.
When `sprite-state-global-mode' is disabled, these commands are disabled again."
  :type '(repeat symbol)
  :group 'sprite-state)

;;;###autoload
(defun sprite-state-modes-merge-alist (current new-entries)
  "Merge NEW-ENTRIES into CURRENT alist, overriding existing keys."
  (append new-entries
          (seq-remove (lambda (entry) (assoc (car entry) new-entries))
                      current)))

;;;###autoload
(defun sprite-state-modes-initialize ()
  "Merge `sprite-state-auto-mode-alist' into `auto-mode-alist'."
  (setq auto-mode-alist
        (sprite-state-modes-merge-alist auto-mode-alist sprite-state-auto-mode-alist)))

(defvar sprite-state--saved-settings nil
  "Saved prior settings recorded by `sprite-state--apply-settings'.")
(defvar sprite-state--owned-modes nil)
(defvar sprite-state--owned-hooks nil)
(defvar sprite-state-global-mode)

(defun sprite-state--hook-functions (spec)
  "Return a list of hook functions for SPEC."
  (if (functionp spec)
      (list spec)
    (ensure-list spec)))

;;;###autoload
(defun sprite-state-register-auto-modes (entries)
  "Register `(REGEXP . MODE)' ENTRIES in `sprite-state-auto-mode-alist'."
  (setq sprite-state-auto-mode-alist
        (sprite-state-modes-merge-alist sprite-state-auto-mode-alist entries))
  (when (bound-and-true-p sprite-state-global-mode)
    (sprite-state-modes-initialize)))

;;;###autoload
(defun sprite-state-register-mode-hooks (hooks)
  "Register `(HOOK . FUNCTION-OR-FUNCTIONS)' HOOKS in `sprite-state-mode-hooks'."
  (seq-do (lambda (entry)
            (let* ((hook (car entry))
                   (existing (when-let* ((cur (assq hook sprite-state-mode-hooks)))
                               (sprite-state--hook-functions (cdr cur))))
                   (combined (seq-uniq (append existing
                                               (sprite-state--hook-functions (cdr entry))))))
              (setf (alist-get hook sprite-state-mode-hooks)
                    (if (cdr combined) combined (car combined)))))
          hooks)
  (when (bound-and-true-p sprite-state-global-mode)
    (sprite-state--add-hooks hooks)))

(defun sprite-state--add-hooks (&optional hooks)
  "Add hook functions from HOOKS (default `sprite-state-mode-hooks')."
  (seq-do (lambda (entry)
            (let ((hook (car entry)))
              (seq-do (lambda (fn)
                        (unless (and (boundp hook)
                                     (memq fn (symbol-value hook)))
                          (push (cons hook fn) sprite-state--owned-hooks))
                        (add-hook hook fn))
                      (sprite-state--hook-functions (cdr entry)))))
          (or hooks sprite-state-mode-hooks)))

(defun sprite-state--remove-hooks ()
  "Remove hook functions added by `sprite-state--add-hooks'."
  (seq-do (lambda (entry)
            (remove-hook (car entry) (cdr entry)))
          sprite-state--owned-hooks)
  (setq sprite-state--owned-hooks nil))

;;;###autoload
(defun sprite-state-enable-commands (&optional disable)
  "Enable commands listed in `sprite-state-enabled-commands'.
When DISABLE is non-nil, disable them instead."
  (dolist (sym sprite-state-enabled-commands)
    (put sym 'disabled (and disable t))))

(defun sprite-state-disable-commands ()
  "Disable commands listed in `sprite-state-enabled-commands'."
  (sprite-state-enable-commands t))

(defun sprite-state--apply-settings (&optional settings)
  "Apply SETTINGS (default `sprite-state-settings').
Record prior default values."
  (seq-do (lambda (entry)
            (let ((symbol (car entry))
                  (value (cdr entry)))
              (unless (assq symbol sprite-state--saved-settings)
                (push (cons symbol
                            (cons (default-boundp symbol)
                                  (and (default-boundp symbol)
                                       (default-value symbol))))
                      sprite-state--saved-settings))
              (set-default symbol value)))
          (or settings sprite-state-settings)))

(defun sprite-state--restore-settings ()
  "Restore settings saved by `sprite-state--apply-settings'."
  (seq-do (lambda (entry)
            (let ((symbol (car entry))
                  (bound (cadr entry))
                  (value (cddr entry)))
              (if bound
                  (set-default symbol value)
                (makunbound symbol))))
          sprite-state--saved-settings)
  (setq sprite-state--saved-settings nil))

(defun sprite-state--stop-owned-modes (&optional save)
  "Stop owned persistence modes, optionally SAVE history first.
Return the first error after attempting every cleanup operation."
  (let (failure)
    (when (and save (memq 'savehist-mode sprite-state--owned-modes)
               (bound-and-true-p savehist-mode))
      (condition-case err (savehist-save)
        (error (setq failure err))))
    (seq-do (lambda (mode)
              (condition-case err (funcall mode -1)
                (error (unless failure (setq failure err)))))
            sprite-state--owned-modes)
    (setq sprite-state--owned-modes nil)
    failure))

(defun sprite-state--start-mode (feature mode)
  "Load FEATURE and enable MODE if it is not already active."
  (require feature)
  (unless (symbol-value mode)
    ;; Record ownership first so partial startup can be rolled back.
    (push mode sprite-state--owned-modes)
    (funcall mode 1)))

(defvar sprite-state--desktop-timer nil)
(defvar sprite-state--last-save-time nil)
(defvar sprite-state--desktop-directory nil)
(defvar sprite-state--active nil)
(defvar sprite-state--restored-file nil)
(defvar lock-file-name-transforms)
(defvar auto-save-file-name-transforms)
(defvar backup-directory-alist)
(defvar desktop-base-file-name)
(defvar desktop-modes-not-to-save)
(defvar desktop-buffers-not-to-save)
(defvar desktop-files-not-to-save)
(declare-function savehist-save "savehist" (&optional auto-save))
(declare-function desktop-read "desktop" (dirname))
(declare-function desktop-restore-file-buffer "desktop" (buffer-filename buffer-name buffer-misc))
(declare-function desktop-save "desktop" (dirname &optional release))
(declare-function sprite-desktop-read "sprite-desktop" (&optional dirname))
(declare-function sprite-desktop-pause "sprite-desktop" ())
(declare-function sprite-desktop--disable-hooks "sprite-desktop" ())
(declare-function sprite-desktop--enable-hooks "sprite-desktop" ())

;;;###autoload
(defun sprite-state-configure ()
  "Apply selected instance state mappings and optional lock policy.
Call before consumers initialize.  This does not load optional packages."
  (seq-do (lambda (mapping)
            (set-default (car mapping) (sprite-state-path (cdr mapping))))
          sprite-state-mappings)
  (when sprite-state-locks-enabled
    (let ((path (if (equal (sprite-instance-name) "solo")
                    (file-name-concat
                     (seq-find #'file-exists-p
                               (list (format "/run/user/%d" (user-uid))
                                     "/var/tmp" (temporary-file-directory)))
                     (format "emacs-%d" (emacs-pid)))
                  (sprite-state-path "locks/"))))
      (make-directory path t)
      (set-file-modes path #o700)
      (setq lock-file-name-transforms
            `(("\\`/.*/\\([^/]+\\)\\'" ,(concat (file-name-as-directory path) "\\1") t)))))
  (when sprite-state-auto-save-enabled
    (sprite-state-setup-auto-save)))

;;;###autoload
(defun sprite-state-setup-auto-save ()
  "Configure auto-save and backup directory paths for this instance."
  (let ((path (sprite-state-path "backup/")))
    (setq auto-save-file-name-transforms `((".*" ,path t)))
    (add-to-list 'backup-directory-alist (cons "." path))
    (unless (file-exists-p path)
      (make-directory path t))
    (set-file-modes path #o700)))

;;;###autoload
(defun sprite-state-agent-shell-state-path (path)
  "Return agent-shell state directory for PATH in this sprite instance."
  (file-name-concat (sprite-state-path "agent-shell") path))

(defalias 'sprite-state-agent-shell-path #'sprite-state-agent-shell-state-path)

(defun sprite-state--desktop-save ()
  "Save the desktop probabilistically, or after 150 seconds."
  (when (or (> 40 (random 100))
            (< 150 (float-time (time-since sprite-state--last-save-time))))
    (desktop-save sprite-state--desktop-directory)
    (setq sprite-state--restored-file
          (expand-file-name desktop-base-file-name sprite-state--desktop-directory)
          sprite-state--last-save-time (current-time))))

(defun sprite-state--merge-desktop-regexps (current extra)
  "Match either CURRENT or EXTRA, preserving each regexp's grouping."
  (if (and current extra)
      (concat "\\(?:" current "\\)\\|\\(?:" extra "\\)")
    (or current extra)))

;;;###autoload
(defun sprite-state-start-desktop ()
  "Start desktop persistence after the state mode is enabled.
This may be called later in startup after setting
`sprite-state-desktop-enabled'; repeated calls do not add timers."
  (when (and sprite-state-global-mode sprite-state-desktop-enabled
             (not sprite-state--desktop-timer)
             (not (equal (sprite-instance-name) "solo")))
    (require 'desktop)
    (sprite-state--apply-settings
     (list (cons 'desktop-modes-not-to-save
                 (append sprite-state-desktop-modes-not-to-save
                         desktop-modes-not-to-save))
           (cons 'desktop-buffers-not-to-save
                 (sprite-state--merge-desktop-regexps
                  desktop-buffers-not-to-save sprite-state-desktop-buffers-not-to-save))
           (cons 'desktop-files-not-to-save
                 (sprite-state--merge-desktop-regexps
                  desktop-files-not-to-save sprite-state-desktop-files-not-to-save))))
    (setq sprite-state--desktop-directory
          (file-name-directory (sprite-state-path "desktop.el")))
    (make-directory sprite-state--desktop-directory t)
    (sprite-state--apply-settings
     (append sprite-state-desktop-settings
             `((desktop-base-file-name . ,(sprite-state-file-prefix "desktop.el"))
               (desktop-base-lock-name . ,(sprite-state-file-prefix
                                           (format "desktop-%d.lock" (emacs-pid))))
               (desktop-path . ,(list sprite-state--desktop-directory
                                      user-emacs-directory
                                      (expand-file-name "~/")))
               (desktop-load-locked-desktop . ,(and (daemonp) t)))))
    (setq sprite-state--last-save-time (current-time))
    (when (eq sprite-state-desktop-restore-style 'staged)
      (require 'sprite-desktop)
      (sprite-desktop--enable-hooks))
    (condition-case err
        (progn
          (let ((file (expand-file-name desktop-base-file-name
                                        sprite-state--desktop-directory)))
            (when (and (file-exists-p file)
                       (not (equal file sprite-state--restored-file)))
              (let ((read-fn (if (eq sprite-state-desktop-restore-style 'staged)
                                 #'sprite-desktop-read
                               #'desktop-read))
                    (orig-restore (symbol-function 'desktop-restore-file-buffer)))
                (cl-letf (((symbol-function 'desktop-restore-file-buffer)
                           (lambda (filename name misc)
                             (when (or (not (stringp filename))
                                       (ignore-errors
                                         (not (access-file filename "Restoring desktop buffer"))))
                               (funcall orig-restore filename name misc)))))
                  (unless (eq t (funcall read-fn sprite-state--desktop-directory))
                    (error "Unable to read desktop in %s" sprite-state--desktop-directory))))
              (setq sprite-state--restored-file file)))
          (setq sprite-state--desktop-timer
                (run-with-idle-timer sprite-state-desktop-idle-interval t
                                     #'sprite-state--desktop-save)))
      (error
       (when (and (eq sprite-state-desktop-restore-style 'staged)
                  (fboundp 'sprite-desktop--disable-hooks))
         (sprite-desktop--disable-hooks))
       (signal (car err) (cdr err))))))

;;;###autoload
(define-minor-mode sprite-state-global-mode
  "Manage the opt-in state lifecycle for this instance.
When `sprite-state-desktop-enabled' is non-nil, named instances restore
once per process and save on a repeating idle timer.  Re-enabling after
disable does not restore the same desktop again.  Disabling cancels the
timer, but cannot undo restored buffers or safely revert changed state
variables.  This mode is
independent of `sprite-mode'."
  :global t
  :group 'sprite-state
  (cond
   ((not sprite-state-global-mode)
    (let ((failure (sprite-state--stop-owned-modes t)))
      (when (fboundp 'sprite-desktop-pause)
        (sprite-desktop-pause))
      (when (fboundp 'sprite-desktop--disable-hooks)
        (sprite-desktop--disable-hooks))
      (when sprite-state--desktop-timer
        (cancel-timer sprite-state--desktop-timer)
        (setq sprite-state--desktop-timer nil))
      (sprite-state-disable-commands)
      (sprite-state--remove-hooks)
      (sprite-state--restore-settings)
      (setq sprite-state--active nil)
      (when failure (signal (car failure) (cdr failure)))))
   ((not sprite-state--active)
    (condition-case err
        (progn
          (sprite-state-configure)
          (sprite-state--apply-settings)
          (sprite-state-modes-initialize)
          (sprite-state--add-hooks)
          (sprite-state-enable-commands)
          (sprite-state--start-mode 'savehist 'savehist-mode)
          (let ((inhibit-message t)
                (message-log-max nil))
            (sprite-state--start-mode 'recentf 'recentf-mode))
          (unless sprite-state-desktop-deferred
            (sprite-state-start-desktop))
          (setq sprite-state--active t))
      (error (sprite-state--stop-owned-modes)
             (when sprite-state--desktop-timer
               (cancel-timer sprite-state--desktop-timer)
               (setq sprite-state--desktop-timer nil))
             (sprite-state-disable-commands)
             (sprite-state--remove-hooks)
             (sprite-state--restore-settings)
             (setq sprite-state-global-mode nil)
             (signal (car err) (cdr err)))))))

(provide 'sprite-state)
;;; sprite-state.el ends here
