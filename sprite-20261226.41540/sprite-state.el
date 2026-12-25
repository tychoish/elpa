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

(declare-function dired-goto-file "dired" (file))
(declare-function dired-flag-file-deletion "dired" (arg &optional interactive))
(declare-function sprite--registry-get "sprite-daemon" (name))
(declare-function sprite--registry-all "sprite-daemon" ())
(declare-function sprite-protected-names "sprite-daemon" ())
(declare-function sprite-lifecycle "sprite-daemon" (sprite-or-name))
(declare-function sprite--running-p "sprite-daemon" (full-name))
(declare-function sprite--running-p-async "sprite-daemon" (full-name callback &optional timeout))
(declare-function sprite--server-file-refused-p "sprite-daemon" (file))
(declare-function sprite--server-file-refused-p-async "sprite-daemon" (file callback &optional timeout))
(declare-function sprite--fan-out-async "sprite-daemon" (items fn done))
(defvar server-auth-dir)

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
  "Load site configuration using the default discovery order or DIRECTORY.
When DIRECTORY is nil, perform the first matching step:
1. If `site.el' exists directly under `user-emacs-directory', require
   feature `site' from it.
2. Otherwise inspect `user/' under `user-emacs-directory': if `site.el'
   exists there, add `user/' to `load-path' and require only feature
   `site' from it.
3. Otherwise, if `user/' exists, add it to `load-path' and require every
   `.el' feature in `user/' in lexicographic order.

Each loaded file must provide the feature matching its basename.
When DIRECTORY is non-nil, apply rules 2 and 3 to DIRECTORY, signaling an
error if DIRECTORY does not exist."
  (let* ((explicit-p (not (null directory)))
         (root-site (unless explicit-p
                      (expand-file-name "site.el" user-emacs-directory)))
         (target-dir (expand-file-name
                      (or directory (expand-file-name "user" user-emacs-directory)))))
    (cond
     ((and root-site (file-exists-p root-site))
      (require 'site (file-name-sans-extension root-site)))
     ((not (file-directory-p target-dir))
      (when explicit-p
        (signal 'file-missing
                (list "Opening directory" "No such file or directory" target-dir))))
     ((file-exists-p (expand-file-name "site.el" target-dir))
      (sprite-state-load-site-conf :name "site" :directory target-dir))
     (t
      (add-to-list 'load-path target-dir)
      (seq-do (lambda (file)
                (sprite-state-load-site-conf
                 :name (file-name-sans-extension (file-name-nondirectory file))
                 :directory target-dir))
              (directory-files target-dir t "\\`[^.#].*\\.el\\'"))))))

(defgroup sprite-state nil
  "Opt-in state persistence for sprite instances."
  :group 'convenience)

(defcustom sprite-state-mappings
  '((agent-shell--saved-sessions-file . "agent-shell/sessions.eld")
    (agent-shell-queue-safe-save-directory . "agent-shell/backups/")
    (agent-shell-queue-state-directory . "agent-shell/")
    (auto-save-list-file-prefix . "auto-save-list/")
    (bookmark-default-file . "bookmarks.el")
    (code-review-db-database-file . "code-review/db.sqlite")
    (code-review-log-file . "code-review/error.log")
    (custom-file . "custom.el")
    (dape-default-breakpoints-file . "dape-breakpoints.el")
    (denote-sync-cache-directory . "denote-sync/")
    (eshell-history-file-name . "eshell")
    (hitl-plan-directory . "hitl/")
    (magit-dash-prune-cache-dir . "magit-dash-gh-prune/")
    (magit-dash-review-directory . "diff-review/")
    (mcpkit-stats-file . "mcpkit-stats.eld")
    (org-id-locations-file . "org-id-locations.eld")
    (orgx-bulk-directory . "orgx-bulk")
    (pcache-directory . "pcache/")
    (project-list-file . "projects.el")
    (projectile-frecency-file . "projectile-frecency.eld")
    (projectile-known-projects-file . "projectile-bookmarks.eld")
    (recentf-save-file . "recentf.el")
    (request-storage-directory . "request/")
    (savehist-file . "history.el")
    (shell-maker-root-path . "shell-maker/")
    (stax-state-file . "stax/state.eld")
    (tramp-persistency-file-name . "tramp.el")
    (transient-history-file . "transient-history.el")
    (transient-values-file . "transient-values.el")
    (url-configuration-directory . "url/"))
  "Alist mapping state variable symbols to instance-scoped relative names.
Call `sprite-state-configure' before the relevant packages initialize.
Applying a mapping does not load its package."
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

(defcustom sprite-state-recentf-deferred t
  "When non-nil, defer starting `recentf-mode' until file open or idle.
Reduces `sprite-state-global-mode' startup time by loading `recentf'
and reading `recentf-save-file' on first file visit or idle timer."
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
(defvar sprite-state--recentf-timer nil)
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
(declare-function recentf-track-opened-file "recentf" ())
(declare-function desktop-read "desktop" (dirname))
(declare-function desktop-restore-file-buffer "desktop" (buffer-filename buffer-name buffer-misc))
(declare-function desktop-save "desktop" (dirname &optional release))
(declare-function sprite-desktop-read "sprite-desktop" (&optional dirname))
(declare-function sprite-desktop-pause "sprite-desktop" ())
(declare-function sprite-desktop--disable-hooks "sprite-desktop" ())
(declare-function sprite-desktop--enable-hooks "sprite-desktop" ())

(defvar sprite-state--established-state-root nil
  "State root directory captured when `sprite-state-initialize-root' ran.")

(defun sprite-state--owned-manifest-file (&optional full-name)
  "Return the ownership manifest path for FULL-NAME or the current instance."
  (when (eq (sprite--effective-state-layout) 'directory)
    (file-name-concat (sprite-instance-daemon-directory full-name)
                      "manifest.eld")))

(defun sprite-state--record-owned-paths (paths &optional kind)
  "Record relative state PATHS under KIND (`state' or `config') in manifest."
  (when-let* ((manifest (sprite-state--owned-manifest-file)))
    (let* ((key (or kind 'state))
           (existing (when (file-exists-p manifest)
                       (ignore-errors
                         (with-temp-buffer
                           (insert-file-contents manifest)
                           (read (current-buffer))))))
           (cur (plist-get existing key))
           (updated (seq-uniq (append cur (ensure-list paths)) #'equal))
           (next (plist-put (copy-sequence existing) key updated)))
      (make-directory (file-name-directory manifest) t)
      (with-temp-file manifest
        (prin1 next (current-buffer))
        (insert "\n")))))

;;;###autoload
(cl-defun sprite-state-initialize-root (&key root layout lifecycle)
  "Establish the instance state layout, root, and lifecycle once.
Optional LAYOUT overrides `SPRITE_STATE_LAYOUT' and `sprite-state-layout'.
Optional ROOT overrides `SPRITE_INSTANCE_DIRECTORY' under `directory'
layout.  Optional LIFECYCLE overrides `SPRITE_LIFECYCLE'.  Repeated
calls with identical values are idempotent; switching signals
`user-error'."
  (let* ((env-root (let ((v (getenv sprite--instance-root-env)))
                     (and v (not (string-empty-p v)) v)))
         (env-layout (let ((v (getenv sprite--state-layout-env)))
                       (pcase v
                         ("directory" 'directory)
                         ("flat" 'flat)
                         ((or 'nil "") nil)
                         (_ (user-error "Invalid %s: %S"
                                        sprite--state-layout-env v)))))
         (chosen-lifecycle (or (sprite--normalize-lifecycle lifecycle)
                               (sprite--effective-lifecycle)))
         (chosen-layout (or layout
                            (when (or root env-root
                                      (sprite--lifecycle-isolated-p chosen-lifecycle))
                              'directory)
                            env-layout
                            sprite-state-layout)))
    (unless (memq chosen-layout '(flat directory))
      (user-error "Invalid `sprite-state-layout': %S" chosen-layout))
    (when (and (eq chosen-layout 'flat) (or root env-root))
      (user-error "Cannot bind directory root under flat layout"))
    (let ((resolved-root
           (if (eq chosen-layout 'directory)
               (sprite--validate-instance-directory
                (or root env-root (sprite-instance-root nil chosen-lifecycle)))
             (sprite-state-root))))
      (when (or sprite--established-state-layout
                sprite--established-instance-root
                sprite-state--established-state-root)
        (let ((same-layout (eq sprite--established-state-layout chosen-layout))
              (same-root (if (eq chosen-layout 'directory)
                             (equal sprite--established-instance-root resolved-root)
                           (equal sprite-state--established-state-root resolved-root))))
          (unless (and same-layout same-root)
            (user-error "Instance state root is already established; changing root requires restart"))))
      (setq sprite--established-state-layout chosen-layout
            sprite-state--established-state-root (sprite-state-root)
            sprite--established-lifecycle chosen-lifecycle
            sprite--established-instance-root
            (when (eq chosen-layout 'directory) resolved-root))
      (if chosen-lifecycle
          (list :layout chosen-layout :root resolved-root :lifecycle chosen-lifecycle)
        (list :layout chosen-layout :root resolved-root)))))

;;;###autoload
(defun sprite-state-load-owned-config (name)
  "Load generated config NAME strictly from this instance's `config/' dir.
Returns non-nil if loaded, nil if the file does not exist or layout is
not `directory'.  Signals `user-error' if NAME or its target escapes
the owned config directory."
  (when (eq (sprite--effective-state-layout) 'directory)
    (let* ((cfg-dir (sprite-instance-config-directory))
           (path (sprite-instance-config-file name)))
      (when (file-exists-p path)
        (when (file-symlink-p path)
          (user-error "Owned config file must not be a symlink: %s" path))
        (unless (and (file-regular-p path)
                     (sprite--canonical-containment-p
                      (file-truename path) (file-truename cfg-dir)))
          (user-error "Config file escapes owned config directory: %s" path))
        (load path nil t)
        path))))

;;;###autoload
(defun sprite-state-configure ()
  "Apply selected instance state mappings and optional lock policy.
Create parent directories for the selected paths before consumers write.
Call before consumers initialize.  This does not load optional packages."
  (let (recorded)
    (seq-do (lambda (mapping)
              (let ((rel (cdr mapping))
                    (path (sprite-state-path (cdr mapping))))
                (make-directory (file-name-directory path) t)
                (set-default (car mapping) path)
                (push rel recorded)))
            sprite-state-mappings)
    (when recorded
      (sprite-state--record-owned-paths (nreverse recorded) 'state)))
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
            `(("\\`/.*/\\([^/]+\\)\\'" ,(concat (file-name-as-directory path) "\\1") t)))
      (unless (equal (sprite-instance-name) "solo")
        (sprite-state--record-owned-paths '("locks/") 'state))))
  (when sprite-state-auto-save-enabled
    (sprite-state-setup-auto-save)))

(defun sprite-state--dir-desktop-lock-p (file state-dir host &optional sprites-dir)
  "Return non-nil if FILE is a directory-layout desktop lock for HOST.
Recognizes `instances', `state-grouped', `state-sprites-tree', and
optional SPRITES-DIR (`sprites-flat') layouts."
  (let* ((host-prefix (concat host "-"))
         (in-state (and state-dir
                        (string-prefix-p (file-name-as-directory (expand-file-name state-dir))
                                         (expand-file-name file))))
         (in-sprites (and sprites-dir
                          (string-prefix-p (file-name-as-directory (expand-file-name sprites-dir))
                                           (expand-file-name file)))))
    (cond
     (in-state
      (let ((parts (split-string (file-relative-name file state-dir) "/")))
        (or
         ;; instances/<host>/<ctrl>/state/desktop-*.lock
         (and (equal (nth 0 parts) "instances")
              (equal (nth 1 parts) host)
              (or (and (= (length parts) 5)
                       (equal (nth 3 parts) "state"))
                  (and (= (length parts) 7)
                       (equal (nth 3 parts) "workers")
                       (equal (nth 5 parts) "state"))))
         ;; state-grouped: <host>-<parent>-sprites[-pool|-ephemeral]/<full>/state/lock
         (and (= (length parts) 4)
              (string-prefix-p host-prefix (nth 0 parts))
              (string-match-p "-sprites\\(?:-pool\\|-ephemeral\\)?\\'" (nth 0 parts))
              (equal (nth 2 parts) "state"))
         ;; state-sprites-tree: sprites/[pool/|ephemeral/]<host>-<parent>/<full>/state/lock
         (and (equal (nth 0 parts) "sprites")
              (or (and (= (length parts) 6)
                       (member (nth 1 parts) '("pool" "ephemeral"))
                       (string-prefix-p host-prefix (nth 2 parts))
                       (equal (nth 4 parts) "state"))
                  (and (= (length parts) 5)
                       (string-prefix-p host-prefix (nth 1 parts))
                       (equal (nth 3 parts) "state")))))))
     (in-sprites
      (let ((parts (split-string (file-relative-name file sprites-dir) "/")))
        ;; sprites-flat: <host>-<parent>-[pool-|ephemeral-]<full>/state/desktop-*.lock
        (and (= (length parts) 3)
             (string-prefix-p host-prefix (nth 0 parts))
             (equal (nth 1 parts) "state")))))))

;;;###autoload
(defun sprite-state-cleanup-candidates (&optional directory)
  "Return stale local Emacs lock files beneath DIRECTORY.
DIRECTORY defaults to `user-emacs-directory'.  Inspect its immediate
children and recursively inspect its state/ and sprites/ subdirectories.
Do not follow directory symlinks.  Only .# symlinks owned by the current
user on this host, and instance-prefixed desktop-PID.lock files owned by
this user and host, are candidates when their process is absent.
Desktop locks must contain the same PID as their filename.  Preserve
foreign, live, and unrecognized locks, and all saved session data.
Remote directories are rejected.  This function does not modify files."
  (when (file-remote-p (or directory user-emacs-directory))
    (user-error "State cleanup requires a local directory"))
  (let* ((directory (file-name-as-directory
                     (expand-file-name (or directory user-emacs-directory))))
         (state (expand-file-name "state" directory))
         (sprites (expand-file-name "sprites" directory))
         (host (car (sprite-conf-host-and-instance)))
         (owner (concat "\\`" (regexp-quote (user-login-name)) "@"
                        (regexp-quote (system-name))
                        "\\.\\([0-9]+\\)\\(?:[:.][0-9]+\\)?\\'"))
         (flat-lock
          (concat "\\`" (regexp-quote host)
                  "-.+-desktop-\\([0-9]+\\)\\.lock"
                  "\\(?:-" (regexp-quote (user-login-name)) "\\)?\\'"))
         (dir-lock
          (concat "\\`desktop-\\([0-9]+\\)\\.lock"
                  "\\(?:-" (regexp-quote (user-login-name)) "\\)?\\'"))
         (files (directory-files directory t "\\`\\.#"))
         candidates)
    (when (and (file-directory-p state) (not (file-symlink-p state)))
      (setq files (append files (directory-files-recursively
                                 state "\\`\\.#\\|desktop-[0-9]+\\.lock"))))
    (when (and (file-directory-p sprites) (not (file-symlink-p sprites)))
      (setq files (append files (directory-files-recursively
                                 sprites "\\`\\.#\\|desktop-[0-9]+\\.lock"))))
    (dolist (file files)
      (let* ((base (file-name-nondirectory file))
             (target (file-symlink-p file))
             (pid
              (cond
               ((and target (string-prefix-p ".#" base)
                     (string-match owner target))
                (string-to-number (match-string 1 target)))
               ((and (not target)
                     (or (and (string-match flat-lock base) (match-string 1 base))
                         (and (sprite-state--dir-desktop-lock-p file state host sprites)
                              (string-match dir-lock base)
                              (match-string 1 base))))
                (let ((expected (match-string 1 base))
                      (attributes (file-attributes file)))
                  (when (and (file-regular-p file)
                             (equal (file-attribute-user-id attributes) (user-uid))
                             (<= (file-attribute-size attributes) 32))
                    (ignore-errors
                      (with-temp-buffer
                        (insert-file-contents-literally file nil 0 32)
                        (when (string-match-p
                               (concat "\\`" (regexp-quote expected) "[ \t\r\n]*\\'")
                               (buffer-string))
                          (string-to-number expected))))))))))
        (when (and pid (> pid 0) (not (process-attributes pid)))
          (push file candidates))))
    (sort candidates #'string-lessp)))

;;;###autoload
(defun sprite-state-cleanup-review (&optional directory)
  "Flag stale local locks in a Dired buffer for human review.
Inspect DIRECTORY as in `sprite-state-cleanup-candidates'.  Nothing is
deleted; use Dired's execute command after reviewing the flagged files.
Return the Dired buffer, or nil when there are no candidates."
  (interactive (list (when current-prefix-arg
                       (read-directory-name "Inspect state under: "))))
  (require 'dired)
  (let ((files (sprite-state-cleanup-candidates directory)))
    (if (null files)
        (progn (message "No stale local state locks found") nil)
      (let ((buffer (dired-noselect
                     (cons (expand-file-name (or directory user-emacs-directory))
                           files))))
        (with-current-buffer buffer
          (dolist (file files)
            (when (dired-goto-file file)
              (dired-flag-file-deletion 1))))
        (when (called-interactively-p 'interactive)
          (pop-to-buffer buffer))
        buffer))))

;;;###autoload
(defun sprite-state-setup-auto-save ()
  "Configure auto-save and backup directory paths for this instance."
  (let ((path (sprite-state-path "backup/")))
    (setq auto-save-file-name-transforms `((".*" ,path t)))
    (add-to-list 'backup-directory-alist (cons "." path))
    (unless (file-exists-p path)
      (make-directory path t))
    (set-file-modes path #o700)
    (sprite-state--record-owned-paths '("backup/") 'state)))

;;;###autoload
(defun sprite-state-set-up-custom-file ()
  "Set `custom-file' to the instance-scoped `custom.el' path.
`custom-file' is also mapped by default in `sprite-state-mappings'
when `sprite-state-configure' runs; this helper remains available for
callers that configure `custom-file' independently or in early
`after-init-hook'."
  (let ((path (sprite-state-path "custom.el")))
    (when (eq (sprite--effective-state-layout) 'directory)
      (make-directory (file-name-directory path) t))
    (sprite-state--record-owned-paths '("custom.el") 'state)
    (setq custom-file path)))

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

;;;; Flat suffix allowlist and metadata audit

(defconst sprite-state--extra-flat-suffixes
  '("locks" "backup" "auto-save-list" "agent-shell" "desktop.el" "sprite")
  "Known non-mapping flat state suffixes owned by sprite instances.")

(defun sprite-state--flat-suffix-allowlist ()
  "Return exact top-level flat suffix names derived from mappings and extras."
  (let ((names (copy-sequence sprite-state--extra-flat-suffixes)))
    (dolist (mapping sprite-state-mappings)
      (let* ((rel (cdr mapping))
             (first (car (split-string rel "/" t))))
        (when (and first (not (string-empty-p first)))
          (push first names))))
    (seq-uniq (sort names #'string-lessp))))

(defun sprite-state--flat-suffix-match (suffix allowlist)
  "Return non-nil when SUFFIX matches ALLOWLIST or `desktop-PID.lock'."
  (let ((clean (if (sprite--include-user-p)
                   (let ((user-suf (concat "-" user-login-name)))
                     (if (string-suffix-p user-suf suffix)
                         (substring suffix 0 (- (length suffix) (length user-suf)))
                       suffix))
                 suffix)))
    (or (member clean allowlist)
        (string-match-p "\\`desktop-[0-9]+\\.lock\\'" clean))))

(defun sprite-state--flat-files-for-instance (full-name &optional state-dir host)
  "Return `(:paths LIST :unknown LIST :symlinks LIST)' for FULL-NAME flat files.
Matches only exact known suffixes from `sprite-state--flat-suffix-allowlist'
plus `desktop-PID.lock'; unrecognized files sharing the exact
`<host>-<full-name>-' prefix are reported in `:unknown' instead of `:paths'."
  (let* ((sdir (file-name-as-directory
                (expand-file-name (or state-dir (sprite-state-root)))))
         (h (or host (car (sprite-conf-host-and-instance))))
         (prefix (format "%s-%s-" h full-name))
         (allowlist (sprite-state--flat-suffix-allowlist))
         paths unknown symlinks)
    (when (and (file-directory-p sdir)
               (not (file-symlink-p (directory-file-name sdir))))
      (dolist (entry (sort (directory-files sdir t directory-files-no-dot-files-regexp)
                           #'string-lessp))
        (let ((base (file-name-nondirectory entry)))
          (when (string-prefix-p prefix base)
            (let* ((suffix (substring base (length prefix)))
                   (no-slash (directory-file-name entry)))
              (cond
               ((equal suffix "sprite") nil) ; legacy marker dir handled separately
               ((file-symlink-p no-slash)
                (push no-slash symlinks))
               ((sprite-state--flat-suffix-match suffix allowlist)
                (push no-slash paths))
               (t
                (push no-slash unknown))))))))
    (list :paths (nreverse paths)
          :unknown (nreverse unknown)
          :symlinks (nreverse symlinks))))

(defun sprite-state--audit-protected-names ()
  "Return list of protected instance names for metadata auditing."
  (if (fboundp 'sprite-protected-names)
      (sprite-protected-names)
    (let* ((own (sprite-instance-name))
           (parts (sprite--parse-full-name own)))
      (delq nil (list own (car parts))))))

(defun sprite-state--audit-lifecycle-for (full-name root-lc)
  "Determine lifecycle symbol for FULL-NAME given optional ROOT-LC."
  (or (when (and (fboundp 'sprite--registry-get)
                 (fboundp 'sprite-lifecycle))
        (when-let* ((s (sprite--registry-get full-name)))
          (sprite-lifecycle s)))
      root-lc))

(defun sprite-state--audit-protection-reason (full-name lc protected-names live-p)
  "Return protection reason string if FULL-NAME must not be deleted, else nil."
  (cond
   ((member full-name protected-names) "protected instance or parent")
   (live-p "instance is running")
   ((eq lc 'bespoke) "bespoke lifecycle")
   (t nil)))

(defun sprite-state--parse-flat-entry-name (base host-prefix allowlist)
  "Parse flat state entry BASE under HOST-PREFIX into (FULL SUFFIX KNOWN-P).
Returns nil when BASE does not start with HOST-PREFIX followed by a valid
sprite full name."
  (when (string-prefix-p host-prefix base)
    (let ((rest (substring base (length host-prefix))))
      (when (string-match "\\`\\([^.-][^.]*\\.[0-9]+\\.[^/]+?\\)-\\(.+\\)\\'" rest)
        (let ((cand (match-string 1 rest))
              (suffix (match-string 2 rest)))
          ;; Handle hyphenated unique-names by matching the longest allowlisted suffix.
          (if (sprite-state--flat-suffix-match suffix allowlist)
              (list cand suffix t)
            (let ((pos 0) found)
              (while (and (not found) (string-match "-" rest pos))
                (let ((p-cand (substring rest 0 (match-beginning 0)))
                      (p-suf (substring rest (match-end 0))))
                  (when (and (sprite--full-name-p p-cand)
                             (sprite-state--flat-suffix-match p-suf allowlist))
                    (setq found (list p-cand p-suf t))))
                (setq pos (match-end 0)))
              (or found
                  (when (sprite--full-name-p cand)
                    (list cand suffix nil))))))))))

(defun sprite-state--audit-collect-items (&optional directory server-dir)
  "Collect raw metadata audit items under DIRECTORY without probing IPC.
Returns a plist `(:items LIST :server-candidates LIST :protected LIST)'."
  (let* ((root (file-name-as-directory
                (expand-file-name (or directory user-emacs-directory))))
         (user-emacs-directory root)
         (state-dir (file-name-as-directory (expand-file-name "state" root)))
         (host (car (sprite-conf-host-and-instance)))
         (host-prefix (concat host "-"))
         (allowlist (sprite-state--flat-suffix-allowlist))
         (protected (sprite-state--audit-protected-names))
         (flat-groups (make-hash-table :test #'equal))
         items server-candidates)
    ;; 1. Worker directory roots across all presets.
    (dolist (wr (sprite--discover-worker-roots host))
      (let* ((full (plist-get wr :name))
             (wroot (directory-file-name (plist-get wr :root-dir)))
             (lc (sprite-state--audit-lifecycle-for full (plist-get wr :lifecycle))))
        (push (list :id (format "worker-root:%s:%s" (plist-get wr :style) full)
                    :kind 'worker-root
                    :name full
                    :paths (list wroot)
                    :unknown nil
                    :symlinks nil
                    :style (plist-get wr :style)
                    :lifecycle lc
                    :decommissioned (plist-get wr :decommissioned))
              items)))
    ;; 2. Flat consumer files & legacy *-sprite marker dirs in state/.
    (when (and (file-directory-p state-dir)
               (not (file-symlink-p (directory-file-name state-dir))))
      (dolist (entry (sort (directory-files state-dir t directory-files-no-dot-files-regexp)
                           #'string-lessp))
        (let ((base (file-name-nondirectory entry))
              (no-slash (directory-file-name entry)))
          (cond
           ;; Legacy <host>-<parent>-sprite/ marker container.
           ((and (file-directory-p no-slash)
                 (not (file-symlink-p no-slash))
                 (string-prefix-p host-prefix base)
                 (string-match-p "-sprite\\(?:-.*\\)?\\'" base)
                 (not (string-match-p "-sprites\\(?:-pool\\|-ephemeral\\)?\\'" base)))
            (dolist (child (sort (directory-files no-slash t directory-files-no-dot-files-regexp)
                                 #'string-lessp))
              (let ((cbase (file-name-nondirectory child))
                    (cno-slash (directory-file-name child)))
                (when (sprite--full-name-p cbase)
                  (if (file-symlink-p cno-slash)
                      (push (list :id (format "legacy-marker:%s" cbase)
                                  :kind 'legacy-marker-dir
                                  :name cbase
                                  :paths nil
                                  :unknown nil
                                  :symlinks (list cno-slash)
                                  :lifecycle (sprite-state--audit-lifecycle-for cbase nil))
                            items)
                    (push (list :id (format "legacy-marker:%s" cbase)
                                :kind 'legacy-marker-dir
                                :name cbase
                                :paths (list cno-slash)
                                :unknown nil
                                :symlinks nil
                                :lifecycle (sprite-state--audit-lifecycle-for cbase nil))
                          items))))))
           ;; Flat <host>-<full-name>-<suffix> files/dirs.
           (t
            (when-let* ((parsed (sprite-state--parse-flat-entry-name
                                 base host-prefix allowlist)))
              (let* ((full (nth 0 parsed))
                     (suffix (nth 1 parsed))
                     (known-p (nth 2 parsed))
                     (grp (or (gethash full flat-groups)
                              (list :paths nil :unknown nil :symlinks nil))))
                (unless (equal suffix "sprite")
                  (cond
                   ((file-symlink-p no-slash)
                    (plist-put grp :symlinks (cons no-slash (plist-get grp :symlinks))))
                   (known-p
                    (plist-put grp :paths (cons no-slash (plist-get grp :paths))))
                   (t
                    (plist-put grp :unknown (cons no-slash (plist-get grp :unknown)))))
                  (puthash full grp flat-groups)))))))))
    (maphash
     (lambda (full grp)
       (when (or (plist-get grp :paths)
                 (plist-get grp :unknown)
                 (plist-get grp :symlinks))
         (push (list :id (format "flat-group:%s" full)
                     :kind 'flat-group
                     :name full
                     :paths (sort (plist-get grp :paths) #'string-lessp)
                     :unknown (sort (plist-get grp :unknown) #'string-lessp)
                     :symlinks (sort (plist-get grp :symlinks) #'string-lessp)
                     :lifecycle (sprite-state--audit-lifecycle-for full nil))
               items)))
     flat-groups)
    ;; 3. Stale lock files.
    (dolist (lock (sprite-state-cleanup-candidates root))
      (push (list :id (format "stale-lock:%s" (file-name-nondirectory lock))
                  :kind 'stale-lock
                  :name nil
                  :paths (list lock)
                  :unknown nil
                  :symlinks nil
                  :lifecycle nil)
            items))
    ;; 4. Server auth file candidates.
    (let ((sdir (or server-dir (bound-and-true-p server-auth-dir))))
      (when (and sdir (file-directory-p sdir)
                 (not (file-symlink-p (directory-file-name sdir))))
        (dolist (f (sort (directory-files sdir t directory-files-no-dot-files-regexp)
                         #'string-lessp))
          (when (and (file-regular-p f) (not (file-symlink-p f)))
            (push f server-candidates)))))
    (list :items (nreverse items)
          :server-candidates (nreverse server-candidates)
          :protected protected)))

(defun sprite-state--audit-finalize-item (item protected live-p)
  "Annotate audit ITEM with `:protected' and `:reason' flags."
  (let* ((name (plist-get item :name))
         (lc (plist-get item :lifecycle))
         (prot-reason (when name
                        (sprite-state--audit-protection-reason
                         name lc protected live-p)))
         (copy (copy-sequence item)))
    (plist-put copy :protected (not (null prot-reason)))
    (when prot-reason
      (plist-put copy :reason prot-reason))
    copy))

;;;###autoload
(cl-defun sprite-metadata-audit (&optional directory &key server-dir)
  "Audit existing flat and directory sprite metadata beneath DIRECTORY.
Groups flat consumer files matching exact allowlisted suffixes, worker
directory roots across all styles, legacy `*-sprite' marker dirs, stale
lock files, and refused server files under SERVER-DIR.  Live, self,
parent, and `bespoke' entries are marked `:protected t'.  Does not
delete files or follow symlinks."
  (when (file-remote-p (or directory user-emacs-directory))
    (user-error "Metadata audit requires a local directory"))
  (let* ((raw (sprite-state--audit-collect-items directory server-dir))
         (protected (plist-get raw :protected))
         (items (plist-get raw :items))
         (server-cands (plist-get raw :server-candidates))
         (live-cache (make-hash-table :test #'equal))
         result)
    (dolist (item items)
      (let* ((name (plist-get item :name))
             (live-p (when (and name (not (member name protected))
                                (fboundp 'sprite--running-p))
                       (if (eq (gethash name live-cache 'missing) 'missing)
                           (puthash name (sprite--running-p name) live-cache)
                         (gethash name live-cache)))))
        (push (sprite-state--audit-finalize-item item protected live-p) result)))
    (dolist (f server-cands)
      (let* ((base (file-name-nondirectory f))
             (prot (member base protected))
             (refused (and (not prot)
                           (fboundp 'sprite--server-file-refused-p)
                           (sprite--server-file-refused-p f))))
        (when (or refused (and prot (fboundp 'sprite--server-file-refused-p)))
          (when refused
            (push (list :id (format "server-file:%s" base)
                        :kind 'server-file
                        :name (and (sprite--full-name-p base) base)
                        :paths (list f)
                        :unknown nil
                        :symlinks nil
                        :lifecycle nil
                        :protected nil
                        :reason "refused TCP server file")
                  result)))))
    (nreverse result)))

;;;###autoload
(cl-defun sprite-metadata-audit-async (callback &optional directory &key server-dir)
  "Asynchronously audit sprite metadata beneath DIRECTORY.
Non-blocking counterpart to `sprite-metadata-audit'.  Invokes CALLBACK
once with the list of classified audit item plists."
  (when (file-remote-p (or directory user-emacs-directory))
    (user-error "Metadata audit requires a local directory"))
  (let* ((raw (sprite-state--audit-collect-items directory server-dir))
         (protected (plist-get raw :protected))
         (items (plist-get raw :items))
         (server-cands (plist-get raw :server-candidates))
         (names (seq-uniq (delq nil (seq-map (lambda (it)
                                              (let ((n (plist-get it :name)))
                                                (unless (member n protected) n)))
                                            items))))
         (live-map (make-hash-table :test #'equal))
         (pending 2)
         (server-items nil)
         (finish-one
          (lambda ()
            (cl-decf pending)
            (when (zerop pending)
              (let ((finalized
                     (seq-map (lambda (it)
                                (let ((n (plist-get it :name)))
                                  (sprite-state--audit-finalize-item
                                   it protected (and n (gethash n live-map)))))
                              items)))
                (funcall callback (append finalized server-items)))))))
    (if (and names (fboundp 'sprite--fan-out-async)
             (fboundp 'sprite--running-p-async))
        (sprite--fan-out-async
         names
         (lambda (name cb)
           (sprite--running-p-async
            name (lambda (alive)
                   (puthash name alive live-map)
                   (funcall cb alive))))
         (lambda (_) (funcall finish-one)))
      (funcall finish-one))
    (if (and server-cands (fboundp 'sprite--fan-out-async)
             (fboundp 'sprite--server-file-refused-p-async))
        (sprite--fan-out-async
         server-cands
         (lambda (f cb)
           (let ((base (file-name-nondirectory f)))
             (if (member base protected)
                 (funcall cb nil)
               (sprite--server-file-refused-p-async
                f (lambda (refused)
                    (funcall cb (when refused
                                  (list :id (format "server-file:%s" base)
                                        :kind 'server-file
                                        :name (and (sprite--full-name-p base) base)
                                        :paths (list f)
                                        :unknown nil
                                        :symlinks nil
                                        :lifecycle nil
                                        :protected nil
                                        :reason "refused TCP server file"))))))))
         (lambda (res)
           (setq server-items (delq nil res))
           (funcall finish-one)))
      (funcall finish-one))))

;;;###autoload
(defun sprite-state-start-desktop ()
  "Start desktop persistence after the state mode is enabled.
This may be called later in startup after setting
`sprite-state-desktop-enabled'; repeated calls do not add timers.
Skipped inside `ephemeral' sprite children."
  (when (and sprite-state-global-mode sprite-state-desktop-enabled
             (not sprite-state--desktop-timer)
             (not (equal (sprite-instance-name) "solo"))
             (not (eq (sprite--effective-lifecycle) 'ephemeral)))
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
    (let* ((dir-layout-p (eq (sprite--effective-state-layout) 'directory))
           (desktop-path-target (sprite-state-path "desktop.el"))
           (lock-rel (format "desktop-%d.lock" (emacs-pid)))
           (lock-target (sprite-state-path lock-rel)))
      (setq sprite-state--desktop-directory
            (file-name-directory desktop-path-target))
      (make-directory sprite-state--desktop-directory t)
      (sprite-state--record-owned-paths (list "desktop.el" lock-rel) 'state)
      (sprite-state--apply-settings
       (append sprite-state-desktop-settings
               `((desktop-base-file-name
                  . ,(if dir-layout-p
                         (file-name-nondirectory desktop-path-target)
                       (sprite-state-file-prefix "desktop.el")))
                 (desktop-base-lock-name
                  . ,(if dir-layout-p
                         (file-name-nondirectory lock-target)
                       (sprite-state-file-prefix lock-rel)))
                 (desktop-path . ,(list sprite-state--desktop-directory))
                 (desktop-load-locked-desktop . ,(and (daemonp) t))))))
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

(defun sprite-state--cancel-recentf-deferral ()
  "Cancel pending deferred `recentf-mode' startup triggers."
  (remove-hook 'find-file-hook #'sprite-state--start-recentf-deferred)
  (advice-remove 'recentf-open #'sprite-state--start-recentf-deferred)
  (advice-remove 'recentf-open-files #'sprite-state--start-recentf-deferred)
  (when (timerp sprite-state--recentf-timer)
    (cancel-timer sprite-state--recentf-timer)
    (setq sprite-state--recentf-timer nil)))

(defun sprite-state--start-recentf-deferred (&rest _)
  "Start `recentf-mode' once on demand and track the current file if any."
  (sprite-state--cancel-recentf-deferral)
  (when (and (bound-and-true-p sprite-state-global-mode)
             sprite-state-recentf-enabled
             (not (bound-and-true-p recentf-mode)))
    (let ((inhibit-message t)
          (message-log-max nil))
      (sprite-state--start-mode 'recentf 'recentf-mode))
    (when (and (buffer-file-name)
               (fboundp 'recentf-track-opened-file))
      (recentf-track-opened-file))))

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
    (sprite-state--cancel-recentf-deferral)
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
        (let ((ephemeral-p (eq (sprite--effective-lifecycle) 'ephemeral)))
          (sprite-state-configure)
          (sprite-state--apply-settings
           (if ephemeral-p
               (append '((projectile-track-known-projects-automatically . nil)
                         (projectile-enable-caching . nil))
                       sprite-state-settings)
             sprite-state-settings))
          (sprite-state-modes-initialize)
          (sprite-state--add-hooks)
          (sprite-state-enable-commands)
          (unless ephemeral-p
            (sprite-state--start-mode 'savehist 'savehist-mode)
            (when (and sprite-state-recentf-enabled
                       (not (bound-and-true-p recentf-mode)))
              (if sprite-state-recentf-deferred
                  (progn
                    (add-hook 'find-file-hook #'sprite-state--start-recentf-deferred -90)
                    (advice-add 'recentf-open :before #'sprite-state--start-recentf-deferred)
                    (advice-add 'recentf-open-files :before #'sprite-state--start-recentf-deferred)
                    (unless noninteractive
                      (setq sprite-state--recentf-timer
                            (run-with-idle-timer 2 nil #'sprite-state--start-recentf-deferred))))
                (let ((inhibit-message t)
                      (message-log-max nil))
                  (sprite-state--start-mode 'recentf 'recentf-mode))))
            (unless sprite-state-desktop-deferred
              (sprite-state-start-desktop)))
          (setq sprite-state--active t))
      (error (sprite-state--cancel-recentf-deferral)
             (sprite-state--stop-owned-modes)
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
