;;; arch.el --- Arch Linux package management UI -*- lexical-binding: t; -*-
;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (transient "0.4.0") (annotated-completing-read "0.1.0") (dashux "0.1") (yaml "0.5.0") (compat "30.0.0.0") (mcpkit "0.1.0") (hitl "0.1.0") (sprite "0.1") (logx "0.1"))
;; Keywords: tools, package, arch, elpa
;; URL: https://github.com/tychoish/arch.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Package management UI for Arch Linux with a pluggable backend registry.
;; Backends register search/install/remove/info operations; the pacman and
;; yay backends are provided.  Additional backends can be registered via
;; `arch-register-backend'.
;;
;; Package operations run serially in a shared buffer that accumulates output.

;;; Code:

(require 'seq)
(require 'map)
(require 'subr-x)
(require 'ansi-color)
(require 'compile)
(require 'comint)
(require 'help-mode)
(require 'tabulated-list)
(require 'transient)
(require 'annotated-completing-read)
(require 'dashux)
(require 'logx)
(require 'compat)

(autoload 'arch-upgrade-packages "arch-upgrade" nil t)
(autoload 'arch-upgrade-group "arch-upgrade" nil t)
(autoload 'arch-register-upgrade-package "arch-upgrade")
(autoload 'arch-updates "arch-updates" nil t)
(autoload 'arch-updates-refresh-async "arch-updates")
(autoload 'arch-elp-list "arch-elp" nil t)
(autoload 'arch-elp-install-packages "arch-elp-bootstrap" nil t)
(autoload 'arch-elp-upgrade-packages "arch-elp-bootstrap" nil t)
(autoload 'arch-elp-upgrade-group "arch-elp-bootstrap" nil t)
(autoload 'arch-elp-install-local "arch-elp-bootstrap" nil t)
(autoload 'arch-elp-refresh-package-quickstart "arch-elp-bootstrap" nil t)
(autoload 'arch-elp-clean-stale-packages "arch-elp-bootstrap" nil t)
(autoload 'arch-elp-setup-sync "arch-elp-setup" nil t)
(autoload 'arch-elp-sync-setup "arch-elp" nil t)
(autoload 'arch-daemons "arch-daemons" nil t)
(autoload 'arch-daemons-detect-restarts "arch-daemons" nil t)
(autoload 'arch-daemons-pacman-restarts "arch-daemons")
(autoload 'arch-daemons-debian-restarts "arch-daemons")
(autoload 'arch-daemons-restart-affected "arch-daemons" nil t)
(autoload 'arch-maintain-system "arch-updates" nil t)
(autoload 'arch-mcp-start "arch-mcp" nil t)

;;; Backend protocol

(cl-defstruct (arch-backend (:constructor arch-backend--make) (:copier nil))
  "A package manager backend."
  name            ; string identifier, e.g. "pacman" or "yay"
  label           ; display label for UI
  search-fn       ; (fn query) → list of arch-pkg
  aur-search-fn   ; (fn query) → list of arch-pkg, AUR only; nil = unsupported
  info-fn         ; (fn pkg-name) → plist of metadata, nil on failure
  files-fn        ; (fn pkg-name) → list of strings, nil if unavailable
  list-fn         ; (fn) → list of arch-pkg (installed packages)
  list-all-fn       ; (fn) → list of all sync-DB arch-pkg (installed + available, with descriptions)
  foreign-fn        ; (fn) → hash table of foreign package names (string → t)
  upgradeable-fn    ; (fn) → hash table of upgradeable package names (string → t)
  populate-cache-fn      ; (fn) → populate arch--info-cache; nil means use pacman fallback
  aur-list-fn            ; (fn) → list of AUR package name strings (for widened list); nil = unsupported
  install-methods        ; alist of (symbol . fn) — method dispatch table, e.g. ((direct . fn) (abs . fn))
  default-install-method ; symbol — preferred method for this backend; nil defers to prompt
  install-batch-fn ; (fn pkg-names) — install many packages in one operation; nil = unsupported
  remove-fn       ; (fn pkg-name)
  upgrade-fn      ; (fn pkg-name) — nil means unsupported
  upgrade-all-fn  ; (fn) — nil means unsupported
  aur-batch-fn    ; (fn pkg-names op) — helper installs/upgrades; nil = unsupported
  abs-install-fn  ; (fn pkg-name) — install/upgrade from source (clone/pull + build); nil = unsupported
  abs-rebuild-fn  ; (fn pkg-name) — rebuild from existing source clone; nil = unsupported
  depgraph-fn     ; (fn) → arch-depgraph; nil = unsupported
  sync-fn
  daemon-restarts-fn ; (fn &optional upgraded-pkgs) → list of restart plists; nil = unsupported
  worker-feature) ; feature that configures and registers this backend in batch Emacs

(defvar arch--backends (make-hash-table :test #'equal)
  "Registry of arch backends keyed by name string.")

(defun arch-register-backend (backend)
  "Register BACKEND in the arch backend registry."
  (setf (map-elt arch--backends (arch-backend-name backend)) backend))

(defvar arch-default-backend "pacman"
  "Name of the backend used when none is specified.")

(defcustom arch-host nil
  "TRAMP directory of the target host, or nil for the local system.
For example, \"/ssh:user@host:/\".  Package buffers retain their target."
  :type '(choice (const :tag "Local" nil) directory)
  :group 'arch)

(defun arch--target-directory (&optional directory)
  "Resolve DIRECTORY on `arch-host', defaulting to its root directory."
  (file-name-as-directory
   (cond
    ((and directory (file-remote-p directory)) directory)
    (arch-host
     (unless (file-remote-p arch-host)
       (user-error "The target must be a TRAMP directory"))
     (cond
      ((null directory) arch-host)
      ((file-name-absolute-p directory) (concat (file-remote-p arch-host) directory))
      (t (expand-file-name directory arch-host))))
    (t (expand-file-name (or directory "~/"))))))

(defun arch--buffer-name (name)
  "Qualify buffer NAME with the active host when remote."
  (if arch-host
      (concat (string-remove-suffix "*" name) " " arch-host "*")
    name))

(defun arch--set-buffer-context (host backend)
  "Keep HOST and BACKEND as the current buffer's package context."
  (setq-local arch-host host)
  (setq-local arch-default-backend backend))

(defun arch--init-list-buffer (host backend)
  "Initialize a package list with HOST and BACKEND already selected."
  (let ((arch-host host)
        (arch-default-backend backend))
    (arch-list-mode))
  (arch--set-buffer-context host backend))

;;;###autoload
(defun arch-select-host (directory backend)
  "Open the package list for target DIRECTORY and package BACKEND.
An empty DIRECTORY selects the local system.  Existing package buffers
retain their host and backend."
  (interactive
   (progn
     (require 'arch-debian)
     (list (read-string "TRAMP directory (empty for local): " arch-host)
           (completing-read "Package backend: " (map-keys arch--backends) nil t
                            nil nil arch-default-backend))))
  (let ((host (unless (or (null directory) (string-empty-p directory))
                (file-name-as-directory directory))))
    (when (and host (not (file-remote-p host)))
      (user-error "Use a TRAMP directory, such as /ssh:host:/"))
    (when (equal backend "apt") (require 'arch-debian))
    (unless (map-elt arch--backends backend)
      (user-error "Unknown backend: %s" backend))
    (set-default 'arch-host host)
    (set-default 'arch-default-backend backend)
    (let ((arch-host host)
          (arch-default-backend backend))
      (arch-list))))

(defcustom arch-aur-backend "yay"
  "Name of the backend used for AUR search and upgrade-all operations.
Change this to use an alternative AUR helper such as \"paru\"."
  :type 'string
  :group 'arch)

(defun arch--default-backend ()
  "Return the default backend or signal a user error."
  (when (equal arch-default-backend "apt") (require 'arch-debian))
  (or (map-elt arch--backends arch-default-backend)
      (user-error "No arch backend registered for %S" arch-default-backend)))

(defun arch--aur-backend ()
  "Return the AUR backend or signal a user error."
  (when (equal arch-default-backend "apt")
    (user-error "The Debian backend does not support AUR operations"))
  (or (map-elt arch--backends arch-aur-backend)
      (user-error "AUR backend %S not registered" arch-aur-backend)))

(defcustom arch-aur-install-method 'abs
  "Method for AUR package installs and upgrades.
`abs' builds each package from source; `helper' invokes `arch-aur-backend'."
  :type '(choice (const :tag "Build from ABS" abs)
                 (const :tag "AUR helper" helper))
  :group 'arch)

(defcustom arch-default-install-method nil
  "Default install method: `direct', `abs', or `rebuild'.
nil means prompt when more than one method is available.
With a prefix argument, always prompt regardless of this setting."
  :type '(choice (const :tag "Prompt" nil)
                 (const :tag "Package manager" direct)
                 (const :tag "AUR source build" abs)
                 (const :tag "Rebuild existing clone" rebuild))
  :group 'arch)

(defcustom arch-bury-progress-buffers nil
  "When non-nil, keep progress buffers buried rather than displaying them."
  :type 'boolean
  :group 'arch)

(defcustom arch-list-enable-notifications t
  "Whether `arch-list-mode' enables notifications while its buffers exist.
Notifications explicitly enabled outside list mode are preserved."
  :type 'boolean
  :group 'arch)

(defcustom arch-list-populate-cache t
  "Whether entering `arch-list-mode' refreshes the package cache.
Refresh immediately when it contains entries, or on an idle timer when empty."
  :type 'boolean
  :group 'arch)

(defcustom arch-after-install-hook nil
  "Hook run after a package installation completes successfully.
Each function is called with one argument, an `arch-pkg' struct instance."
  :type 'hook
  :group 'arch)

(defcustom arch-after-upgrade-hook nil
  "Hook run after a package upgrade completes successfully.
Each function is called with one argument, an `arch-pkg' struct instance."
  :type 'hook
  :group 'arch)

(defcustom arch-after-remove-hook nil
  "Hook run after a package removal completes successfully.
Each function is called with one argument, an `arch-pkg' struct instance."
  :type 'hook
  :group 'arch)

(defcustom arch-after-upgrade-all-hook nil
  "Hook run after a full system package upgrade completes successfully.
Each function is called with no arguments."
  :type 'hook
  :group 'arch)

;;; Package struct

(cl-defstruct (arch-pkg (:constructor arch-pkg--make) (:copier nil))
  "Represents a package known to a backend."
  name          ; string
  version       ; string
  repo          ; string, e.g. "core", "extra", "aur"
  description   ; string
  installed-p   ; boolean — package is installed
  upgradeable-p ; boolean — upgrade available in sync db
  aur-p         ; boolean — foreign/AUR package (not in sync db)
  explicit-p    ; boolean — explicitly installed (not as a dependency)
  required-by-p ; boolean — required by other installed packages
  (orphan-p 'unknown))

(defun arch--ensure-pkg (pkg)
  "Ensure PKG is an `arch-pkg' struct instance.
If PKG is already an `arch-pkg', return it.  If PKG is a package name string,
attempt to load cached info or construct an `arch-pkg' struct for it."
  (cond
   ((arch-pkg-p pkg) pkg)
   ((stringp pkg)
    (let ((info (arch--cached-info pkg)))
      (arch-pkg--make
       :name pkg
       :version (plist-get info 'version)
       :repo (plist-get info 'repository)
       :description (plist-get info 'description)
       :installed-p (not (null (plist-get info 'install-date))))))
   (t pkg)))

;;; Faces

(defface arch-face-installed
  '((t :inherit success))
  "Face for installed (official repo, current) packages."
  :group 'arch)

(defface arch-face-upgradeable
  '((t :inherit warning :weight bold))
  "Face for official-repo packages with an available upgrade."
  :group 'arch)

(defface arch-face-aur
  '((t :inherit font-lock-keyword-face))
  "Face for AUR (foreign) packages that are current."
  :group 'arch)

(defface arch-face-aur-stale
  '((t :inherit warning :weight bold))
  "Face for AUR packages that have an available upgrade."
  :group 'arch)

(defface arch-face-available
  '((t :inherit shadow))
  "Face for packages available in the sync db but not installed."
  :group 'arch)

(defface arch-face-orphan
  '((t :inherit error :weight bold))
  "Face for orphaned packages (installed as dep, not required by anyone)."
  :group 'arch)

(defface arch-face-version-old
  '((t :inherit error :weight bold))
  "Face for version numbers of packages that have an available upgrade."
  :group 'arch)

(defface arch-face-pkg-name
  '((t :inherit link :weight bold))
  "Face for package names in the arch info buffer."
  :group 'arch)

(defface arch-face-yaml-key
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for YAML keys in the arch info buffer."
  :group 'arch)

(defface arch-face-pkg-link
  '((t :inherit link))
  "Face for package names in the arch list, styled as hyperlinks."
  :group 'arch)

(defface arch-face-pkg-link-marked
  '((t :inherit link :weight bold))
  "Face for marked package names in the arch list."
  :group 'arch)

;;; Info cache

(defvar arch--info-cache (make-hash-table :test #'equal)
  "Cache mapping package name string → info plist from pacman -Qi/-Si.")

(defvar arch--cache-populated-p nil
  "Non-nil once `arch--populate-cache' has run a full bulk populate.
A single package looked up via `arch--cached-info' adds one entry to
`arch--info-cache' without setting this flag, so callers can still tell
the difference between \"cache has one stray entry\" and \"cache is
actually populated\".")

(defvar arch--list-cache-timer nil
  "Pending timer for populating the cache for Arch list buffers.")

(defvar arch--cache-context '(nil "pacman")
  "Host and backend owning the current package caches.")

(defun arch--ensure-context ()
  "Invalidate cached state when changing host or backend."
  (unless (equal arch--cache-context (list arch-host arch-default-backend))
    (arch-cache-drop)
    (setq arch--cache-context (list arch-host arch-default-backend))))

(defun arch--cache-get (pkg-name)
  "Return cached info plist for PKG-NAME, or nil."
  (arch--ensure-context)
  (map-elt arch--info-cache pkg-name))

(defun arch--cache-put (pkg-name plist)
  "Store PLIST in the info cache under PKG-NAME."
  (arch--ensure-context)
  (setf (map-elt arch--info-cache pkg-name) plist))

;;;###autoload
(defun arch-cache-drop ()
  "Clear all cached package info and dependency graphs."
  (interactive)
  (when arch--list-cache-timer
    (cancel-timer arch--list-cache-timer)
    (setq arch--list-cache-timer nil))
  (clrhash arch--info-cache)
  (arch-depgraph-clear)
  (setq arch--cache-populated-p nil)
  (logx-info :cat 'arch :echo t :msg "arch: package cache cleared"))

;;;###autoload
(defun arch-cache-reload ()
  "Clear and repopulate the package info cache and dependency graphs."
  (interactive)
  (clrhash arch--info-cache)
  (arch-depgraph-clear)
  (setq arch--cache-populated-p nil)
  (arch--populate-cache)
  (logx-info :cat 'arch :echo t
             :msg (format "arch: cache reloaded (%d packages)"
                          (hash-table-count arch--info-cache))))

(defun arch--pacman-populate-cache ()
  "Populate info cache from `pacman -Qi', referencing `pacman -Sl' for repo."
  (let ((repo-index
         (map-into
          (seq-map (lambda (pkg) (cons (arch-pkg-name pkg) (arch-pkg-repo pkg)))
                   (arch--parse-sync-list (arch--run-sync (list "pacman" "--sync" "--list"))))
          '(hash-table :test equal))))
    (seq-do
     (lambda (plist)
       (when-let* ((name (plist-get plist 'name)))
         (arch--cache-put name
                          (if-let* ((repo (map-elt repo-index name)))
                              (plist-put plist 'repository repo)
                            plist))))
     (arch--parse-multi-info (arch--run-sync (list "pacman" "--query" "--info"))))))

;;; Dependency graph & driver cache

(cl-defstruct (arch-depgraph (:constructor arch-depgraph--make) (:copier nil))
  "Directed dependency graph and cached index for package drivers."
  driver-key       ; symbol or string identifier (e.g. 'elpa, "pacman")
  nodes            ; list of all package symbols/strings in the graph
  deps-map         ; hash-table: pkg -> list of direct dependencies
  dependents-map   ; hash-table: pkg -> list of direct dependents (reverse deps)
  zero-deps        ; list of packages with zero dependencies (sorted)
  zero-dependents  ; list of packages with zero dependents (sorted)
  timestamp        ; float-time when built
  extra)           ; plist of driver-specific metadata

(defvar arch-depgraph--cache (make-hash-table :test #'equal)
  "Driver-keyed cache of `arch-depgraph' instances.")

(defun arch--depgraph-compare (a b)
  "Return non-nil if A should be sorted before B (handles symbols and strings)."
  (let ((sa (if (symbolp a) (symbol-name a) (format "%s" a)))
        (sb (if (symbolp b) (symbol-name b) (format "%s" b))))
    (string-lessp sa sb)))

(defun arch-depgraph-clear (&optional driver-key)
  "Clear the cached dependency graph for DRIVER-KEY, or all drivers when nil."
  (if driver-key
      (map-delete arch-depgraph--cache driver-key)
    (clrhash arch-depgraph--cache)))

(defun arch-depgraph-get (driver-key &optional builder-fn force)
  "Return the cached `arch-depgraph' for DRIVER-KEY.
When FORCE is non-nil or no graph is cached, call BUILDER-FN (which takes no
arguments and returns an `arch-depgraph') to populate and cache the graph."
  (let ((cached (map-elt arch-depgraph--cache driver-key)))
    (if (and cached (not force))
        cached
      (when builder-fn
        (let ((graph (funcall builder-fn)))
          (setf (map-elt arch-depgraph--cache driver-key) graph)
          graph)))))

(defun arch-depgraph-build (driver-key packages deps-fn &optional extra)
  "Build an `arch-depgraph' for DRIVER-KEY.
PACKAGES is a list of package identifiers (symbols or strings).
DEPS-FN is a function called with a package identifier that returns its
list of direct dependencies.
EXTRA is an optional plist of driver metadata."
  (let* ((nodes (delete-dups (copy-sequence packages)))
         (deps-table (make-hash-table :test #'equal))
         (dependents-table (make-hash-table :test #'equal))
         (zero-deps nil)
         (zero-dependents nil))
    (dolist (pkg nodes)
      (puthash pkg nil deps-table)
      (puthash pkg nil dependents-table))
    (dolist (pkg nodes)
      (let ((raw-deps (funcall deps-fn pkg)))
        (puthash pkg raw-deps deps-table)
        (dolist (dep raw-deps)
          (puthash dep (cons pkg (gethash dep dependents-table nil)) dependents-table))))
    (dolist (pkg nodes)
      (let ((deps (gethash pkg deps-table))
            (dependents (gethash pkg dependents-table)))
        (when (null deps)
          (push pkg zero-deps))
        (when (null dependents)
          (push pkg zero-dependents))))
    (arch-depgraph--make
     :driver-key driver-key
     :nodes (sort (copy-sequence nodes) #'arch--depgraph-compare)
     :deps-map deps-table
     :dependents-map dependents-table
     :zero-deps (sort zero-deps #'arch--depgraph-compare)
     :zero-dependents (sort zero-dependents #'arch--depgraph-compare)
     :timestamp (float-time)
     :extra extra)))

(defun arch--depgraph-walk (table start-node)
  "Walk adjacency TABLE from START-NODE, returning all reachable nodes."
  (let ((visited (make-hash-table :test #'equal))
        (queue (copy-sequence (gethash start-node table nil)))
        (result nil))
    (dolist (item queue)
      (puthash item t visited))
    (while queue
      (let* ((curr (pop queue))
             (neighbors (gethash curr table nil)))
        (push curr result)
        (dolist (next neighbors)
          (unless (gethash next visited)
            (puthash next t visited)
            (push next queue)))))
    (sort (delete-dups result) #'arch--depgraph-compare)))

(defun arch-depgraph-dependencies (graph pkg &optional transitive)
  "Return direct dependencies of PKG in GRAPH.
When TRANSITIVE is non-nil, return all recursive dependencies (cycle-safe)."
  (if (not transitive)
      (sort (copy-sequence (gethash pkg (arch-depgraph-deps-map graph))) #'arch--depgraph-compare)
    (arch--depgraph-walk (arch-depgraph-deps-map graph) pkg)))

(defun arch-depgraph-dependents (graph pkg &optional transitive)
  "Return direct dependents (reverse dependencies) of PKG in GRAPH.
When TRANSITIVE is non-nil, return all recursive dependents (cycle-safe)."
  (if (not transitive)
      (sort (copy-sequence (gethash pkg (arch-depgraph-dependents-map graph))) #'arch--depgraph-compare)
    (arch--depgraph-walk (arch-depgraph-dependents-map graph) pkg)))

(defun arch-depgraph-deps-of-dependents (graph pkg &optional transitive)
  "Return all dependencies of all dependents of PKG in GRAPH.
Finds all packages D that depend on PKG, then collects all dependencies of
each D.  When TRANSITIVE is non-nil, collects recursive dependencies of each D.
Excludes PKG itself from the resulting list."
  (let* ((dependents (arch-depgraph-dependents graph pkg transitive))
         (acc nil))
    (dolist (d dependents)
      (let ((d-deps (arch-depgraph-dependencies graph d transitive)))
        (setq acc (append d-deps acc))))
    (sort (delete pkg (delete-dups acc)) #'arch--depgraph-compare)))

(defalias 'arch-depgraph-zero-dependencies #'arch-depgraph-zero-deps
  "Return list of packages in GRAPH that have zero dependencies.")

(defun arch-pacman-depgraph (&optional force)
  "Return the cached `arch-depgraph' for installed pacman packages.
When FORCE is non-nil, rebuild the graph from `arch--info-cache'."
  (arch--ensure-context)
  (arch-depgraph-get
   "pacman"
   (lambda ()
     (unless arch--cache-populated-p (arch--populate-cache))
     (let* ((names (map-keys arch--info-cache))
            (deps-fn (lambda (pkg-name)
                       (when-let* ((plist (arch--cache-get pkg-name))
                                   (deps-str (plist-get plist 'depends-on))
                                   ((not (equal deps-str "None"))))
                         (seq-remove #'string-empty-p
                                     (mapcar (lambda (d)
                                               (car (split-string d "[><=]")))
                                             (arch--yaml-split deps-str)))))))
       (arch-depgraph-build "pacman" names deps-fn)))
   force))

(defun arch--populate-cache ()
  "Populate the package info cache via the current backend's populate-cache-fn."
  (arch--ensure-context)
  (when arch--list-cache-timer
    (cancel-timer arch--list-cache-timer)
    (setq arch--list-cache-timer nil))
  (if-let* ((fn (arch-backend-populate-cache-fn (arch--default-backend))))
      (funcall fn)
    (arch--pacman-populate-cache))
  (setq arch--cache-populated-p t))

(defun arch--cached-info (pkg-name)
  "Return info for PKG-NAME from cache, fetching via backend if absent."
  (if-let* ((plist (arch--cache-get pkg-name))
            ((not (plist-get plist 'summary-only))))
      plist
    (when-let* ((plist (funcall (arch-backend-info-fn (arch--default-backend)) pkg-name)))
      (when-let* ((summary (arch--cache-get pkg-name))
                  ((plist-get summary 'summary-only)))
        (setq plist (append plist summary))
        (setq plist (plist-put plist 'summary-only nil)))
      (arch--cache-put pkg-name plist)
      plist)))

;;; Shell helpers

(defun arch--run-sync (args &optional require-success)
  "Run ARGS synchronously and return stdout as a string.
If REQUIRE-SUCCESS is non-nil, return nil when the command exits non-zero."
  (let ((target (arch--target-directory)))
    (with-temp-buffer
      (let* ((default-directory target)
             (exit (apply #'process-file "env" nil t nil "LC_ALL=C" args)))
        (unless (and require-success (not (and (integerp exit) (zerop exit))))
          (buffer-string))))))

(defun arch--run-async (args callback &optional directory)
  "Run ARGS asynchronously on `arch-host' (or DIRECTORY).
Calls CALLBACK with (EXIT-CODE STDOUT) when the process finishes."
  (let* ((target (arch--target-directory directory))
         (default-directory (if (file-directory-p target) target
                              (file-name-directory (directory-file-name target))))
         (buf (generate-new-buffer " *arch-async*"))
         (proc (make-process
                :name "arch-async"
                :buffer buf
                :command (append '("env" "LC_ALL=C") args)
                :file-handler t
                :connection-type 'pipe
                :noquery t
                :sentinel
                (lambda (p _event)
                  (when (memq (process-status p) '(exit signal))
                    (let ((code (process-exit-status p))
                          (out (if (buffer-live-p buf)
                                   (with-current-buffer buf (buffer-string))
                                 "")))
                      (when (buffer-live-p buf)
                        (kill-buffer buf))
                      (funcall callback code out)))))))
    (set-process-query-on-exit-flag proc nil)
    proc))

;;; Install & output buffer mode

(defun arch-install-recompile-disabled ()
  "Inform the user that recompile is disabled in arch install buffers."
  (interactive)
  (logx-echo "Recompile is disabled in arch install buffers; new commands are appended."))

(defun arch-install-kill-process ()
  "Send SIGKILL to the running arch process in the current buffer."
  (interactive)
  (if-let* ((proc (get-buffer-process (current-buffer))))
      (if (process-live-p proc)
          (progn
            (kill-process proc)
            (logx-info :cat 'arch :echo t
                       :msg (format "Sent SIGKILL to process %s" (process-name proc))))
        (user-error "Process %s is not running" (process-name proc)))
    (user-error "No process in current buffer")))

(defun arch-install-interrupt-process ()
  "Send SIGINT to the running arch process in the current buffer."
  (interactive)
  (if-let* ((proc (get-buffer-process (current-buffer))))
      (if (process-live-p proc)
          (progn
            (interrupt-process proc)
            (logx-info :cat 'arch :echo t
                       :msg (format "Sent SIGINT to process %s" (process-name proc))))
        (user-error "Process %s is not running" (process-name proc)))
    (user-error "No process in current buffer")))

(defun arch-install-stop-process ()
  "Send SIGTSTP (stop) to the running arch process in the current buffer."
  (interactive)
  (if-let* ((proc (get-buffer-process (current-buffer))))
      (if (process-live-p proc)
          (progn
            (stop-process proc)
            (logx-info :cat 'arch :echo t
                       :msg (format "Sent SIGTSTP to process %s" (process-name proc))))
        (user-error "Process %s is not running" (process-name proc)))
    (user-error "No process in current buffer")))

(defun arch-install-send-input (input)
  "Send INPUT to the current worker without echoing it in the buffer."
  (interactive (list (read-passwd "Worker input (hidden): ")))
  (let ((process (get-buffer-process (current-buffer))))
    (unless (and process (process-live-p process))
      (user-error "No live process in this buffer"))
    (process-send-string process (concat input "\n"))))

(defvar-keymap arch-install-mode-map
  :doc "Keymap for `arch-install-mode'."
  :parent compilation-mode-map
  "g"       #'arch-install-recompile-disabled
  "C-c C-k" #'arch-install-kill-process
  "C-c C-c" #'arch-install-interrupt-process
  "C-c C-i" #'arch-install-send-input
  "C-c C-z" #'arch-install-stop-process
  "k"       #'arch-install-kill-process
  "b"       #'arch-switch-to-buffer
  "q"       #'quit-window)

(define-derived-mode arch-install-mode compilation-mode "Arch-Install"
  "Major mode for Arch Linux package installation and build output buffers.
Derived from `compilation-mode' with `recompile' disabled so that successive
commands accumulate output in the buffer."
  (setq-local compilation-scroll-output nil)
  (setq-local header-line-format '(:eval (or arch--worker-status "Idle")))
  (setq-local buffer-read-only t))

(defvar-local arch--worker-status nil
  "Description of the active package operation.")

(defun arch--signal-name (sig-num)
  "Return human-readable signal name string for SIG-NUM."
  (pcase sig-num
    (1 "SIGHUP")
    (2 "SIGINT")
    (3 "SIGQUIT")
    (6 "SIGABRT")
    (9 "SIGKILL")
    (11 "SIGSEGV")
    (13 "SIGPIPE")
    (14 "SIGALRM")
    (15 "SIGTERM")
    (_ (format "SIG#%d" sig-num))))

(defun arch--init-install-buffer (buf)
  "Initialize BUF with `arch-install-mode' if not already set."
  (with-current-buffer buf
    (unless (derived-mode-p 'arch-install-mode)
      (arch-install-mode))))

(defconst arch--worker-buffer-name "*arch-package-worker*"
  "Name of the shared package operation buffer.")

(defvar arch--worker-queue nil "Pending package operations in execution order.")

(defvar arch--operation-callback nil
  "Completion callback dynamically supplied by an operation driver.")

(defun arch--worker-buffer ()
  "Return the shared package operation buffer."
  (get-buffer-create (arch--buffer-name arch--worker-buffer-name)))

(defun arch--pkg-run (pkg-name args &optional op pkg directory)
  "Queue ARGS for PKG-NAME with OP, PKG and DIRECTORY."
  (arch--worker-run args op (or pkg pkg-name) directory))

(defun arch--worker-run (args &optional op pkgs directory callback context)
  "Run or queue ARGS with OP, PKGS, and DIRECTORY in the worker buffer.
CALLBACK receives the finished process.  CONTEXT captures the host and
backend so queued commands cannot be redirected by a later host change."
  (let* ((context (or context (list arch-host arch-default-backend)))
         (callback (or callback arch--operation-callback))
         (arch-host (car context))
         (arch-default-backend (cadr context))
         (directory (arch--target-directory directory))
         (buf (arch--worker-buffer))
         (running (get-buffer-process buf)))
    (if (and running (process-live-p running))
        (progn
          (setq arch--worker-queue
                (nconc arch--worker-queue
                       (list (list args op pkgs directory callback context))))
          (logx-info :cat 'arch :echo t
                     :msg (format "Queued arch operation: %s"
                                  (mapconcat #'identity args " ")))
          nil)
      (arch--init-install-buffer buf)
      (let* ((target (file-name-as-directory (or directory (expand-file-name "~/"))))
             (default-directory (if (file-directory-p target) target
                                  (file-name-directory (directory-file-name target))))
             proc)
        (with-current-buffer buf
          (arch--set-buffer-context (car context) (cadr context))
          (setq default-directory target)
          (let ((inhibit-read-only t)
                (following (seq-filter (lambda (win) (= (window-point win) (point-max)))
                                       (get-buffer-window-list buf nil t))))
            (save-excursion
              (goto-char (point-max))
              (insert (propertize (format "\n=== [%s] $ %s ===\n"
                                        (format-time-string "%Y-%m-%d %H:%M:%S")
                                        (mapconcat #'identity args " "))
                                'face 'bold)))
            (dolist (win following) (set-window-point win (point-max)))))
        (setq proc (make-process :name "arch-worker" :buffer buf :command args
                                 :file-handler t
                                 :filter #'arch--pkg-filter :sentinel #'arch--pkg-sentinel))
        (unless (processp proc)
          (error "File handler could not start package worker"))
        (with-current-buffer buf
          (setq arch--worker-status (mapconcat #'shell-quote-argument args " "))
          (force-mode-line-update))
        (set-process-query-on-exit-flag proc nil)
        (process-put proc 'arch-worker t)
        (process-put proc 'arch-op op)
        (process-put proc 'arch-pkgs pkgs)
        (process-put proc 'arch-callback callback)
        (process-put proc 'arch-context context)
        (if arch-bury-progress-buffers (bury-buffer buf) (display-buffer buf))
        proc))))

(defun arch--pkg-filter (proc output)
  "Insert OUTPUT into PROC's buffer, rendering ANSI escape sequences as faces,
collapsing carriage-return-overwritten progress lines (git/makepkg download
and build-percentage output), and auto-scrolling displaying windows."
  (let ((buf (process-buffer proc)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (let ((inhibit-read-only t)
              (moving (= (point) (process-mark proc)))
              (following (seq-filter
                          (lambda (win)
                            (= (window-point win) (marker-position (process-mark proc))))
                          (get-buffer-window-list buf nil t))))
          (save-excursion
            (let ((start (marker-position (process-mark proc))))
              (goto-char start)
              (insert output)
              (comint-carriage-motion start (point-max))
              (ansi-color-apply-on-region start (point-max))))
          (set-marker (process-mark proc) (point-max))
          (when moving
            (goto-char (point-max)))
          (dolist (win following)
            (set-window-point win (point-max))))))))

(defun arch--pkg-sentinel (proc event)
  "Append completion notice for PROC and run post-operation hooks."
  (let ((status (process-status proc))
        (exit-code (process-exit-status proc))
        (buf (process-buffer proc)))
    (when (and buf (buffer-live-p buf))
      (with-current-buffer buf
        (let ((inhibit-read-only t)
              (following (seq-filter (lambda (win) (= (window-point win) (point-max)))
                                     (get-buffer-window-list buf nil t)))
              (time-str (format-time-string "%Y-%m-%d %H:%M:%S")))
          (when (memq status '(exit signal))
            (setq arch--worker-status nil)
            (force-mode-line-update))
          (save-excursion
            (goto-char (point-max))
            (pcase status
              ('exit
               (if (zerop exit-code)
                   (insert (propertize (format "\n[Process %s finished successfully at %s]\n"
                                               (process-name proc) time-str)
                                       'face 'compilation-info))
                 (insert (propertize (format "\n[Process %s exited abnormally with code %d at %s]\n"
                                             (process-name proc) exit-code time-str)
                                     'face 'compilation-error))))
              ('signal
               (let ((sig-name (arch--signal-name exit-code)))
                 (insert (propertize (format "\n[Process %s terminated by signal %s (%d: %s) at %s]\n"
                                             (process-name proc)
                                             sig-name
                                             exit-code
                                             (string-trim event)
                                             time-str)
                                     'face 'compilation-error))))
              (_
               (insert (propertize (format "\n[Process %s: %s at %s]\n"
                                           (process-name proc) (string-trim event) time-str)
                                   'face 'font-lock-comment-face)))))
          (set-marker (process-mark proc) (point-max))
          (dolist (win following)
            (set-window-point win (point-max)))))))
  (condition-case err
      (let* ((context (process-get proc 'arch-context))
             (arch-host (if context (car context) arch-host))
             (arch-default-backend (if context (cadr context) arch-default-backend)))
        (when-let* (((and (eq (process-status proc) 'exit)
                          (zerop (process-exit-status proc))))
                    (op (process-get proc 'arch-op))
                    (pkgs (or (process-get proc 'arch-pkgs) '(nil))))
          (pcase op
            ('install
             (let ((pkg-list (if (listp pkgs) pkgs (list pkgs))))
               (dolist (pkg pkg-list)
                 (when pkg
                   (run-hook-with-args 'arch-after-install-hook (arch--ensure-pkg pkg))))))
            ('upgrade
             (let ((pkg-list (if (listp pkgs) pkgs (list pkgs))))
               (dolist (pkg pkg-list)
                 (when pkg
                   (run-hook-with-args 'arch-after-upgrade-hook (arch--ensure-pkg pkg))))))
            ('remove
             (let ((pkg-list (if (listp pkgs) pkgs (list pkgs))))
               (dolist (pkg pkg-list)
                 (when pkg
                   (run-hook-with-args 'arch-after-remove-hook (arch--ensure-pkg pkg))))))
            ('upgrade-all
             (run-hooks 'arch-after-upgrade-all-hook)))))
    (error (logx-error :cat 'arch
                       :msg (format "Arch completion hook failed: %s"
                                    (error-message-string err)))))
  (when (and (memq (process-status proc) '(exit signal))
             (process-get proc 'arch-worker) arch--worker-queue)
    (arch--worker-next))
  (when (memq (process-status proc) '(exit signal))
    (when-let* ((callback (process-get proc 'arch-callback)))
      (process-put proc 'arch-callback nil)
      (condition-case err
          (funcall callback proc)
        (error (logx-error :cat 'arch
                           :msg (format "Arch worker callback failed: %s"
                                        (error-message-string err))))))))

(defun arch--worker-next ()
  "Start the next queued operation, reporting startup errors to its driver."
  (when arch--worker-queue
    (let ((operation (pop arch--worker-queue)))
      (condition-case err
          (apply #'arch--worker-run operation)
        (error
         (logx-error :cat 'arch :echo t
                     :msg (format "Arch worker could not start: %s"
                                  (error-message-string err)))
         (when-let* ((callback (nth 4 operation)))
           (condition-case callback-error
               (funcall callback nil)
             (error (logx-error :cat 'arch
                                :msg (format "Arch worker callback failed: %s"
                                             (error-message-string callback-error))))))
         (arch--worker-next))))))
;;; Parsers

(defun arch--parse-search-output (output)
  "Parse `pacman -Ss' OUTPUT into a list of arch-pkg structs."
  (let (pkgs)
    (with-temp-buffer
      (insert output)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties
                     (line-beginning-position)
                     (line-end-position))))
          (when (string-match "^\\([^/[:space:]]+\\)/\\([^[:space:]]+\\) \\([^[:space:]]+\\)" line)
            (let ((repo (match-string 1 line))
                  (name (match-string 2 line))
                  (version (match-string 3 line))
                  (installed-p (string-match-p "\\[installed" line)))
              (forward-line 1)
              (let ((desc (string-trim
                           (buffer-substring-no-properties
                            (line-beginning-position)
                            (line-end-position)))))
                (push (arch-pkg--make
                       :name name
                       :version version
                       :repo repo
                       :description desc
                       :installed-p installed-p)
                      pkgs))))
          (forward-line 1))))
    (nreverse pkgs)))

(defun arch--parse-info-output (output)
  "Parse `pacman -Qi' or `pacman -Si' OUTPUT for one package into a plist."
  (let (result last-key)
    (seq-do
     (lambda (line)
       (cond
        ((string-match "^\\([^[:space:]][^:]*?\\)\\s-*:\\s-*\\(.*\\)$" line)
         (setq last-key
               (intern (downcase (replace-regexp-in-string
                                  "[[:space:]]+" "-"
                                  (string-trim (match-string 1 line))))))
         (setq result (plist-put result last-key (string-trim (match-string 2 line)))))
        ((and last-key (string-match "^[[:space:]]+\\(\\S-.*\\)$" line))
         (let ((existing (or (plist-get result last-key) "")))
           (setq result (plist-put result last-key
                                   (if (string-empty-p existing)
                                       (match-string 1 line)
                                     (concat existing "  " (match-string 1 line)))))))))
     (split-string output "\n"))
    result))

(defun arch--parse-multi-info (output)
  "Parse `pacman -Qi' OUTPUT for multiple packages into a list of plists."
  (thread-last (split-string output "\n\n" t)
    (seq-map #'arch--parse-info-output)
    (seq-filter #'identity)))

(defun arch--parse-installed-output (output)
  "Parse `pacman -Q' OUTPUT into a list of arch-pkg structs."
  (thread-last (split-string output "\n" t)
    (seq-map (lambda (line)
               (let ((parts (split-string line " " t)))
                 (arch-pkg--make
                  :name (car parts)
                  :version (cadr parts)
                  :repo "local"
                  :installed-p t))))))

(defun arch--foreign-packages ()
  "Return hash table of foreign (non-sync-db, typically AUR) package names."
  (map-into
   (thread-last (split-string (arch--run-sync (list "pacman" "--query" "--foreign")) "\n" t)
     (seq-map (lambda (line) (car (split-string line " " t))))
     (seq-filter #'identity)
     (seq-map (lambda (name) (cons name t))))
   '(hash-table :test equal)))

(defun arch--parse-upgrade-lines (output)
  "Parse `checkupdates' / `pacman -Qu' / `yay -Qua' OUTPUT into plists.
Each plist has `:name', `:current', `:available', and `:ignored'."
  (let (items)
    (dolist (line (split-string (or output "") "\n" t))
      (when (string-match
             "\\`\\([^[:space:]]+\\)[[:space:]]+\\([^[:space:]]+\\)[[:space:]]+->[[:space:]]+\\([^[:space:]]+\\)\\(.*\\)\\'"
             line)
        (let ((name (match-string 1 line))
              (cur (match-string 2 line))
              (avail (match-string 3 line))
              (tail (match-string 4 line)))
          (push (list :name name
                      :current cur
                      :available avail
                      :ignored (string-match-p "\\[ignored\\]" (or tail "")))
                items))))
    (nreverse items)))

(defun arch--upgradeable-packages ()
  "Return hash table of package names with available upgrades.
Parses `pacman -Qu' output, which has the form \"name old -> new\".
Lines not matching this format (warnings, blank lines) are skipped."
  (let ((output (concat (arch--run-sync (list "pacman" "--query" "--upgrades"))
                        "\n"
                        (when (let ((default-directory (arch--target-directory)))
                                (if arch-host (executable-find "yay" t)
                                  (executable-find "yay")))
                          (arch--run-sync (list "yay" "--query" "--upgrades" "--aur") t)))))
    (map-into
     (seq-map (lambda (entry) (cons (plist-get entry :name) t))
              (arch--parse-upgrade-lines output))
     '(hash-table :test equal))))

;;; Pacman backend implementation

(defun arch--pacman-search (query)
  "Search for QUERY via pacman; return list of arch-pkg."
  (arch--parse-search-output (arch--run-sync (list "pacman" "--sync" "--search" query))))

(defun arch--yay-search (query)
  "Search for QUERY via yay; return list of arch-pkg."
  (arch--parse-search-output (arch--run-sync (list "yay" "--sync" "--search" query))))

(defun arch--yay-search-aur (query)
  "Search AUR only for QUERY via `yay'; return list of arch-pkg."
  (arch--parse-search-output (arch--run-sync (list "yay" "--sync" "--search" "--aur" query))))

(defun arch--pacman-info (pkg-name)
  "Return info plist for PKG-NAME, trying --query --info then --sync --info."
  (when-let* ((output (or (arch--run-sync (list "pacman" "--query" "--info" pkg-name) t)
                          (arch--run-sync (list "pacman" "--sync" "--info" pkg-name) t))))
    (arch--parse-info-output output)))

(defun arch--pacman-files (pkg-name)
  "Return list of files owned by PKG-NAME, or nil if not installed."
  (when-let* ((output (arch--run-sync (list "pacman" "--query" "--list" pkg-name) t)))
    (thread-last (split-string output "\n" t)
      (seq-map (lambda (line) (cadr (split-string line " " t))))
      (seq-filter #'identity)
      (seq-remove #'directory-name-p))))

(defun arch--pacman-list ()
  "Return list of installed packages as arch-pkg structs."
  (arch--parse-installed-output (arch--run-sync (list "pacman" "--query"))))

(defun arch--parse-sync-list (output)
  "Parse `pacman --sync --list' OUTPUT into a list of arch-pkg structs."
  (thread-last (split-string output "\n" t)
    (seq-filter (lambda (line) (>= (length (split-string line " " t)) 3)))
    (seq-map (lambda (line)
               (let ((parts (split-string line " " t)))
                 (arch-pkg--make
                  :name (cadr parts)
                  :version (caddr parts)
                  :repo (car parts)
                  :installed-p (string-match-p "\\[installed" line)))))))

(defun arch--pacman-list-all ()
  "Return all packages in the sync DB as arch-pkg structs."
  (arch--parse-sync-list (arch--run-sync (list "pacman" "--sync" "--list"))))

(defun arch--pacman-list-all-with-desc ()
  "Return all sync-DB packages as arch-pkg structs, including descriptions."
  (arch--parse-search-output (arch--run-sync (list "pacman" "--sync" "--search" "."))))

(defun arch--yay-aur-list ()
  "Return list of all AUR package names from `yay --sync --list --aur --quiet'."
  (seq-filter #'identity
              (split-string (or (arch--run-sync (list "yay" "--sync" "--list" "--aur" "--quiet")) "") "\n" t)))

(defun arch--yay-list-all ()
  "Return all sync-DB packages plus AUR name stubs from `yay -Slaq'.
AUR stubs use version \"<aur>\" and blank description; they update in the
list display once info is fetched and cached via `arch-list-fetch-info'."
  (let* ((sync-pkgs (arch--pacman-list-all-with-desc))
         (sync-names (map-into (seq-map (lambda (p) (cons (arch-pkg-name p) t)) sync-pkgs)
                               '(hash-table :test equal))))
    (append sync-pkgs
            (thread-last (arch--yay-aur-list)
              (seq-remove (lambda (name) (map-elt sync-names name)))
              (seq-map (lambda (name)
                         (arch-pkg--make
                          :name name
                          :version "<aur>"
                          :repo "aur"
                          :description ""
                          :installed-p nil)))))))


(defun arch--pacman-install (pkg-name &optional pkg)
  "Install PKG-NAME via pacman."
  (arch--pkg-run pkg-name
                 (list "sudo" "pacman" "--noconfirm" "--noprogressbar" "--sync" pkg-name)
                 'install
                 (or pkg pkg-name)))

(defun arch--yay-aur-batch (names op)
  "Install or upgrade AUR NAMES with yay, recording OP."
  (arch--worker-run (append '("yay" "--sync" "--noconfirm") names) op names))

(defun arch--pacman-install-batch (pkg-names)
  "Install PKG-NAMES via one pacman --sync invocation into the worker buffer."
  (arch--worker-run (append (list "sudo" "pacman" "--noconfirm" "--noprogressbar" "--sync") pkg-names)
                    'install
                    pkg-names))

(defun arch--pacman-remove (pkg-name &optional pkg)
  "Remove PKG-NAME via pacman."
  (arch--pkg-run pkg-name
                 (list "sudo" "pacman" "--noconfirm" "--noprogressbar"
                       "--remove" "--nosave" "--recursive" pkg-name)
                 'remove
                 (or pkg pkg-name)))

(defun arch--pacman-upgrade (pkg-name &optional pkg)
  "Upgrade PKG-NAME via pacman."
  (arch--pkg-run pkg-name
                 (list "sudo" "pacman" "--noconfirm" "--noprogressbar" "--sync" pkg-name)
                 'upgrade
                 (or pkg pkg-name)))

(defun arch--pacman-upgrade-all ()
  "Full system upgrade via pacman."
  (arch--pkg-run "pacman"
                 (list "sudo" "pacman" "--noconfirm" "--noprogressbar"
                       "--sync" "--refresh" "--sysupgrade")
                 'upgrade-all))

(defun arch--yay-remove (pkg-name &optional pkg)
  "Remove PKG-NAME via yay."
  (arch--pkg-run pkg-name
                 (list "yay" "--noconfirm" "--noprogressbar"
                       "--remove" "--nosave" "--recursive" pkg-name)
                 'remove
                 (or pkg pkg-name)))

(defun arch--pacman-upgrade-all-warn-aur ()
  "Full system upgrade via pacman only; logs a warning that AUR/foreign
packages are not covered.  Pacman has no visibility into AUR package
versions, so upgrading those requires rebuilding individually via
`arch-abs-install'."
  (logx-warn :cat 'arch :echo t
             :msg "arch: upgrading via pacman only — AUR/foreign packages will not be upgraded")
  (arch--pacman-upgrade-all))

;;; Pacman system operations

;;;###autoload
(defun arch-sync ()
  "Refresh package indexes through the selected backend."
  (interactive)
  (funcall (or (arch-backend-sync-fn (arch--default-backend))
               (user-error "Backend does not support index refresh"))))

;;;###autoload
(defun arch-sync-force ()
  "Force index refresh through the selected backend when supported."
  (interactive)
  (funcall (or (arch-backend-sync-fn (arch--default-backend))
               (user-error "Backend does not support index refresh")) t))

(defun arch--pacman-sync (&optional force)
  "Refresh pacman indexes, forcing re-download when FORCE is non-nil."
  (arch--pkg-run "pacman" (append '("sudo" "pacman" "--noconfirm" "--noprogressbar"
                                           "--sync" "--refresh")
                                    (when force '("--refresh")))))

;;;###autoload
(defun arch-upgrade-system ()
  "Upgrade installed packages without syncing databases (`pacman -Su')."
  (interactive)
  (when (equal arch-default-backend "apt")
    (user-error "Use arch-upgrade-all for a full Debian upgrade"))
  (when (yes-or-no-p "Upgrade system without syncing databases? ")
    (arch--pkg-run "pacman"
                   (list "sudo" "pacman" "--noconfirm" "--noprogressbar"
                         "--sync" "--sysupgrade")
                   'upgrade-all)))

;;; AUR abs build

(defcustom arch-abs-directory "~/abs/"
  "Directory where AUR packages are cloned for building via makepkg."
  :type 'directory
  :group 'arch)

(defun arch--aur-abs-pkg-dir (pkg-name)
  "Return the abs clone directory for PKG-NAME."
  (expand-file-name pkg-name (arch--target-directory arch-abs-directory)))

(defun arch--aur-abs-clone-url (pkg-name)
  "Return the AUR git URL for PKG-NAME."
  (format "https://aur.archlinux.org/%s.git" pkg-name))

(defalias 'arch--abs-clone-url #'arch--aur-abs-clone-url)
(defalias 'arch--abs-pkg-dir #'arch--aur-abs-pkg-dir)

(defvar arch--aur-operation nil
  "Operation to record for ABS installs dispatched as upgrades.")

(defun arch--aur-abs-install (pkg-name &optional pkg op)
  "Install PKG-NAME from AUR: clone to abs dir, then run makepkg -sfi.
Registered as AUR backend's `abs-install-fn'; called via `arch-abs-install'."
  (make-directory (arch--target-directory arch-abs-directory) t)
  (let* ((pkg-dir (arch--aur-abs-pkg-dir pkg-name))
         (shell-dir (file-local-name pkg-dir))
         (fetch-cmd (if (file-directory-p pkg-dir)
                        (format "git -C %s pull --quiet" (shell-quote-argument shell-dir))
                      (format "git clone %s %s"
                              (shell-quote-argument (arch--aur-abs-clone-url pkg-name))
                              (shell-quote-argument shell-dir)))))
    (arch--pkg-run pkg-name
                   (list "bash" "-c"
                         (format "%s && cd %s && makepkg --syncdeps --force --install --noconfirm --noprogressbar"
                                 fetch-cmd
                                 (shell-quote-argument shell-dir)))
                   (or op arch--aur-operation 'install)
                   (or pkg pkg-name)
                   pkg-dir)))

(defun arch--aur-abs-rebuild (pkg-name &optional pkg)
  "Rebuild PKG-NAME in its existing abs directory without pulling.
Registered as AUR backend's `abs-rebuild-fn'; called via `arch-abs-rebuild'."
  (let ((pkg-dir (arch--aur-abs-pkg-dir pkg-name)))
    (unless (file-directory-p pkg-dir)
      (user-error "No abs directory for %s; use arch-abs-install first" pkg-name))
    (arch--pkg-run pkg-name
                   (list "bash" "-c"
                         (format "cd %s && makepkg --syncdeps --force --install --noconfirm --noprogressbar"
                                 (shell-quote-argument (file-local-name pkg-dir))))
                   'upgrade
                   (or pkg pkg-name)
                   pkg-dir)))

;;;###autoload
(defun arch-abs-install (pkg-name)
  "Install or upgrade PKG-NAME from AUR via `arch-aur-backend' abs-install-fn."
  (interactive "sAUR package name: ")
  (funcall (or (arch-backend-abs-install-fn (arch--aur-backend))
              (user-error "Backend %S does not support AUR source installs"
                          (arch-backend-name (arch--aur-backend))))
          pkg-name))

;;;###autoload
(defun arch-abs-rebuild (pkg-name)
  "Rebuild PKG-NAME from AUR clone via `arch-aur-backend' abs-rebuild-fn."
  (interactive "sAUR package name: ")
  (funcall (or (arch-backend-abs-rebuild-fn (arch--aur-backend))
              (user-error "Backend %S does not support AUR source rebuilds"
                          (arch-backend-name (arch--aur-backend))))
          pkg-name))

(defun arch--aur-run (names op)
  "Install or upgrade AUR NAMES with configured method, recording OP."
  (pcase arch-aur-install-method
    ('abs (let ((arch--aur-operation op))
            (seq-do #'arch-abs-install names)))
    ('helper
     (let* ((backend (arch--aur-backend))
            (fn (or (arch-backend-aur-batch-fn backend)
                    (user-error "Backend %s has no AUR helper batch operation"
                                (arch-backend-name backend)))))
       (funcall fn names op)))
    (_ (user-error "Invalid AUR install method: %s" arch-aur-install-method))))

(defun arch--package-aur-p (name)
  "Return non-nil when NAME is a known AUR package."
  (or (equal (plist-get (arch--cache-get name) 'repository) "aur")
      (arch--pkg-aur-source-p name)
      (when-let* ((fn (arch-backend-list-all-fn (arch--default-backend)))
                  (pkg (seq-find (lambda (p) (equal (arch-pkg-name p) name))
                                 (funcall fn))))
        (or (arch-pkg-aur-p pkg) (equal (arch-pkg-repo pkg) "aur")))))

;;; ACR search/select

(defun arch--select-from-pkgs (pkgs prompt)
  "ACR-select from PKGS list with PROMPT; return selected name or nil."
  (let ((index (map-into
                (seq-map (lambda (p) (cons (arch-pkg-name p) p)) pkgs)
                '(hash-table :test equal))))
    (annotated-completing-read
     (seq-map (lambda (pkg)
                (cons (arch-pkg-name pkg)
                      (format "[%s] %s%s"
                              (or (arch-pkg-repo pkg) "?")
                              (or (arch-pkg-description pkg) "")
                              (if (arch-pkg-installed-p pkg) " [installed]" ""))))
              pkgs)
     :prompt prompt
     :require-match t
     :category 'arch-package
     :group-name (lambda (name)
                   (when-let* ((pkg (map-elt index name)))
                     (or (arch-pkg-repo pkg) "other"))))))

(defconst arch--install-method-labels
  '((direct  . "Install via package manager")
    (abs     . "Build from AUR source (clone + makepkg)")
    (rebuild . "Rebuild existing AUR source clone"))
  "Display labels for install method symbols used in `arch--install-dispatch'.")

(defun arch--install-dispatch (pkg-name)
  "Install PKG-NAME using the active backend's install-methods alist.
Filters out `rebuild' when no abs directory exists.  Method selection:
prefer `arch-default-install-method' (user override), then the backend's
`default-install-method'; auto-selects when only one method is available;
always prompts when called with a prefix argument."
  (let* ((backend (arch--default-backend))
         (all-methods (arch-backend-install-methods backend))
         (methods (seq-filter (lambda (m)
                                (or (not (eq (car m) 'rebuild))
                                    (file-directory-p (arch--aur-abs-pkg-dir pkg-name))))
                              all-methods))
         (effective-default (or arch-default-install-method
                                (arch-backend-default-install-method backend)))
         (method
          (cond
           ((null (cdr methods)) (caar methods))
           ((and effective-default
                 (not current-prefix-arg)
                 (assq effective-default methods))
            effective-default)
           (t (intern (annotated-completing-read
                       (seq-map (lambda (m)
                                  (cons (symbol-name (car m))
                                        (or (cdr (assq (car m) arch--install-method-labels))
                                            (symbol-name (car m)))))
                                methods)
                       :prompt (format "Install %s: " pkg-name)
                       :require-match t))))))
    (when-let* ((fn (cdr (assq method methods))))
      (funcall fn pkg-name))))

(defun arch--select-package-to-install (&optional prompt)
  "ACR-select a package name to install from all known packages.
Return the selected name, or nil if the user cancels."
  (let* ((backend (arch--default-backend))
         (pkgs (if-let* ((fn (arch-backend-list-all-fn backend)))
                    (funcall fn)
                  (arch--pacman-list-all)))
         (index (map-into (seq-map (lambda (p) (cons (arch-pkg-name p) p)) pkgs)
                          '(hash-table :test equal))))
    (annotated-completing-read
     (seq-map (lambda (pkg)
                (cons (arch-pkg-name pkg)
                      (format "[%s] (%s)" (arch-pkg-repo pkg) (arch-pkg-version pkg))))
              pkgs)
     :prompt (or prompt "Install package: ")
     :require-match t
     :category 'arch-package
     :group-name (lambda (name)
                   (when-let* ((pkg (map-elt index name)))
                     (arch-pkg-repo pkg))))))

(defun arch--install-with-installed-guard (name installed-p)
  "Install NAME via `arch--install-dispatch' unless INSTALLED-P.
When NAME is already installed, `i' should not silently reinstall it, so
prompt to select a different package to install instead.  Use an upgrade
command to reinstall or upgrade an already-installed package."
  (if installed-p
      (when-let* ((other (arch--select-package-to-install
                          (format "%s is already installed; install: " name))))
        (arch--install-dispatch other))
    (arch--install-dispatch name)))

(defun arch--search-packages (query aur-only)
  "Return packages matching QUERY, searching only AUR when AUR-ONLY."
  (if aur-only
      (let* ((backend (arch--aur-backend))
             (fn (or (arch-backend-aur-search-fn backend)
                     (user-error "Backend %S does not support AUR-only search"
                                 (arch-backend-name backend)))))
        (funcall fn query))
    (funcall (or (arch-backend-search-fn (arch--default-backend))
                 (user-error "Backend does not support search")) query)))

(defvar-local arch--list-backend nil
  "Backend used by the current arch-list buffer.")

(defvar-local arch--list-search nil
  "Search query and AUR-only flag for this list, or nil.")

(defun arch--search-list (query aur-only)
  "Display results for QUERY in a package list; AUR-ONLY limits the search."
  (let ((host arch-host)
        (backend arch-default-backend)
        (buf (get-buffer-create
              (arch--buffer-name (if aur-only "*arch-aur-search*" "*arch-search*")))))
    (with-current-buffer buf
      (arch--init-list-buffer host backend)
      (setq arch--list-backend (arch--default-backend)
            arch--list-search (cons query aur-only))
      (arch-list-refresh)
      (setq dashux--base (dashux-copy-state dashux--current)))
    (pop-to-buffer buf)))

;;;###autoload
(defun arch-search (query)
  "Search registered backends for QUERY and display a package list."
  (interactive "sSearch packages: ")
  (arch--search-list query nil))

;;;###autoload
(defun arch-search-aur (query)
  "Search the AUR for QUERY and display a package list."
  (interactive "sSearch AUR: ")
  (arch--search-list query t))

;;;###autoload
(defun arch-find-package ()
  "ACR-select from all sync-DB packages and open arch-info.
Annotation mirrors columns: [repo]  Stat  (version)  description."
  (interactive)
  (arch--ensure-context)
  (unless arch--cache-populated-p
    (arch--populate-cache))
  (let* ((backend (arch--default-backend))
         (pkgs (if-let* ((fn (arch-backend-list-all-fn backend)))
                    (funcall fn)
                  (arch--pacman-list-all)))
         (index (map-into (seq-map (lambda (p) (cons (arch-pkg-name p) p)) pkgs)
                          '(hash-table :test equal)))
         (candidates
          (seq-map (lambda (pkg)
                     (let* ((name (arch-pkg-name pkg))
                            (plist (arch--cache-get name))
                            (status (if plist
                                        (let* ((explicit (equal (plist-get plist 'install-reason)
                                                                "Explicitly installed"))
                                               (req (plist-get plist 'required-by))
                                               (req-p (and req (not (equal req "None")))))
                                          (concat (if explicit "E" "D")
                                                  (if req-p "+req" "   ")))
                                      "     ")))
                       (cons name
                             (format "[%s]  %s  (%s)  %s"
                                     (arch-pkg-repo pkg)
                                     status
                                     (arch-pkg-version pkg)
                                     (or (plist-get plist 'description)
                                         (arch-pkg-description pkg)
                                         "")))))
                   pkgs))
         (selected (annotated-completing-read
                    candidates
                    :prompt "Package: "
                    :require-match t
                    :category 'arch-package
                    :group-name (lambda (name)
                                  (when-let* ((pkg (map-elt index name)))
                                    (arch-pkg-repo pkg))))))
    (when selected
      (arch-show-info selected))))

;;; Package info view

(defun arch--info-buffer-name (pkg-name)
  "Return the buffer name for PKG-NAME's info buffer."
  (arch--buffer-name (format "*arch-info<%s>*" pkg-name)))

(defvar-local arch--info-package nil
  "Package name displayed in the current arch-info buffer.")

(defvar-local arch--info-aur-p nil
  "Non-nil if the package displayed in the current arch-info buffer is from AUR.")

;;; YAML rendering helpers

(defconst arch--info-fields
  '(("name"           name           nil)
    ("version"        version         nil)
    ("repository"     repository      nil)
    ("description"    description     nil)
    ("url"            url             nil)
    ("licenses"       licenses        nil)
    ("depends-on"     depends-on      t)
    ("optional-deps"  optional-deps   t)
    ("required-by"    required-by     t)
    ("install-reason" install-reason  nil)
    ("install-date"   install-date    nil)
    ("installed-size" installed-size  nil)
    ("packager"       packager        nil))
  "Fields shown in arch-info: (yaml-key plist-symbol multi-value-p).")

(defun arch--yaml-split (value)
  "Split a pacman multi-value string into a list."
  (seq-remove #'string-empty-p
              (mapcar #'string-trim (split-string value "[[:space:]]\\{2,\\}" t))))

(defun arch--yaml-key-str (key)
  "Return KEY as a propertized YAML key string."
  (propertize (concat key ":") 'face 'arch-face-yaml-key))

(defun arch--yaml-insert-pair (key value)
  "Insert a YAML `key: value' line."
  (insert (arch--yaml-key-str key) " " value "\n"))

(defun arch--yaml-insert-list (key items)
  "Insert a YAML key with a block sequence of ITEMS.
List items containing ': ' are single-quoted to avoid YAML mapping ambiguity."
  (insert (arch--yaml-key-str key) "\n")
  (seq-do (lambda (item)
            (insert "  - "
                    (if (string-match-p ": " item)
                        (format "'%s'" (replace-regexp-in-string "'" "''" item))
                      item)
                    "\n"))
          items))

(defun arch--yaml-insert-url (key url)
  "Insert a YAML key with URL as a clickable hyperlink button."
  (insert (arch--yaml-key-str key) " ")
  (insert-text-button url
                      'action (lambda (_b) (browse-url url))
                      'follow-link t
                      'help-echo "mouse-1: open in browser")
  (insert "\n"))

(defun arch--yaml-insert-eww-url (key url)
  "Insert a YAML key with URL as a button that opens in eww."
  (insert (arch--yaml-key-str key) " ")
  (insert-text-button url
                      'action (lambda (_b) (eww url))
                      'follow-link t
                      'help-echo "mouse-1: open in eww")
  (insert "\n"))

(defun arch--pkg-aur-source-p (pkg-name)
  "Return non-nil if PKG-NAME is a foreign (AUR) package.
Checked via `arch--foreign-packages', the same pacman `--query --foreign'
lookup used by the package list view."
  (and (map-elt (funcall (or (arch-backend-foreign-fn (arch--default-backend))
                             #'arch--foreign-packages)) pkg-name) t))

(defun arch--info-render (pkg-name plist files)
  "Render PKG-NAME info from PLIST and FILES as YAML into the current buffer."
  (let ((inhibit-read-only t)
        (aur-p arch--info-aur-p))
    (erase-buffer)
    (seq-do
     (lambda (field)
       (when-let* ((val (plist-get plist (cadr field)))
                   ((not (equal val "None"))))
         (cond
            ((caddr field)
             (arch--yaml-insert-list (car field) (arch--yaml-split val)))
            ((equal (car field) "url")
             (arch--yaml-insert-url (car field) val))
            (t
             (arch--yaml-insert-pair (car field) val)))))
     arch--info-fields)
    (when aur-p
      (arch--yaml-insert-url     "aur-url"
                                 (format "https://aur.archlinux.org/packages/%s" pkg-name))
      (arch--yaml-insert-url     "aur-git"
                                 (format "https://aur.archlinux.org/%s.git" pkg-name))
      (arch--yaml-insert-eww-url "pkgbuild"
                                 (format "https://aur.archlinux.org/cgit/aur.git/plain/PKGBUILD?h=%s"
                                         pkg-name)))
    (when files
      (arch--yaml-insert-list "files" files))))

(defvar-keymap arch-info-map
  :doc "Keymap for arch info help buffers.  Inherits `help-mode-map'."
  :parent help-mode-map
  "q" #'quit-window
  "i" #'arch-info-install
  "r" #'arch-info-remove
  "u" #'arch-info-upgrade
  "s" #'arch-search
  "S" #'arch-search-aur
  "l" #'arch-list
  "p" #'arch-find-package)
(define-key arch-info-map (kbd "K") #'arch-kill-buffers)
(define-key arch-info-map (kbd "b") #'arch-switch-to-buffer)
(define-key arch-info-map (kbd "?") #'arch-info-menu)

;;;###autoload
(defun arch-show-info (pkg-name &optional fallback)
  "Display detailed info for PKG-NAME in a read-only buffer."
  (interactive "sPackage name: ")
  (let* ((host arch-host)
         (backend-name arch-default-backend)
         (backend (arch--default-backend))
         (plist (or (arch--cached-info pkg-name) fallback
                    (user-error "No info found for package %S" pkg-name)))
         (files (funcall (arch-backend-files-fn backend) pkg-name))
         (buf-name (arch--info-buffer-name pkg-name)))
    (with-help-window buf-name
      (with-current-buffer standard-output
        (arch--set-buffer-context host backend-name)
        (setq arch--info-package pkg-name)
        (setq arch--info-aur-p (or (equal (plist-get plist 'repository) "aur")
                                   (arch--pkg-aur-source-p pkg-name)))
        (when-let* ((arch--info-aur-p)
                    (pkg-dir (arch--aur-abs-pkg-dir pkg-name))
                    ((file-directory-p pkg-dir)))
          (setq default-directory pkg-dir))
        (arch--info-render pkg-name plist files)
        (goto-char (point-min))))
    (when-let* ((buf (get-buffer buf-name)))
      (with-current-buffer buf
        (use-local-map arch-info-map)))))


(transient-define-prefix arch-info-menu ()
  "Actions for the arch package info buffer."
  [["Install"
    ("i"  "Install"     arch-info-install)]
   ["Modify"
    ("r"  "Remove"      arch-info-remove)
    ("u"  "Upgrade"     arch-info-upgrade)]
   ["AUR (abs)"
    ("bi" "Install/upgrade"     arch-info-abs-install
     :inapt-if-nil arch--info-aur-p)
    ("br" "Reinstall (no pull)" arch-info-abs-rebuild
     :inapt-if-nil arch--info-aur-p)]
   ["Navigate"
    ("ss" "Search"               arch-search)
    ("sa" "Search AUR"           arch-search-aur)
    ("p"  "Find package"         arch-find-package)
    ("l"  "Package list"         arch-list)
    ("o"  "Switch buffer"        arch-switch-to-buffer)
    ("ki" "Kill buffers"         arch-kill-buffers)
    ("q"  "Quit"                 quit-window)]])

;;;###autoload
(defun arch-kill-info-buffers ()
  "Kill all *arch-info<...>* package info buffers."
  (interactive)
  (let ((killed 0))
    (seq-do (lambda (buf)
              (when (string-match-p "^\\*arch-info<" (buffer-name buf))
                (kill-buffer buf)
                (setq killed (1+ killed))))
            (buffer-list))
    (logx-info :cat 'arch :echo t
               :msg (format "arch: killed %d info buffer%s"
                            killed (if (= killed 1) "" "s")))))

;;;###autoload
(defun arch-kill-progress-buffers ()
  "Kill all *arch:<pkg>* and shared worker progress buffers.
Buffers with a still-running process are left alone."
  (interactive)
  (let ((killed 0) (skipped 0))
    (seq-do (lambda (buf)
              (when (arch--progress-buffer-p buf nil)
                (if (get-buffer-process buf)
                    (setq skipped (1+ skipped))
                  (kill-buffer buf)
                  (setq killed (1+ killed)))))
            (buffer-list))
    (logx-info :cat 'arch :echo t
               :msg (format "arch: killed %d progress buffer%s%s"
                            killed (if (= killed 1) "" "s")
                            (if (> skipped 0)
                                (format " (%d still running, skipped)" skipped)
                              "")))))

;;;###autoload
(defun arch-kill-buffers ()
  "Kill all arch progress and info buffers.
See `arch-kill-progress-buffers' and `arch-kill-info-buffers'."
  (interactive)
  (arch-kill-progress-buffers)
  (arch-kill-info-buffers))

(defun arch-info-install ()
  "Install package in buffer, selecting method via `arch--install-dispatch'.
If it is already installed, prompts to select a different package instead of
reinstalling; use `arch-info-upgrade' to upgrade/reinstall it."
  (interactive)
  (let ((installed (plist-get (arch--cached-info arch--info-package) 'install-date)))
    (if (and arch--info-aur-p (not installed))
        (arch--aur-run (list arch--info-package) 'install)
      (arch--install-with-installed-guard arch--info-package installed))))

(defun arch-info-remove ()
  "Remove the package shown in this buffer."
  (interactive)
  (when (yes-or-no-p (format "Remove %s? " arch--info-package))
    (funcall (arch-backend-remove-fn (arch--default-backend)) arch--info-package)))

(defun arch-info-upgrade ()
  "Upgrade the package shown in this buffer."
  (interactive)
  (if arch--info-aur-p
      (arch--aur-run (list arch--info-package) 'upgrade)
    (when-let* ((fn (arch-backend-upgrade-fn (arch--default-backend))))
      (funcall fn arch--info-package))))

(defun arch-info-abs-install ()
  "Install or upgrade the package shown in this buffer from AUR source.
See `arch-abs-install'."
  (interactive)
  (arch-abs-install arch--info-package))

(defun arch-info-abs-rebuild ()
  "Reinstall the package shown in this buffer from its existing abs clone.
See `arch-abs-rebuild'."
  (interactive)
  (arch-abs-rebuild arch--info-package))

;;; Tabulated list view

(defconst arch--list-buffer-name "*arch-packages*"
  "Name of the arch package list buffer.")

;; window placement: progress buffers take over an existing window rather
;; than popping a new one, but never displace the arch package list window

(defun arch--progress-buffer-p (buf _action)
  "Return non-nil if BUF is *arch:<pkg>* or the shared worker buffer.
BUF may be a buffer or a buffer name, per the `display-buffer-alist'
condition-function contract."
  (let ((name (if (bufferp buf) (buffer-name buf) buf)))
    (or (string-match-p "^\\*arch:" name)
        (string-prefix-p (string-remove-suffix "*" arch--worker-buffer-name) name))))

(defun arch--info-buffer-p (buf)
  "Return non-nil if BUF is an *arch-info<...>* package info buffer.
BUF may be a buffer or a buffer name."
  (string-match-p "^\\*arch-info<" (if (bufferp buf) (buffer-name buf) buf)))

(defun arch--transient-buffer-p (buf _action)
  "Return non-nil if BUF is an arch progress or info buffer.
Covers the same buffers as `arch--progress-buffer-p' plus
`arch--info-buffer-p'; these reuse each other's window instead of splitting.
BUF may be a buffer or a buffer name, per the `display-buffer-alist'
condition-function contract."
  (or (arch--progress-buffer-p buf nil)
      (arch--info-buffer-p buf)))

(defun arch--takeover-window (buffer _alist)
  "Action: display BUFFER by taking over another arch progress/info window.
Prefers a window already showing a buffer of the same kind (progress vs.
info) as BUFFER, then any other arch progress/info window, then any other
non-dedicated window.  Never takes over the window showing
`arch--list-buffer-name'."
  (let* ((same-kind-p (if (arch--info-buffer-p buffer)
                          #'arch--info-buffer-p
                        (lambda (b) (arch--progress-buffer-p b nil))))
         (candidates (seq-remove
                     (lambda (w)
                       (or (window-dedicated-p w)
                           (equal (buffer-name (window-buffer w)) arch--list-buffer-name)
                           (with-current-buffer (window-buffer w)
                             (derived-mode-p 'arch-list-mode))))
                     (window-list nil 'nomini))))
    (when-let* ((win (or (seq-find (lambda (w) (funcall same-kind-p (window-buffer w))) candidates)
                         (seq-find (lambda (w) (arch--transient-buffer-p (window-buffer w) nil)) candidates)
                         (seq-find (lambda (w) (not (eq w (selected-window)))) candidates)
                         (car candidates))))
      (set-window-buffer win buffer)
      win)))

(add-to-list 'display-buffer-alist
             '(arch--transient-buffer-p
               (arch--takeover-window
                display-buffer-pop-up-window)))

;;; Buffer switching

(defun arch--buffer-kind (buf)
  "Return a label string categorizing arch-related buffer BUF, or nil.
Used to group candidates in `arch-switch-to-buffer'."
  (let ((name (buffer-name buf)))
    (cond
     ((or (equal name arch--list-buffer-name)
          (with-current-buffer buf (derived-mode-p 'arch-list-mode))) "list")
     ((arch--info-buffer-p name) "info")
     ((arch--progress-buffer-p name nil) "compile")
     (t nil))))

(defun arch--buffer-annotation (buf)
  "Return an annotation string for arch buffer BUF in `arch-switch-to-buffer'."
  (pcase (arch--buffer-kind buf)
    ("compile" (if (get-buffer-process buf) "running" "idle"))
    ("info" (or (buffer-local-value 'arch--info-package buf) ""))
    (_ "")))

;;;###autoload
(defun arch-switch-to-buffer ()
  "ACR-select and switch to an open arch buffer, grouped by list/info/compile."
  (interactive)
  (let ((buffers (seq-filter #'arch--buffer-kind (buffer-list))))
    (unless buffers
      (user-error "No arch buffers open"))
    (switch-to-buffer
     (annotated-completing-read
      (seq-map (lambda (buf) (cons (buffer-name buf) (arch--buffer-annotation buf)))
               buffers)
      :prompt "Switch to arch buffer: "
      :require-match t
      :category 'arch-buffer
      :group-name (lambda (name) (arch--buffer-kind (get-buffer name)))))))

(defvar-local arch--marked (make-hash-table :test #'equal)
  "Hash table of marked package names in the current arch-list buffer.")

(defvar-local arch--filter nil
  "Current filter predicate (arch-pkg → bool) for arch-list, or nil for no filter.")

(defvar-local arch--all-entries nil
  "Full unfiltered tabulated-list entries for the current arch-list buffer.")

(defvar-local arch--view-cached nil
  "Non-nil after the current view's scoped pool has been populated.")

(defvar-local arch--list-wide nil
  "When non-nil, arch-list shows all sync-DB packages rather than installed only.")

(defun arch--enrich-pkg (pkg foreign upgradeable)
  "Set aur-p, upgradeable-p, explicit-p, and required-by-p on PKG from context."
  (let* ((name (arch-pkg-name pkg))
         (plist (arch--cache-get name))
         (req (when plist (plist-get plist 'required-by))))
    (setf (arch-pkg-aur-p pkg) (or (equal (arch-pkg-repo pkg) "aur")
                                   (and (map-elt foreign name) t)))
    (setf (arch-pkg-upgradeable-p pkg) (and (map-elt upgradeable name) t))
    (when plist
      (setf (arch-pkg-explicit-p pkg)
            (equal (plist-get plist 'install-reason) "Explicitly installed"))
      (setf (arch-pkg-required-by-p pkg)
            (and req (not (equal req "None")))))
    (when (plist-member plist 'orphan-p)
      (setf (arch-pkg-orphan-p pkg) (plist-get plist 'orphan-p))))
  pkg)

(defun arch--pkg-repo-display (pkg)
  "Return the display string for PKG's repository."
  (cond
   ((arch-pkg-aur-p pkg) "aur")
   ((plist-get (arch--cache-get (arch-pkg-name pkg)) 'repository))
   ((equal (arch-pkg-repo pkg) "local") "")
   (t (arch-pkg-repo pkg))))

(defun arch--pkg-status (pkg)
  "Return a 5-char propertized status string for PKG.
avail=not installed  expl=explicit  E+req=explicit+required by others
dep=dependency  D+req=dep+required by others  orphn=orphaned dependency"
  (if (arch-pkg-installed-p pkg)
      (let* ((explicit (arch-pkg-explicit-p pkg))
             (req (arch-pkg-required-by-p pkg))
             (orphan (and (not explicit) (not req)))
             (str (cond
                   (orphan "orphn")
                   ((and explicit req) "E+req")
                   (explicit "expl")
                   (req "D+req")
                   (t "dep")))
             (face (if orphan 'arch-face-orphan 'arch-face-installed))
             (desc (string-join
                    (list (if (arch-pkg-aur-p pkg) "AUR" "official repo")
                          (if explicit "explicitly installed" "installed as dependency")
                          (if req "required by other packages" "not required by other packages"))
                    " · ")))
        (propertize str 'face face 'help-echo desc))
    (propertize "avail" 'face 'arch-face-available
                'help-echo "available in repository, not installed")))

(defun arch--list-name-string (name markedp)
  "Return NAME propertized as a hyperlink, bold when MARKEDP."
  (propertize name 'face (if markedp 'arch-face-pkg-link-marked 'arch-face-pkg-link)))

(defun arch--build-list-entry (pkg marked)
  "Build a tabulated-list entry for arch-pkg PKG.
MARKED is a hash table of marked package names."
  (let ((desc (or (plist-get (arch--cache-get (arch-pkg-name pkg)) 'description)
                  (arch-pkg-description pkg)
                  ""))
        (ver (or (plist-get (arch--cache-get (arch-pkg-name pkg)) 'version)
                 (arch-pkg-version pkg) "")))
    (list pkg
          (vector
           (arch--list-name-string (arch-pkg-name pkg) (map-elt marked (arch-pkg-name pkg)))
           (arch--pkg-repo-display pkg)
           (arch--pkg-status pkg)
           (if (arch-pkg-upgradeable-p pkg)
               (propertize ver 'face 'arch-face-version-old)
             ver)
           desc))))

(defvar arch-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    map)
  "Keymap for `arch-list-mode'.")

(define-key arch-list-mode-map (kbd "B")   #'arch-list-abs-install)
(define-key arch-list-mode-map (kbd "v i") #'arch-list-view-installed)
(define-key arch-list-mode-map (kbd "v u") #'arch-list-view-upgradeable)
(define-key arch-list-mode-map (kbd "i")   #'arch-list-install)
(define-key arch-list-mode-map (kbd "I")   #'arch-list-fetch-info)
(define-key arch-list-mode-map (kbd "a")   #'arch-list-actions)
(define-key arch-list-mode-map (kbd "r")   #'arch-list-remove)
(define-key arch-list-mode-map (kbd "f")   #'dashux-filter)
(define-key arch-list-mode-map (kbd "F")   #'arch-list-filter-clear)
(define-key arch-list-mode-map (kbd "u")   #'arch-list-upgrade)
(define-key arch-list-mode-map (kbd "U")   #'arch-list-upgrade-all)
(define-key arch-list-mode-map (kbd "x u") #'arch-list-upgrade-marked)
(define-key arch-list-mode-map (kbd "SPC") #'arch-list-toggle-mark)
(define-key arch-list-mode-map (kbd "m")   #'arch-list-menu)
(define-key arch-list-mode-map (kbd "M")   #'arch-list-unmark-all)
(define-key arch-list-mode-map (kbd "DEL") #'arch-list-unmark)
(define-key arch-list-mode-map (kbd "s")   #'arch-search)
(define-key arch-list-mode-map (kbd "S")   #'arch-search-aur)
(define-key arch-list-mode-map (kbd "j")   #'arch-list-find)
(define-key arch-list-mode-map (kbd "w")   #'arch-list-toggle-wide)
(define-key arch-list-mode-map (kbd "K")   #'arch-kill-buffers)
(define-key arch-list-mode-map (kbd "g")   #'arch-list-refresh)
(define-key arch-list-mode-map (kbd "C")   #'arch-cache-reload)
(define-key arch-list-mode-map (kbd "RET") #'arch-list-show-info)
(define-key arch-list-mode-map (kbd "b")   #'arch-switch-to-buffer)
(define-key arch-list-mode-map (kbd "?")   #'arch-list-menu)

(define-derived-mode arch-list-mode tabulated-list-mode "arch"
  "Major mode for browsing and managing Arch Linux packages.

Columns: Name | Repo | Stat | Version | Description
  Repo: repository (core/extra/aur/…)
  Stat: expl=explicit, dep=dependency, req=required, avail=not installed
  Version: shown in bold red when an upgrade is available

Marks: SPC toggles, m marks, DEL unmarks, M unmarks all.
Filter: f to set, F to clear.  a for package actions menu.
Wide mode: w toggles all-packages view (installed-only vs full sync DB).

\\{arch-list-mode-map}"
  (setq tabulated-list-format
        (vector
         '("Name"        30 t)
         '("Repo"         7 t)
         '("Stat"         5 t)
         '("Version"     15 t)
         '("Description" 44 nil)))
  (setq tabulated-list-sort-key '("Name" . nil))
  (tabulated-list-init-header)
  (setq arch--marked (make-hash-table :test #'equal))
  (arch--list-setup)
  (dashux-mode 1)
  (let ((map (copy-keymap dashux-mode-map))
        (views (copy-keymap dashux-map)))
    (keymap-set views "i" #'arch-list-view-installed)
    (keymap-set views "u" #'arch-list-view-upgradeable)
    (keymap-set map "v" (cons "views" views))
    (setq-local minor-mode-overriding-map-alist
                (cons (cons 'dashux-mode map) minor-mode-overriding-map-alist))))

(defun arch-list-toggle-wide ()
  "Toggle between installed-only and all-packages (sync DB) view."
  (interactive)
  (setq arch--list-search nil
        arch--list-wide (not arch--list-wide))
  (arch-list-refresh)
  (logx-echo "arch: %s" (if arch--list-wide "showing all packages" "showing installed only")))

(defun arch-list-refresh ()
  "Refresh the arch package list buffer."
  (interactive)
  (arch--ensure-context)
  (unless (or arch--cache-populated-p arch--list-cache-timer)
    (arch--populate-cache))
  (let* ((backend (or arch--list-backend (arch--default-backend)))
         (foreign (if-let* ((fn (arch-backend-foreign-fn backend)))
                      (funcall fn)
                    (arch--foreign-packages)))
         (upgradeable (if-let* ((fn (arch-backend-upgradeable-fn backend)))
                          (funcall fn)
                        (arch--upgradeable-packages)))
         (pkgs (seq-map (lambda (pkg) (arch--enrich-pkg pkg foreign upgradeable))
                        (if arch--list-search
                            (arch--search-packages (car arch--list-search) (cdr arch--list-search))
                          (if arch--list-wide
                            (if-let* ((fn (arch-backend-list-all-fn backend)))
                                (funcall fn)
                              (arch--pacman-list-all))
                          (funcall (arch-backend-list-fn backend)))))))
    (setq arch--all-entries
          (seq-map (lambda (pkg) (arch--build-list-entry pkg arch--marked)) pkgs))
    (setq arch--view-cached t)
    (if dashux-mode
        (progn
          (setf (dashux-state-scope dashux--current) (arch--view-scope))
          (arch--view-render dashux--current)
          (dashux--sync-buffer-name))
      (setq tabulated-list-entries
            (if arch--filter
                (seq-filter (lambda (entry) (funcall arch--filter (car entry)))
                            arch--all-entries)
              arch--all-entries))
      (tabulated-list-print t))))

;;; Filter predicates

(defun arch--filter-marked-p (pkg)
  "Return non-nil when PKG is marked in the current list."
  (map-elt arch--marked (arch-pkg-name pkg)))

(defun arch--filter-installed-p (pkg) (arch-pkg-installed-p pkg))
(defun arch--filter-upgradeable-p (pkg)    (arch-pkg-upgradeable-p pkg))
(defun arch--filter-aur-p (pkg)            (arch-pkg-aur-p pkg))
(defun arch--filter-explicit-p (pkg)       (arch-pkg-explicit-p pkg))
(defun arch--filter-dep-p (pkg)            (not (arch-pkg-explicit-p pkg)))
(defun arch--filter-orphan-p (pkg)
  (if (eq (arch-pkg-orphan-p pkg) 'unknown)
      (and (not (arch-pkg-explicit-p pkg)) (not (arch-pkg-required-by-p pkg)))
    (arch-pkg-orphan-p pkg)))
(defun arch--filter-required-p (pkg)       (arch-pkg-required-by-p pkg))
(defun arch--filter-not-installed-p (pkg)  (not (arch-pkg-installed-p pkg)))

(defconst arch--filter-options
  '(("marked"         arch--filter-marked-p        "marked packages")
    ("installed"      arch--filter-installed-p     "currently installed")
    ("upgradeable"    arch--filter-upgradeable-p   "has an available upgrade")
    ("aur"            arch--filter-aur-p            "AUR/foreign packages")
    ("explicit"       arch--filter-explicit-p       "explicitly installed")
    ("dep"            arch--filter-dep-p            "installed as a dependency")
    ("orphan"         arch--filter-orphan-p         "dep packages not required by anyone")
    ("required"       arch--filter-required-p       "required by other packages")
    ("not-installed"  arch--filter-not-installed-p  "available but not installed (wide mode)"))
  "Alist of (label predicate-symbol description) for arch-list filters.")

(defun arch--list-filter-view (predicate label)
  "Open a filtered view of this list using PREDICATE and LABEL."
  (let ((source (current-buffer))
        (buf (generate-new-buffer (format "*arch-list: %s*" label))))
    (with-current-buffer buf
      (arch--init-list-buffer (buffer-local-value 'arch-host source)
                              (buffer-local-value 'arch-default-backend source))
      (setq arch--list-backend (buffer-local-value 'arch--list-backend source))
      (setq arch--list-search (buffer-local-value 'arch--list-search source))
      (setq arch--list-wide (buffer-local-value 'arch--list-wide source))
      (setq arch--marked (copy-hash-table (buffer-local-value 'arch--marked source)))
      (setq arch--all-entries
            (seq-map (lambda (entry) (arch--build-list-entry (car entry) arch--marked))
                     (buffer-local-value 'arch--all-entries source)))
      (setq arch--filter predicate)
      (setq tabulated-list-entries
            (seq-filter (lambda (entry) (funcall predicate (car entry))) arch--all-entries))
      (tabulated-list-print t))
    (pop-to-buffer buf)))

(defun arch-list-filter ()
  "Open a filtered package list via ACR."
  (interactive)
  (dashux-filter))

(defun arch-list-view-installed ()
  "Open a view of installed packages in the current list."
  (interactive)
  (dashux-add-clause '(status + installed)))

(defun arch-list-view-upgradeable ()
  "Open a view of upgradeable packages in the current list."
  (interactive)
  (dashux-add-clause '(status + upgradeable)))

(defun arch-list-filter-clear ()
  "Remove the active filter and show all packages."
  (interactive)
  (dashux-reset-to-base))

(defun arch-explicit-packages ()
  "Return (name . source) pairs for every explicitly-installed package.
SOURCE is \"pacman\" for an official-repo package or \"aur\" for a
foreign package, classified the same way `arch--filter-explicit-p' and
`arch--filter-aur-p' classify packages for the list view.  This is the
one public accessor `arch-sets.el' uses to build an export; it does not
reach into `arch--info-cache' or `arch-pkg' internals directly."
  (arch--ensure-context)
  (unless arch--cache-populated-p
    (arch--populate-cache))
  (let* ((backend (arch--default-backend))
         (foreign (funcall (arch-backend-foreign-fn backend)))
         (upgradeable (funcall (arch-backend-upgradeable-fn backend))))
    (thread-last (funcall (arch-backend-list-fn backend))
                 (seq-map (lambda (pkg) (arch--enrich-pkg pkg foreign upgradeable)))
                 (seq-filter #'arch--filter-explicit-p)
                 (seq-map (lambda (pkg)
                            (cons (arch-pkg-name pkg)
                                  (if (arch-pkg-aur-p pkg) "aur"
                                    (if (equal (arch-backend-name backend) "apt") "apt" "pacman"))))))))

;;; Package actions

(defun arch-list-actions ()
  "ACR interface of actions for the package at point."
  (interactive)
  (let* ((pkg (arch-list--pkg-at-point))
         (name (arch-pkg-name pkg))
         (backend (or arch--list-backend (arch--default-backend)))
         (actions
          (list
           (cons "show info"
                 (cons #'arch-list-show-info     "Display package details"))
           (cons "install"
                 (cons #'arch-list-install
                       "Install (prompts for a different package if already installed)"))
           (cons "fetch info"
                 (cons #'arch-list-fetch-info
                       "Fetch and cache full info for this entry"))
           (cons "remove"
                 (cons (lambda () (when (yes-or-no-p (format "Remove %s? " name))
                                    (funcall (arch-backend-remove-fn backend) name)))
                       "Remove package"))
           (cons "upgrade"
                 (cons (lambda () (when-let* ((fn (arch-backend-upgrade-fn backend)))
                                    (funcall fn name)))
                       "Upgrade to latest version"))
           (cons "abs install/upgrade"
                 (cons (lambda () (arch-abs-install name))
                       "Install/upgrade from AUR source (clone or pull + makepkg)"))
           (cons "abs reinstall"
                 (cons (lambda () (arch-abs-rebuild name))
                       "Rebuild from existing AUR source clone, without pulling"))
           (cons "mark"
                 (cons #'arch-list-mark          "Add to marked set"))
           (cons "unmark"
                 (cons #'arch-list-unmark        "Remove from marked set"))
           (cons "kill info buffers"
                 (cons #'arch-kill-info-buffers     "Kill all *arch-info<...>* buffers"))
           (cons "kill progress buffers"
                 (cons #'arch-kill-progress-buffers "Kill all *arch:<pkg>* buffers (skips running)"))))
         (choice (annotated-completing-read
                  (seq-map (lambda (a) (cons (car a) (cddr a))) actions)
                  :prompt (format "[%s]: " name)
                  :require-match t
                  :category 'arch-action)))
    (when-let* ((entry (assoc choice actions)))
      (funcall (cadr entry)))))

(defun arch-list--pkg-at-point ()
  "Return arch-pkg at point or signal a user error."
  (or (tabulated-list-get-id)
      (user-error "No package at point")))

(defun arch-list--pkg-at-point-p ()
  "Return non-nil if there is a package at point."
  (tabulated-list-get-id))

(defun arch--list-update-mark (name)
  "Update stored and displayed mark for package NAME."
  (let ((text (arch--list-name-string name (map-elt arch--marked name))))
    (when-let* ((entry (seq-find (lambda (e) (equal name (arch-pkg-name (car e))))
                                 arch--all-entries)))
      (aset (cadr entry) 0 text))
    (tabulated-list-set-col 0 text t)))

(defun arch-list-toggle-mark ()
  "Toggle mark on the package at point without moving point."
  (interactive)
  (when-let* ((pkg (tabulated-list-get-id))
              (name (arch-pkg-name pkg)))
    (if (map-elt arch--marked name)
        (map-delete arch--marked name)
      (setf (map-elt arch--marked name) t))
    (arch--list-update-mark name)))

(defun arch-list-mark ()
  "Mark the package at point and advance to the next line."
  (interactive)
  (when-let* ((pkg (tabulated-list-get-id)))
    (setf (map-elt arch--marked (arch-pkg-name pkg)) t)
    (arch--list-update-mark (arch-pkg-name pkg))
    (forward-line 1)))

(defun arch-list-unmark ()
  "Unmark the package at point and move to the previous line."
  (interactive)
  (when-let* ((pkg (tabulated-list-get-id)))
    (map-delete arch--marked (arch-pkg-name pkg))
    (arch--list-update-mark (arch-pkg-name pkg))
    (forward-line -1)))

(defun arch-list-unmark-all ()
  "Unmark all packages in the list."
  (interactive)
  (clrhash arch--marked)
  (seq-do (lambda (entry)
            (aset (cadr entry) 0 (arch--list-name-string (arch-pkg-name (car entry)) nil)))
          arch--all-entries)
  (tabulated-list-print t))

(defun arch--list-marked-names ()
  "Return list of marked package name strings."
  (map-keys arch--marked))

(defun arch-list-install-marked ()
  "Install marked packages using `arch-aur-install-method' for AUR packages."
  (interactive)
  (let ((names (or (arch--list-marked-names) (user-error "No packages marked")))
        (backend (or arch--list-backend (arch--default-backend)))
        aur official)
    (dolist (entry arch--all-entries)
      (let ((pkg (car entry)))
        (when (member (arch-pkg-name pkg) names)
          (if (arch-pkg-aur-p pkg)
              (push (arch-pkg-name pkg) aur)
            (push (arch-pkg-name pkg) official)))))
    (unless (= (length names) (+ (length aur) (length official)))
      (user-error "Some marked packages are not in this list"))
    (when (yes-or-no-p (format "Install %d marked packages? " (length names)))
      (when official
        (if-let* ((fn (arch-backend-install-batch-fn backend)))
            (funcall fn (nreverse official))
          (seq-do #'arch--install-dispatch (nreverse official))))
      (when aur (arch--aur-run (nreverse aur) 'install)))))

(defun arch-list-upgrade-marked ()
  "Upgrade marked packages, building AUR packages serially by default."
  (interactive)
  (let ((names (or (arch--list-marked-names) (user-error "No packages marked")))
        aur official)
    (dolist (entry arch--all-entries)
      (let ((pkg (car entry)))
        (when (member (arch-pkg-name pkg) names)
          (if (arch-pkg-aur-p pkg)
              (push (arch-pkg-name pkg) aur)
            (push (arch-pkg-name pkg) official)))))
    (unless (= (length names) (+ (length aur) (length official)))
      (user-error "Some marked packages are not in this list"))
    (when (yes-or-no-p (format "Upgrade %d marked packages? " (length names)))
      (when official
        (let ((fn (or (arch-backend-upgrade-fn (or arch--list-backend (arch--default-backend)))
                      (user-error "Backend does not support upgrades"))))
          (seq-do fn (nreverse official))))
      (when aur (arch--aur-run (nreverse aur) 'upgrade)))))

(defun arch-list-remove-marked ()
  "Remove all marked packages."
  (interactive)
  (let ((names (or (arch--list-marked-names)
		   (user-error "No packages marked")))
        (fn (arch-backend-remove-fn (or arch--list-backend (arch--default-backend)))))
    (when (yes-or-no-p (format "Remove %d marked packages? " (length names)))
      (seq-do (lambda (name) (funcall fn name)) names))))

(defun arch-list-find ()
  "Jump to package in list using ACR with table-column annotations."
  (interactive)
  (let* ((pkg-index (map-into
                     (seq-map (lambda (e) (cons (arch-pkg-name (car e)) (car e)))
                              tabulated-list-entries)
                     '(hash-table :test equal)))
         (candidates
          (seq-map (lambda (e)
                     (let* ((pkg (car e))
                            (name (arch-pkg-name pkg)))
                       (cons name
                             (format "[%s]  %s  (%s)  %s"
                                     (arch--pkg-repo-display pkg)
                                     (arch--pkg-status pkg)
                                     (or (arch-pkg-version pkg) "")
                                     (or (plist-get (arch--cache-get name) 'description)
                                         (arch-pkg-description pkg) "")))))
                   tabulated-list-entries))
         (name (annotated-completing-read
                candidates
                :prompt "Jump to package: "
                :require-match t
                :category 'arch-package
                :group-name (lambda (n)
                              (when-let* ((pkg (map-elt pkg-index n)))
                                (arch--pkg-repo-display pkg))))))
    (when name
      (goto-char (point-min))
      (while (and (not (eobp))
                  (not (equal (when-let* ((pkg (tabulated-list-get-id)))
                                (arch-pkg-name pkg))
                              name)))
        (forward-line 1)))))

(defun arch-list-install ()
  "Install the package at point, selecting method via `arch--install-dispatch'.
If it is already installed, prompts to select a different package instead of
reinstalling; use `arch-list-upgrade' to upgrade/reinstall it."
  (interactive)
  (let ((pkg (arch-list--pkg-at-point)))
    (if (and (arch-pkg-aur-p pkg) (not (arch-pkg-installed-p pkg)))
        (arch--aur-run (list (arch-pkg-name pkg)) 'install)
      (arch--install-with-installed-guard (arch-pkg-name pkg) (arch-pkg-installed-p pkg)))))

(defun arch-list-fetch-info ()
  "Fetch and cache full info for the package at point; update its list entry.
Useful for AUR stub entries (version \"<aur>\") added by the widened list."
  (interactive)
  (let* ((pkg (arch-list--pkg-at-point))
         (name (arch-pkg-name pkg)))
    (logx-echo "arch: fetching info for %s..." name)
    (arch--cached-info name)
    (let ((new-entry (arch--build-list-entry pkg arch--marked)))
      (setq arch--all-entries
            (seq-map (lambda (e) (if (equal (arch-pkg-name (car e)) name) new-entry e))
                     arch--all-entries))
      (unless arch--filter
        (setq tabulated-list-entries arch--all-entries)))
    (tabulated-list-print t)
    (logx-echo "arch: info fetched for %s" name)))

(defun arch-list-remove ()
  "Remove the package at point."
  (interactive)
  (let ((name (arch-pkg-name (arch-list--pkg-at-point))))
    (when (yes-or-no-p (format "Remove %s? " name))
      (funcall (arch-backend-remove-fn (or arch--list-backend (arch--default-backend))) name))))

(defun arch-list-upgrade ()
  "Upgrade the package at point."
  (interactive)
  (let ((pkg (arch-list--pkg-at-point)))
    (if (arch-pkg-aur-p pkg)
        (arch--aur-run (list (arch-pkg-name pkg)) 'upgrade)
      (when-let* ((fn (arch-backend-upgrade-fn (or arch--list-backend (arch--default-backend)))))
        (funcall fn (arch-pkg-name pkg))))))

(defun arch-list-upgrade-all ()
  "Upgrade all packages via the current backend."
  (interactive)
  (when-let* ((fn (arch-backend-upgrade-all-fn (or arch--list-backend (arch--default-backend))))
              ((yes-or-no-p "Upgrade all packages? ")))
    (funcall fn)))

(defun arch-list-abs-install ()
  "Install or upgrade the package at point from AUR source (`arch-abs-install').
Clones the abs directory if absent; otherwise pulls and rebuilds."
  (interactive)
  (arch-abs-install (arch-pkg-name (arch-list--pkg-at-point))))

(defun arch-list-abs-rebuild ()
  "Reinstall package at point from existing abs clone (`arch-abs-rebuild').
Rebuilds without pulling; use `arch-list-abs-install' to update source first."
  (interactive)
  (arch-abs-rebuild (arch-pkg-name (arch-list--pkg-at-point))))

(defun arch-list-show-info ()
  "Show package info for the entry at point."
  (interactive)
  (let ((pkg (arch-list--pkg-at-point)))
    (arch-show-info (arch-pkg-name pkg)
                    (list 'name (arch-pkg-name pkg) 'version (arch-pkg-version pkg)
                          'repository (arch-pkg-repo pkg) 'description (arch-pkg-description pkg)))))

;;; Transient menus

(transient-define-prefix arch-list-menu ()
  "Actions for the arch package list buffer."
  [["Package"
    ("a"   "Actions menu"    arch-list-actions
     :inapt-if-not arch-list--pkg-at-point-p)
    ("i"   "Install"         arch-list-install
     :inapt-if-not arch-list--pkg-at-point-p)
    ("r"   "Remove"          arch-list-remove
     :inapt-if-not arch-list--pkg-at-point-p)
    ("u"   "Upgrade"         arch-list-upgrade
     :inapt-if-not arch-list--pkg-at-point-p)
    ("xa"  "Upgrade all"     arch-list-upgrade-all)]
   ["AUR (abs)"
    ("bi"  "Install/upgrade"  arch-list-abs-install
     :inapt-if-not arch-list--pkg-at-point-p)
    ("br"  "Reinstall (no pull)" arch-list-abs-rebuild
     :inapt-if-not arch-list--pkg-at-point-p)]
   ["Marked"
    ("SPC" "Toggle mark"     arch-list-toggle-mark)
    ("mm"  "Mark"            arch-list-mark)
    ("DEL" "Unmark"          arch-list-unmark)
    ("mc"  "Unmark all"      arch-list-unmark-all)
    ("xi"  "Install marked"  arch-list-install-marked)
    ("xr"  "Remove marked"   arch-list-remove-marked)
    ("xu"  "Upgrade marked"  arch-list-upgrade-marked)]
   ["View"
    ("RET" "Package info"    arch-list-show-info
     :inapt-if-not arch-list--pkg-at-point-p)
    ("fi"  "Fetch info"      arch-list-fetch-info
     :inapt-if-not arch-list--pkg-at-point-p)
    ("p"   "Find package"    arch-find-package)
    ("/"   "Find in list"    arch-list-find)
    ("tc"  "Toggle wide"     arch-list-toggle-wide)
    ("fs"  "Filter"          arch-list-filter)
    ("vi"  "Installed"       arch-list-view-installed)
    ("vu"  "Upgradeable"     arch-list-view-upgradeable)
    ("fc"  "Clear filter"    arch-list-filter-clear)
    ("ss"  "Search"          arch-search)
    ("sa"  "Search AUR"      arch-search-aur)
    ("g"   "Refresh"         arch-list-refresh)
    ("o"   "Switch buffer"   arch-switch-to-buffer)]
   ["System"
    ("y"  "Sync databases"       arch-sync)
    ("xf" "Force sync databases" arch-sync-force)
    ("ki" "Kill buffers"         arch-kill-buffers)
    ("cr" "Reload cache"         arch-cache-reload)]])

;;;###autoload
(transient-define-prefix arch-dispatch ()
  "Entry point for Arch Linux package management."
  [["Search"
    ("ss" "Search"      arch-search)
    ("sa" "Search AUR"  arch-search-aur)]
   ["View"
    ("l"  "List installed"    arch-list)
    ("fp" "Find package"      arch-find-package)
    ("i"  "Package info"      arch-show-info)
    ("b"  "Switch buffer"     arch-switch-to-buffer)
    ("ki" "Kill buffers"      arch-kill-buffers)]
   ["Install"
    ("xp" "Install"  arch-install)]
   ["System"
    ("y"  "Sync databases (-Sy)"        arch-sync)
    ("h"  "Select host/backend"         arch-select-host)
    ("P"  "Upgrade configured packages" arch-upgrade-packages)
    ("G"  "Upgrade package group"       arch-upgrade-group)
    ("xf" "Force sync (-Syy)"           arch-sync-force)
    ("p"  "Upgrade installed (-Su)"     arch-upgrade-system)
    ("U"  "Pending system updates"       arch-updates)
    ("u"  "Full system upgrade"          arch-upgrade-all)
    ("xa" "Full upgrade (pacman, AUR skipped)" arch-upgrade-all-yay)
    ("d"  "Daemons dashboard"            arch-daemons)
    ("m"  "Maintain system"              arch-maintain-system)]
   ["ELPA"
    ("el" "List ELPA packages"           arch-elp-list)
    ("ep" "Install bootstrap packages"   arch-elp-install-packages)
    ("eu" "Upgrade ELPA packages"        arch-elp-upgrade-packages)
    ("eg" "Upgrade ELPA group"           arch-elp-upgrade-group)
    ("ec" "Clean stale ELPA packages"    arch-elp-clean-stale-packages)]])

;;; Top-level commands

;;;###autoload
(defun arch-list ()
  "Open the arch package list showing installed packages."
  (interactive)
  (let ((host arch-host)
        (backend arch-default-backend)
        (buf (get-buffer-create (arch--buffer-name arch--list-buffer-name))))
    (with-current-buffer buf
      (arch--init-list-buffer host backend)
      (setq arch--list-backend (arch--default-backend))
      (arch-list-refresh))
    (pop-to-buffer buf)))

;;;###autoload
(defun arch-install (pkg-name)
  "Install PKG-NAME via default backend, selecting via ACR when interactive."
  (interactive
   (let* ((backend (arch--default-backend))
          (pkgs (if-let* ((fn (arch-backend-list-all-fn backend)))
                    (funcall fn)
                  (arch--pacman-list-all)))
          (index (map-into (seq-map (lambda (p) (cons (arch-pkg-name p) p)) pkgs)
                           '(hash-table :test equal))))
     (list (annotated-completing-read
            (seq-map (lambda (pkg)
                       (cons (arch-pkg-name pkg)
                             (format "[%s] (%s)" (arch-pkg-repo pkg) (arch-pkg-version pkg))))
                     pkgs)
            :prompt "Install package: "
            :require-match t
            :category 'arch-package
            :group-name (lambda (name)
                          (when-let* ((pkg (map-elt index name)))
                            (arch-pkg-repo pkg)))))))
  (if (arch--package-aur-p pkg-name)
      (arch--aur-run (list pkg-name) 'install)
    (arch--install-dispatch pkg-name)))

;;;###autoload
(defun arch-remove (pkg-name)
  "Remove PKG-NAME via the default backend, selecting via ACR when interactive."
  (interactive
   (progn
     (arch--ensure-context)
     (unless arch--cache-populated-p
       (arch--populate-cache))
     (list (annotated-completing-read
            (map-apply (lambda (name plist)
                         (cons name
                               (format "[%s] %s"
                                       (or (plist-get plist 'repository) "aur")
                                       (or (plist-get plist 'description) ""))))
                       arch--info-cache)
            :prompt "Remove package: "
            :require-match t
            :category 'arch-package
            :group-name (lambda (name)
                          (or (plist-get (arch--cache-get name) 'repository) "aur"))))))
  (when (yes-or-no-p (format "Remove %s? " pkg-name))
    (funcall (arch-backend-remove-fn (arch--default-backend)) pkg-name)))

;;;###autoload
(defun arch-upgrade (pkg-name)
  "Upgrade PKG-NAME via default backend, selecting via ACR when interactive."
  (interactive
   (progn
     (arch--ensure-context)
     (unless arch--cache-populated-p
       (arch--populate-cache))
     (let* ((upgradeable (or (map-keys (funcall (arch-backend-upgradeable-fn (arch--default-backend))))
                             (user-error "No packages with available upgrades"))))
       (list (annotated-completing-read
              (seq-map (lambda (name)
                         (cons name
                               (format "[%s] %s"
                                       (or (plist-get (arch--cache-get name) 'repository) "aur")
                                       (or (plist-get (arch--cache-get name) 'description) ""))))
                       upgradeable)
              :prompt "Upgrade package: "
              :require-match t
              :category 'arch-package
              :group-name (lambda (name)
                            (or (plist-get (arch--cache-get name) 'repository) "aur")))))))
  (if (arch--package-aur-p pkg-name)
      (arch--aur-run (list pkg-name) 'upgrade)
    (when-let* ((fn (arch-backend-upgrade-fn (arch--default-backend))))
      (funcall fn pkg-name))))

;;;###autoload
(defun arch-upgrade-all ()
  "Upgrade the full system through the selected backend."
  (interactive)
  (when-let* ((fn (arch-backend-upgrade-all-fn (arch--default-backend)))
              ((yes-or-no-p "Upgrade all packages? ")))
    (funcall fn)))

;;;###autoload
(defun arch-upgrade-all-yay ()
  "Upgrade all pacman-managed packages via `arch-aur-backend'.
AUR/foreign packages are not upgraded; a warning is logged.  Rebuild those
individually via `arch-abs-install'."
  (interactive)
  (when-let* ((fn (arch-backend-upgrade-all-fn (arch--aur-backend)))
              ((yes-or-no-p "Upgrade all packages (AUR packages will not be upgraded)? ")))
    (funcall fn)))

;;; Backend registration

(arch-register-backend
 (arch-backend--make
  :name "pacman"
  :label "pacman"
  :search-fn #'arch--pacman-search
  :info-fn #'arch--pacman-info
  :files-fn #'arch--pacman-files
  :list-fn #'arch--pacman-list
  :list-all-fn #'arch--pacman-list-all-with-desc
  :foreign-fn #'arch--foreign-packages
  :upgradeable-fn #'arch--upgradeable-packages
  :populate-cache-fn #'arch--pacman-populate-cache
  :install-methods '((direct . arch--pacman-install))
  :default-install-method 'direct
  :install-batch-fn #'arch--pacman-install-batch
  :remove-fn #'arch--pacman-remove
  :upgrade-fn #'arch--pacman-upgrade
  :upgrade-all-fn #'arch--pacman-upgrade-all
  :sync-fn #'arch--pacman-sync
  :depgraph-fn    #'arch-pacman-depgraph
  :daemon-restarts-fn #'arch-daemons-pacman-restarts))

(arch-register-backend
   (arch-backend--make
    :name "yay"
    :label "yay (AUR)"
    :search-fn #'arch--yay-search
    :aur-search-fn #'arch--yay-search-aur
    :info-fn #'arch--pacman-info
    :files-fn #'arch--pacman-files
    :list-fn #'arch--pacman-list
    :list-all-fn #'arch--yay-list-all
    :foreign-fn #'arch--foreign-packages
    :upgradeable-fn #'arch--upgradeable-packages
    :populate-cache-fn #'arch--pacman-populate-cache
    :aur-list-fn #'arch--yay-aur-list
    :aur-batch-fn #'arch--yay-aur-batch
    :install-methods '((abs     . arch--aur-abs-install)
                       (rebuild . arch--aur-abs-rebuild))
    :default-install-method 'abs
    :remove-fn #'arch--yay-remove
    :upgrade-fn #'arch--aur-abs-install
    :upgrade-all-fn #'arch--pacman-upgrade-all-warn-aur
    :sync-fn #'arch--pacman-sync
    :abs-install-fn #'arch--aur-abs-install
    :abs-rebuild-fn #'arch--aur-abs-rebuild
    :daemon-restarts-fn #'arch-daemons-pacman-restarts))

(declare-function alert "alert")

(defun arch--notify (text)
  "Display TEXT using alert when available, otherwise echo-only display."
  (logx-info :cat 'arch :msg text)
  (condition-case nil
      (progn
        (unless (fboundp 'alert)
          (require 'alert))
        (alert text :title "Arch Package Manager"))
    (error (logx--echo-display text))))

;;;###autoload
(defun arch-alert-after-install (pkg)
  "Display desktop notification via `alert' after PKG install."
  (arch--notify (format "Installed package %s" (arch-pkg-name pkg))))

;;;###autoload
(defun arch-alert-after-upgrade (pkg)
  "Display desktop notification via `alert' after PKG upgrade."
  (arch--notify (format "Upgraded package %s" (arch-pkg-name pkg))))

;;;###autoload
(defun arch-alert-after-remove (pkg)
  "Display desktop notification via `alert' after PKG remove."
  (arch--notify (format "Removed package %s" (arch-pkg-name pkg))))

;;;###autoload
(defun arch-alert-after-upgrade-all ()
  "Display desktop notification via `alert' after system upgrade."
  (arch--notify "System upgrade completed"))

(defvar arch--list-notification-buffers nil
  "List buffers currently requesting automatic notifications.")

(defvar arch--list-notification-hooks-added nil
  "Notification hook entries installed by list mode.")

;;;###autoload
(defun arch-enable-desktop-notifications ()
  "Enable desktop notifications via `alert' for arch package operations.
Notifications enabled explicitly remain active after list buffers close."
  (interactive)
  (setq arch--list-notification-hooks-added nil)
  (add-hook 'arch-after-install-hook #'arch-alert-after-install)
  (add-hook 'arch-after-upgrade-hook #'arch-alert-after-upgrade)
  (add-hook 'arch-after-remove-hook #'arch-alert-after-remove)
  (add-hook 'arch-after-upgrade-all-hook #'arch-alert-after-upgrade-all))

(defun arch--list-notifications-stop ()
  "Stop this buffer requesting automatic notifications."
  (setq arch--list-notification-buffers
        (delq (current-buffer) arch--list-notification-buffers))
  (remove-hook 'change-major-mode-hook #'arch--list-notifications-stop t)
  (remove-hook 'kill-buffer-hook #'arch--list-notifications-stop t)
  (unless arch--list-notification-buffers
    (seq-do (lambda (entry) (remove-hook (car entry) (cdr entry)))
            arch--list-notification-hooks-added)
    (setq arch--list-notification-hooks-added nil)))

(defun arch--list-populate-cache ()
  "Populate the cache and refresh open Arch list buffers."
  (setq arch--list-cache-timer nil)
  (seq-do (lambda (buffer)
            (with-current-buffer buffer
              (when (derived-mode-p 'arch-list-mode)
                (arch--populate-cache)
                (arch-list-refresh))))
          (buffer-list)))

(defun arch--list-setup ()
  "Configure notifications and cache for `arch-list-mode'."
  (arch--ensure-context)
  (when arch-list-populate-cache
    (if (> (hash-table-count arch--info-cache) 0)
        (arch--populate-cache)
      (unless arch--list-cache-timer
        (setq arch--list-cache-timer
              (run-with-idle-timer 2 nil #'arch--list-populate-cache)))))
  (if arch-list-enable-notifications
      (progn
        (unless arch--list-notification-buffers
          (seq-do (lambda (entry)
                    (unless (memq (cdr entry) (default-value (car entry)))
                      (push entry arch--list-notification-hooks-added)
                      (add-hook (car entry) (cdr entry))))
                  '((arch-after-install-hook . arch-alert-after-install)
                    (arch-after-upgrade-hook . arch-alert-after-upgrade)
                    (arch-after-remove-hook . arch-alert-after-remove)
                    (arch-after-upgrade-all-hook . arch-alert-after-upgrade-all))))
        (add-to-list 'arch--list-notification-buffers (current-buffer))
        (add-hook 'change-major-mode-hook #'arch--list-notifications-stop nil t)
        (add-hook 'kill-buffer-hook #'arch--list-notifications-stop nil t))
    (arch--list-notifications-stop)))

(defun arch--view-scope ()
  "Capture the current package query as printable scope data."
  (list :host arch-host :backend arch-default-backend
        :wide arch--list-wide :search arch--list-search))

(defun arch--view-render (state)
  "Render cached packages matching STATE without running package commands."
  (setq arch--view-cached t)
  (setq tabulated-list-entries
        (dashux-filter-items (dashux-backend-for-mode) state arch--all-entries))
  (tabulated-list-print t))

(defun arch--view-attribute (name cardinality values match)
  "Create attribute NAME with CARDINALITY, VALUES, and a package MATCH predicate.
VALUES is either a list of values or a function deriving one from a package."
  (dashux-attribute-create
   :name name :label (symbol-name name) :cardinality cardinality
   :values-fn (lambda (items)
                (if (functionp values)
                    (thread-last items
                      (seq-map (lambda (entry) (funcall values (car entry))))
                      (seq-filter #'identity)
                      seq-uniq
                      (seq-map #'list))
                  (seq-map #'list values)))
   :match-fn (lambda (entry value) (funcall match (car entry) value))))

(dashux-register-backend
 (dashux-backend-create
  :id 'arch-list :mode 'arch-list-mode
  :format-buffer-name (lambda (tag)
                        (arch--buffer-name (if tag
                                              (format "*arch-list: %s*" tag)
                                            "*arch-list*")))
  :items-fn (lambda () arch--all-entries)
  :attributes
  (list
   (arch--view-attribute
    'status 'multi '(installed not-installed upgradeable explicit dep orphan required marked)
    (lambda (pkg value)
      (funcall (cdr (assq value '((installed . arch--filter-installed-p)
                                  (not-installed . arch--filter-not-installed-p)
                                  (upgradeable . arch--filter-upgradeable-p)
                                  (explicit . arch--filter-explicit-p)
                                  (dep . arch--filter-dep-p)
                                  (orphan . arch--filter-orphan-p)
                                  (required . arch--filter-required-p)
                                  (marked . arch--filter-marked-p))))
               pkg)))
   (arch--view-attribute 'repo 'single #'arch--pkg-repo-display
                         (lambda (pkg value) (equal value (arch--pkg-repo-display pkg))))
   (arch--view-attribute 'source 'single '(official aur)
                         (lambda (pkg value)
                           (eq value (if (arch-pkg-aur-p pkg) 'aur 'official))))
   (dashux-attribute-create
    :name 'match :label "regexp" :cardinality 'multi
    :prompt-fn (lambda (_) (read-regexp "Package regexp: "))
    :match-fn (lambda (entry value)
                (string-match-p value
                                (concat (arch-pkg-name (car entry)) " "
                                        (arch-pkg-description (car entry)))))))
  :default-state-fn (lambda () (dashux-state-create :scope (arch--view-scope)))
  :apply-fn
  (lambda (state)
    (let* ((scope (dashux-state-scope state))
           (changed (not (equal scope (arch--view-scope)))))
      (arch--set-buffer-context (plist-get scope :host) (plist-get scope :backend))
      (setq arch--list-backend (arch--default-backend))
      (setq arch--list-wide (plist-get scope :wide))
      (setq arch--list-search (plist-get scope :search))
      (if (or changed (not arch--view-cached))
          (arch-list-refresh)
        (arch--view-render state))))
  :capture-extra-fn (lambda () (list :sort tabulated-list-sort-key))
  :restore-extra-fn (lambda (extra)
                      (when (plist-member extra :sort)
                        (setq tabulated-list-sort-key (plist-get extra :sort))))
  :scope-format-fn
  (lambda (scope)
    (string-join (delq nil (list (when (plist-get scope :wide) "all")
                                (car (plist-get scope :search)))) " "))
  :clone-fn
  (lambda (source target _state)
    (with-current-buffer target
      (setq arch--marked (copy-hash-table (buffer-local-value 'arch--marked source)))
      (setq arch--all-entries
            (seq-map (lambda (entry)
                       (arch--build-list-entry (copy-sequence (car entry)) arch--marked))
                     (buffer-local-value 'arch--all-entries source)))
      (setq arch--view-cached t)
      (setq arch--list-backend (buffer-local-value 'arch--list-backend source))))
  :open-buffer-fn
  (lambda (state)
    (let ((buffer (generate-new-buffer "*arch-list*"))
          (arch-list-populate-cache nil)
          (arch-list-enable-notifications nil)
          (scope (dashux-state-scope state)))
      (with-current-buffer buffer
        (arch--init-list-buffer (plist-get scope :host) (plist-get scope :backend))
        (setq arch--list-wide (plist-get scope :wide))
        (setq arch--list-search (plist-get scope :search)))
      buffer))))

(provide 'arch)
;;; arch.el ends here
