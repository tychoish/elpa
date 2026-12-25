;;; arch-elp-setup.el --- Post-install external setup for ELPA packages -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, package, arch, elpa
;; URL: https://github.com/tychoish/arch.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Translates declarative `:elpaish-setup' package metadata and bundled
;; `dependencies.json' manifests into idempotent, resumable `hitl-plan'
;; workflows (`arch-elp-setup' domain, `:execution 'steps').
;;
;; Responsibilities:
;; - Inspect installed/upgraded/removed ELPA packages for `:elpaish-setup'.
;; - Resolve missing OS packages against the active `arch' backend.
;; - Manage a persistent Python venv outside `package-user-dir' using `uv'
;;   when available or `python3 -m venv', passing `--system-site-packages'
;;   on Arch/pacman so system PyQt6 packages remain accessible.
;; - Stage or run local `npm_install' / `vue_install' builds per package dir.
;; - Skip redundant OS/venv work across upgrades when fingerprints match.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'package)
(require 'seq)
(require 'subr-x)
(require 'logx)
(require 'hitl-plan)

(declare-function arch--default-backend "arch" ())
(declare-function arch-backend-install-batch-fn "arch" (backend))
(declare-function arch-backend-list-fn "arch" (backend))
(declare-function arch-backend-name "arch" (backend))
(declare-function arch-install "arch" (pkg-name))
(declare-function arch-pkg-name "arch" (pkg))
(declare-function eaf-epc-live-p "eaf-epc" (mngr))
(declare-function eaf--kill-python-process "eaf" ())

(defvar eaf-epc-process)
(defvar eaf-python-command)

(defgroup arch-elp-setup nil
  "Post-install external setup orchestration for ELPA packages."
  :group 'arch-elp
  :prefix "arch-elp-setup-")

(defcustom arch-elp-setup-state-directory
  (locate-user-emacs-file "var/arch-elp-setup/")
  "Directory storing persistent setup state, stamps, and `hitl-plan' files."
  :type 'directory
  :group 'arch-elp-setup)

(defcustom arch-elp-setup-venv-root
  (locate-user-emacs-file "var/arch-elp-setup/venvs/")
  "Root directory for managed Python virtual environments."
  :type 'directory
  :group 'arch-elp-setup)

(defcustom arch-elp-setup-trigger-policy 'review
  "Policy controlling how post-install/upgrade external setup runs.
- `review': stage an auditable `hitl-plan' and notify without executing.
- `prompt': ask before staging/executing setup steps.
- `auto-venv': execute non-privileged venv/npm/verify steps automatically
  while keeping privileged OS package installs gated in `hitl-plan'."
  :type '(choice (const :tag "Stage hitl-plan for review" review)
                 (const :tag "Prompt before setup" prompt)
                 (const :tag "Auto-sync venv/npm, gate OS deps" auto-venv))
  :group 'arch-elp-setup)

(defcustom arch-elp-setup-python-installer 'auto
  "Tooling preference for creating virtual environments and installing pip deps.
`auto' uses `uv' when present on `exec-path', falling back to `python3'."
  :type '(choice (const :tag "Auto (prefer uv)" auto)
                 (const :tag "Always use uv" uv)
                 (const :tag "Always use python3 -m venv" python3))
  :group 'arch-elp-setup)

(defcustom arch-elp-setup-python-command "python3"
  "Python executable used when `uv' is not selected or available."
  :type 'string
  :group 'arch-elp-setup)

(defcustom arch-elp-setup-npm-command "npm"
  "Node package manager executable used for `npm_install' and `vue_install'."
  :type 'string
  :group 'arch-elp-setup)

(defvar arch-elp-setup-process-restart-functions nil
  "Hook run to restart external runtimes after a package upgrade.
Functions receive (PKG-SYM SETUP-SPEC).")

(defun arch-elp-setup--plan-directory ()
  "Return the `hitl-plan' storage directory for `arch-elp-setup'."
  (expand-file-name "plans/" arch-elp-setup-state-directory))

(defun arch-elp-setup--state-file ()
  "Return the persistent setup fingerprint state file path."
  (expand-file-name "state.eld" arch-elp-setup-state-directory))

(defun arch-elp-setup--read-state ()
  "Read persistent setup state alist from disk."
  (let ((file (arch-elp-setup--state-file)))
    (when (file-readable-p file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents file)
            (let ((data (read (current-buffer))))
              (when (listp data) data)))
        (error nil)))))

(defun arch-elp-setup--write-state (state)
  "Persist setup STATE alist atomically to disk."
  (let ((file (arch-elp-setup--state-file)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (insert ";; -*- mode: emacs-lisp; coding: utf-8-unix -*-\n")
      (pp state (current-buffer)))))

(defun arch-elp-setup--installed-desc (pkg)
  "Return installed `package-desc' for PKG (symbol, string, or desc), or nil."
  (cond
   ((package-desc-p pkg) pkg)
   ((symbolp pkg) (and (boundp 'package-alist) (cadr (assq pkg package-alist))))
   ((stringp pkg) (and (boundp 'package-alist) (cadr (assq (intern pkg) package-alist))))))

(defun arch-elp-setup-package-spec (pkg)
  "Return `:elpaish-setup' plist for installed PKG, or nil."
  (when-let* ((desc (arch-elp-setup--installed-desc pkg)))
    (cdr (assq :elpaish-setup (package-desc-extras desc)))))

(defun arch-elp-setup--distro-key ()
  "Return `dependencies.json' package-manager key for the active `arch' backend."
  (let ((bname (when (and (featurep 'arch) (fboundp 'arch--default-backend))
                 (when-let* ((backend (ignore-errors (arch--default-backend))))
                   (arch-backend-name backend)))))
    (pcase bname
      ((or "pacman" "yay" "paru" "arch") "pacman")
      ((or "apt" "apt-get" "debian" "ubuntu") "apt")
      ((pred stringp) bname)
      (_ (if (executable-find "pacman") "pacman" "apt")))))

(defun arch-elp-setup--platform-key ()
  "Return `dependencies.json' pip platform key for current OS."
  (pcase system-type
    ('darwin "darwin")
    ((or 'windows-nt 'cygwin 'ms-dos) "win32")
    (_ "linux")))

(defun arch-elp-setup--manifest-path (desc spec)
  "Return absolute manifest file path for DESC and setup SPEC, or nil."
  (when-let* ((dir (and desc (package-desc-dir desc)))
              (manifest (or (plist-get spec :manifest)
                            (let ((cand (expand-file-name "dependencies.json" dir)))
                              (when (file-exists-p cand) "dependencies.json")))))
    (let ((path (expand-file-name manifest dir)))
      (when (file-readable-p path)
        path))))

(defun arch-elp-setup--filter-pacman-pip (pip-list)
  "Drop PyPI PyQt6 packages from PIP-LIST when system Qt6 comes from pacman."
  (seq-remove (lambda (item)
                (string-match-p "\\`PyQt6\\(?:\\b\\|==\\|-\\)" (format "%s" item)))
              pip-list))

(defun arch-elp-setup-parse-manifest (manifest-file &optional distro-key)
  "Parse EAF-style MANIFEST-FILE for DISTRO-KEY into a normalized plist.
Returns plist with `:os-deps', `:pip-deps', `:npm-install', `:vue-install',
`:npm-rebuild', `:npm-global', and `:raw-hash'."
  (when (and manifest-file (file-readable-p manifest-file))
    (let* ((raw (with-temp-buffer
                  (insert-file-contents-literally manifest-file)
                  (buffer-string)))
           (json (json-parse-string raw :object-type 'alist :array-type 'list
                                    :null-object nil :false-object nil))
           (distro (or distro-key (arch-elp-setup--distro-key)))
           (distro-sym (intern distro))
           (plat-sym (intern (arch-elp-setup--platform-key)))
           (os-deps (alist-get distro-sym json))
           (pip-alist (alist-get 'pip json))
           (pip-distro (and (listp pip-alist) (alist-get distro-sym pip-alist)))
           (pip-plat (and (listp pip-alist) (alist-get plat-sym pip-alist)))
           (pip-deps (cond
                      (pip-distro pip-distro)
                      ((and (equal distro "pacman") pip-plat)
                       (arch-elp-setup--filter-pacman-pip pip-plat))
                      (t pip-plat))))
      (list :os-deps (mapcar (lambda (x) (format "%s" x)) os-deps)
            :pip-deps (mapcar (lambda (x) (format "%s" x)) pip-deps)
            :npm-install (not (null (alist-get 'npm_install json)))
            :vue-install (not (null (alist-get 'vue_install json)))
            :npm-rebuild (not (null (alist-get 'npm_rebuild json)))
            :npm-global (mapcar (lambda (x) (format "%s" x))
                                (alist-get 'npm_global json))
            :raw-hash (secure-hash 'sha256 raw)))))

(defun arch-elp-setup-venv-dir (&optional venv-group)
  "Return venv directory for VENV-GROUP (defaults to \"eaf\")."
  (directory-file-name
   (expand-file-name (or venv-group "eaf") arch-elp-setup-venv-root)))

(defun arch-elp-setup-venv-python (&optional venv-group)
  "Return Python interpreter path inside VENV-GROUP's venv."
  (expand-file-name (if (eq system-type 'windows-nt)
                        "Scripts/python.exe"
                      "bin/python")
                    (arch-elp-setup-venv-dir venv-group)))

(defun arch-elp-setup--use-uv-p ()
  "Return non-nil when `uv' should be used for venv and pip operations."
  (pcase arch-elp-setup-python-installer
    ('uv (unless (executable-find "uv")
           (user-error "`arch-elp-setup-python-installer' is `uv', but `uv' is not in PATH"))
         t)
    ('python3 nil)
    (_ (not (null (executable-find "uv"))))))

(defun arch-elp-setup--system-site-packages-p (&optional distro-key)
  "Return non-nil when venv for DISTRO-KEY should inherit system site-packages."
  (equal (or distro-key (arch-elp-setup--distro-key)) "pacman"))

(defun arch-elp-setup--installed-os-packages ()
  "Return hash table of installed OS package names from active `arch' backend."
  (when (and (require 'arch nil t)
             (fboundp 'arch--default-backend))
    (when-let* ((backend (ignore-errors (arch--default-backend)))
                (list-fn (arch-backend-list-fn backend)))
      (let ((pkgs (ignore-errors (funcall list-fn))))
        (map-into (seq-map (lambda (p) (cons (arch-pkg-name p) t)) pkgs)
                  '(hash-table :test equal))))))

(defun arch-elp-setup-missing-os-deps (os-deps)
  "Return subset of OS-DEPS not currently installed on active `arch' backend."
  (if (null os-deps)
      nil
    (if-let* ((installed (arch-elp-setup--installed-os-packages)))
        (seq-remove (lambda (dep) (map-elt installed dep)) os-deps)
      os-deps)))

(defun arch-elp-setup--global-fingerprint (pkg-sym spec parsed distro-key venv-dir)
  "Compute stable setup fingerprint for PKG-SYM independent of ELPA version."
  (secure-hash 'sha256
               (prin1-to-string
                (list :pkg pkg-sym
                      :spec spec
                      :manifest-hash (plist-get parsed :raw-hash)
                      :distro distro-key
                      :venv venv-dir))))

(defun arch-elp-setup--dir-fingerprint (pkg-dir parsed)
  "Compute package-directory fingerprint for Node builds under PKG-DIR."
  (secure-hash 'sha256
               (prin1-to-string
                (list :dir pkg-dir
                      :manifest-hash (plist-get parsed :raw-hash)
                      :npm-install (plist-get parsed :npm-install)
                      :vue-install (plist-get parsed :vue-install)
                      :npm-rebuild (plist-get parsed :npm-rebuild)))))

(defun arch-elp-setup--run-process (program dir &rest args)
  "Run PROGRAM with ARGS in DIR synchronously, signaling an error on failure."
  (let ((default-directory (file-name-as-directory (expand-file-name dir))))
    (with-temp-buffer
      (let ((exit (apply #'call-process program nil (list t t) nil args)))
        (unless (and (numberp exit) (zerop exit))
          (error "%s %s failed (exit %s): %s"
                 program (string-join args " ") exit
                 (string-trim (buffer-string))))
        (string-trim (buffer-string))))))

(defun arch-elp-setup--record-package-stamp (pkg-sym venv-group global-fp dir-fp pkg-dir)
  "Store setup fingerprint stamps for PKG-SYM in persistent state."
  (let* ((state (arch-elp-setup--read-state))
         (pkgs (alist-get 'packages state))
         (entry (list :venv-group (or venv-group "eaf")
                      :global-fp global-fp
                      :dir-fp dir-fp
                      :pkg-dir pkg-dir
                      :updated (format-time-string "%Y-%m-%dT%H:%M:%SZ" nil t))))
    (setf (alist-get pkg-sym pkgs) entry)
    (setf (alist-get 'packages state) pkgs)
    (arch-elp-setup--write-state state)))

(defun arch-elp-setup--remove-package-stamp (pkg-sym)
  "Remove PKG-SYM from persistent setup state and return removed entry."
  (let* ((state (arch-elp-setup--read-state))
         (pkgs (alist-get 'packages state))
         (entry (alist-get pkg-sym pkgs)))
    (when entry
      (setq pkgs (assq-delete-all pkg-sym pkgs))
      (setf (alist-get 'packages state) pkgs)
      (arch-elp-setup--write-state state))
    entry))

(defun arch-elp-setup--live-eaf-process-p ()
  "Return non-nil when an EAF Python EPC process is currently alive."
  (and (boundp 'eaf-epc-process)
       eaf-epc-process
       (fboundp 'eaf-epc-live-p)
       (eaf-epc-live-p eaf-epc-process)))

(defun arch-elp-setup-inspect (pkg &optional action)
  "Inspect installed PKG and return setup plan details plist, or nil.
ACTION is `installed', `upgraded', or `sync'."
  (when-let* ((desc (arch-elp-setup--installed-desc pkg))
              (spec (arch-elp-setup-package-spec desc)))
    (let* ((pkg-sym (package-desc-name desc))
           (pkg-dir (package-desc-dir desc))
           (venv-group (or (plist-get spec :venv-group) "eaf"))
           (venv-dir (arch-elp-setup-venv-dir venv-group))
           (venv-py (arch-elp-setup-venv-python venv-group))
           (distro (arch-elp-setup--distro-key))
           (manifest (arch-elp-setup--manifest-path desc spec))
           (parsed (and manifest (arch-elp-setup-parse-manifest manifest distro)))
           (os-deps (plist-get parsed :os-deps))
           (missing-os (arch-elp-setup-missing-os-deps os-deps))
           (pip-deps (plist-get parsed :pip-deps))
           (needs-npm (or (plist-get parsed :npm-install)
                          (plist-get parsed :vue-install)
                          (plist-get parsed :npm-rebuild)))
           (state (arch-elp-setup--read-state))
           (saved (alist-get pkg-sym (alist-get 'packages state)))
           (global-fp (arch-elp-setup--global-fingerprint
                       pkg-sym spec parsed distro venv-dir))
           (dir-fp (and needs-npm (arch-elp-setup--dir-fingerprint pkg-dir parsed)))
           (venv-exists (file-executable-p venv-py))
           (global-current (and venv-exists
                                (equal global-fp (plist-get saved :global-fp))))
           (dir-current (or (not needs-npm)
                            (and (equal dir-fp (plist-get saved :dir-fp))
                                 (file-directory-p
                                  (expand-file-name "node_modules" pkg-dir)))))
           (ops nil))
      (when missing-os
        (push 'arch-install-deps ops))
      (when (and (or pip-deps (plist-get spec :python-entry))
                 (not global-current))
        (push 'venv-sync ops))
      (when (and needs-npm (not dir-current))
        (push 'npm-build ops))
      (when (or (memq 'venv-sync ops) (memq 'npm-build ops))
        (push 'verify-runtime ops))
      (when (and (eq action 'upgraded) (arch-elp-setup--live-eaf-process-p))
        (push 'restart-process ops))
      (list :pkg pkg-sym
            :action (or action 'sync)
            :pkg-dir pkg-dir
            :spec spec
            :manifest manifest
            :distro distro
            :venv-group venv-group
            :venv-dir venv-dir
            :venv-python venv-py
            :missing-os missing-os
            :pip-deps pip-deps
            :npm-install (plist-get parsed :npm-install)
            :vue-install (plist-get parsed :vue-install)
            :npm-rebuild (plist-get parsed :npm-rebuild)
            :global-fp global-fp
            :dir-fp dir-fp
            :global-current global-current
            :dir-current dir-current
            :ops (nreverse ops)))))

;;; hitl-plan Operations and Domain

(defun arch-elp-setup--op-arch-install-deps ()
  "Install missing OS dependencies via the active `arch' backend."
  (let* ((target hitl-plan-current-target)
         (missing (arch-elp-setup-missing-os-deps (plist-get target :missing-os))))
    (if (null missing)
        (hitl-plan-skip "OS packages already installed")
      (require 'arch)
      (let* ((backend (arch--default-backend))
             (batch-fn (arch-backend-install-batch-fn backend)))
        (if batch-fn
            (funcall batch-fn missing)
          (dolist (pkg missing)
            (arch-install pkg)))
        t))))

(defun arch-elp-setup--op-venv-sync ()
  "Create or update the persistent Python venv and install pip dependencies."
  (let* ((target hitl-plan-current-target)
         (venv-dir (plist-get target :venv-dir))
         (venv-py (plist-get target :venv-python))
         (distro (plist-get target :distro))
         (pip-deps (plist-get target :pip-deps))
         (use-uv (arch-elp-setup--use-uv-p))
         (sys-site (arch-elp-setup--system-site-packages-p distro)))
    (make-directory (file-name-directory venv-dir) t)
    (unless (file-executable-p venv-py)
      (if use-uv
          (apply #'arch-elp-setup--run-process
                 "uv" (file-name-directory venv-dir)
                 (delq nil (list "venv"
                                 (when sys-site "--system-site-packages")
                                 venv-dir)))
        (apply #'arch-elp-setup--run-process
               arch-elp-setup-python-command (file-name-directory venv-dir)
               (delq nil (list "-m" "venv"
                               (when sys-site "--system-site-packages")
                               venv-dir)))))
    (when pip-deps
      (if use-uv
          (apply #'arch-elp-setup--run-process
                 "uv" venv-dir "pip" "install" "--python" venv-py pip-deps)
        (apply #'arch-elp-setup--run-process
               venv-py venv-dir "-m" "pip" "install" pip-deps)))
    (arch-elp-setup--record-package-stamp
     (plist-get target :pkg)
     (plist-get target :venv-group)
     (plist-get target :global-fp)
     (plist-get target :dir-fp)
     (plist-get target :pkg-dir))
    t))

(defun arch-elp-setup--op-npm-build ()
  "Run local npm/vue build steps in the installed package directory."
  (let* ((target hitl-plan-current-target)
         (pkg-dir (plist-get target :pkg-dir))
         (npm-install (plist-get target :npm-install))
         (vue-install (plist-get target :vue-install))
         (npm-rebuild (plist-get target :npm-rebuild)))
    (cond
     ((not (or npm-install vue-install npm-rebuild))
      (hitl-plan-skip "no npm steps"))
     ((not (file-directory-p pkg-dir))
      (error "Package directory %s does not exist" pkg-dir))
     (t
      (when (or npm-install vue-install)
        (arch-elp-setup--run-process
         arch-elp-setup-npm-command pkg-dir "install" "--force"))
      (when vue-install
        (arch-elp-setup--run-process
         arch-elp-setup-npm-command pkg-dir "run" "build"))
      (when npm-rebuild
        (arch-elp-setup--run-process
         arch-elp-setup-npm-command pkg-dir "rebuild"))
      (arch-elp-setup--record-package-stamp
       (plist-get target :pkg)
       (plist-get target :venv-group)
       (plist-get target :global-fp)
       (plist-get target :dir-fp)
       pkg-dir)
      t))))

(defun arch-elp-setup--op-verify-runtime ()
  "Verify Python venv imports and check `eaf-python-command'."
  (let* ((target hitl-plan-current-target)
         (venv-py (plist-get target :venv-python))
         (spec (plist-get target :spec))
         (pkg-dir (plist-get target :pkg-dir))
         (entry (plist-get spec :python-entry)))
    (unless (file-executable-p venv-py)
      (error "Python venv executable %s missing" venv-py))
    (arch-elp-setup--run-process
     venv-py pkg-dir "-c" "import epc, sexpdata")
    (when entry
      (let ((entry-path (expand-file-name entry pkg-dir)))
        (unless (file-exists-p entry-path)
          (error "Python entry file %s missing" entry-path))))
    (when (and (boundp 'eaf-python-command)
               (not (equal (expand-file-name (format "%s" eaf-python-command))
                           (expand-file-name venv-py))))
      (logx-info :cat 'arch.elp :echo t
                 :msg (format "[arch-elp-setup] Tip: set `eaf-python-command' to %S" venv-py)))
    t))

(defun arch-elp-setup--op-restart-process ()
  "Restart live external runtime processes after package upgrade."
  (let* ((target hitl-plan-current-target)
         (pkg-sym (plist-get target :pkg))
         (spec (plist-get target :spec)))
    (run-hook-with-args 'arch-elp-setup-process-restart-functions pkg-sym spec)
    (if (arch-elp-setup--live-eaf-process-p)
        (progn
          (when (fboundp 'eaf--kill-python-process)
            (eaf--kill-python-process))
          t)
      (hitl-plan-skip "no live EAF process"))))

(defun arch-elp-setup--op-cleanup-state ()
  "Clean setup stamp for removed PKG; delete group venv if no users remain."
  (let* ((target hitl-plan-current-target)
         (pkg-sym (plist-get target :pkg))
         (removed (arch-elp-setup--remove-package-stamp pkg-sym))
         (venv-group (or (plist-get target :venv-group)
                         (plist-get removed :venv-group))))
    (when venv-group
      (let* ((state (arch-elp-setup--read-state))
             (pkgs (alist-get 'packages state))
             (still-used
              (seq-some (lambda (entry)
                          (and (equal (plist-get (cdr entry) :venv-group) venv-group)
                               (package-installed-p (car entry))))
                        pkgs)))
        (unless still-used
          (let ((venv-dir (arch-elp-setup-venv-dir venv-group)))
            (when (file-directory-p venv-dir)
              (delete-directory venv-dir t))))))
    t))

(defun arch-elp-setup--format-target (target)
  "Format setup TARGET plist for display in `hitl-plan'."
  (format "%s (%s)"
          (plist-get target :pkg)
          (or (plist-get target :venv-group) "setup")))

(defun arch-elp-setup--visit-target (target &optional other-window)
  "Visit TARGET's manifest file or package directory."
  (let ((path (or (plist-get target :manifest)
                  (plist-get target :pkg-dir))))
    (unless (and path (file-exists-p path))
      (user-error "No manifest or directory for %s" (plist-get target :pkg)))
    (if other-window
        (find-file-other-window path)
      (find-file path))))

(hitl-plan-register-domain 'arch-elp-setup
  :label "ELPA External Setup"
  :directory #'arch-elp-setup--plan-directory
  :resolve-target #'identity
  :format-target #'arch-elp-setup--format-target
  :visit-target #'arch-elp-setup--visit-target)

(hitl-plan-register-op 'arch-elp-setup 'arch-install-deps
  :key ?a
  :label "install missing OS dependencies via arch"
  :queueable t
  :describe (lambda () "arch-install-deps")
  :apply #'arch-elp-setup--op-arch-install-deps)

(hitl-plan-register-op 'arch-elp-setup 'venv-sync
  :key ?v
  :label "create/sync persistent Python venv"
  :queueable t
  :describe (lambda () "venv-sync")
  :apply #'arch-elp-setup--op-venv-sync)

(hitl-plan-register-op 'arch-elp-setup 'npm-build
  :key ?n
  :label "run local npm/vue build"
  :queueable t
  :describe (lambda () "npm-build")
  :apply #'arch-elp-setup--op-npm-build)

(hitl-plan-register-op 'arch-elp-setup 'verify-runtime
  :key ?c
  :label "verify Python runtime imports"
  :queueable t
  :describe (lambda () "verify-runtime")
  :apply #'arch-elp-setup--op-verify-runtime)

(hitl-plan-register-op 'arch-elp-setup 'restart-process
  :key ?r
  :label "restart live EAF EPC process"
  :queueable t
  :describe (lambda () "restart-process")
  :apply #'arch-elp-setup--op-restart-process)

(hitl-plan-register-op 'arch-elp-setup 'cleanup-state
  :key ?d
  :label "clean up removed package setup state"
  :queueable t
  :describe (lambda () "cleanup-state")
  :apply #'arch-elp-setup--op-cleanup-state)

;;; Orchestration and Lifecycle Triggers

(defun arch-elp-setup-stage-plan (info &optional description)
  "Create and save a `hitl-plan' from inspected setup INFO.
Returns the created `hitl-plan', or nil when INFO has no pending ops."
  (when-let* ((ops (plist-get info :ops)))
    (hitl-plan-create
     :domain 'arch-elp-setup
     :execution 'steps
     :description (or description
                      (format "External setup for %s (%s)"
                              (plist-get info :pkg)
                              (plist-get info :action)))
     :targets (list info)
     :ops ops)))

(defun arch-elp-setup-run-info (info &optional execute-p)
  "Stage or execute setup steps described by INFO.
When EXECUTE-P is non-nil (or under `auto-venv' for non-OS steps), execute
eligible steps; otherwise stage a `hitl-plan' for review."
  (when-let* ((ops (plist-get info :ops)))
    (pcase arch-elp-setup-trigger-policy
      ('prompt
       (when (or noninteractive
                 (yes-or-no-p (format "Stage external setup for %s (%s)? "
                                      (plist-get info :pkg)
                                      (mapconcat #'symbol-name ops ", "))))
         (let ((plan (arch-elp-setup-stage-plan info)))
           (when (and execute-p plan)
             (hitl-plan-execute plan))
           plan)))
      ('auto-venv
       (let* ((os-ops (seq-filter (lambda (op) (eq op 'arch-install-deps)) ops))
              (non-os-ops (seq-remove (lambda (op) (eq op 'arch-install-deps)) ops))
              (non-os-plan (when non-os-ops
                             (arch-elp-setup-stage-plan
                              (plist-put (copy-sequence info) :ops non-os-ops)
                              (format "Venv/npm setup for %s" (plist-get info :pkg)))))
              (os-plan (when os-ops
                         (arch-elp-setup-stage-plan
                          (plist-put (copy-sequence info) :ops os-ops)
                          (format "OS dependencies for %s" (plist-get info :pkg))))))
         (when non-os-plan
           (hitl-plan-execute non-os-plan))
         (when os-plan
           (logx-info :cat 'arch.elp :echo t
                      :msg (format "[arch-elp-setup] Staged OS dependency plan %s for %s"
                                   (hitl-plan-id os-plan) (plist-get info :pkg))))
         (or os-plan non-os-plan)))
      (_
       (let ((plan (arch-elp-setup-stage-plan info)))
         (when (and execute-p plan)
           (hitl-plan-execute plan))
         (when (and plan (not execute-p))
           (logx-info :cat 'arch.elp :echo t
                      :msg (format "[arch-elp-setup] Staged setup plan %s for %s (%s)"
                                   (hitl-plan-id plan)
                                   (plist-get info :pkg)
                                   (mapconcat #'symbol-name ops ", "))))
         plan)))))

;;;###autoload
(defun arch-elp-setup-handle-package-event (pkg status &optional _res)
  "Handle package lifecycle event for PKG with STATUS.
STATUS may be `installed', `upgraded', or `removed'."
  (let ((pkg-sym (if (symbolp pkg) pkg (intern (format "%s" pkg)))))
    (if (eq status 'removed)
        (when (or (alist-get pkg-sym (alist-get 'packages (arch-elp-setup--read-state)))
                  (arch-elp-setup-package-spec pkg-sym))
          (let ((plan (hitl-plan-create
                       :domain 'arch-elp-setup
                       :execution 'steps
                       :description (format "Cleanup setup state for %s" pkg-sym)
                       :targets (list (list :pkg pkg-sym :action 'removed))
                       :ops '(cleanup-state))))
            (hitl-plan-execute plan)
            plan))
      (when-let* ((info (arch-elp-setup-inspect pkg-sym status)))
        (arch-elp-setup-run-info info)))))

;;;###autoload
(defun arch-elp-setup-sync (&optional pkg execute)
  "Inspect installed packages with `:elpaish-setup' and stage/run setup.
When PKG is non-nil, inspect only PKG.  When EXECUTE is non-nil (or with
prefix argument interactively), execute the staged plan immediately."
  (interactive
   (list nil current-prefix-arg))
  (let* ((candidates (if pkg
                         (list (if (symbolp pkg) pkg (intern (format "%s" pkg))))
                       (seq-filter #'arch-elp-setup-package-spec
                                   (map-keys (and (boundp 'package-alist) package-alist)))))
         (plans nil))
    (dolist (pkg-sym candidates)
      (when-let* ((info (arch-elp-setup-inspect pkg-sym 'sync))
                  (plan (arch-elp-setup-run-info info execute)))
        (push plan plans)))
    (let ((plans (nreverse plans)))
      (when (called-interactively-p 'any)
        (if plans
            (logx-info :cat 'arch.elp :echo t
                       :msg (format "[arch-elp-setup] %s %d setup plan(s)"
                                    (if execute "Executed" "Staged") (length plans)))
          (logx-echo "[arch-elp-setup] All external setups are up to date")))
      plans)))

(provide 'arch-elp-setup)
;;; arch-elp-setup.el ends here
