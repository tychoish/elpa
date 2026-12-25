;;; arch-elp-bootstrap.el --- ELPA bootstrapping and upgrade workflows -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, package, arch, elpa
;; URL: https://github.com/tychoish/arch.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Client-side ELPA/MELPA package catalog, bootstrapping, upgrade, commit
;; marker tracking, stale version cleanup, load-path synchronization, and
;; `package-quickstart' optimization.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'package)
(require 'seq)
(require 'subr-x)
;; Cold-bootstrap invariant: `init.el' installs `arch' via `package-install'
;; before invoking `arch-elp-bootstrap', which pulls `logx' from
;; `Package-Requires'.
(require 'logx)
(require 'annotated-completing-read)
(require 'hitl-plan)
(require 'hitl-plan-ui)

(declare-function arch-elp-show-info "arch-elp" (pkg-name))
(declare-function elpaish--local-repo-path "elpaish" (recipe))

(declare-function package--build-compatibility-table "package" ())
(declare-function package--description-file "package" (dir))
(declare-function package--download-one-archive "package" (archive file &optional async))
(declare-function package--reload-previously-loaded "package" (pkg-desc &optional warn))
(declare-function package--update-downloads-in-progress "package" (entry))
(declare-function package-quickstart-refresh "package" ())
(declare-function package-read-all-archive-contents "package" ())
(declare-function package-upgrade "package" (name))
(declare-function package-reinstall "package" (pkg))
(declare-function elpaish-install--package-quickstart-refresh-optimize "elpaish-install" (orig-fn &rest args))
(declare-function elpaish-recipe-p "elpaish" (object))
(declare-function elpaish-recipe-name "elpaish" (recipe))
(declare-function elpaish-recipe-repository-path "elpaish" (recipe))
(declare-function elpaish-recipe-files "elpaish" (recipe))
(declare-function elpaish-recipe-summary "elpaish" (recipe))
(declare-function copy-elpaish-recipe "elpaish" (recipe))
(declare-function elpaish--remote-url-p "elpaish" (path))
(declare-function elpaish-recipe-name-from-url "elpaish-recipes" (url))
(declare-function elpaish-build-package "elpaish" (recipe &optional stream output-directory-path))
(declare-function elpaish-load-packages "elpaish-recipes" (&optional files))
(declare-function elpaish-resolve-recipe "elpaish-recipes" (pkg))
(declare-function elpaish-repo-clean-hash "elpaish-recipes" (recipe))
(declare-function elpaish-build-source-artifact "elpaish-recipes" (repository &rest args))
(declare-function elpaish-async-build-package-in-sprite "elpaish-async" (recipe &rest args))
(declare-function elpaish-async-acquire-sprite-targets "elpaish-async" (count))
(declare-function elpaish--resolve-repo-path "elpaish" (recipe))
(declare-function elpaish--git-string "elpaish" (dir &rest args))
(declare-function elpaish--git-lines "elpaish" (dir &rest args))
(declare-function sprite-future-p "sprite-future" (object))
(declare-function sprite-future-then "sprite-future" (future callback &optional on-reject))
(declare-function sprite-future-cancel "sprite-future" (future &optional reason))
(declare-function sprite-pool-mapcar "sprite-fleet" (fn-or-form items &rest args))
(declare-function arch-elp-setup-handle-package-event "arch-elp-setup" (pkg status &optional res))

(defvar arch-bury-progress-buffers)
(defvar elpaish-bootstrap-packages)
(defvar elpaish-parallel-jobs)
(defvar elpaish-registry)
(defvar elpaish-recipe-local-search-dirs)
(defvar elpaish-release-mode)
(defvar elpaish-sign-packages)
(defvar elpaish-work-dir)
(defvar elpaish--last-build-error)
(defvar package-archive-priorities)
(defvar package--downloads-in-progress)
(defvar package-quickstart-file)
(defvar package-user-dir)
(defvar sprite-max-count)
(defvar warning-inhibit-types)
(defvar warning-suppress-log-types)
(defvar warning-suppress-types)

(defgroup arch-elp nil
  "Emacs Lisp package management."
  :group 'arch)

(defgroup arch-elp-bootstrap nil
  "ELPA package bootstrapping, upgrades, and quickstart optimization."
  :group 'arch-elp
  :prefix "arch-elp-")

(defcustom arch-elp-packages-list nil
  "List of package symbols to ensure are installed on the system.
Used as the default target list for `arch-elp-install-packages' when no
explicit packages are specified."
  :type '(repeat symbol)
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-upgrade-packages-list nil
  "List of package symbols to upgrade on demand.
Packages in this list are a subset of `arch-elp-packages-list'.  Used as
the default target list for `arch-elp-upgrade-packages'."
  :type '(repeat symbol)
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-package-groups nil
  "Alist mapping package group symbols to group specifications.
Each entry has the form `(GROUP-NAME :policy POLICY :packages (PKG ...))'
or simple alist form `(GROUP-NAME . (PKG1 PKG2 ...))'."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-concurrency 1
  "Maximum concurrent package operations when running asynchronously."
  :type 'integer
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-local-workers nil
  "Maximum concurrent sprite build workers for local recipe installs.
When nil, derives the worker limit from `elpaish-parallel-jobs' capped by
`sprite-max-count' when available."
  :type '(choice (const :tag "Auto" nil)
                 (integer :tag "Worker count"))
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-yield-delay 0.1
  "Delay in seconds between package steps when yielding to the event loop."
  :type 'number
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-verbose nil
  "When non-nil, emit progress messages for up-to-date packages too."
  :type 'boolean
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-confirm-intermediate nil
  "When non-nil, prompt before each package work item during interactive runs."
  :type 'boolean
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-reinstall-mode nil
  "When non-nil, upgrade operations reinstall packages from configured archives."
  :type 'boolean
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-quickstart-refresh-delay 1.0
  "Idle seconds to wait before regenerating `package-quickstart-file'."
  :type 'number
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-package-updated-functions nil
  "Hook run when a package is installed or upgraded.
Each function is called with three arguments: PKG (symbol), STATUS
\(\\='installed or \\='upgraded), and RES (the result plist)."
  :type 'hook
  :group 'arch-elp-bootstrap)

(defcustom arch-elp-after-package-install-hook nil
  "Normal hook run after each package is installed or upgraded.
Functions take no arguments."
  :type 'hook
  :group 'arch-elp-bootstrap)

(defface arch-elp-up-to-date-face
  '((t :inherit shadow))
  "Face used in the progress buffer for up-to-date packages."
  :group 'arch-elp-bootstrap)

(defvar arch-elp--quickstart-refresh-timer nil
  "Timer used to debounce calls to `package-quickstart-refresh'.")

(defvar arch-elp-quickstart-rebuild-needed nil
  "Non-nil when a quickstart load failure requires a forced rebuild.")

(defconst arch-elp--commit-marker-file ".elpaish-commit"
  "Filename inside an installed package directory caching build commit info.")

;;;###autoload
(defun arch-elp-toggle-reinstall-mode ()
  "Toggle forced reinstallation for subsequent upgrade operations."
  (interactive)
  (setq arch-elp-reinstall-mode (not arch-elp-reinstall-mode))
  (logx-echo "arch-elp reinstall mode %s"
             (if arch-elp-reinstall-mode "enabled" "disabled")))

(defun arch-elp--run-package-updated-hooks (pkg status res)
  "Run hooks signalling that PKG was installed or upgraded.
STATUS is `installed' or `upgraded' and RES is the result plist."
  (when (require 'arch-elp-setup nil t)
    (arch-elp-setup-handle-package-event pkg status res))
  (run-hook-with-args 'arch-elp-package-updated-functions pkg status res)
  (run-hooks 'arch-elp-after-package-install-hook))

;;; Catalog & Group Registration

(defun arch-elp--append-unique-symbols (list-var pkgs)
  "Append unique non-nil symbols from PKGS to LIST-VAR and return its value."
  (let ((existing (symbol-value list-var))
        (added nil))
    (dolist (p (flatten-tree pkgs))
      (when (and (symbolp p) p (not (memq p existing)) (not (memq p added)))
        (push p added)))
    (when added
      (set list-var (append existing (nreverse added))))
    (symbol-value list-var)))

;;;###autoload
(defun arch-elp-register-packages (&rest pkgs)
  "Append unique package symbols from PKGS to `arch-elp-packages-list'.
PKGS can be package symbols or lists of symbols.  Return the updated list."
  (arch-elp--append-unique-symbols 'arch-elp-packages-list pkgs))

;;;###autoload
(defun arch-elp-register-upgrade-packages (&rest pkgs)
  "Append unique package symbols from PKGS to `arch-elp-upgrade-packages-list'.
Also ensures PKGS are present in `arch-elp-packages-list' so the upgrade
list remains a subset of the installed package catalog."
  (arch-elp--append-unique-symbols 'arch-elp-packages-list pkgs)
  (arch-elp--append-unique-symbols 'arch-elp-upgrade-packages-list pkgs))

(defun arch-elp--install-group-p (group)
  "Return non-nil if GROUP represents an install-only group."
  (or (memq group '(install install-only))
      (and (symbolp group)
           (string-prefix-p "install-" (symbol-name group)))))

(defun arch-elp--group-policy (group-entry)
  "Return policy (`upgrade' or `install') for GROUP-ENTRY."
  (cond
   ((and (cdr group-entry) (keywordp (cadr group-entry)))
    (or (plist-get (cdr group-entry) :policy) 'upgrade))
   ((arch-elp--install-group-p (car group-entry))
    'install)
   (t 'upgrade)))

(defun arch-elp--group-packages-list (group-entry)
  "Return list of unique package symbols from GROUP-ENTRY."
  (let ((raw (if (and (cdr group-entry) (keywordp (cadr group-entry)))
                 (plist-get (cdr group-entry) :packages)
               (cdr group-entry))))
    (seq-filter (lambda (p) (and (symbolp p) p))
                (delete-dups (flatten-tree raw)))))

;;;###autoload
(defun arch-elp-get-group-packages (group)
  "Return list of package symbols registered under GROUP symbol."
  (when-let* ((entry (assq group arch-elp-package-groups)))
    (arch-elp--group-packages-list entry)))

;;;###autoload
(defun arch-elp-register-group (group pkgs &optional policy)
  "Register package symbols PKGS under GROUP symbol with POLICY.
POLICY can be `upgrade' (default) or `install'.  If GROUP matches
`install', `install-only', or starts with \"install-\" and POLICY is
nil, POLICY defaults to `install'.  Returns `arch-elp-package-groups'."
  (unless (symbolp group)
    (user-error "GROUP must be a symbol, got %S" group))
  (let* ((actual-policy (or policy (if (arch-elp--install-group-p group)
                                       'install
                                     'upgrade)))
         (clean-pkgs (seq-filter (lambda (p) (and (symbolp p) p))
                                 (delete-dups (flatten-tree pkgs))))
         (existing (assq group arch-elp-package-groups))
         (prior-pkgs (when existing (arch-elp--group-packages-list existing)))
         (combined (delete-dups (append prior-pkgs clean-pkgs)))
         (spec (list :policy actual-policy :packages combined)))
    (setq arch-elp-package-groups
          (if existing
              (mapcar (lambda (entry)
                        (if (eq entry existing)
                            (cons group spec)
                          entry))
                      arch-elp-package-groups)
            (cons (cons group spec) arch-elp-package-groups)))
    (if (eq actual-policy 'upgrade)
        (apply #'arch-elp-register-upgrade-packages clean-pkgs)
      (apply #'arch-elp-register-packages clean-pkgs)))
  arch-elp-package-groups)

;;;###autoload
(defun arch-elp-register-groups (&optional groups)
  "Register package GROUPS into `arch-elp-package-groups'.
GROUPS defaults to `arch-elp-package-groups' when omitted or nil.
GROUPS is an alist of `(GROUP . (PKG ...))' or
`(GROUP :policy POLICY :packages (PKG ...))'."
  (interactive)
  (dolist (entry (copy-sequence (or groups arch-elp-package-groups)))
    (cond
     ((and (consp entry) (keywordp (cadr entry)))
      (arch-elp-register-group
       (car entry)
       (plist-get (cdr entry) :packages)
       (plist-get (cdr entry) :policy)))
     ((consp entry)
      (arch-elp-register-group
       (car entry)
       (cdr entry)
       (if (arch-elp--install-group-p (car entry)) 'install 'upgrade)))))
  arch-elp-package-groups)

(defun arch-elp--get-upgrade-packages ()
  "Return packages from upgrade list that are in `arch-elp-packages-list'."
  (seq-filter (lambda (p) (memq p arch-elp-packages-list))
              arch-elp-upgrade-packages-list))

;;; Commit Marker Helpers

(defun arch-elp--valid-commit-p (commit)
  "Return COMMIT when it is a non-empty, committed hash string."
  (and (stringp commit)
       (not (string-empty-p commit))
       (not (equal commit "uncommitted"))
       commit))

(defun arch-elp--read-installed-commit (pkg)
  "Return cached commit plist (:commit HASH :stream STREAM) for PKG, or nil."
  (when-let* ((desc (and (boundp 'package-alist) (cadr (assq pkg package-alist))))
              ((package-desc-p desc))
              (dir (package-desc-dir desc))
              ((stringp dir))
              (marker (expand-file-name arch-elp--commit-marker-file dir))
              ((file-readable-p marker)))
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents marker)
          (let ((data (read (current-buffer))))
            (cond
             ((arch-elp--valid-commit-p data)
              (list :commit data))
             ((and (listp data)
                   (arch-elp--valid-commit-p (plist-get data :commit)))
              data))))
      (error nil))))

(defun arch-elp--write-installed-commit (desc commit &optional stream)
  "Record COMMIT and STREAM in DESC's install directory, or remove if nil."
  (when-let* (((package-desc-p desc))
              (dir (package-desc-dir desc))
              ((stringp dir))
              ((file-directory-p dir)))
    (let ((marker (expand-file-name arch-elp--commit-marker-file dir)))
      (if (arch-elp--valid-commit-p commit)
          (with-temp-file marker
            (insert (prin1-to-string (list :commit commit :stream stream)) "\n"))
        (when (file-exists-p marker)
          (delete-file marker))))))

(defun arch-elp--archive-commit (arch-desc)
  "Return the `:commit' extra string from ARCH-DESC, or nil."
  (when (package-desc-p arch-desc)
    (let ((commit (cdr (assq :commit (package-desc-extras arch-desc)))))
      (when (and (stringp commit) (not (string-empty-p commit)))
        commit))))

(defun arch-elp--commit-matches-p (pkg commit &optional stream)
  "Return non-nil when PKG's installed commit marker matches COMMIT and STREAM."
  (when-let* ((valid (arch-elp--valid-commit-p commit))
              (cached (arch-elp--read-installed-commit pkg)))
    (let ((cached-stream (plist-get cached :stream)))
      (and (equal (plist-get cached :commit) valid)
           (or (null stream)
               (null cached-stream)
               (eq cached-stream stream))))))

(defun arch-elp--reload-previously-loaded (desc)
  "Reload previously loaded features for package DESC when supported."
  (when (and desc (fboundp 'package--reload-previously-loaded))
    (condition-case nil
        (package--reload-previously-loaded desc)
      (error nil))))

;;; Package Maintenance & Cleanup

;;;###autoload
(defun arch-elp-delete-package-artifacts (pkg)
  "Delete installed directory and artifacts for PKG in `package-user-dir'.
PKG can be a string or symbol.  Returns list of deleted file paths."
  (let* ((pkg-sym (if (stringp pkg) (intern pkg) pkg))
         (pkg-name (symbol-name pkg-sym))
         (prefix (regexp-quote (concat pkg-name "-")))
         (deleted nil))
    (when (and (boundp 'package-user-dir)
               (stringp package-user-dir)
               (file-directory-p package-user-dir))
      (dolist (entry (directory-files package-user-dir nil "\\`[^.]" t))
        (let ((full-path (expand-file-name entry package-user-dir)))
          (when (and (string-prefix-p (concat pkg-name "-") entry)
                     (string-match-p (format "\\`%s[0-9]" prefix) entry))
            (if (file-directory-p full-path)
                (delete-directory full-path t)
              (delete-file full-path))
            (push full-path deleted)))))
    (when (boundp 'package-alist)
      (setq package-alist (assq-delete-all pkg-sym package-alist)))
    (nreverse deleted)))

(defun arch-elp--collect-stale-package-entries (elpa-dir)
  "Return list of stale package plists under ELPA-DIR."
  (let ((groups (make-hash-table :test #'equal))
        (stale-entries nil))
    (dolist (entry (directory-files elpa-dir nil "\\`[^.]" t))
      (let ((full-path (expand-file-name entry elpa-dir)))
        (when (and (file-directory-p full-path)
                   (not (member entry '("archives" "gnupg"))))
          (let* ((desc (condition-case nil
                           (package-load-descriptor full-path)
                         (error nil)))
                 (item (cond
                        (desc
                         (list :name (symbol-name (package-desc-name desc))
                               :version (package-desc-version desc)
                               :dir entry
                               :path full-path))
                        ((string-match
                          "\\`\\(.*?\\)-\\([0-9]+\\(?:\\.[0-9]+\\)*\\)\\'"
                          entry)
                         (list :name (match-string 1 entry)
                               :version (condition-case nil
                                            (version-to-list (match-string 2 entry))
                                          (error '(0)))
                               :dir entry
                               :path full-path)))))
            (when item
              (let ((name (plist-get item :name)))
                (setf (map-elt groups name) (cons item (map-elt groups name)))))))))
    (map-do
     (lambda (_name items)
       (when (> (length items) 1)
         (let ((sorted (sort items (lambda (a b)
                                     (version-list-< (plist-get b :version)
                                                     (plist-get a :version))))))
           (dolist (stale (cdr sorted))
             (push stale stale-entries)))))
     groups)
    (nreverse stale-entries)))

;;;###autoload
(defun arch-elp-clean-stale-packages (&optional no-prompt)
  "Find and remove older, duplicate versions of packages in `package-user-dir'.
Keeps the newest version of each package and prompts to delete older
versions unless NO-PROMPT is non-nil.  Returns count of deleted versions."
  (interactive)
  (require 'package)
  (unless (and (boundp 'package-user-dir)
               (stringp package-user-dir)
               (file-directory-p package-user-dir))
    (user-error "Package directory %s does not exist" package-user-dir))
  (let ((stale-entries (arch-elp--collect-stale-package-entries package-user-dir))
        (deleted-count 0)
        (delete-all no-prompt))
    (if (null stale-entries)
        (progn
          (logx-echo "[arch-elp] No stale package versions found in %s" package-user-dir)
          0)
      (catch 'cancel
        (dolist (item stale-entries)
          (let* ((dir-name (plist-get item :dir))
                 (full-dir (plist-get item :path))
                 (prefix (expand-file-name dir-name package-user-dir))
                 (associated (seq-filter #'file-exists-p
                                         (list (concat prefix ".tar")
                                               (concat prefix ".tar.sig")
                                               (concat prefix ".signed")
                                               (concat prefix ".el"))))
                 (should-delete
                  (if delete-all
                      t
                    (pcase (read-answer
                            (format "Delete stale package %s? " dir-name)
                            '(("yes" ?y "delete this package")
                              ("no" ?n "skip this package")
                              ("all" ?! "delete all remaining stale packages")
                              ("cancel" ?q "abort remaining deletions")))
                      ("yes" t)
                      ("no" nil)
                      ("all" (setq delete-all t) t)
                      ("cancel" (throw 'cancel nil))))))
            (when should-delete
              (delete-directory full-dir t)
              (seq-do #'delete-file associated)
              (cl-incf deleted-count)
              (logx-info :cat 'arch.bootstrap
                         :msg (format "[arch-elp] Deleted stale package %s" dir-name))))))
      (when (> deleted-count 0)
        (arch-elp-schedule-quickstart-refresh))
      (logx-info :cat 'arch.bootstrap :echo t
                 :msg (format "[arch-elp] Finished cleaning: deleted %d stale package version(s)"
                              deleted-count))
      deleted-count)))

;;; Load-Path Sync & Reactivation

;;;###autoload
(defun arch-elp-sync-package-load-paths ()
  "Prune stale package directories from `load-path'.
Also ensures current ELPA directories and autoloads are loaded."
  (let ((elpa-dir (expand-file-name package-user-dir)))
    (when (file-directory-p elpa-dir)
      (let ((newest-dirs (make-hash-table :test #'equal))
            (stale-dirs (make-hash-table :test #'equal)))
        (setf (map-elt stale-dirs
                       (directory-file-name (expand-file-name "archives" elpa-dir)))
              t)
        (setf (map-elt stale-dirs
                       (directory-file-name (expand-file-name "gnupg" elpa-dir)))
              t)
        (dolist (dir (directory-files elpa-dir t "\\`[^.]" t))
          (when (file-directory-p dir)
            (let ((base (file-name-nondirectory dir)))
              (unless (member base '("archives" "gnupg"))
                (if (string-match "\\`\\(.*?\\)-\\([0-9]+\\(?:\\.[0-9]+\\)*\\)\\'" base)
                    (let* ((name (match-string 1 base))
                           (ver (condition-case nil
                                    (version-to-list (match-string 2 base))
                                  (error '(0))))
                           (prev (map-elt newest-dirs name)))
                      (if (or (null prev) (version-list-< (car prev) ver))
                          (progn
                            (when prev
                              (setf (map-elt stale-dirs (cdr prev)) t))
                            (setf (map-elt newest-dirs name) (cons ver dir)))
                        (setf (map-elt stale-dirs dir) t)))
                  (setf (map-elt newest-dirs base) (cons '(0) dir)))))))
        (setq load-path
              (seq-filter
               (lambda (p)
                 (and (file-directory-p p)
                      (not (map-elt stale-dirs
                                    (directory-file-name (expand-file-name p))))))
               load-path))
        (map-do
         (lambda (pkg-name entry)
           (let* ((dir (cdr entry))
                  (autoloads-file (expand-file-name (concat pkg-name "-autoloads") dir)))
             (add-to-list 'load-path dir)
             (when (or (file-exists-p (concat autoloads-file ".el"))
                       (file-exists-p (concat autoloads-file ".elc")))
               (load autoloads-file t t))))
         newest-dirs)))))

;;;###autoload
(defun arch-elp-reactivate-packages ()
  "Refresh installed package activation and reload previously loaded files.
Reload failures are warned and do not prevent other packages from loading."
  (interactive)
  (when (and (called-interactively-p 'interactive)
             (not (yes-or-no-p "Reactivate and reload installed packages in this Emacs? ")))
    (user-error "Package reactivation canceled"))
  (let ((loaded nil)
        (old-dirs nil)
        (failures nil)
        (count 0))
    (dolist (entry package-alist)
      (when-let* ((desc (cadr entry))
                  (dir (package-desc-dir desc)))
        (push (directory-file-name (expand-file-name dir)) old-dirs)
        (dolist (history load-history)
          (when (and (stringp (car history))
                     (file-in-directory-p (car history) dir))
            (push (cons (car entry) (file-relative-name (car history) dir)) loaded)))))
    (setq package-alist nil
          package-activated-list nil)
    (package-load-all-descriptors)
    (setq load-path
          (seq-remove (lambda (path)
                        (and (stringp path)
                             (member (directory-file-name (expand-file-name path))
                                     old-dirs)))
                      load-path))
    (let ((package-quickstart nil))
      (package-activate-all))
    (dolist (item loaded)
      (condition-case err
          (let* ((desc (cadr (assq (car item) package-alist)))
                 (dir (and (memq (car item) package-activated-list)
                           desc
                           (package-desc-dir desc))))
            (unless dir
              (error "Package is no longer installed"))
            (load (file-name-sans-extension (expand-file-name (cdr item) dir)) nil t)
            (cl-incf count))
        (error (push (cons item (error-message-string err)) failures))))
    (setq failures (nreverse failures))
    (if failures
        (logx-warn :cat 'arch.bootstrap :echo t
                   :msg (format "Package reload failures: %S" failures))
      (logx-info :cat 'arch.bootstrap :echo t
                 :msg (format "Reactivated packages and reloaded %d files" count)))
    failures))

;;; Quickstart Management & Optimization

;;;###autoload
(defun arch-elp-optimize-quickstart-file (file)
  "Transform FILE (`package-quickstart.el') into a streamlined format.
Consolidates `load-path' additions into a static pre-expanded list,
strips docstrings, removes definition prefixes, and removes redundant
boilerplate."
  (when (file-exists-p file)
    (with-temp-buffer
      (delay-mode-hooks (emacs-lisp-mode))
      (insert-file-contents file)
      (let ((dirs nil))
        (goto-char (point-min))
        (while (re-search-forward
                "(add-to-list 'load-path (or (and load-file-name (directory-file-name (file-name-directory load-file-name))) (car load-path)))"
                nil t)
          (let ((match-beg (match-beginning 0))
                (match-end (match-end 0)))
            (save-excursion
              (when (re-search-backward "load-file-name \"\\([^\"]+\\)\"" nil t)
                (push (file-name-directory (match-string 1)) dirs)))
            (delete-region match-beg match-end)))
        (goto-char (point-min))
        (while (re-search-forward "(register-definition-prefixes" nil t)
          (backward-up-list 1)
          (let ((beg (point)))
            (forward-sexp 1)
            (when (looking-at "\n") (forward-char 1))
            (delete-region beg (point))))
        (goto-char (point-min))
        (while (re-search-forward
                "(autoload[ \t\n\r]+['#][^ \t\n\r]+[ \t\n\r]+\"[^\"]+\"[ \t\n\r]+\""
                nil t)
          (backward-char 1)
          (let ((beg (point)))
            (forward-sexp 1)
            (delete-region beg (point))
            (insert "nil")))
        (goto-char (point-min))
        (while (re-search-forward "(provide '[^)]+-autoloads)" nil t)
          (delete-region (match-beginning 0) (match-end 0)))
        (goto-char (point-min))
        (while (re-search-forward
                "(let\\*\\s-*((\\s-*load-file-name\\s-+\"[^\"]+\"\\s-*)\\s-*(\\s-*load-true-file-name\\s-+load-file-name\\s-*))"
                nil t)
          (replace-match "(progn"))
        (goto-char (point-min))
        (while (re-search-forward "[\x0c\r]" nil t)
          (replace-match ""))
        (goto-char (point-min))
        (while (re-search-forward "\n[ \t]*\n[ \t]*\n+" nil t)
          (replace-match "\n\n"))
        (goto-char (point-min))
        (forward-line 3)
        (let ((clean-dirs (delete-dups
                           (mapcar #'expand-file-name
                                   (mapcar #'directory-file-name (nreverse dirs))))))
          (insert "(setq load-path\n      (append '")
          (prin1 clean-dirs (current-buffer))
          (insert "\n              load-path))\n\n"))
        (write-region (point-min) (point-max) file nil 'silent)))))

(defun arch-elp--package-quickstart-refresh-optimize (orig-fn &rest args)
  "Optimize quickstart file format and compile bytecode around ORIG-FN with ARGS."
  (require 'bytecomp)
  (let ((real-byte-compile (symbol-function 'byte-compile-file)))
    (cl-letf (((symbol-function 'byte-compile-file)
               (lambda (file)
                 (arch-elp-optimize-quickstart-file file)
                 (with-temp-buffer
                   (let ((byte-compile-log-buffer (buffer-name))
                         (display-buffer-alist
                          (cons (cons (regexp-quote (buffer-name))
                                      '(display-buffer-no-window))
                                display-buffer-alist))
                         (warning-inhibit-types
                          (cons '(bytecomp)
                                (and (boundp 'warning-inhibit-types)
                                     warning-inhibit-types)))
                         (warning-suppress-types
                          (cons '(bytecomp)
                                (and (boundp 'warning-suppress-types)
                                     warning-suppress-types)))
                         (warning-suppress-log-types
                          (cons '(bytecomp)
                                (and (boundp 'warning-suppress-log-types)
                                     warning-suppress-log-types)))
                         (inhibit-message t)
                         (message-log-max nil))
                     (funcall real-byte-compile file)))
                 file)))
      (apply orig-fn args))))

(defun arch-elp--ensure-quickstart-advice ()
  "Install quickstart optimization advice once and strip legacy elpaish advice."
  (advice-remove 'package-quickstart-refresh
                 #'elpaish-install--package-quickstart-refresh-optimize)
  (when (fboundp 'elpaish-install--package-quickstart-refresh-optimize)
    (advice-remove 'package-quickstart-refresh
                   (symbol-function 'elpaish-install--package-quickstart-refresh-optimize)))
  (unless (advice-member-p #'arch-elp--package-quickstart-refresh-optimize
                           'package-quickstart-refresh)
    (advice-add 'package-quickstart-refresh :around
                #'arch-elp--package-quickstart-refresh-optimize)))

;;;###autoload
(defun arch-elp-package-quickstart-stale-p ()
  "Return non-nil when `package-quickstart-file' or its .elc is missing or stale."
  (let ((elc (concat (file-name-sans-extension package-quickstart-file) ".elc")))
    (or arch-elp-quickstart-rebuild-needed
        (not (file-exists-p package-quickstart-file))
        (not (file-exists-p elc))
        (time-less-p
         (file-attribute-modification-time (file-attributes elc))
         (file-attribute-modification-time (file-attributes package-quickstart-file)))
        (and (file-directory-p package-user-dir)
             (or (file-newer-than-file-p package-user-dir package-quickstart-file)
                 (let ((quickstart-mtime
                        (file-attribute-modification-time (file-attributes elc))))
                   (seq-some
                    (lambda (pkg-dir)
                      (and (file-directory-p pkg-dir)
                           (fboundp 'package--description-file)
                           (file-exists-p
                            (expand-file-name (package--description-file pkg-dir) pkg-dir))
                           (time-less-p
                            quickstart-mtime
                            (file-attribute-modification-time (file-attributes pkg-dir)))))
                    (directory-files package-user-dir t "\\`[^.]" t))))))))

;;;###autoload
(defun arch-elp-refresh-package-quickstart (&optional force)
  "Regenerate `package-quickstart-file' and clear the debounce timer.
When FORCE is nil, do nothing unless quickstart file is stale.
Returns non-nil when quickstart was refreshed."
  (interactive "P")
  (setq arch-elp--quickstart-refresh-timer nil)
  (when (or force (arch-elp-package-quickstart-stale-p))
    (logx-info :cat 'arch.bootstrap
               :msg (format "[arch-elp] %s; refreshing package quickstart"
                            (if force "Package changes detected or refresh requested"
                              "Package quickstart is stale")))
    (require 'package)
    (arch-elp--ensure-quickstart-advice)
    (arch-elp-sync-package-load-paths)
    (package-quickstart-refresh)
    (setq arch-elp-quickstart-rebuild-needed nil)
    (arch-elp--native-compile-quickstart)
    t))

(defun arch-elp--native-compile-quickstart ()
  "Native-compile `package-quickstart-file' when native compilation is available."
  (when (and (fboundp 'native-comp-available-p)
             (native-comp-available-p)
             (boundp 'package-quickstart-file)
             (file-exists-p package-quickstart-file))
    (if (fboundp 'native-compile-async)
        (native-compile-async package-quickstart-file)
      (when (fboundp 'native-compile)
        (native-compile package-quickstart-file)))))

(defvar arch-elp--quickstart-process nil
  "Batch subprocess regenerating `package-quickstart-file', or nil.")

(defvar arch-elp--quickstart-callbacks nil
  "Callbacks waiting for `arch-elp--quickstart-process'.
Each is called with (ERR REFRESHED).")

(defun arch-elp--quickstart-command ()
  "Return the command line for a batch Emacs regenerating the quickstart file."
  (list (expand-file-name invocation-name invocation-directory)
        "--batch" "-Q"
        "--eval"
        (format "%S"
                `(progn
                   (setq load-path ',load-path)
                   (setq package-user-dir ,package-user-dir)
                   (setq package-directory-list ',(bound-and-true-p package-directory-list))
                   (setq package-quickstart-file ,package-quickstart-file)
                   (setq package-quickstart t)
                   (require 'package)
                   (require 'arch-elp-bootstrap)
                   (arch-elp--ensure-quickstart-advice)
                   (package-quickstart-refresh)))))

(defun arch-elp--notify-refresh-callbacks (callbacks &rest args)
  "Deliver ARGS to every waiting refresh CALLBACKS entry in request order."
  (dolist (callback (nreverse callbacks))
    (condition-case err
        (apply callback args)
      ((error quit)
       (logx-error :cat 'arch.bootstrap
                   :msg (format "[arch-elp] Refresh callback failed: %s"
                                (error-message-string err)))))))

(defun arch-elp--quickstart-sentinel (process _event)
  "Finish an asynchronous quickstart refresh when PROCESS exits."
  (when (and (eq process arch-elp--quickstart-process)
             (not (process-live-p process)))
    (setq arch-elp--quickstart-process nil)
    (let ((callbacks (prog1 arch-elp--quickstart-callbacks
                       (setq arch-elp--quickstart-callbacks nil)))
          (ok (zerop (process-exit-status process)))
          (err nil))
      (if ok
          (progn
            (setq arch-elp-quickstart-rebuild-needed nil)
            (condition-case compile-error
                (arch-elp--native-compile-quickstart)
              (error
               (logx-error :cat 'arch.bootstrap
                           :msg (format "[arch-elp] Quickstart compilation failed: %s"
                                        (error-message-string compile-error)))))
            (logx-info :cat 'arch.bootstrap
                       :msg "[arch-elp] package quickstart refreshed"))
        (setq err (format "package quickstart refresh failed (see %s)"
                          (buffer-name (process-buffer process))))
        (logx-error :cat 'arch.bootstrap
                    :msg (format "[arch-elp] %s" err)))
      (arch-elp--notify-refresh-callbacks callbacks err ok))))

;;;###autoload
(defun arch-elp-refresh-package-quickstart-async (&optional force callback)
  "Regenerate `package-quickstart-file' in a batch subprocess.
Do nothing unless the quickstart file is stale or FORCE is non-nil.
When CALLBACK is non-nil, invoke it with (ERR REFRESHED).  Return the
subprocess, the already-running one, or nil when nothing was started."
  (interactive "P")
  (setq arch-elp--quickstart-refresh-timer nil)
  (cond
   (arch-elp--quickstart-process
    (when callback (push callback arch-elp--quickstart-callbacks))
    arch-elp--quickstart-process)
   ((or force (arch-elp-package-quickstart-stale-p))
    (require 'package)
    (arch-elp-sync-package-load-paths)
    (when callback (push callback arch-elp--quickstart-callbacks))
    (logx-debug :cat 'arch.bootstrap
                :msg "[arch-elp] refreshing package quickstart in the background")
    (condition-case err
        (setq arch-elp--quickstart-process
              (make-process :name "arch-elp-quickstart"
                            :buffer (get-buffer-create " *arch-elp-quickstart*")
                            :command (arch-elp--quickstart-command)
                            :connection-type 'pipe
                            :noquery t
                            :sentinel #'arch-elp--quickstart-sentinel))
      (error
       (arch-elp--notify-refresh-callbacks
        (prog1 arch-elp--quickstart-callbacks
          (setq arch-elp--quickstart-callbacks nil))
        (error-message-string err) nil)
       nil)))
   (t
    (when callback (funcall callback nil nil))
    nil)))

;;;###autoload
(defun arch-elp-flush-package-quickstart (&optional force)
  "Ensure any pending `package-quickstart-refresh' runs immediately.
When FORCE is non-nil, force refresh even if no debounce timer was pending."
  (when (or force (timerp arch-elp--quickstart-refresh-timer))
    (when (timerp arch-elp--quickstart-refresh-timer)
      (cancel-timer arch-elp--quickstart-refresh-timer)
      (setq arch-elp--quickstart-refresh-timer nil))
    (arch-elp-refresh-package-quickstart t)))

;;;###autoload
(defun arch-elp-schedule-quickstart-refresh (&rest _)
  "Debounce regeneration of `package-quickstart-file' after package operations."
  (if noninteractive
      (arch-elp-refresh-package-quickstart t)
    (when (timerp arch-elp--quickstart-refresh-timer)
      (cancel-timer arch-elp--quickstart-refresh-timer))
    (setq arch-elp--quickstart-refresh-timer
          (run-with-idle-timer arch-elp-quickstart-refresh-delay
                               nil
                               (lambda ()
                                 (arch-elp-refresh-package-quickstart-async t))))))

(defun arch-elp--on-bootstrap-finished (results _action)
  "Schedule quickstart refresh when RESULTS include installed or upgraded items."
  (when (seq-some (lambda (result)
                    (memq (plist-get result :status) '(:installed :upgraded)))
                  results)
    (arch-elp-schedule-quickstart-refresh)))

(defcustom arch-elp-bootstrap-finished-functions
  (list #'arch-elp--on-bootstrap-finished)
  "Hook run when package bootstrap or installation completes.
Each function is called with two arguments: RES-LIST (the list of package
result plists) and ACTION (symbol, \\='upgrade or \\='install)."
  :type 'hook
  :group 'arch-elp-bootstrap)

(defvar arch-elp--active-cancel-handle nil
  "Cancellation handle function for active async package operation.")

(defvar arch-elp--active-plan nil
  "Currently active `hitl-plan' for ELPA bootstrap/upgrade operations.")

(defvar arch-elp--plan-sessions (make-hash-table :test #'equal)
  "Runtime session state for `arch-elp' `hitl-plan' executions keyed by plan ID.")

(defun arch-elp--require-elpaish ()
  "Ensure optional `elpaish' recipe and build functions are loaded."
  (unless (and (fboundp 'elpaish-resolve-recipe)
               (fboundp 'elpaish-build-package))
    (user-error "Local recipe builds require `elpaish'; load `elpaish' and `elpaish-recipes' first")))

(defun arch-elp--resolve-local-workers (&optional workers)
  "Return effective positive integer worker count for local sprite builds.
WORKERS overrides `arch-elp-local-workers'.  When neither is set, derives
the limit from `elpaish-parallel-jobs' capped by `sprite-max-count'."
  (let ((explicit (or workers arch-elp-local-workers)))
    (if (and (integerp explicit) (> explicit 0))
        explicit
      (let* ((jobs (if (and (boundp 'elpaish-parallel-jobs)
                            (integerp elpaish-parallel-jobs)
                            (> elpaish-parallel-jobs 0))
                       elpaish-parallel-jobs
                     1))
             (cap (if (and (boundp 'sprite-max-count)
                           (integerp sprite-max-count)
                           (> sprite-max-count 0))
                      sprite-max-count
                    jobs)))
        (max 1 (min jobs cap))))))

(defun arch-elp--resolve-recipe (pkg)
  "Resolve `elpaish-recipe' for PKG when `elpaish' is loaded."
  (when (fboundp 'elpaish-resolve-recipe)
    (elpaish-resolve-recipe pkg)))

(defun arch-elp--repo-clean-hash (recipe)
  "Return clean Git HEAD hash for RECIPE when `elpaish' is loaded."
  (when (fboundp 'elpaish-repo-clean-hash)
    (elpaish-repo-clean-hash recipe)))

(defun arch-elp--ensure-recipes-loaded ()
  "Load `elpaish-registry' recipes when `elpaish' is available and empty."
  (arch-elp--require-elpaish)
  (unless (and (boundp 'elpaish-registry)
               (hash-table-p elpaish-registry)
               (> (hash-table-count elpaish-registry) 0))
    (when (fboundp 'elpaish-load-packages)
      (elpaish-load-packages))))

(defun arch-elp--installed-version (pkg)
  "Return the installed version of PKG as a string, or \"not installed\"."
  (if-let* ((desc (and (boundp 'package-alist) (cadr (assq pkg package-alist)))))
      (package-version-join (package-desc-version desc))
    "not installed"))

(defun arch-elp--archive-version (pkg)
  "Return available archive version string for PKG, or nil if unknown."
  (when-let* ((entry (and (boundp 'package-archive-contents)
                          (listp package-archive-contents)
                          (assq pkg package-archive-contents)))
              (desc (cadr entry))
              (ver (and (package-desc-p desc) (package-desc-version desc))))
    (package-version-join ver)))

(defun arch-elp--package-install-dir (pkg version)
  "Return installed directory path for PKG and VERSION if it exists."
  (when (and (boundp 'package-user-dir)
             (stringp package-user-dir)
             (stringp version)
             (not (string= version "not installed")))
    (let ((dir (expand-file-name (format "%s-%s" pkg version) package-user-dir)))
      (when (file-directory-p dir) dir))))

(defun arch-elp--version-generation-time (version)
  "Extract generation timestamp string from snapshot VERSION if date-based.
VERSION may be a version string or version list.  Returns \"YYYY-MM-DD HH:MM\"
or nil."
  (let ((ver-str (cond
                  ((stringp version) version)
                  ((and (listp version) version)
                   (condition-case nil (package-version-join version) (error nil))))))
    (when (and ver-str
               (string-match
                "\\`\\([12][0-9]\\{3\\}\\)\\([01][0-9]\\)\\([0-3][0-9]\\)\\.\\([0-9]+\\)\\'"
                ver-str))
      (let* ((year (string-to-number (match-string 1 ver-str)))
             (month (string-to-number (match-string 2 ver-str)))
             (day (string-to-number (match-string 3 ver-str)))
             (time-str (match-string 4 ver-str))
             (time-num (string-to-number time-str))
             (len (length time-str))
             (hour (cond
                    ((memq len '(4 6)) (string-to-number (substring time-str 0 2)))
                    ((> time-num 2400) (/ time-num 10000))
                    (t (/ time-num 100))))
             (min (cond
                   ((memq len '(4 6)) (string-to-number (substring time-str 2 4)))
                   ((> time-num 2400) (% (/ time-num 100) 100))
                   (t (% time-num 100)))))
        (when (and (<= 1 month 12) (<= 1 day 31) (<= 0 hour 23) (<= 0 min 59))
          (format "%04d-%02d-%02d %02d:%02d" year month day hour min))))))

(defun arch-elp--package-previous-timestamps (pkg &optional version-str)
  "Return plist of previous version and timestamps for PKG.
Inspects `package-alist' and `package-user-dir' using VERSION-STR if given."
  (let* ((desc (and (boundp 'package-alist) (cadr (assq pkg package-alist))))
         (ver (or version-str
                  (and (package-desc-p desc)
                       (package-version-join (package-desc-version desc)))
                  (arch-elp--installed-version pkg)))
         (installed-p (and (stringp ver) (not (string= ver "not installed"))))
         (inst-dir (and installed-p
                        (or (and (package-desc-p desc)
                                 (stringp (package-desc-dir desc))
                                 (file-directory-p (package-desc-dir desc))
                                 (package-desc-dir desc))
                            (arch-elp--package-install-dir pkg ver))))
         (raw-ver (when (and inst-dir
                             (string-match (format "\\`%s-\\(.+\\)\\'"
                                                   (regexp-quote (symbol-name pkg)))
                                           (file-name-nondirectory
                                            (directory-file-name inst-dir))))
                    (match-string 1 (file-name-nondirectory
                                     (directory-file-name inst-dir)))))
         (pkg-file (and inst-dir
                        (or (let ((p1 (expand-file-name (format "%s-pkg.el" pkg) inst-dir)))
                              (when (file-exists-p p1) p1))
                            (let ((p2 (expand-file-name (format "%s.el" pkg) inst-dir)))
                              (when (file-exists-p p2) p2)))))
         (autoloads-file (and inst-dir
                              (let ((af (expand-file-name (format "%s-autoloads.el" pkg) inst-dir)))
                                (when (file-exists-p af) af))))
         (prev-gen (when installed-p
                     (or (arch-elp--version-generation-time (or raw-ver ver))
                         (when pkg-file
                           (format-time-string
                            "%Y-%m-%d %H:%M"
                            (file-attribute-modification-time
                             (file-attributes pkg-file)))))))
         (prev-local (when inst-dir
                       (let ((target (or autoloads-file inst-dir)))
                         (when (file-exists-p target)
                           (format-time-string
                            "%Y-%m-%d %H:%M"
                            (file-attribute-modification-time
                             (file-attributes target))))))))
    (list :prev-version (when installed-p ver)
          :prev-generated prev-gen
          :prev-local-update prev-local)))

(defun arch-elp--package-up-to-date-p (pkg &optional action stream)
  "Return non-nil when PKG is already up to date for ACTION and STREAM."
  (let ((act (or action 'upgrade)))
    (cond
     ((eq act 'install)
      (package-installed-p pkg))
     ((eq act 'reinstall)
      nil)
     ((eq act 'repo-install)
      (when (package-installed-p pkg)
        (when-let* ((recipe (arch-elp--resolve-recipe pkg))
                    (clean-hash (arch-elp--repo-clean-hash recipe)))
          (arch-elp--commit-matches-p pkg clean-hash stream))))
     (t
      (when (package-installed-p pkg)
        (let* ((inst-desc (and (boundp 'package-alist)
                               (cadr (assq pkg package-alist))))
               (arch-desc (and (boundp 'package-archive-contents)
                               (listp package-archive-contents)
                               (cadr (assq pkg package-archive-contents))))
               (inst-ver (and (package-desc-p inst-desc)
                              (package-desc-version inst-desc)))
               (arch-ver (and (package-desc-p arch-desc)
                              (package-desc-version arch-desc)))
               (arch-commit (arch-elp--archive-commit arch-desc))
               (cached-commit (plist-get (arch-elp--read-installed-commit pkg) :commit)))
          (cond
           ((and arch-commit cached-commit (equal arch-commit cached-commit))
            t)
           ((and inst-ver arch-ver)
            (not (version-list-< inst-ver arch-ver)))
           ((and inst-ver
                 (bound-and-true-p package-archive-contents)
                 (seq-some (lambda (e) (and (consp e) (package-desc-p (cadr e))))
                           package-archive-contents))
            t)
           (t nil))))))))

;;; Artifact Verification & Local Build Install

(defun arch-elp--verify-artifact (artifact recipe)
  "Verify that tar ARTIFACT contains the expected main file for RECIPE."
  (when (and artifact
             (stringp artifact)
             (string-suffix-p ".tar" artifact)
             (file-exists-p artifact)
             recipe
             (fboundp 'elpaish-recipe-name)
             (fboundp 'elpaish-recipe-files))
    (let* ((name (elpaish-recipe-name recipe))
           (rec-files (elpaish-recipe-files recipe))
           (pkg-only (and rec-files
                          (member (format "%s-pkg.el" name) rec-files)
                          (not (member (format "%s.el" name) rec-files))))
           (main-file (cond
                       (pkg-only (format "%s-pkg.el" name))
                       ((string-suffix-p ".el" name) name)
                       (t (concat name ".el")))))
      (with-temp-buffer
        (when (zerop (call-process "tar" nil t nil "-tf" artifact))
          (let ((entries (split-string (buffer-string) "\n" t)))
            (unless (seq-some (lambda (entry)
                                (or (string= entry main-file)
                                    (string-suffix-p (concat "/" main-file) entry)))
                              entries)
              (error "Refusing to install %s: main file %s missing from artifact %s"
                     name main-file (file-name-nondirectory artifact)))))))))

(defun arch-elp--install-built-artifact (pkg artifact recipe &optional prev-ver clean-hash stream notify)
  "Verify and install ARTIFACT for PKG and RECIPE, caching CLEAN-HASH.
PREV-VER is the prior version string if upgrading.  STREAM is recorded in
the commit marker.  When NOTIFY is non-nil, log installation and run
package-updated hooks.  Returns a result plist with `:desc'."
  (arch-elp--verify-artifact artifact recipe)
  (let* ((pkg-sym (if (symbolp pkg) pkg (intern (format "%s" pkg))))
         (pkg-name (symbol-name pkg-sym))
         (built-desc (package-install-file artifact))
         (desc (or (seq-find (lambda (candidate)
                               (equal (package-desc-version candidate)
                                      (package-desc-version built-desc)))
                             (cdr (assq (package-desc-name built-desc) package-alist)))
                   built-desc))
         (new-ver (and desc (package-version-join (package-desc-version desc))))
         (status (if prev-ver :upgraded :installed))
         (res (list :status status
                    :pkg pkg-sym
                    :from prev-ver
                    :to new-ver
                    :desc desc)))
    (arch-elp--write-installed-commit
     desc
     (when (equal clean-hash (arch-elp--repo-clean-hash recipe))
       clean-hash)
     stream)
    (arch-elp--reload-previously-loaded desc)
    (when notify
      (logx-info :cat 'arch.bootstrap
                 :msg (format "[arch-elp] Installed %s (%s)" pkg-name (or new-ver "")))
      (arch-elp--run-package-updated-hooks
       pkg-sym (if prev-ver 'upgraded 'installed) res))
    res))

(defun arch-elp--process-repository-package (pkg &optional stream)
  "Build and install single repository package PKG for STREAM.
Returns a result plist with `:status', `:pkg', `:from', `:to', `:desc',
or `:error' on failure."
  (arch-elp--ensure-recipes-loaded)
  (let* ((pkg-sym (if (symbolp pkg) pkg (intern (format "%s" pkg))))
         (pkg-name (symbol-name pkg-sym))
         (recipe (arch-elp--resolve-recipe pkg))
         (effective-stream (or stream 'snapshot))
         (prev-desc (and (boundp 'package-alist) (cadr (assq pkg-sym package-alist))))
         (prev-ver (and prev-desc (package-version-join (package-desc-version prev-desc)))))
    (if (null recipe)
        (progn
          (logx-warn :cat 'arch.bootstrap :echo t
                     :msg (format "Skipping %s: no recipe found in repository" pkg-name))
          (list :status :failed :pkg pkg-sym :error "No recipe found in repository"))
      (let* ((temp-dir (make-temp-file "arch-elp-repo-" t))
             (build-dir (expand-file-name "build" temp-dir))
             (clean-hash (arch-elp--repo-clean-hash recipe))
             (elpaish-sign-packages nil))
        (unwind-protect
            (condition-case err
                (let ((artifact (elpaish-build-package recipe effective-stream build-dir)))
                  (if (not (and artifact (file-exists-p artifact)))
                      (let ((err-msg (or (and (boundp 'elpaish--last-build-error)
                                              elpaish--last-build-error)
                                         "Build produced no artifact")))
                        (logx-error :cat 'arch.bootstrap :echo t
                                    :msg (format "Failed to build %s: %s" pkg-name err-msg))
                        (list :status :failed :pkg pkg-sym :error err-msg))
                    (arch-elp--install-built-artifact
                     pkg-sym artifact recipe prev-ver clean-hash effective-stream t)))
              (error
               (logx-error :cat 'arch.bootstrap :echo t
                           :msg (format "Failed %s: %s" pkg-name (error-message-string err)))
               (list :status :failed :pkg pkg-sym :error (error-message-string err))))
          (when (file-directory-p temp-dir)
            (delete-directory temp-dir t)))))))

;;; Core Single Package Processor

(defun arch-elp--process-package (pkg &optional action refresh)
  "Perform single package PKG operation for ACTION.
ACTION may be `upgrade' (default), `install', or `reinstall'.
When REFRESH is non-nil, refresh package archives first."
  (require 'package)
  (unless (bound-and-true-p package-archive-contents)
    (package-initialize))
  (when refresh
    (package-refresh-contents))
  (let* ((act (or action 'upgrade))
         (arch-commit (arch-elp--archive-commit
                       (and (boundp 'package-archive-contents)
                            (listp package-archive-contents)
                            (cadr (assq pkg package-archive-contents)))))
         (finalize-desc
          (lambda (desc &optional reload)
            (arch-elp--write-installed-commit desc arch-commit nil)
            (when reload
              (arch-elp--reload-previously-loaded desc))))
         (install-fresh
          (lambda ()
            (package-install pkg)
            (funcall finalize-desc (cadr (assq pkg package-alist)) t)
            (let ((res (list :status :installed :pkg pkg)))
              (arch-elp--run-package-updated-hooks pkg 'installed res)
              res))))
    (condition-case err
        (pcase act
          ('reinstall
           (unless (assq pkg package-archive-contents)
             (user-error "Package `%s' is not available in any configured archive" pkg))
           (let* ((prev-desc (cadr (assq pkg package-alist)))
                  (prev-ver (and prev-desc
                                 (package-version-join (package-desc-version prev-desc)))))
             (if (and prev-desc (fboundp 'package-reinstall))
                 (package-reinstall pkg)
               (package-install pkg))
             (let* ((new-desc (cadr (assq pkg package-alist)))
                    (new-ver (and new-desc
                                  (package-version-join (package-desc-version new-desc))))
                    (res (list :status :upgraded :pkg pkg :from prev-ver :to new-ver)))
               (funcall finalize-desc new-desc t)
               (arch-elp--run-package-updated-hooks pkg 'upgraded res)
               res)))
          ('install
           (if (package-installed-p pkg)
               (list :status :already-installed :pkg pkg)
             (funcall install-fresh)))
          (_
           (cond
            ((not (package-installed-p pkg))
             (funcall install-fresh))
            ((and arch-commit
                  (arch-elp--commit-matches-p pkg arch-commit))
             (list :status :up-to-date :pkg pkg))
            ((fboundp 'package-upgrade)
             (let* ((installed-desc (cadr (assq pkg package-alist)))
                    (inst-ver (and installed-desc (package-desc-version installed-desc))))
               (condition-case sub-err
                   (progn
                     (package-upgrade pkg)
                     (let* ((new-desc (cadr (assq pkg package-alist)))
                            (new-ver (and new-desc (package-desc-version new-desc)))
                            (from-str (and inst-ver (package-version-join inst-ver)))
                            (to-str (and new-ver (package-version-join new-ver)))
                            (res (list :status :upgraded :pkg pkg :from from-str :to to-str)))
                       (funcall finalize-desc new-desc nil)
                       (arch-elp--run-package-updated-hooks pkg 'upgraded res)
                       res))
                 (user-error
                  (let ((arch-desc (cadr (assq pkg package-archive-contents))))
                    (if (and arch-desc
                             (or (null inst-ver)
                                 (not (version-list-< inst-ver
                                                      (package-desc-version arch-desc)))))
                        (list :status :up-to-date :pkg pkg)
                      (list :status :failed :pkg pkg :error (error-message-string sub-err)))))
                 (error (signal (car sub-err) (cdr sub-err))))))
            (t
             (let* ((installed-desc (cadr (assq pkg package-alist)))
                    (archive-desc (cadr (assq pkg package-archive-contents)))
                    (inst-ver (and installed-desc (package-desc-version installed-desc)))
                    (arch-ver (and archive-desc (package-desc-version archive-desc))))
               (if (and inst-ver arch-ver (version-list-< inst-ver arch-ver))
                   (progn
                     (package-install pkg)
                     (funcall finalize-desc (cadr (assq pkg package-alist)) t)
                     (let ((res (list :status :upgraded
                                      :pkg pkg
                                      :from (package-version-join inst-ver)
                                      :to (package-version-join arch-ver))))
                       (arch-elp--run-package-updated-hooks pkg 'upgraded res)
                       res))
                 (list :status :up-to-date :pkg pkg)))))))
      (error
       (list :status :failed :pkg pkg :error (error-message-string err))))))

;;; Summary & Logging Helpers

(defun arch-elp--format-duration (seconds)
  "Format duration SECONDS as a concise human-readable string."
  (let ((secs (max 0.0 (or seconds 0.0))))
    (if (>= secs 60.0)
        (format "%dm %.1fs" (/ (truncate secs) 60) (mod secs 60.0))
      (format "%.2fs" secs))))

(defun arch-elp--log-item-result (idx total pkg res)
  "Emit concise progress message for RES of PKG at IDX of TOTAL."
  (pcase (plist-get res :status)
    (:installed
     (logx-info :cat 'arch.bootstrap
                :msg (format "[arch-elp] [%d/%d] Installed %s (activated)" idx total pkg)))
    (:upgraded
     (if (and (plist-get res :from) (plist-get res :to))
         (logx-info :cat 'arch.bootstrap
                    :msg (format "[arch-elp] [%d/%d] Upgraded %s from %s to %s (reloaded)"
                                 idx total pkg (plist-get res :from) (plist-get res :to)))
       (logx-info :cat 'arch.bootstrap
                  :msg (format "[arch-elp] [%d/%d] Upgraded %s (reloaded)" idx total pkg))))
    (:failed
     (logx-error :cat 'arch.bootstrap :echo t
                 :msg (format "[%d/%d] Failed %s: %s"
                              idx total pkg (plist-get res :error))))
    (_
     (when arch-elp-verbose
       (logx-debug :cat 'arch.bootstrap
                   :msg (format "[arch-elp] [%d/%d] %s is up to date" idx total pkg))))))

(defun arch-elp--report-summary (res-list action &optional stats)
  "Display summary message for RES-LIST, ACTION, and optional timing STATS."
  (let ((installed nil)
        (upgraded nil)
        (up-to-date 0)
        (failed nil)
        (op-label (pcase action
                    ('install "Installation")
                    ('repo-install "Repository installation")
                    ('reinstall "Reinstallation")
                    (_ "Bootstrap")))
        (timing-suffix
         (if (and stats (plist-get stats :wall-time))
             (format " [wall: %s, actual: %s, wait: %s]%s"
                     (arch-elp--format-duration (plist-get stats :wall-time))
                     (arch-elp--format-duration (plist-get stats :actual-time))
                     (arch-elp--format-duration (plist-get stats :wait-time))
                     (if (and (plist-member stats :main-time)
                              (plist-member stats :sprite-time))
                         (format " [active: %s, main: %s, sprites: %s]"
                                 (arch-elp--format-duration (plist-get stats :active-wall-time))
                                 (arch-elp--format-duration (plist-get stats :main-time))
                                 (arch-elp--format-duration (plist-get stats :sprite-time)))
                       ""))
           "")))
    (dolist (res res-list)
      (let ((p (plist-get res :pkg)))
        (pcase (plist-get res :status)
          (:installed (push p installed))
          (:upgraded (push p upgraded))
          ((or :up-to-date :already-installed) (cl-incf up-to-date))
          (:failed (push (cons p (plist-get res :error)) failed)))))
    (let ((parts nil))
      (when upgraded
        (push (format "%d upgraded (%s)"
                      (length upgraded)
                      (mapconcat (lambda (x) (format "%s" x)) (nreverse upgraded) ", "))
              parts))
      (when installed
        (push (format "%d installed (%s)"
                      (length installed)
                      (mapconcat (lambda (x) (format "%s" x)) (nreverse installed) ", "))
              parts))
      (when (> up-to-date 0)
        (push (format "%d up to date" up-to-date) parts))
      (when failed
        (push (format "%d failed (%s)"
                      (length failed)
                      (mapconcat (lambda (f) (format "%s" (car f))) (nreverse failed) ", "))
              parts))
      (cond
       ((and (null upgraded) (null installed) (null failed))
        (logx-info :cat 'arch.bootstrap :echo t
                   :msg (format "[arch-elp] %s complete: all %d package(s) up to date.%s"
                                op-label up-to-date timing-suffix)))
       (failed
        (logx-warn :cat 'arch.bootstrap :echo t
                   :msg (format "%s complete: %s.%s"
                                op-label
                                (string-join (nreverse parts) ", ")
                                timing-suffix)))
       (t
        (logx-info :cat 'arch.bootstrap :echo t
                   :msg (format "[arch-elp] %s complete: %s.%s"
                                op-label (string-join (nreverse parts) ", ") timing-suffix)))))))

;;; Cooperative Sync & Background Batch Runners

(defvar arch-elp--refresh-archives-process nil
  "Batch subprocess refreshing ELPA archive contents, or nil.")

(defvar arch-elp--refresh-archives-callbacks nil
  "Callbacks waiting for `arch-elp--refresh-archives-process'.
Each is called with (ERR).")

(defun arch-elp--refresh-archives-command ()
  "Return the command line for a batch Emacs refreshing package archives."
  (list (expand-file-name invocation-name invocation-directory)
        "--batch" "-Q"
        "--eval"
        (format "%S"
                `(progn
                   (setq package-user-dir ,package-user-dir)
                   (setq package-archives ',package-archives)
                   (setq package-archive-priorities
                         ',(bound-and-true-p package-archive-priorities))
                   (require 'package)
                   (package-initialize t)
                   (package-refresh-contents)))))

(defun arch-elp--refresh-archives-sentinel (process _event)
  "Finish an asynchronous archive refresh when PROCESS exits."
  (when (and (eq process arch-elp--refresh-archives-process)
             (not (process-live-p process)))
    (setq arch-elp--refresh-archives-process nil)
    (let ((callbacks (prog1 arch-elp--refresh-archives-callbacks
                       (setq arch-elp--refresh-archives-callbacks nil)))
          (err (unless (zerop (process-exit-status process))
                 (format "package archive refresh failed (see %s)"
                         (buffer-name (process-buffer process))))))
      (unless err
        (condition-case read-err
            (progn
              (require 'package)
              (package-read-all-archive-contents))
          (error (setq err (error-message-string read-err)))))
      (arch-elp--notify-refresh-callbacks callbacks err))))

(defun arch-elp-refresh-archives-async (callback)
  "Refresh ELPA archive contents in a batch subprocess and call CALLBACK.
CALLBACK is invoked with (ERR), where ERR is nil on success or an error
message string on failure.  Reuses an in-flight refresh process."
  (when callback
    (push callback arch-elp--refresh-archives-callbacks))
  (or arch-elp--refresh-archives-process
      (condition-case err
          (setq arch-elp--refresh-archives-process
                (make-process :name "arch-elp-refresh-archives"
                              :buffer (get-buffer-create " *arch-elp-refresh-archives*")
                              :command (arch-elp--refresh-archives-command)
                              :connection-type 'pipe
                              :noquery t
                              :sentinel #'arch-elp--refresh-archives-sentinel))
        (error
         (arch-elp--notify-refresh-callbacks
          (prog1 arch-elp--refresh-archives-callbacks
            (setq arch-elp--refresh-archives-callbacks nil))
          (error-message-string err))
         nil))))

(defun arch-elp--ensure-archives-initialized (refresh &optional action)
  "Initialize `package.el' and refresh archives for ACTION when REFRESH or empty."
  (unless (bound-and-true-p package-archive-contents)
    (package-initialize))
  (when (or refresh (eq action 'upgrade) (null package-archive-contents))
    (logx-debug :cat 'arch.bootstrap
                :msg "[arch-elp] Refreshing package archive contents...")
    (package-refresh-contents)))

(cl-defun arch-elp--do-packages (pkgs &key (action 'upgrade) refresh)
  "Perform package operation ACTION for PKGS synchronously.
If REFRESH is non-nil, call `package-refresh-contents' first."
  (let ((target-pkgs (if (eq action 'install)
                         (seq-remove #'package-installed-p pkgs)
                       pkgs)))
    (unless (and (eq action 'install) (null target-pkgs))
      (arch-elp--ensure-archives-initialized refresh action)
      (let ((results nil)
            (total (length target-pkgs))
            (idx 0))
        (dolist (pkg target-pkgs)
          (cl-incf idx)
          (let ((res (arch-elp--process-package pkg action nil)))
            (push res results)
            (arch-elp--log-item-result idx total pkg res)))
        (let ((final-res (nreverse results)))
          (arch-elp--report-summary final-res action)
          (run-hook-with-args 'arch-elp-bootstrap-finished-functions final-res action)
          final-res)))))

(defun arch-elp--remote-eval-form (pkg action parent-user-dir parent-archives refresh)
  "Generate Lisp form for remote sprite execution of PKG with ACTION.
PARENT-USER-DIR and PARENT-ARCHIVES configure the worker environment.
If REFRESH is non-nil, refreshes package contents remotely."
  `(progn
     (eval-when-compile (require 'package))
     (let ((package-user-dir ,parent-user-dir)
           (package-archives ',parent-archives))
       (require 'arch-elp-bootstrap)
       (arch-elp--process-package ',pkg ',action ,refresh))))

(defun arch-elp--on-async-complete (res-list action callback)
  "Activate updated packages from RES-LIST for ACTION and invoke CALLBACK."
  (condition-case nil
      (if (fboundp 'package-read-all-archive-contents)
          (package-read-all-archive-contents)
        (package-initialize))
    (error nil))
  (dolist (res res-list)
    (when (memq (plist-get res :status) '(:installed :upgraded))
      (when-let* ((pkg (plist-get res :pkg)))
        (condition-case nil
            (progn
              (package-activate pkg)
              (arch-elp--reload-previously-loaded (cadr (assq pkg package-alist))))
          (error nil))
        (arch-elp--run-package-updated-hooks
         pkg
         (if (eq (plist-get res :status) :installed) 'installed 'upgraded)
         res))))
  (arch-elp--report-summary res-list action)
  (run-hook-with-args 'arch-elp-bootstrap-finished-functions res-list action)
  (when callback (funcall callback res-list)))

(cl-defun arch-elp--do-packages-async (pkgs &key (action 'upgrade) refresh concurrency delay pool-size callback)
  "Perform package operation ACTION for PKGS asynchronously in the background.
Uses cooperative `run-at-time' stepping (without displaying progress UI),
or `sprite-pool-mapcar' when POOL-SIZE is set and loaded.  Calls CALLBACK
when complete and returns a cancellation handle function."
  (ignore concurrency)
  (let ((target-pkgs (if (eq action 'install)
                         (seq-remove #'package-installed-p pkgs)
                       pkgs)))
    (cond
     ((and (eq action 'install) (null target-pkgs))
      (when callback (funcall callback nil))
      (lambda (&optional _) nil))
     ((and pool-size
           (featurep 'sprite-fleet)
           (fboundp 'sprite-pool-mapcar)
           (fboundp 'sprite-future-then))
      (let* ((parent-user-dir package-user-dir)
             (parent-archives package-archives)
             (future (sprite-pool-mapcar
                      (lambda (pkg)
                        (arch-elp--remote-eval-form
                         pkg action parent-user-dir parent-archives refresh))
                      target-pkgs
                      :pool-size pool-size
                      :async t)))
        (logx-info :cat 'arch.bootstrap :echo t
                   :msg (format "[arch-elp] %s %d package(s) asynchronously via sprite pool..."
                                (if (eq action 'install) "Installing" "Bootstrapping")
                                (length target-pkgs)))
        (sprite-future-then
         future
         (lambda (res-list)
           (arch-elp--on-async-complete res-list action callback)))
        (lambda (&optional _)
          (when (and (fboundp 'sprite-future-cancel)
                     (fboundp 'sprite-future-p)
                     (sprite-future-p future))
            (sprite-future-cancel future :user-cancel)))))
     (t
      (unless (bound-and-true-p package-archive-contents)
        (package-initialize))
      (let* ((queue (copy-sequence target-pkgs))
             (total (length queue))
             (idx 0)
             (results nil)
             (step-delay (or delay arch-elp-yield-delay 0.1))
             (timer nil)
             (cancelled nil)
             (step-fn nil)
             (cancel-fn
              (lambda (&optional _)
                (setq cancelled t)
                (when (timerp timer)
                  (cancel-timer timer)
                  (setq timer nil))
                (setq arch-elp--active-cancel-handle nil)))
             (start-stepping
              (lambda ()
                (logx-info :cat 'arch.bootstrap :echo t
                           :msg (format "[arch-elp] %s %d package(s) asynchronously..."
                                        (if (eq action 'install) "Installing" "Bootstrapping")
                                        total))
                (setq arch-elp--active-cancel-handle cancel-fn)
                (setq timer (run-at-time 0 nil step-fn)))))
        (setq step-fn
              (lambda ()
                (setq timer nil)
                (unless cancelled
                  (if queue
                      (let* ((pkg (pop queue))
                             (res (arch-elp--process-package pkg action nil)))
                        (cl-incf idx)
                        (push res results)
                        (arch-elp--log-item-result idx total pkg res)
                        (setq timer (run-at-time step-delay nil step-fn)))
                    (setq arch-elp--active-cancel-handle nil)
                    (let ((final-res (nreverse results)))
                      (arch-elp--report-summary final-res action)
                      (run-hook-with-args 'arch-elp-bootstrap-finished-functions
                                          final-res action)
                      (when callback (funcall callback final-res)))))))
        (if (or refresh (null package-archive-contents))
            (progn
              (logx-debug :cat 'arch.bootstrap
                          :msg "[arch-elp] Refreshing package archive contents asynchronously...")
              (setq arch-elp--active-cancel-handle cancel-fn)
              (arch-elp-refresh-archives-async
               (lambda (err)
                 (unless cancelled
                   (if err
                       (progn
                         (setq arch-elp--active-cancel-handle nil)
                         (logx-error :cat 'arch.bootstrap :echo t
                                     :msg (format "[arch-elp] Archive refresh failed: %s" err))
                         (when callback
                           (funcall callback (list (list :status :failed :error err)))))
                     (funcall start-stepping))))))
          (funcall start-stepping))
        cancel-fn)))))

;;;###autoload
(defun arch-elp-cancel ()
  "Cancel any in-flight asynchronous ELPA package operation."
  (interactive)
  (let ((handle arch-elp--active-cancel-handle))
    (setq arch-elp--active-cancel-handle nil)
    (when (functionp handle)
      (ignore-errors (funcall handle :cancel)))))

;;; Interactive Progress Mode & Helpers

(defun arch-elp--insert-version-link (pkg ver)
  "Insert VER as a Dired button for PKG if installed directory exists."
  (if (and ver (stringp ver) (not (string= ver "not installed")))
      (if-let* ((dir (arch-elp--package-install-dir pkg ver)))
          (insert-button ver
                         'action (lambda (_) (dired dir))
                         'help-echo (format "Open %s in Dired" dir)
                         'follow-link t)
        (insert ver))
    (insert (or ver ""))))

(defun arch-elp--package-source (pkg)
  "Return repository source archive string for PKG if known."
  (or (when-let* ((desc (and (boundp 'package-alist) (cadr (assq pkg package-alist))))
                  ((package-desc-p desc)))
        (package-desc-archive desc))
      (when-let* ((entry (and (boundp 'package-archive-contents)
                              (assq pkg package-archive-contents)))
                  (desc (cadr entry))
                  ((package-desc-p desc)))
        (package-desc-archive desc))
      (when (and (boundp 'elpaish-registry)
                 (hash-table-p elpaish-registry)
                 (or (map-elt elpaish-registry (symbol-name pkg))
                     (map-elt elpaish-registry pkg)))
        "elpaish")))

(defun arch-elp--display-progress-buffer (buffer)
  "Display or bury progress BUFFER according to `arch-bury-progress-buffers'."
  (if (bound-and-true-p arch-bury-progress-buffers)
      (bury-buffer buffer)
    (display-buffer buffer)))

(defun arch-elp--rejection-message (reject-val)
  "Return a concise string describing sprite rejection REJECT-VAL."
  (cond
   ((stringp reject-val) reject-val)
   ((and (consp reject-val) (symbolp (car reject-val))
         (get (car reject-val) 'error-conditions))
    (error-message-string reject-val))
   ((consp reject-val) (format "%s" (cdr reject-val)))
   (t (format "%S" reject-val))))

;;; `hitl-plan' Domain & Drivers for ELPA Lifecycle

(defun arch-elp--archive-mtime (name)
  "Return formatted modification time of archive NAME's local contents, or nil."
  (when (and name (boundp 'package-user-dir) (stringp package-user-dir))
    (let ((content-file (expand-file-name
                         (format "archives/%s/archive-contents" name)
                         package-user-dir)))
      (when (file-exists-p content-file)
        (format-time-string "%Y-%m-%d %H:%M"
                            (file-attribute-modification-time
                             (file-attributes content-file)))))))

(defun arch-elp--plan-format-target (target)
  "Return (SOURCE . LABEL) columns for an `arch-elp' `hitl-plan' TARGET."
  (pcase (plist-get target :kind)
    ('refresh
     (if-let* ((name (plist-get target :archive)))
         (let* ((from (plist-get target :from-mtime))
                (to (plist-get target :to-mtime))
                (ver-str (cond
                          ((and from to (not (equal from to)))
                           (format "%s -> %s" from to))
                          (to (format "%s" to))
                          (from (format "%s" from))
                          (t (plist-get target :url)))))
           (cons "archive"
                 (if ver-str (format "%s (%s)" name ver-str) (format "%s" name))))
       (cons "archive" "Refresh package archive contents")))
    ('quickstart (cons "quickstart" "Refresh package quickstart and clean stale packages"))
    (_
     (let* ((pkg (plist-get target :pkg))
            (src (or (arch-elp--package-source pkg) "elpa"))
            (from (plist-get target :from))
            (to (plist-get target :to))
            (ver-str (cond
                      ((and from to (not (equal from to)))
                       (format "%s -> %s" from to))
                      (to (format "%s" to))
                      (from (format "%s" from))
                      (t nil))))
       (cons src (if ver-str (format "%s (%s)" pkg ver-str) (format "%s" pkg)))))))

(defun arch-elp--plan-visit-target (target &optional other-window)
  "Open installed directory, local ELPAish repo, or info for TARGET."
  (pcase (plist-get target :kind)
    ((or 'refresh 'quickstart) nil)
    (_
     (let* ((pkg (plist-get target :pkg))
            (desc (and (boundp 'package-alist) (cadr (assq pkg package-alist))))
            (inst-dir (and desc (package-desc-dir desc)))
            (recipe (arch-elp--resolve-recipe pkg))
            (repo-dir (and recipe (fboundp 'elpaish--local-repo-path)
                           (elpaish--local-repo-path recipe)))
            (dir (or (and inst-dir (file-directory-p inst-dir) inst-dir)
                     (and repo-dir (file-directory-p repo-dir) repo-dir))))
       (cond
        (dir
         (if other-window (dired-other-window dir) (dired dir))
         t)
        ((fboundp 'arch-elp-show-info)
         (arch-elp-show-info pkg)
         t))))))

(defun arch-elp--plan-format-summary (plan)
  "Return extra summary lines for `arch-elp' PLAN."
  (let* ((session (map-elt arch-elp--plan-sessions (hitl-plan-id plan)))
         (sprite-times (and session (plist-get session :sprite-times))))
    (when (and (hash-table-p sprite-times) (> (hash-table-count sprite-times) 0))
      (let ((parts (seq-map (lambda (k)
                              (format "%s: %s" k
                                      (arch-elp--format-duration (map-elt sprite-times k))))
                            (sort (map-keys sprite-times) #'string<))))
        (list (cons "Sprites" parts))))))

(defun arch-elp--plan-session (plan)
  "Return or initialize the runtime session plist for `arch-elp' PLAN."
  (or (map-elt arch-elp--plan-sessions (hitl-plan-id plan))
      (let ((session (list :plan plan
                           :action 'upgrade
                           :stream 'snapshot
                           :results nil
                           :active-builds (make-hash-table :test #'equal)
                           :active-downloads (make-hash-table :test #'equal)
                           :sprite-times (make-hash-table :test #'equal)
                           :leased-targets nil
                           :idle-targets nil
                           :targets-requested 0
                           :targets-initialized nil)))
        (setf (map-elt arch-elp--plan-sessions (hitl-plan-id plan)) session)
        session)))

(defun arch-elp--plan-record-result (session res)
  "Append RES to SESSION's results list."
  (when res
    (let ((results (plist-get session :results)))
      (setf (plist-get session :results) (cons res results))
      (setf (map-elt arch-elp--plan-sessions
                     (hitl-plan-id (plist-get session :plan)))
            session))))

(defun arch-elp--plan-ensure-targets (plan session remaining-count)
  "Acquire sprite build targets for repo-install in PLAN and SESSION."
  (let* ((stats (hitl-plan-async-stats plan))
         (cur-workers (or (plist-get stats :concurrency)
                          (plist-get session :workers)
                          1))
         (cur-confirm (plist-get stats :confirm))
         (active-builds (plist-get session :active-builds))
         (leased (plist-get session :leased-targets))
         (req-count (or (plist-get session :targets-requested) 0)))
    (when (and (not cur-confirm)
               (> cur-workers 1)
               (fboundp 'elpaish-async-acquire-sprite-targets))
      (let ((needed (min cur-workers (+ remaining-count (hash-table-count active-builds)))))
        (when (and (> needed 1) (> needed req-count))
          (setf (plist-get session :targets-requested) needed
                (plist-get session :targets-initialized) t)
          (let ((acquired (condition-case nil
                              (elpaish-async-acquire-sprite-targets needed)
                            (error nil)))
                (idle (plist-get session :idle-targets)))
            (dolist (tgt acquired)
              (unless (member tgt leased)
                (setq leased (append leased (list tgt)))
                (unless (seq-some (lambda (info) (equal tgt (plist-get info :target)))
                                  (map-values active-builds))
                  (setq idle (append idle (list tgt))))))
            (setf (plist-get session :leased-targets) leased
                  (plist-get session :idle-targets) idle)))))))

(defvar arch-elp--download-callbacks (make-hash-table :test #'equal)
  "Map of active `(ARCHIVE . FILE)' download entries to completion callbacks.")

(defun arch-elp--on-download-progress (entry)
  "Invoke and remove the registered completion callback for downloaded ENTRY."
  (when-let* ((cb (map-elt arch-elp--download-callbacks entry)))
    (map-delete arch-elp--download-callbacks entry)
    (when (zerop (hash-table-count arch-elp--download-callbacks))
      (advice-remove 'package--update-downloads-in-progress
                     #'arch-elp--on-download-progress))
    (funcall cb)))

(defun arch-elp--ensure-keyring ()
  "Ensure `package-user-dir' exists and import default ELPA keyring."
  (unless (file-exists-p package-user-dir)
    (make-directory package-user-dir t))
  (let ((default-keyring (expand-file-name "package-keyring.gpg" data-directory)))
    (when (and (package-check-signature) (file-exists-p default-keyring))
      (ignore-errors (package-import-keyring default-keyring)))))

(defun arch-elp--plan-refresh-package-targets (plan)
  "Update `:to' on pending package steps in PLAN from `package-archive-contents'."
  (dolist (step (hitl-plan-steps plan))
    (when (eq (hitl-plan-step-status step) 'pending)
      (let* ((target (hitl-plan-step-target step))
             (pkg (plist-get target :pkg)))
        (when pkg
          (when-let* ((ver (arch-elp--archive-version pkg)))
            (setf (hitl-plan-step-target step)
                  (plist-put (copy-sequence target) :to ver))))))))

(defun arch-elp--plan-finish-archive-step (plan step name)
  "Record updated mtime for archive NAME on STEP and refresh targets in PLAN."
  (let ((new-mtime (arch-elp--archive-mtime name)))
    (when new-mtime
      (setf (hitl-plan-step-target step)
            (plist-put (copy-sequence (hitl-plan-step-target step))
                       :to-mtime new-mtime)))
    (arch-elp--plan-refresh-package-targets plan)
    new-mtime))

(defun arch-elp--plan-op-refresh ()
  "Execute `refresh-archives' operation for current `hitl-plan' step."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (step-id (hitl-plan-step-id step))
         (target hitl-plan-current-target)
         (session (arch-elp--plan-session plan))
         (refresh (plist-get target :refresh))
         (action (or (plist-get session :action) 'upgrade))
         (sync (plist-get session :sync))
         (name (plist-get target :archive))
         (url (plist-get target :url))
         (package-archives (or (plist-get session :captured-archives) package-archives))
         (package-archive-priorities (or (plist-get session :captured-priorities)
                                         (and (boundp 'package-archive-priorities)
                                              package-archive-priorities))))
    (unless (or (eq action 'repo-install)
                (bound-and-true-p package-archive-contents))
      (package-initialize))
    (if (not refresh)
        (hitl-plan-skip "skipped")
      (arch-elp--ensure-keyring)
      (let ((archive (or (and name (assoc name package-archives))
                         (and name url (cons name url)))))
        (cond
         ((null archive)
          (let ((inhibit-quit t) (quit-flag nil))
            (package-refresh-contents))
          (arch-elp--plan-refresh-package-targets plan)
          t)
         (sync
          (let ((inhibit-quit t) (quit-flag nil))
            (package--download-one-archive archive "archive-contents" nil)
            (package-read-all-archive-contents)
            (package--build-compatibility-table))
          (arch-elp--plan-finish-archive-step plan step name)
          t)
         (t
          (let* ((target-entry (cons archive "archive-contents"))
                 (active-downloads (or (plist-get session :active-downloads)
                                       (let ((tbl (make-hash-table :test #'equal)))
                                         (setf (plist-get session :active-downloads) tbl)
                                         tbl)))
                 (in-dispatch t)
                 (completed-sync nil)
                 (cleanup (lambda ()
                            (map-delete active-downloads step-id)
                            (map-delete arch-elp--download-callbacks target-entry)
                            (when (zerop (hash-table-count arch-elp--download-callbacks))
                              (advice-remove 'package--update-downloads-in-progress
                                             #'arch-elp--on-download-progress)))))
            (setf (map-elt active-downloads step-id) target-entry)
            (setf (map-elt arch-elp--download-callbacks target-entry)
                  (lambda ()
                    (map-delete active-downloads step-id)
                    (if in-dispatch
                        (setq completed-sync t)
                      (when (and (eq (hitl-plan-step-status step) 'active)
                                 (hitl-plan--active-p plan))
                        (let ((package-archives
                               (or (plist-get session :captured-archives)
                                   package-archives))
                              (package-archive-priorities
                               (or (plist-get session :captured-priorities)
                                   package-archive-priorities)))
                          (when package--downloads-in-progress
                            (ignore-errors
                              (package-read-all-archive-contents)
                              (package--build-compatibility-table)))
                          (let ((new-mtime (arch-elp--plan-finish-archive-step plan step name)))
                            (hitl-plan-complete-step
                             plan step-id 'done
                             (or new-mtime "updated"))))))))
            (advice-add 'package--update-downloads-in-progress
                        :after #'arch-elp--on-download-progress)
            (condition-case err
                (package--download-one-archive archive "archive-contents" t)
              (error
               (setq in-dispatch nil)
               (funcall cleanup)
               (signal (car err) (cdr err))))
            (setq in-dispatch nil)
            (if (and (not completed-sync)
                     (boundp 'package--downloads-in-progress)
                     (member target-entry package--downloads-in-progress))
                (hitl-plan-async (format "downloading %s" name))
              (funcall cleanup)
              (arch-elp--plan-finish-archive-step plan step name)
              t))))))))

(defun arch-elp--plan-op-package (action)
  "Execute package ACTION for the current step.
ACTION is `install', `upgrade', `reinstall', or `remove'."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (target hitl-plan-current-target)
         (session (arch-elp--plan-session plan))
         (pkg (plist-get target :pkg))
         (force (or (plist-get target :force) (plist-get session :force)))
         (eff-act (if (and force (eq action 'upgrade)) 'reinstall action))
         (package-archives (or (plist-get session :captured-archives) package-archives))
         (package-archive-priorities (or (plist-get session :captured-priorities)
                                         (and (boundp 'package-archive-priorities)
                                              package-archive-priorities))))
    (when (and (not (eq eff-act 'remove))
               (not (bound-and-true-p package-archive-contents)))
      (package-initialize))
    (if (eq eff-act 'remove)
        (let ((desc (and (boundp 'package-alist) (cadr (assq pkg package-alist)))))
          (if (null desc)
              (hitl-plan-skip "not installed")
            (package-delete desc)
            (when (require 'arch-elp-setup nil t)
              (arch-elp-setup-handle-package-event pkg 'removed))
            (let ((res (list :status :removed :pkg pkg)))
              (arch-elp--plan-record-result session res)
              t)))
      (let* ((ver (arch-elp--installed-version pkg))
             (ts (arch-elp--package-previous-timestamps pkg ver))
             (raw-res (arch-elp--process-package pkg eff-act nil))
             (res (append raw-res ts))
             (status (plist-get res :status))
             (utd (memq status '(:up-to-date :already-installed))))
        (arch-elp--plan-record-result session res)
        (when-let* ((to-ver (or (plist-get res :to) (arch-elp--installed-version pkg))))
          (setf (hitl-plan-step-target step)
                (plist-put (copy-sequence target) :to to-ver)))
        (cond
         ((eq status :failed)
          (error "%s" (or (plist-get res :error) "Package operation failed")))
         (utd
          (hitl-plan-skip "current"))
         (t t))))))

(defun arch-elp--plan-op-repo-install ()
  "Execute `repo-install' for current `hitl-plan' step (sprite-async or sync)."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (step-id (hitl-plan-step-id step))
         (target hitl-plan-current-target)
         (session (arch-elp--plan-session plan))
         (pkg (plist-get target :pkg))
         (stream (or (plist-get session :stream) 'snapshot))
         (force (or (plist-get target :force) (plist-get session :force)))
         (sync (plist-get session :sync))
         (sprite-async-p (and (not sync)
                              (fboundp 'elpaish-async-build-package-in-sprite))))
    (if (and (not force) (arch-elp--package-up-to-date-p pkg 'repo-install stream))
        (progn
          (arch-elp--plan-record-result session (list :status :up-to-date :pkg pkg))
          (hitl-plan-skip "current"))
      (if (not sprite-async-p)
          (let* ((res (arch-elp--process-repository-package pkg stream))
                 (status (plist-get res :status)))
            (arch-elp--plan-record-result session res)
            (when-let* ((to-ver (or (plist-get res :to) (arch-elp--installed-version pkg))))
              (setf (hitl-plan-step-target step)
                    (plist-put (copy-sequence target) :to to-ver)))
            (if (eq status :failed)
                (error "%s" (or (plist-get res :error) "Repository build failed"))
              t))
        (require 'sprite-future)
        (let ((rem (seq-count (lambda (s) (eq (hitl-plan-step-status s) 'pending))
                              (hitl-plan-steps plan))))
          (arch-elp--plan-ensure-targets plan session rem))
        (arch-elp--ensure-recipes-loaded)
        (let* ((recipe (arch-elp--resolve-recipe pkg))
               (active-builds (plist-get session :active-builds))
               (leased (plist-get session :leased-targets))
               (idle (plist-get session :idle-targets))
               (sprite-target (when leased (prog1 (car idle)
                                             (setf (plist-get session :idle-targets) (cdr idle)))))
               (release-target
                (lambda ()
                  (when (and sprite-target
                             (member sprite-target (plist-get session :leased-targets))
                             (not (member sprite-target (plist-get session :idle-targets))))
                    (setf (plist-get session :idle-targets)
                          (cons sprite-target (plist-get session :idle-targets))))))
               (sprite-times (plist-get session :sprite-times)))
          (if (null recipe)
              (progn
                (funcall release-target)
                (let ((res (list :status :failed :pkg pkg :error "No recipe found in repository")))
                  (arch-elp--plan-record-result session res)
                  (error "No recipe found in repository")))
            (let* ((clean-hash (arch-elp--repo-clean-hash recipe))
                   (staging-dir (make-temp-file "elpaish-sprite-build-" t))
                   (cleanup-staging (lambda ()
                                      (when (and staging-dir (file-directory-p staging-dir))
                                        (ignore-errors (delete-directory staging-dir t)))))
                   (dispatch-t0 (float-time))
                   (fut (condition-case dispatch-err
                            (apply #'elpaish-async-build-package-in-sprite
                                   (or recipe pkg)
                                   :stream stream
                                   :staging-dir staging-dir
                                   (when sprite-target (list :sprite sprite-target)))
                          (error
                           (list :status :failed :pkg pkg
                                 :stage :dispatch
                                 :error (error-message-string dispatch-err))))))
              (if (and (fboundp 'sprite-future-p) (sprite-future-p fut)
                       (fboundp 'sprite-future-then))
                  (let ((complete-build
                         (lambda (sprite-hint handler)
                           (when-let* ((info (map-elt active-builds step-id)))
                             (let* ((cb-t0 (float-time))
                                    (dur (max 0.0 (- cb-t0 (or (plist-get info :start-time) cb-t0))))
                                    (skey (or sprite-target sprite-hint "sprite")))
                               (map-delete active-builds step-id)
                               (setf (map-elt sprite-times skey)
                                     (+ (or (map-elt sprite-times skey) 0.0) dur))
                               (funcall release-target)
                               (let* ((res (unwind-protect (funcall handler)
                                             (funcall cleanup-staging)))
                                      (st (plist-get res :status))
                                      (utd (memq st '(:up-to-date :already-installed)))
                                      (step-status (cond ((eq st :failed) 'failed)
                                                         (utd 'skipped)
                                                         (t 'done)))
                                      (msg (cond ((eq st :failed) (plist-get res :error))
                                                 (utd "current")
                                                 (t (format "sprite: %s" skey)))))
                                 (arch-elp--plan-record-result session res)
                                 (when-let* ((to-ver (or (plist-get res :to)
                                                         (arch-elp--installed-version pkg))))
                                   (setf (hitl-plan-step-target step)
                                         (plist-put (copy-sequence target) :to to-ver)))
                                 (hitl-plan-complete-step
                                  plan step-id step-status msg
                                  (list :sprite skey :sprite-time dur))))))))
                    (setf (map-elt active-builds step-id)
                          (list :future fut :target sprite-target :staging-dir staging-dir
                                :start-time dispatch-t0))
                    (sprite-future-then
                     fut
                     (lambda (build-res)
                       (funcall complete-build
                                (plist-get build-res :sprite)
                                (lambda ()
                                  (condition-case install-err
                                      (if (eq (plist-get build-res :status) :ok)
                                          (let* ((artifact (plist-get build-res :artifact))
                                                 (prev-desc (and (boundp 'package-alist)
                                                                 (cadr (assq pkg package-alist))))
                                                 (prev-ver (and prev-desc
                                                                (package-version-join
                                                                 (package-desc-version prev-desc)))))
                                            (arch-elp--install-built-artifact
                                             pkg artifact recipe prev-ver clean-hash
                                             (or stream 'snapshot) t))
                                        (let ((stage (plist-get build-res :stage))
                                              (err-msg (or (plist-get build-res :error)
                                                           "Build failed in sprite worker")))
                                          (list :status :failed :pkg pkg :stage stage
                                                :error (if stage
                                                           (format "[%s] %s"
                                                                   (string-remove-prefix ":" (symbol-name stage))
                                                                   err-msg)
                                                         err-msg))))
                                    (error
                                     (list :status :failed :pkg pkg
                                           :error (error-message-string install-err)))))))
                     (lambda (reject-val)
                       (funcall complete-build
                                nil
                                (lambda ()
                                  (list :status :failed :pkg pkg
                                        :error (arch-elp--rejection-message reject-val))))))
                    (hitl-plan-async (format "building in %s" (or sprite-target "sprite"))))
                (funcall cleanup-staging)
                (funcall release-target)
                (arch-elp--plan-record-result session fut)
                (if (eq (plist-get fut :status) :failed)
                    (error "%s" (or (plist-get fut :error) "Build failed"))
                  t)))))))))

(defun arch-elp--plan-op-quickstart ()
  "Execute `:order-last' quickstart refresh and stale cleanup for current plan."
  (let* ((plan hitl-plan-current-plan)
         (session (arch-elp--plan-session plan))
         (results (nreverse (copy-sequence (plist-get session :results))))
         (action (or (plist-get session :action) 'upgrade))
         (changed (seq-some (lambda (res)
                              (memq (plist-get res :status)
                                    '(:installed :upgraded :removed)))
                            results))
         (quickstart-enabled
          (memq #'arch-elp--on-bootstrap-finished
                arch-elp-bootstrap-finished-functions))
         (arch-elp-bootstrap-finished-functions
          (remove #'arch-elp--on-bootstrap-finished
                  arch-elp-bootstrap-finished-functions))
         (callback (plist-get session :callback)))
    (when (and changed quickstart-enabled)
      (arch-elp-flush-package-quickstart t))
    (when changed
      (condition-case nil
          (arch-elp-clean-stale-packages t)
        (error nil)))
    (let ((stats (hitl-plan-async-stats plan)))
      (when (eq arch-elp--active-plan plan)
        (setq arch-elp--active-plan nil
              arch-elp--active-cancel-handle nil))
      (arch-elp--report-summary results action stats)
      (run-hook-with-args 'arch-elp-bootstrap-finished-functions results action)
      (when callback
        (funcall callback results)))
    (if changed t (hitl-plan-skip "no changes"))))

(defun arch-elp--plan-cancel-step (plan step)
  "Cancel in-flight sprite build or archive download for STEP of `arch-elp' PLAN."
  (when-let* ((session (map-elt arch-elp--plan-sessions (hitl-plan-id plan)))
              (step-id (hitl-plan-step-id step)))
    (when-let* ((active-downloads (plist-get session :active-downloads))
                (entry (map-elt active-downloads step-id)))
      (map-delete active-downloads step-id)
      (map-delete arch-elp--download-callbacks entry)
      (when (zerop (hash-table-count arch-elp--download-callbacks))
        (advice-remove 'package--update-downloads-in-progress
                       #'arch-elp--on-download-progress))
      (when (boundp 'package--downloads-in-progress)
        (setq package--downloads-in-progress
              (remove entry package--downloads-in-progress))))
    (when-let* ((active-builds (plist-get session :active-builds))
                (info (map-elt active-builds step-id)))
      (map-delete active-builds step-id)
      (when-let* ((fut (plist-get info :future))
                  ((fboundp 'sprite-future-cancel)))
        (sprite-future-cancel fut :user-cancel))
      (when-let* ((sdir (plist-get info :staging-dir))
                  ((file-directory-p sdir)))
        (ignore-errors (delete-directory sdir t)))
      (when-let* ((tgt (plist-get info :target))
                  ((member tgt (plist-get session :leased-targets)))
                  ((not (member tgt (plist-get session :idle-targets)))))
        (setf (plist-get session :idle-targets)
              (cons tgt (plist-get session :idle-targets)))))))

(defun arch-elp--plan-recover-step (plan step)
  "Mark failed STEP of `arch-elp' PLAN for forced reinstall and reset it."
  (let ((target (hitl-plan-step-target step)))
    (when (plist-get target :pkg)
      (setf (hitl-plan-step-target step)
            (plist-put (copy-sequence target) :force t)))
    (setf (hitl-plan-step-status step) 'pending
          (hitl-plan-step-message step) nil)
    (hitl-plan-save plan)
    (hitl-plan-ui-refresh-plan plan)))

(hitl-plan-register-domain 'arch-elp
  :label "Arch ELPA Packages"
  :async-p t
  :yield-delay arch-elp-yield-delay
  :concurrency 1
  :resolve-target #'identity
  :format-target #'arch-elp--plan-format-target
  :visit-target #'arch-elp--plan-visit-target
  :format-summary #'arch-elp--plan-format-summary
  :cancel-step #'arch-elp--plan-cancel-step
  :recover-step #'arch-elp--plan-recover-step)

(hitl-plan-register-op 'arch-elp 'refresh-archives
  :key ?g
  :label "refresh package archives"
  :describe (lambda () "refresh-archives")
  :apply #'arch-elp--plan-op-refresh)

(hitl-plan-register-op 'arch-elp 'install
  :key ?i
  :label "install ELPA package"
  :describe (lambda () "install")
  :apply (lambda () (arch-elp--plan-op-package 'install)))

(hitl-plan-register-op 'arch-elp 'upgrade
  :key ?u
  :label "upgrade ELPA package"
  :describe (lambda () "upgrade")
  :apply (lambda () (arch-elp--plan-op-package 'upgrade)))

(hitl-plan-register-op 'arch-elp 'reinstall
  :key ?R
  :label "reinstall ELPA package"
  :describe (lambda () "reinstall")
  :apply (lambda () (arch-elp--plan-op-package 'reinstall)))

(hitl-plan-register-op 'arch-elp 'remove
  :key ?r
  :label "remove ELPA package"
  :describe (lambda () "remove")
  :apply (lambda () (arch-elp--plan-op-package 'remove)))

(hitl-plan-register-op 'arch-elp 'repo-install
  :key ?l
  :label "build and install local ELPAish recipe"
  :describe (lambda () "repo-install")
  :apply #'arch-elp--plan-op-repo-install)

(hitl-plan-register-op 'arch-elp 'quickstart-refresh
  :key ?q
  :label "refresh quickstart and clean stale packages"
  :order-last t
  :describe (lambda () "quickstart-refresh")
  :apply #'arch-elp--plan-op-quickstart)

(cl-defun arch-elp--upgrade-run (pkgs refresh sync delay callback &optional action
                                       &key stream confirm paused cleanup workers force)
  "Run interactive upgrade/install of PKGS in a `hitl-plan-mode' buffer.
REFRESH controls archive refresh, SYNC runs synchronously, DELAY sets
step yield delay, CALLBACK receives result plists, and ACTION is
`upgrade', `install', `reinstall', `remove', or `repo-install'.  STREAM,
CONFIRM, PAUSED, CLEANUP, WORKERS, and FORCE configure execution options."
  (ignore cleanup)
  (let* ((act (or action 'upgrade))
         (cur-delay (or delay arch-elp-yield-delay))
         (cur-confirm (if confirm t arch-elp-confirm-intermediate))
         (cur-workers (if (eq act 'repo-install)
                          (arch-elp--resolve-local-workers workers)
                        1))
         (refresh-targets
          (when (and refresh (boundp 'package-archives) package-archives)
            (seq-map (lambda (archive)
                       (let ((name (car archive))
                             (url (cdr archive)))
                         (list :kind 'refresh
                               :archive name
                               :url url
                               :from-mtime (arch-elp--archive-mtime name)
                               :refresh t)))
                     package-archives)))
         (pkg-targets
          (seq-map (lambda (pkg)
                     (list :pkg pkg
                           :from (arch-elp--installed-version pkg)
                           :to (arch-elp--archive-version pkg)
                           :force (and force t)))
                   pkgs))
         (plan (hitl-plan-create
                :domain 'arch-elp
                :description (format "ELPA %s (%d packages)" act (length pkgs))
                :targets (or refresh-targets pkg-targets)
                :ops (list (if refresh-targets 'refresh-archives act))
                :metadata (list :async (not sync)
                                :yield-delay cur-delay
                                :concurrency cur-workers
                                :confirm-step cur-confirm)))
         (session (list :plan plan
                        :action act
                        :stream (or stream 'snapshot)
                        :force (and force t)
                        :callback callback
                        :sync (and sync t)
                        :workers cur-workers
                        :captured-archives (copy-alist package-archives)
                        :captured-priorities (and (boundp 'package-archive-priorities)
                                                  (copy-alist package-archive-priorities))
                        :results nil
                        :active-builds (make-hash-table :test #'equal)
                        :active-downloads (make-hash-table :test #'equal)
                        :sprite-times (make-hash-table :test #'equal)
                        :leased-targets nil
                        :idle-targets nil
                        :targets-requested 0
                        :targets-initialized nil))
         (buf nil)
         (cancel-fn (lambda (&optional _)
                      (hitl-plan-async-cancel plan)
                      (when (eq arch-elp--active-plan plan)
                        (setq arch-elp--active-plan nil
                              arch-elp--active-cancel-handle nil)))))
    (setf (map-elt arch-elp--plan-sessions (hitl-plan-id plan)) session)
    (when refresh-targets
      (hitl-plan-add-op plan act pkg-targets))
    (hitl-plan-add-op plan 'quickstart-refresh (list (list :kind 'quickstart)))
    (setq buf (hitl-plan-review plan nil))
    (arch-elp--display-progress-buffer buf)
    (setq arch-elp--active-plan plan
          arch-elp--active-cancel-handle cancel-fn)
    (cond
     (sync
      (unwind-protect
          (progn
            (hitl-plan-execute plan)
            (hitl-plan-ui-refresh-plan plan))
        (when (eq arch-elp--active-plan plan)
          (setq arch-elp--active-plan nil
                arch-elp--active-cancel-handle nil)))
      (nreverse (copy-sequence (plist-get session :results))))
     (paused
      (setf (hitl-plan-status plan) 'paused)
      (hitl-plan-save plan)
      (hitl-plan-ui-refresh-plan plan)
      cancel-fn)
     (t
      (hitl-plan-execute-async
       plan
       :yield-delay cur-delay
       :concurrency cur-workers
       :confirm-step cur-confirm
       :on-finish (lambda (p)
                    (when (eq arch-elp--active-plan p)
                      (setq arch-elp--active-plan nil
                            arch-elp--active-cancel-handle nil))))
      cancel-fn))))

;;; Public Entrypoints

(defun arch-elp--parse-package-args (args &optional default-refresh)
  "Parse positional package symbols and keyword options from ARGS.
DEFAULT-REFRESH initializes the `:refresh' option when omitted."
  (let ((pkgs nil)
        (refresh default-refresh)
        (action nil)
        (sync nil)
        (async :unset)
        (concurrency nil)
        (delay nil)
        (pool-size nil)
        (callback nil)
        (group nil)
        (force nil)
        (confirm :unset)
        (paused nil)
        (remaining (copy-sequence args)))
    (while remaining
      (let ((arg (pop remaining)))
        (cond
         ((eq arg :refresh)     (setq refresh (pop remaining)))
         ((eq arg :action)      (setq action (pop remaining)))
         ((eq arg :sync)        (setq sync (pop remaining)))
         ((eq arg :async)       (setq async (pop remaining)))
         ((eq arg :concurrency) (setq concurrency (pop remaining)))
         ((eq arg :delay)       (setq delay (pop remaining)))
         ((eq arg :pool-size)   (setq pool-size (pop remaining)))
         ((eq arg :group)       (setq group (pop remaining)))
         ((memq arg '(:force :reinstall)) (setq force (pop remaining)))
         ((or (eq arg :confirm) (eq arg :confirm-intermediate))
          (setq confirm (pop remaining)))
         ((eq arg :paused)      (setq paused (pop remaining)))
         ((eq arg :cleanup)     (pop remaining))
         ((eq arg :status)      (pop remaining))
         ((or (eq arg :callback) (eq arg :on-done))
          (setq callback (pop remaining)))
         ((listp arg)
          (dolist (p (flatten-tree arg))
            (when (symbolp p) (push p pkgs))))
         ((symbolp arg)
          (push arg pkgs)))))
    (list :pkgs (delete-dups (nreverse pkgs))
          :refresh refresh
          :action action
          :sync sync
          :async async
          :concurrency concurrency
          :delay delay
          :pool-size pool-size
          :callback callback
          :group group
          :force force
          :confirm confirm
          :paused paused)))

;;;###autoload
(defun arch-elp-install-packages (&rest args)
  "Ensure configured or specified ELPA packages in ARGS are installed.
Falls back to `arch-elp-packages-list', or `elpaish-bootstrap-packages'
when `arch-elp-packages-list' is nil.  With `:async t', runs quietly in
the background without displaying `*Arch ELPA Progress*'."
  (interactive)
  (let* ((interactive-p (called-interactively-p 'any))
         (opts (arch-elp--parse-package-args (if interactive-p nil args)))
         (pkgs (plist-get opts :pkgs))
         (force-refresh (plist-get opts :refresh))
         (action (or (plist-get opts :action) 'install))
         (sync (plist-get opts :sync))
         (async (plist-get opts :async))
         (concurrency (plist-get opts :concurrency))
         (delay (plist-get opts :delay))
         (pool-size (plist-get opts :pool-size))
         (callback (plist-get opts :callback)))
    (if (eq action 'upgrade)
        (apply #'arch-elp-upgrade-packages
               (append pkgs
                       (list :refresh force-refresh :sync sync
                             :async (if (eq async :unset) t async)
                             :concurrency concurrency :delay delay
                             :pool-size pool-size :callback callback)))
      (when pkgs
        (apply #'arch-elp-register-packages pkgs))
      (let* ((catalog (or pkgs
                          arch-elp-packages-list
                          (bound-and-true-p elpaish-bootstrap-packages)))
             (missing (seq-remove #'package-installed-p catalog))
             (is-async (and (eq async t) (not sync))))
        (cond
         ((and (null missing) (not force-refresh))
          (when interactive-p
            (logx-echo "[arch-elp] All %d package(s) are already installed."
                       (length catalog)))
          (when callback (funcall callback nil))
          nil)
         (is-async
          (arch-elp--do-packages-async
           (if force-refresh catalog missing)
           :action 'install
           :refresh force-refresh
           :concurrency concurrency
           :delay delay
           :pool-size pool-size
           :callback callback))
         ((and interactive-p (not noninteractive))
          (let ((to-install (if force-refresh catalog missing)))
            (arch-elp--upgrade-run to-install force-refresh sync delay callback 'install)))
         (t
          (arch-elp--ensure-archives-initialized (or force-refresh missing))
          (let* ((to-install (if force-refresh catalog missing))
                 (results nil)
                 (total (length to-install))
                 (idx 0))
            (dolist (pkg to-install)
              (cl-incf idx)
              (let ((res (arch-elp--process-package pkg 'install nil)))
                (push res results)
                (arch-elp--log-item-result idx total pkg res)))
            (let ((final-res (nreverse results)))
              (arch-elp--report-summary final-res 'install)
              (run-hook-with-args 'arch-elp-bootstrap-finished-functions final-res 'install)
              (when callback (funcall callback final-res))
              final-res))))))))

;;;###autoload
(defun arch-elp-upgrade-packages (&rest args)
  "Upgrade on-demand ELPA packages to their latest archive versions.
ARGS accepts package symbols, lists, and keyword options (`:group',
`:sync', `:async', `:refresh', `:force', `:reinstall', `:delay',
`:confirm', `:paused', `:callback')."
  (interactive "P")
  (let* ((interactive-p (called-interactively-p 'any))
         (prefix-arg-val (when interactive-p (car args)))
         (opts (arch-elp--parse-package-args (if interactive-p nil args) t))
         (pkgs (plist-get opts :pkgs))
         (group (plist-get opts :group))
         (refresh (plist-get opts :refresh))
         (force (or (equal prefix-arg-val '(16))
                    (plist-get opts :force)
                    arch-elp-reinstall-mode))
         (sync (or (and prefix-arg-val (not (equal prefix-arg-val '(16))))
                   (plist-get opts :sync)))
         (async (let ((a (plist-get opts :async)))
                  (if (eq a :unset) :default a)))
         (delay (plist-get opts :delay))
         (confirm (let ((c (plist-get opts :confirm)))
                    (if (eq c :unset) arch-elp-confirm-intermediate c)))
         (paused (plist-get opts :paused))
         (callback (plist-get opts :callback)))
    (when group
      (let ((group-pkgs (arch-elp-get-group-packages group)))
        (unless group-pkgs
          (user-error "Group `%s' not found or has no registered packages" group))
        (setq pkgs (delete-dups (append pkgs group-pkgs)))))
    (when arch-elp--active-cancel-handle
      (user-error "An Arch ELPA package operation is already running"))
    (when pkgs
      (apply #'arch-elp-register-upgrade-packages pkgs))
    (let* ((raw-targets (or pkgs (arch-elp--get-upgrade-packages)))
           (target-pkgs (seq-filter (lambda (p) (memq p arch-elp-packages-list))
                                    raw-targets))
           (is-sync (or sync (eq async nil))))
      (if (null target-pkgs)
          (progn
            (logx-warn :cat 'arch.bootstrap :echo t
                       :msg "[arch-elp] No packages configured in `arch-elp-upgrade-packages-list' to upgrade.")
            (when callback (funcall callback nil))
            nil)
        (arch-elp--upgrade-run
         target-pkgs refresh is-sync delay callback
         (if force 'reinstall 'upgrade)
         :confirm confirm :paused paused :cleanup t)))))

;;;###autoload
(defun arch-elp-reinstall-packages (&rest args)
  "Reinstall packages in ARGS (or `arch-elp-upgrade-packages-list')."
  (interactive "P")
  (if (called-interactively-p 'any)
      (arch-elp-upgrade-packages :force t :sync (not (null (car args))))
    (apply #'arch-elp-upgrade-packages (append args '(:force t)))))

;;;###autoload
(defun arch-elp-upgrade-group (group &optional sync)
  "Upgrade all packages belonging to GROUP.
Interactively, prompt for GROUP among `arch-elp-package-groups'.
With prefix argument SYNC, run synchronously."
  (interactive
   (let* ((groups (or arch-elp-package-groups
                      (user-error "No package groups registered")))
          (table (mapcar (lambda (entry)
                           (let* ((g (car entry))
                                  (pol (arch-elp--group-policy entry))
                                  (pkgs (arch-elp--group-packages-list entry)))
                             (cons (symbol-name g)
                                   (format "%d packages [%s]" (length pkgs) pol))))
                         groups))
          (choice (annotated-completing-read
                   table :prompt "Upgrade package group: " :require-match t)))
     (list (intern choice) current-prefix-arg)))
  (let ((pkgs (arch-elp-get-group-packages group)))
    (unless pkgs
      (user-error "Group `%s' has no registered packages" group))
    (arch-elp-upgrade-packages pkgs :sync (not (null sync)))))

;;;###autoload
(cl-defun arch-elp-install-local-packages (&optional scope &key stream sync async delay confirm cleanup callback workers force)
  "Build and install packages from local ELPAish recipes into Emacs.
SCOPE may be `installed' (default), `upgrade', `all', a list of package
symbols/strings, or a single symbol/string.  STREAM, SYNC, ASYNC, DELAY,
CONFIRM, CLEANUP, CALLBACK, WORKERS, and FORCE control execution."
  (interactive
   (progn
     (arch-elp--ensure-recipes-loaded)
     (let* ((installed-pkgs (seq-filter #'arch-elp--resolve-recipe arch-elp-packages-list))
            (upgrade-pkgs (seq-filter #'arch-elp--resolve-recipe
                                      (or (arch-elp--get-upgrade-packages)
                                          arch-elp-upgrade-packages-list)))
            (all-count (if (and (boundp 'elpaish-registry) (hash-table-p elpaish-registry))
                           (hash-table-count elpaish-registry)
                         0))
            (table `(("installed" . ,(format "Packages registered for installation (%d)"
                                             (length installed-pkgs)))
                     ("upgrade"   . ,(format "Packages registered for upgrade (%d)"
                                             (length upgrade-pkgs)))
                     ("all"       . ,(format "All packages defined in repository (%d)"
                                             all-count))))
            (choice (annotated-completing-read table
                                               :prompt "Install local packages: "
                                               :default "installed"
                                               :require-match t)))
       (list (intern (downcase (string-trim choice)))
             :sync (and current-prefix-arg (not (equal current-prefix-arg '(16))))
             :async (or (null current-prefix-arg) (equal current-prefix-arg '(16)))
             :force (equal current-prefix-arg '(16))))))
  (arch-elp--ensure-recipes-loaded)
  (let* ((scope-sym (cond
                     ((null scope) 'installed)
                     ((stringp scope) (intern (downcase (string-trim scope))))
                     ((keywordp scope) (intern (substring (symbol-name scope) 1)))
                     ((symbolp scope) (intern (downcase (symbol-name scope))))
                     (t scope)))
         (raw-targets
          (cond
           ((listp scope) scope)
           ((eq scope-sym 'all)
            (seq-map #'intern (map-keys elpaish-registry)))
           ((eq scope-sym 'upgrade)
            (seq-filter #'arch-elp--resolve-recipe
                        (or (arch-elp--get-upgrade-packages)
                            arch-elp-upgrade-packages-list)))
           ((eq scope-sym 'installed)
            (seq-filter #'arch-elp--resolve-recipe arch-elp-packages-list))
           ((symbolp scope-sym) (list scope-sym))
           (t (seq-filter #'arch-elp--resolve-recipe arch-elp-packages-list))))
         (target-pkgs (seq-map (lambda (p) (if (symbolp p) p (intern (format "%s" p))))
                               raw-targets))
         (effective-stream (or stream 'snapshot))
         (is-sync (cond (sync t) (async nil) (t (and noninteractive t)))))
    (if (null target-pkgs)
        (progn
          (logx-warn :cat 'arch.bootstrap :echo t
                     :msg (format "No repository package recipes found matching scope '%s'."
                                  scope-sym))
          (when callback (funcall callback nil))
          nil)
      (when (and (not is-sync) arch-elp--active-cancel-handle)
        (user-error "An Arch ELPA package operation is already running"))
      (let* ((extract-descs
              (lambda (res-list)
                (delq nil (seq-map (lambda (r) (plist-get r :desc)) res-list))))
             (wrapped-cb
              (when callback
                (lambda (res-list)
                  (funcall callback (funcall extract-descs res-list)))))
             (run-res
              (arch-elp--upgrade-run
               target-pkgs nil is-sync delay wrapped-cb 'repo-install
               :stream effective-stream :confirm confirm
               :cleanup cleanup :workers workers :force force)))
        (if is-sync
            (funcall extract-descs run-res)
          run-res)))))

;;;###autoload
(cl-defun arch-elp-install-local-package (&optional package &key stream sync async delay confirm cleanup callback workers force)
  "Build and install a PACKAGE (or list) from local ELPAish recipes.
STREAM, SYNC, ASYNC, DELAY, CONFIRM, CLEANUP, CALLBACK, WORKERS, and FORCE
control execution."
  (interactive
   (progn
     (arch-elp--ensure-recipes-loaded)
     (let* ((names (sort (map-keys elpaish-registry) #'string<))
            (table (seq-map (lambda (n)
                              (let* ((r (map-elt elpaish-registry n))
                                     (summary (if (and r (fboundp 'elpaish-recipe-summary))
                                                  (elpaish-recipe-summary r)
                                                "")))
                                (cons n (if (string-empty-p summary)
                                            "registered recipe"
                                          summary))))
                            names))
            (multi current-prefix-arg)
            (prompt (if multi "Install local package(s): " "Install local package: "))
            (choice (annotated-completing-read table
                                               :prompt prompt
                                               :require-match t
                                               :multiple (and multi t))))
       (list (if (listp choice)
                 (seq-map (lambda (c) (intern (string-trim c))) choice)
               (intern (string-trim choice)))
             :sync (not (null current-prefix-arg))
             :async (null current-prefix-arg)))))
  (unless package (user-error "No package specified"))
  (let* ((is-list (listp package))
         (targets (if is-list package (list package)))
         (is-sync (cond (sync t) (async nil) (t (and noninteractive t))))
         (wrapped-cb (when callback
                       (lambda (descs)
                         (funcall callback (if is-list descs (car descs))))))
         (res (arch-elp-install-local-packages
               targets :stream stream :sync is-sync :async (not is-sync)
               :delay delay :confirm confirm :cleanup cleanup
               :workers workers :force force :callback wrapped-cb)))
    (if is-sync
        (if is-list res
          (or (car res)
              (error "Failed to install repository package: %s" package)))
      res)))

(defun arch-elp--normalize-git-url (url)
  "Return canonical host/path string for Git URL, or nil."
  (when (and (stringp url) (not (string-empty-p (string-trim url))))
    (let ((s (string-trim-right (string-trim url) "/+")))
      (setq s (string-remove-suffix ".git" s))
      (cond
       ((string-match "\\`git@\\([^:]+\\):\\(.+\\)\\'" s)
        (downcase (format "%s/%s" (match-string 1 s) (match-string 2 s))))
       ((string-match "\\`\\(?:https?\\|ssh\\|git\\)://\\(?:[^@]+@\\)?\\([^/]+\\)/\\(.+\\)\\'" s)
        (downcase (format "%s/%s" (match-string 1 s) (match-string 2 s))))
       (t (downcase s))))))

(defun arch-elp--remote-url-string-p (value)
  "Return non-nil when VALUE looks like a remote Git URL."
  (if (fboundp 'elpaish--remote-url-p)
      (elpaish--remote-url-p value)
    (and (stringp value)
         (string-match-p "\\`\\(?:https?://\\|git@\\|git://\\|ssh://\\)" value))))

(defun arch-elp--git-origin-url (dir)
  "Return origin remote URL for Git checkout DIR, or nil."
  (when (and dir (file-exists-p (expand-file-name ".git" dir)))
    (if (fboundp 'elpaish--git-string)
        (ignore-errors (elpaish--git-string dir "remote" "get-url" "origin"))
      (with-temp-buffer
        (when (zerop (call-process "git" nil t nil "-C" (expand-file-name dir)
                                   "remote" "get-url" "origin"))
          (let ((out (string-trim (buffer-string))))
            (unless (string-empty-p out) out)))))))

(defun arch-elp--url-candidate-names (url &optional explicit-name)
  "Return distinct candidate directory names for remote Git URL.
EXPLICIT-NAME, when provided, is tried first."
  (let* ((clean (string-trim-right url "/+"))
         (base (string-remove-suffix ".git" (file-name-nondirectory clean)))
         (stem (if (fboundp 'elpaish-recipe-name-from-url)
                   (elpaish-recipe-name-from-url url)
                 (string-remove-suffix ".el" base)))
         (el-stem (unless (string-suffix-p ".el" stem) (concat stem ".el")))
         (exp (and explicit-name
                   (if (symbolp explicit-name) (symbol-name explicit-name) explicit-name))))
    (seq-uniq (delq nil (list exp base stem el-stem)))))

(defun arch-elp--find-local-checkout (url &optional explicit-name)
  "Return existing local Git checkout matching remote URL, or nil.
Checks registered recipes in `elpaish-registry', `elpaish-work-dir',
`elpaish-recipe-local-search-dirs', and \"external/\" directories."
  (let ((target-norm (arch-elp--normalize-git-url url))
        (names (arch-elp--url-candidate-names url explicit-name)))
    (or (when (and (boundp 'elpaish-registry) (hash-table-p elpaish-registry)
                   (fboundp 'elpaish--local-repo-path))
          (seq-some (lambda (recipe)
                      (let ((rurl (and (fboundp 'elpaish-recipe-repository-path)
                                       (elpaish-recipe-repository-path recipe))))
                        (when (and (stringp rurl)
                                   (equal target-norm (arch-elp--normalize-git-url rurl)))
                          (elpaish--local-repo-path recipe))))
                    (map-values elpaish-registry)))
        (let ((roots (delq nil
                           (append (and (boundp 'elpaish-recipe-local-search-dirs)
                                        elpaish-recipe-local-search-dirs)
                                   (list "~/src/"
                                         (expand-file-name "external/" user-emacs-directory)
                                         (expand-file-name "external/" default-directory))
                                   (and (boundp 'elpaish-work-dir)
                                        (stringp elpaish-work-dir)
                                        (list elpaish-work-dir))))))
          (seq-some
           (lambda (root)
             (let ((rdir (expand-file-name root)))
               (when (file-directory-p rdir)
                 (seq-some (lambda (name)
                             (let* ((cand (expand-file-name name rdir))
                                    (origin (and (file-directory-p cand)
                                                 (arch-elp--git-origin-url cand))))
                               (when (and origin
                                          (equal target-norm
                                                 (arch-elp--normalize-git-url origin)))
                                 cand)))
                           names))))
           (seq-uniq roots))))))

(defun arch-elp--resolve-local-repository (repository &optional options)
  "Resolve REPOSITORY to an extant local checkout when one exists.
OPTIONS is the plist passed to `arch-elp-install-local'.  Returns the
local directory (or updated recipe copy) to avoid cloning."
  (cond
   ((and (fboundp 'elpaish-recipe-p) (elpaish-recipe-p repository))
    (let* ((target (and (fboundp 'elpaish-recipe-repository-path)
                        (elpaish-recipe-repository-path repository)))
           (local (or (and (fboundp 'elpaish--local-repo-path)
                           (elpaish--local-repo-path repository))
                      (and (arch-elp--remote-url-string-p target)
                           (arch-elp--find-local-checkout
                            target (and (fboundp 'elpaish-recipe-name)
                                        (elpaish-recipe-name repository))))))
           (idx (and local
                     (arch-elp--remote-url-string-p target)
                     (fboundp 'copy-elpaish-recipe)
                     (cl-position 'repository-path
                                  (mapcar #'car (cl-struct-slot-info 'elpaish-recipe))))))
      (if idx
          (let ((copy (copy-elpaish-recipe repository)))
            (aset copy idx local)
            (logx-info :cat 'arch.bootstrap
                       :msg (format "arch-elp: using local checkout %s for %s" local target))
            copy)
        repository)))
   ((arch-elp--remote-url-string-p repository)
    (if-let* ((local (arch-elp--find-local-checkout
                      repository (plist-get options :name))))
        (progn
          (logx-info :cat 'arch.bootstrap
                     :msg (format "arch-elp: using local checkout %s for %s" local repository))
          local)
      repository))
   (t repository)))

;;;###autoload
(defun arch-elp-install-local (&optional repository &rest options)
  "Build REPOSITORY and install its package in the current Emacs session.
REPOSITORY may be a local directory, Git URL, `elpaish-recipe', or a scope
symbol (`installed', `upgrade', `all').  OPTIONS are passed to
`elpaish-build-source-artifact' or `arch-elp-install-local-packages'.
When REPOSITORY is a Git URL or remote recipe with an extant local
checkout, builds directly from that checkout instead of cloning."
  (interactive
   (list (let ((input (read-string
                       "Repository directory, Git URL, or scope (installed/upgrade/all, default installed): ")))
           (if (string-empty-p (string-trim input)) 'installed input))))
  (cond
   ((or (null repository)
        (and (stringp repository) (string-empty-p (string-trim repository)))
        (memq repository '(installed upgrade all :installed :upgrade :all)))
    (let ((scope (pcase repository
                   ((or :installed 'installed) 'installed)
                   ((or :upgrade 'upgrade) 'upgrade)
                   ((or :all 'all) 'all)
                   (_ 'installed))))
      (apply #'arch-elp-install-local-packages scope options)))
   (t
    (unless (fboundp 'elpaish-build-source-artifact)
      (user-error "Local source builds require `elpaish'; load `elpaish-recipes' first"))
    (let ((effective-repo (arch-elp--resolve-local-repository repository options))
          (temp-dir (make-temp-file "arch-elp-local-" t)))
      (unwind-protect
          (let* ((built (elpaish-build-source-artifact
                         effective-repo :output-dir temp-dir :stream 'snapshot :options options))
                 (artifact (plist-get built :artifact))
                 (recipe (plist-get built :recipe))
                 (clean-hash (plist-get built :clean-hash))
                 (name (plist-get built :name)))
            (plist-get
             (arch-elp--install-built-artifact
              (intern name) artifact recipe nil clean-hash 'snapshot nil)
             :desc))
        (when (file-directory-p temp-dir)
          (delete-directory temp-dir t)))))))

;;;###autoload
(defun arch-elp-upgrade-local (&optional scope &rest options)
  "Build and upgrade local ELPAish repository packages for SCOPE.
SCOPE defaults to `upgrade'; OPTIONS are passed to
`arch-elp-install-local-packages'.  Interactively, prompt with
`annotated-completing-read' for the scope and execution mode."
  (interactive
   (progn
     (arch-elp--ensure-recipes-loaded)
     (let* ((upgrade-pkgs (seq-filter #'arch-elp--resolve-recipe
                                      (or (arch-elp--get-upgrade-packages)
                                          arch-elp-upgrade-packages-list)))
            (installed-pkgs (seq-filter #'arch-elp--resolve-recipe
                                        arch-elp-packages-list))
            (table `(("upgrade"        . ,(format "Upgrade local packages asynchronously (%d)"
                                                  (length upgrade-pkgs)))
                     ("upgrade-sync"   . ,(format "Upgrade local packages synchronously (%d)"
                                                  (length upgrade-pkgs)))
                     ("reinstall"      . ,(format "Force rebuild and reinstall upgrade packages (%d)"
                                                  (length upgrade-pkgs)))
                     ("installed"      . ,(format "Upgrade installed catalog packages asynchronously (%d)"
                                                  (length installed-pkgs)))
                     ("installed-sync" . ,(format "Upgrade installed catalog packages synchronously (%d)"
                                                  (length installed-pkgs)))))
            (choice (annotated-completing-read table
                                               :prompt "Upgrade local packages: "
                                               :default "upgrade"
                                               :require-match t)))
       (pcase choice
         ("upgrade"        '(upgrade :async t))
         ("upgrade-sync"   '(upgrade :sync t))
         ("reinstall"      '(upgrade :async t :force t))
         ("installed"      '(installed :async t))
         ("installed-sync" '(installed :sync t))
         (_                '(upgrade :async t))))))
  (apply #'arch-elp-install-local-packages (or scope 'upgrade) options))

;;;###autoload
(defun arch-elp-rebuild-local-package (pkg &optional stream)
  "Rebuild PKG from its local clean Git checkout and reinstall it.
STREAM defaults to `snapshot' (or `elpaish-release-mode')."
  (interactive
   (progn
     (arch-elp--ensure-recipes-loaded)
     (let* ((pkgs (delete-dups
                   (append (map-keys elpaish-registry)
                           (mapcar #'symbol-name arch-elp-packages-list))))
            (choice (annotated-completing-read pkgs :prompt "Rebuild local package: ")))
       (list (intern choice)))))
  (arch-elp--ensure-recipes-loaded)
  (let* ((pkg-sym (if (stringp pkg) (intern pkg) pkg))
         (pkg-name (symbol-name pkg-sym))
         (recipe (or (arch-elp--resolve-recipe pkg-sym)
                     (user-error "No ELPAish recipe found for %s" pkg-name)))
         (repo-dir (and (fboundp 'elpaish--resolve-repo-path)
                        (elpaish--resolve-repo-path recipe)))
         (effective-stream (or stream
                               (and (boundp 'elpaish-release-mode) elpaish-release-mode)
                               'snapshot)))
    (unless (and repo-dir (file-directory-p repo-dir))
      (user-error "Local checkout directory not found for %s: %s" pkg-name repo-dir))
    (let ((git-dir (expand-file-name ".git" repo-dir)))
      (unless (or (file-directory-p git-dir) (file-regular-p git-dir))
        (user-error "Local directory is not a Git repository: %s" repo-dir)))
    (let ((dirty (and (fboundp 'elpaish--git-string)
                      (elpaish--git-string repo-dir "status" "--porcelain"))))
      (when (and dirty (not (string-empty-p (string-trim dirty))))
        (user-error "Cannot rebuild %s: repository at %s has uncommitted changes"
                    pkg-name repo-dir)))
    (let ((upstream (and (fboundp 'elpaish--git-string)
                         (elpaish--git-string repo-dir "rev-parse" "--abbrev-ref"
                                              "--symbolic-full-name" "@{u}"))))
      (when (or (null upstream) (string-empty-p (string-trim upstream)))
        (user-error "Cannot rebuild %s: current branch in %s has no remote tracking branch"
                    pkg-name repo-dir)))
    (let ((unpushed (and (fboundp 'elpaish--git-lines)
                         (elpaish--git-lines repo-dir "rev-list" "@{u}..HEAD"))))
      (when (and unpushed (not (seq-empty-p unpushed)))
        (user-error "Cannot rebuild %s: local repository in %s has unpushed commits"
                    pkg-name repo-dir)))
    (arch-elp-delete-package-artifacts pkg-name)
    (let* ((clean-hash (arch-elp--repo-clean-hash recipe))
           (dest-file (elpaish-build-package recipe effective-stream)))
      (unless (and dest-file (file-exists-p dest-file))
        (error "Failed to build package artifact for %s" pkg-name))
      (arch-elp--install-built-artifact
       pkg-sym dest-file recipe nil clean-hash effective-stream nil)
      (arch-elp-schedule-quickstart-refresh)
      (logx-info :cat 'arch.bootstrap :echo t
                 :msg (format "[arch-elp] Successfully rebuilt and reinstalled %s from %s"
                              pkg-name repo-dir))
      dest-file)))

;;; Programmatic Ops Entrypoint

(defun arch-elp--ops-upgrade-one (pkg reinstall)
  "Upgrade or reinstall PKG and return a structured ops plist.
When REINSTALL is non-nil, force reinstallation of PKG."
  (let ((old (arch-elp--installed-version pkg)))
    (condition-case err
        (if reinstall
            (progn
              (if (fboundp 'package-reinstall)
                  (package-reinstall pkg)
                (package-install pkg))
              (list :package (symbol-name pkg)
                    :status "reinstalled"
                    :from (unless (string= old "not installed") old)
                    :to (let ((v (arch-elp--installed-version pkg)))
                          (unless (string= v "not installed") v))))
          (let ((res (arch-elp--process-package pkg 'upgrade nil)))
            (list :package (symbol-name pkg)
                  :status (pcase (plist-get res :status)
                            (:upgraded "upgraded")
                            (:installed "installed")
                            (:up-to-date "up-to-date")
                            (_ "error"))
                  :from (plist-get res :from)
                  :to (plist-get res :to)
                  :error (plist-get res :error))))
      (error (list :package (symbol-name pkg)
                   :status "error"
                   :error (error-message-string err))))))

;;;###autoload
(cl-defun arch-elp-ops-upgrade (&key packages all refresh reinstall async pool-size)
  "Upgrade installed PACKAGES, or all upgradable packages when ALL is non-nil.
REFRESH refreshes archives at most once.  REINSTALL forces reinstallation.
ASYNC runs in the background via `arch-elp--do-packages-async' with
POOL-SIZE workers and returns immediately without calling synchronous
`package-refresh-contents'.  Returns a structured plist."
  (let* ((start (float-time))
         (to-sym (lambda (x) (if (stringp x) (intern x) x)))
         (names (mapcar to-sym packages))
         (select-targets
          (lambda ()
            (if (and names (not all))
                names
              (seq-remove (lambda (pkg)
                            (arch-elp--package-up-to-date-p pkg 'upgrade))
                          (mapcar #'car package-alist))))))
    (unless (bound-and-true-p package--initialized)
      (package-initialize))
    (if async
        (let* ((need-refresh (or refresh (null package-archive-contents)))
               (dispatch
                (lambda (targets)
                  (arch-elp--do-packages-async
                   targets :action 'upgrade :refresh nil :pool-size (or pool-size 4)))))
          (if need-refresh
              (progn
                (arch-elp-refresh-archives-async
                 (lambda (err)
                   (if err
                       (logx-error :cat 'arch.bootstrap :echo t
                                   :msg (format "[arch-elp] Async upgrade aborted: %s" err))
                     (funcall dispatch (funcall select-targets)))))
                (list :status "started"
                      :refreshing t
                      :packages (vconcat (mapcar #'symbol-name
                                                 (if (and names (not all)) names nil)))))
            (let ((targets (funcall select-targets)))
              (funcall dispatch targets)
              (list :status "started"
                    :packages (vconcat (mapcar #'symbol-name targets))))))
      (when (or refresh (null package-archive-contents))
        (package-refresh-contents))
      (let ((targets (funcall select-targets))
            upgraded failed (current 0))
        (dolist (pkg targets)
          (let ((res (arch-elp--ops-upgrade-one pkg reinstall)))
            (pcase (plist-get res :status)
              ((or "upgraded" "installed" "reinstalled") (push res upgraded))
              ("up-to-date" (cl-incf current))
              (_ (push res failed)))))
        (when upgraded
          (arch-elp-schedule-quickstart-refresh))
        (list :status (if failed "partial_error" "ok")
              :upgraded (vconcat (nreverse upgraded))
              :up_to_date current
              :failed (vconcat (nreverse failed))
              :elapsed_ms (round (* 1000 (- (float-time) start))))))))

(provide 'arch-elp-bootstrap)

;; Local Variables:
;; package-lint-main-file: "arch.el"
;; End:
;;; arch-elp-bootstrap.el ends here
