;;; arch-elpa-bootstrap.el --- ELPA bootstrapping and upgrade workflows -*- lexical-binding: t; -*-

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
(require 'annotated-completing-read)

(declare-function package--description-file "package" (dir))
(declare-function package--reload-previously-loaded "package" (pkg-desc &optional warn))
(declare-function package-quickstart-refresh "package" ())
(declare-function package-read-all-archive-contents "package" ())
(declare-function package-upgrade "package" (name))
(declare-function package-reinstall "package" (pkg))
(declare-function elpaish-install--package-quickstart-refresh-optimize "elpaish-install" (orig-fn &rest args))
(declare-function elpaish-recipe-p "elpaish" (object))
(declare-function elpaish-recipe-name "elpaish" (recipe))
(declare-function elpaish-recipe-files "elpaish" (recipe))
(declare-function elpaish-recipe-summary "elpaish" (recipe))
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

(defvar arch-bury-progress-buffers)
(defvar elpaish-bootstrap-packages)
(defvar elpaish-parallel-jobs)
(defvar elpaish-registry)
(defvar elpaish-release-mode)
(defvar elpaish-sign-packages)
(defvar elpaish--last-build-error)
(defvar package-archive-priorities)
(defvar package-quickstart-file)
(defvar package-user-dir)
(defvar sprite-max-count)
(defvar warning-inhibit-types)
(defvar warning-suppress-log-types)
(defvar warning-suppress-types)

(defgroup arch-elpa nil
  "Emacs Lisp package management."
  :group 'arch)

(defgroup arch-elpa-bootstrap nil
  "ELPA package bootstrapping, upgrades, and quickstart optimization."
  :group 'arch-elpa
  :prefix "arch-elpa-")

(defcustom arch-elpa-packages-list nil
  "List of package symbols to ensure are installed on the system.
Used as the default target list for `arch-elpa-install-packages' when no
explicit packages are specified."
  :type '(repeat symbol)
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-upgrade-packages-list nil
  "List of package symbols to upgrade on demand.
Packages in this list are a subset of `arch-elpa-packages-list'.  Used as
the default target list for `arch-elpa-upgrade-packages'."
  :type '(repeat symbol)
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-package-groups nil
  "Alist mapping package group symbols to group specifications.
Each entry has the form `(GROUP-NAME :policy POLICY :packages (PKG ...))'
or simple alist form `(GROUP-NAME . (PKG1 PKG2 ...))'."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-concurrency 1
  "Maximum concurrent package operations when running asynchronously."
  :type 'integer
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-local-workers nil
  "Maximum concurrent sprite build workers for local recipe installs.
When nil, derives the worker limit from `elpaish-parallel-jobs' capped by
`sprite-max-count' when available."
  :type '(choice (const :tag "Auto" nil)
                 (integer :tag "Worker count"))
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-yield-delay 0.005
  "Delay in seconds between package steps when yielding to the event loop."
  :type 'number
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-verbose nil
  "When non-nil, emit progress messages for up-to-date packages too."
  :type 'boolean
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-confirm-intermediate nil
  "When non-nil, prompt before each package work item during interactive runs."
  :type 'boolean
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-reinstall-mode nil
  "When non-nil, upgrade operations reinstall packages from configured archives."
  :type 'boolean
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-quickstart-refresh-delay 1.0
  "Idle seconds to wait before regenerating `package-quickstart-file'."
  :type 'number
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-package-updated-functions nil
  "Hook run when a package is installed or upgraded.
Each function is called with three arguments: PKG (symbol), STATUS
\(\\='installed or \\='upgraded), and RES (the result plist)."
  :type 'hook
  :group 'arch-elpa-bootstrap)

(defcustom arch-elpa-after-package-install-hook nil
  "Normal hook run after each package is installed or upgraded.
Functions take no arguments."
  :type 'hook
  :group 'arch-elpa-bootstrap)

(defface arch-elpa-up-to-date-face
  '((t :inherit shadow))
  "Face used in the progress buffer for up-to-date packages."
  :group 'arch-elpa-bootstrap)

(defvar arch-elpa--quickstart-refresh-timer nil
  "Timer used to debounce calls to `package-quickstart-refresh'.")

(defconst arch-elpa--commit-marker-file ".elpaish-commit"
  "Filename inside an installed package directory caching build commit info.")

;;;###autoload
(defun arch-elpa-toggle-reinstall-mode ()
  "Toggle forced reinstallation for subsequent upgrade operations."
  (interactive)
  (setq arch-elpa-reinstall-mode (not arch-elpa-reinstall-mode))
  (message "arch-elpa reinstall mode %s"
           (if arch-elpa-reinstall-mode "enabled" "disabled")))

(defun arch-elpa--run-package-updated-hooks (pkg status res)
  "Run hooks signalling that PKG was installed or upgraded.
STATUS is `installed' or `upgraded' and RES is the result plist."
  (run-hook-with-args 'arch-elpa-package-updated-functions pkg status res)
  (run-hooks 'arch-elpa-after-package-install-hook))

;;; Catalog & Group Registration

(defun arch-elpa--append-unique-symbols (list-var pkgs)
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
(defun arch-elpa-register-packages (&rest pkgs)
  "Append unique package symbols from PKGS to `arch-elpa-packages-list'.
PKGS can be package symbols or lists of symbols.  Return the updated list."
  (arch-elpa--append-unique-symbols 'arch-elpa-packages-list pkgs))

;;;###autoload
(defun arch-elpa-register-upgrade-packages (&rest pkgs)
  "Append unique package symbols from PKGS to `arch-elpa-upgrade-packages-list'.
Also ensures PKGS are present in `arch-elpa-packages-list' so the upgrade
list remains a subset of the installed package catalog."
  (arch-elpa--append-unique-symbols 'arch-elpa-packages-list pkgs)
  (arch-elpa--append-unique-symbols 'arch-elpa-upgrade-packages-list pkgs))

(defun arch-elpa--install-group-p (group)
  "Return non-nil if GROUP represents an install-only group."
  (or (memq group '(install install-only))
      (and (symbolp group)
           (string-prefix-p "install-" (symbol-name group)))))

(defun arch-elpa--group-policy (group-entry)
  "Return policy (`upgrade' or `install') for GROUP-ENTRY."
  (cond
   ((and (cdr group-entry) (keywordp (cadr group-entry)))
    (or (plist-get (cdr group-entry) :policy) 'upgrade))
   ((arch-elpa--install-group-p (car group-entry))
    'install)
   (t 'upgrade)))

(defun arch-elpa--group-packages-list (group-entry)
  "Return list of unique package symbols from GROUP-ENTRY."
  (let ((raw (if (and (cdr group-entry) (keywordp (cadr group-entry)))
                 (plist-get (cdr group-entry) :packages)
               (cdr group-entry))))
    (seq-filter (lambda (p) (and (symbolp p) p))
                (delete-dups (flatten-tree raw)))))

;;;###autoload
(defun arch-elpa-get-group-packages (group)
  "Return list of package symbols registered under GROUP symbol."
  (when-let* ((entry (assq group arch-elpa-package-groups)))
    (arch-elpa--group-packages-list entry)))

;;;###autoload
(defun arch-elpa-register-group (group pkgs &optional policy)
  "Register package symbols PKGS under GROUP symbol with POLICY.
POLICY can be `upgrade' (default) or `install'.  If GROUP matches
`install', `install-only', or starts with \"install-\" and POLICY is
nil, POLICY defaults to `install'.  Returns `arch-elpa-package-groups'."
  (unless (symbolp group)
    (user-error "GROUP must be a symbol, got %S" group))
  (let* ((actual-policy (or policy (if (arch-elpa--install-group-p group)
                                       'install
                                     'upgrade)))
         (clean-pkgs (seq-filter (lambda (p) (and (symbolp p) p))
                                 (delete-dups (flatten-tree pkgs))))
         (existing (assq group arch-elpa-package-groups))
         (prior-pkgs (when existing (arch-elpa--group-packages-list existing)))
         (combined (delete-dups (append prior-pkgs clean-pkgs)))
         (spec (list :policy actual-policy :packages combined)))
    (if existing
        (setcdr existing spec)
      (push (cons group spec) arch-elpa-package-groups))
    (if (eq actual-policy 'upgrade)
        (apply #'arch-elpa-register-upgrade-packages clean-pkgs)
      (apply #'arch-elpa-register-packages clean-pkgs)))
  arch-elpa-package-groups)

;;;###autoload
(defun arch-elpa-register-groups (groups)
  "Register multiple package GROUPS into `arch-elpa-package-groups'.
GROUPS is an alist of `(GROUP . (PKG ...))' or
`(GROUP :policy POLICY :packages (PKG ...))'."
  (dolist (entry groups)
    (cond
     ((and (consp entry) (keywordp (cadr entry)))
      (arch-elpa-register-group
       (car entry)
       (plist-get (cdr entry) :packages)
       (plist-get (cdr entry) :policy)))
     ((consp entry)
      (arch-elpa-register-group
       (car entry)
       (cdr entry)
       (if (arch-elpa--install-group-p (car entry)) 'install 'upgrade)))))
  arch-elpa-package-groups)

(defun arch-elpa--get-upgrade-packages ()
  "Return packages from upgrade list that are in `arch-elpa-packages-list'."
  (seq-filter (lambda (p) (memq p arch-elpa-packages-list))
              arch-elpa-upgrade-packages-list))

;;; Commit Marker Helpers

(defun arch-elpa--valid-commit-p (commit)
  "Return COMMIT when it is a non-empty, committed hash string."
  (and (stringp commit)
       (not (string-empty-p commit))
       (not (equal commit "uncommitted"))
       commit))

(defun arch-elpa--read-installed-commit (pkg)
  "Return cached commit plist (:commit HASH :stream STREAM) for PKG, or nil."
  (when-let* ((desc (and (boundp 'package-alist) (cadr (assq pkg package-alist))))
              ((package-desc-p desc))
              (dir (package-desc-dir desc))
              ((stringp dir))
              (marker (expand-file-name arch-elpa--commit-marker-file dir))
              ((file-readable-p marker)))
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents marker)
          (let ((data (read (current-buffer))))
            (cond
             ((arch-elpa--valid-commit-p data)
              (list :commit data))
             ((and (listp data)
                   (arch-elpa--valid-commit-p (plist-get data :commit)))
              data))))
      (error nil))))

(defun arch-elpa--write-installed-commit (desc commit &optional stream)
  "Record COMMIT and STREAM in DESC's install directory, or remove if nil."
  (when-let* (((package-desc-p desc))
              (dir (package-desc-dir desc))
              ((stringp dir))
              ((file-directory-p dir)))
    (let ((marker (expand-file-name arch-elpa--commit-marker-file dir)))
      (if (arch-elpa--valid-commit-p commit)
          (with-temp-file marker
            (insert (prin1-to-string (list :commit commit :stream stream)) "\n"))
        (when (file-exists-p marker)
          (delete-file marker))))))

(defun arch-elpa--archive-commit (arch-desc)
  "Return the `:commit' extra string from ARCH-DESC, or nil."
  (when (package-desc-p arch-desc)
    (let ((commit (cdr (assq :commit (package-desc-extras arch-desc)))))
      (when (and (stringp commit) (not (string-empty-p commit)))
        commit))))

(defun arch-elpa--commit-matches-p (pkg commit &optional stream)
  "Return non-nil when PKG's installed commit marker matches COMMIT and STREAM."
  (when-let* ((valid (arch-elpa--valid-commit-p commit))
              (cached (arch-elpa--read-installed-commit pkg)))
    (let ((cached-stream (plist-get cached :stream)))
      (and (equal (plist-get cached :commit) valid)
           (or (null stream)
               (null cached-stream)
               (eq cached-stream stream))))))

(defun arch-elpa--reload-previously-loaded (desc)
  "Reload previously loaded features for package DESC when supported."
  (when (and desc (fboundp 'package--reload-previously-loaded))
    (condition-case nil
        (package--reload-previously-loaded desc)
      (error nil))))

;;; Package Maintenance & Cleanup

;;;###autoload
(defun arch-elpa-delete-package-artifacts (pkg)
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

(defun arch-elpa--collect-stale-package-entries (elpa-dir)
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
(defun arch-elpa-clean-stale-packages (&optional no-prompt)
  "Find and remove older, duplicate versions of packages in `package-user-dir'.
Keeps the newest version of each package and prompts to delete older
versions unless NO-PROMPT is non-nil.  Returns count of deleted versions."
  (interactive)
  (require 'package)
  (unless (and (boundp 'package-user-dir)
               (stringp package-user-dir)
               (file-directory-p package-user-dir))
    (user-error "Package directory %s does not exist" package-user-dir))
  (let ((stale-entries (arch-elpa--collect-stale-package-entries package-user-dir))
        (deleted-count 0)
        (delete-all no-prompt))
    (if (null stale-entries)
        (progn
          (message "[arch-elpa] No stale package versions found in %s" package-user-dir)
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
              (message "[arch-elpa] Deleted stale package %s" dir-name)))))
      (when (> deleted-count 0)
        (arch-elpa-schedule-quickstart-refresh))
      (message "[arch-elpa] Finished cleaning: deleted %d stale package version(s)"
               deleted-count)
      deleted-count)))

;;; Load-Path Sync & Reactivation

;;;###autoload
(defun arch-elpa-sync-package-load-paths ()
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
(defun arch-elpa-reactivate-packages ()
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
        (display-warning 'arch-elpa-bootstrap
                         (format "Package reload failures: %S" failures))
      (message "Reactivated packages and reloaded %d files" count))
    failures))

;;; Quickstart Management & Optimization

;;;###autoload
(defun arch-elpa-optimize-quickstart-file (file)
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

(defun arch-elpa--package-quickstart-refresh-optimize (orig-fn &rest args)
  "Optimize quickstart file format and compile bytecode around ORIG-FN with ARGS."
  (require 'bytecomp)
  (let ((real-byte-compile (symbol-function 'byte-compile-file)))
    (cl-letf (((symbol-function 'byte-compile-file)
               (lambda (file)
                 (arch-elpa-optimize-quickstart-file file)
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

(defun arch-elpa--ensure-quickstart-advice ()
  "Install quickstart optimization advice once and strip legacy elpaish advice."
  (advice-remove 'package-quickstart-refresh
                 #'elpaish-install--package-quickstart-refresh-optimize)
  (when (fboundp 'elpaish-install--package-quickstart-refresh-optimize)
    (advice-remove 'package-quickstart-refresh
                   (symbol-function 'elpaish-install--package-quickstart-refresh-optimize)))
  (unless (advice-member-p #'arch-elpa--package-quickstart-refresh-optimize
                           'package-quickstart-refresh)
    (advice-add 'package-quickstart-refresh :around
                #'arch-elpa--package-quickstart-refresh-optimize)))

;;;###autoload
(defun arch-elpa-package-quickstart-stale-p ()
  "Return non-nil when `package-quickstart-file' or its .elc is missing or stale."
  (let ((elc (concat (file-name-sans-extension package-quickstart-file) ".elc")))
    (or (not (file-exists-p package-quickstart-file))
        (not (file-exists-p elc))
        (time-less-p
         (file-attribute-modification-time (file-attributes elc))
         (file-attribute-modification-time (file-attributes package-quickstart-file)))
        (and (file-directory-p package-user-dir)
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
                (directory-files package-user-dir t "\\`[^.]" t)))))))

;;;###autoload
(defun arch-elpa-refresh-package-quickstart (&optional force)
  "Regenerate `package-quickstart-file' and clear the debounce timer.
When FORCE is nil, do nothing unless quickstart file is stale.
Returns non-nil when quickstart was refreshed."
  (interactive "P")
  (setq arch-elpa--quickstart-refresh-timer nil)
  (when (or force (arch-elpa-package-quickstart-stale-p))
    (message "[arch-elpa] %s; refreshing package quickstart"
             (if force "Package changes detected or refresh requested"
               "Package quickstart is stale"))
    (require 'package)
    (arch-elpa--ensure-quickstart-advice)
    (arch-elpa-sync-package-load-paths)
    (package-quickstart-refresh)
    (when (and (fboundp 'native-comp-available-p)
               (native-comp-available-p)
               (boundp 'package-quickstart-file)
               (file-exists-p package-quickstart-file))
      (if (fboundp 'native-compile-async)
          (native-compile-async package-quickstart-file)
        (when (fboundp 'native-compile)
          (native-compile package-quickstart-file))))
    t))

;;;###autoload
(defun arch-elpa-flush-package-quickstart (&optional force)
  "Ensure any pending `package-quickstart-refresh' runs immediately.
When FORCE is non-nil, force refresh even if no debounce timer was pending."
  (when (or force (timerp arch-elpa--quickstart-refresh-timer))
    (when (timerp arch-elpa--quickstart-refresh-timer)
      (cancel-timer arch-elpa--quickstart-refresh-timer)
      (setq arch-elpa--quickstart-refresh-timer nil))
    (arch-elpa-refresh-package-quickstart t)))

;;;###autoload
(defun arch-elpa-schedule-quickstart-refresh (&rest _)
  "Debounce regeneration of `package-quickstart-file' after package operations."
  (if noninteractive
      (arch-elpa-refresh-package-quickstart t)
    (when (timerp arch-elpa--quickstart-refresh-timer)
      (cancel-timer arch-elpa--quickstart-refresh-timer))
    (setq arch-elpa--quickstart-refresh-timer
          (run-with-idle-timer arch-elpa-quickstart-refresh-delay
                               nil
                               (lambda ()
                                 (arch-elpa-refresh-package-quickstart t))))))

(defun arch-elpa--on-bootstrap-finished (results _action)
  "Schedule quickstart refresh when RESULTS include installed or upgraded items."
  (when (seq-some (lambda (result)
                    (memq (plist-get result :status) '(:installed :upgraded)))
                  results)
    (arch-elpa-schedule-quickstart-refresh)))

(defcustom arch-elpa-bootstrap-finished-functions
  (list #'arch-elpa--on-bootstrap-finished)
  "Hook run when package bootstrap or installation completes.
Each function is called with two arguments: RES-LIST (the list of package
result plists) and ACTION (symbol, \\='upgrade or \\='install)."
  :type 'hook
  :group 'arch-elpa-bootstrap)

(defvar arch-elpa--active-cancel-handle nil
  "Cancellation handle function for active async package operation.")

(defvar-local arch-elpa--progress-last-active nil
  "Most recently displayed active stage or package.")

(defvar-local arch-elpa--progress-context nil
  "Context plist for restarting or continuing the current progress operation.")

(defvar-local arch-elpa--progress-step-fn nil
  "Step function for resuming progress execution.")

(defvar-local arch-elpa--progress-control-fn nil
  "Control dispatcher function for mutating active progress execution state.")

(defconst arch-elpa--progress-buffer-name "*Arch ELPA Progress*"
  "Buffer name used for interactive ELPA install and upgrade progress.")

(defun arch-elpa--require-elpaish ()
  "Ensure optional `elpaish' recipe and build functions are loaded."
  (unless (and (fboundp 'elpaish-resolve-recipe)
               (fboundp 'elpaish-build-package))
    (user-error "Local recipe builds require `elpaish'; load `elpaish' and `elpaish-recipes' first")))

(defun arch-elpa--resolve-local-workers (&optional workers)
  "Return effective positive integer worker count for local sprite builds.
WORKERS overrides `arch-elpa-local-workers'.  When neither is set, derives
the limit from `elpaish-parallel-jobs' capped by `sprite-max-count'."
  (let ((explicit (or workers arch-elpa-local-workers)))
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

(defun arch-elpa--resolve-recipe (pkg)
  "Resolve `elpaish-recipe' for PKG when `elpaish' is loaded."
  (when (fboundp 'elpaish-resolve-recipe)
    (elpaish-resolve-recipe pkg)))

(defun arch-elpa--repo-clean-hash (recipe)
  "Return clean Git HEAD hash for RECIPE when `elpaish' is loaded."
  (when (fboundp 'elpaish-repo-clean-hash)
    (elpaish-repo-clean-hash recipe)))

(defun arch-elpa--ensure-recipes-loaded ()
  "Load `elpaish-registry' recipes when `elpaish' is available and empty."
  (arch-elpa--require-elpaish)
  (unless (and (boundp 'elpaish-registry)
               (hash-table-p elpaish-registry)
               (> (hash-table-count elpaish-registry) 0))
    (when (fboundp 'elpaish-load-packages)
      (elpaish-load-packages))))

(defun arch-elpa--installed-version (pkg)
  "Return the installed version of PKG as a string, or \"not installed\"."
  (if-let* ((desc (and (boundp 'package-alist) (cadr (assq pkg package-alist)))))
      (package-version-join (package-desc-version desc))
    "not installed"))

(defun arch-elpa--archive-version (pkg)
  "Return available archive version string for PKG, or nil if unknown."
  (when-let* ((entry (and (boundp 'package-archive-contents)
                          (listp package-archive-contents)
                          (assq pkg package-archive-contents)))
              (desc (cadr entry))
              (ver (and (package-desc-p desc) (package-desc-version desc))))
    (package-version-join ver)))

(defun arch-elpa--package-install-dir (pkg version)
  "Return installed directory path for PKG and VERSION if it exists."
  (when (and (boundp 'package-user-dir)
             (stringp package-user-dir)
             (stringp version)
             (not (string= version "not installed")))
    (let ((dir (expand-file-name (format "%s-%s" pkg version) package-user-dir)))
      (when (file-directory-p dir) dir))))

(defun arch-elpa--version-generation-time (version)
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

(defun arch-elpa--package-previous-timestamps (pkg &optional version-str)
  "Return plist of previous version and timestamps for PKG.
Inspects `package-alist' and `package-user-dir' using VERSION-STR if given."
  (let* ((desc (and (boundp 'package-alist) (cadr (assq pkg package-alist))))
         (ver (or version-str
                  (and (package-desc-p desc)
                       (package-version-join (package-desc-version desc)))
                  (arch-elpa--installed-version pkg)))
         (installed-p (and (stringp ver) (not (string= ver "not installed"))))
         (inst-dir (and installed-p
                        (or (and (package-desc-p desc)
                                 (stringp (package-desc-dir desc))
                                 (file-directory-p (package-desc-dir desc))
                                 (package-desc-dir desc))
                            (arch-elpa--package-install-dir pkg ver))))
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
                     (or (arch-elpa--version-generation-time (or raw-ver ver))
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

(defun arch-elpa--package-up-to-date-p (pkg &optional action stream)
  "Return non-nil when PKG is already up to date for ACTION and STREAM."
  (let ((act (or action 'upgrade)))
    (cond
     ((eq act 'install)
      (package-installed-p pkg))
     ((eq act 'reinstall)
      nil)
     ((eq act 'repo-install)
      (when (package-installed-p pkg)
        (when-let* ((recipe (arch-elpa--resolve-recipe pkg))
                    (clean-hash (arch-elpa--repo-clean-hash recipe)))
          (arch-elpa--commit-matches-p pkg clean-hash stream))))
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
               (arch-commit (arch-elpa--archive-commit arch-desc))
               (cached-commit (plist-get (arch-elpa--read-installed-commit pkg) :commit)))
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

(defun arch-elpa--verify-artifact (artifact recipe)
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

(defun arch-elpa--install-built-artifact (pkg artifact recipe &optional prev-ver clean-hash stream notify)
  "Verify and install ARTIFACT for PKG and RECIPE, caching CLEAN-HASH.
PREV-VER is the prior version string if upgrading.  STREAM is recorded in
the commit marker.  When NOTIFY is non-nil, log installation and run
package-updated hooks.  Returns a result plist with `:desc'."
  (arch-elpa--verify-artifact artifact recipe)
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
    (arch-elpa--write-installed-commit
     desc
     (when (equal clean-hash (arch-elpa--repo-clean-hash recipe))
       clean-hash)
     stream)
    (arch-elpa--reload-previously-loaded desc)
    (when notify
      (message "[arch-elpa] Installed %s (%s)" pkg-name (or new-ver ""))
      (arch-elpa--run-package-updated-hooks
       pkg-sym (if prev-ver 'upgraded 'installed) res))
    res))

(defun arch-elpa--process-repository-package (pkg &optional stream)
  "Build and install single repository package PKG for STREAM.
Returns a result plist with `:status', `:pkg', `:from', `:to', `:desc',
or `:error' on failure."
  (arch-elpa--ensure-recipes-loaded)
  (let* ((pkg-sym (if (symbolp pkg) pkg (intern (format "%s" pkg))))
         (pkg-name (symbol-name pkg-sym))
         (recipe (arch-elpa--resolve-recipe pkg))
         (effective-stream (or stream 'snapshot))
         (prev-desc (and (boundp 'package-alist) (cadr (assq pkg-sym package-alist))))
         (prev-ver (and prev-desc (package-version-join (package-desc-version prev-desc)))))
    (if (null recipe)
        (progn
          (display-warning 'arch-elpa-bootstrap
                           (format "Skipping %s: no recipe found in repository" pkg-name))
          (list :status :failed :pkg pkg-sym :error "No recipe found in repository"))
      (let* ((temp-dir (make-temp-file "arch-elpa-repo-" t))
             (build-dir (expand-file-name "build" temp-dir))
             (clean-hash (arch-elpa--repo-clean-hash recipe))
             (elpaish-sign-packages nil))
        (unwind-protect
            (condition-case err
                (let ((artifact (elpaish-build-package recipe effective-stream build-dir)))
                  (if (not (and artifact (file-exists-p artifact)))
                      (let ((err-msg (or (and (boundp 'elpaish--last-build-error)
                                              elpaish--last-build-error)
                                         "Build produced no artifact")))
                        (display-warning 'arch-elpa-bootstrap
                                         (format "Failed to build %s: %s" pkg-name err-msg)
                                         :error)
                        (list :status :failed :pkg pkg-sym :error err-msg))
                    (arch-elpa--install-built-artifact
                     pkg-sym artifact recipe prev-ver clean-hash effective-stream t)))
              (error
               (display-warning 'arch-elpa-bootstrap
                                (format "Failed %s: %s" pkg-name (error-message-string err))
                                :error)
               (list :status :failed :pkg pkg-sym :error (error-message-string err))))
          (when (file-directory-p temp-dir)
            (delete-directory temp-dir t)))))))

;;; Core Single Package Processor

(defun arch-elpa--process-package (pkg &optional action refresh)
  "Perform single package PKG operation for ACTION.
ACTION may be `upgrade' (default), `install', or `reinstall'.
When REFRESH is non-nil, refresh package archives first."
  (require 'package)
  (unless (bound-and-true-p package-archive-contents)
    (package-initialize))
  (when refresh
    (package-refresh-contents))
  (let* ((act (or action 'upgrade))
         (arch-commit (arch-elpa--archive-commit
                       (and (boundp 'package-archive-contents)
                            (listp package-archive-contents)
                            (cadr (assq pkg package-archive-contents)))))
         (finalize-desc
          (lambda (desc &optional reload)
            (arch-elpa--write-installed-commit desc arch-commit nil)
            (when reload
              (arch-elpa--reload-previously-loaded desc))))
         (install-fresh
          (lambda ()
            (package-install pkg)
            (funcall finalize-desc (cadr (assq pkg package-alist)) t)
            (let ((res (list :status :installed :pkg pkg)))
              (arch-elpa--run-package-updated-hooks pkg 'installed res)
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
               (arch-elpa--run-package-updated-hooks pkg 'upgraded res)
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
                  (arch-elpa--commit-matches-p pkg arch-commit))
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
                       (arch-elpa--run-package-updated-hooks pkg 'upgraded res)
                       res))
                 (user-error (list :status :up-to-date :pkg pkg))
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
                       (arch-elpa--run-package-updated-hooks pkg 'upgraded res)
                       res))
                 (list :status :up-to-date :pkg pkg)))))))
      (error
       (list :status :failed :pkg pkg :error (error-message-string err))))))

;;; Summary & Logging Helpers

(defun arch-elpa--format-duration (seconds)
  "Format duration SECONDS as a concise human-readable string."
  (let ((secs (max 0.0 (or seconds 0.0))))
    (if (>= secs 60.0)
        (format "%dm %.1fs" (/ (truncate secs) 60) (mod secs 60.0))
      (format "%.2fs" secs))))

(defun arch-elpa--log-item-result (idx total pkg res)
  "Emit concise progress message for RES of PKG at IDX of TOTAL."
  (pcase (plist-get res :status)
    (:installed
     (message "[arch-elpa] [%d/%d] Installed %s (activated)" idx total pkg))
    (:upgraded
     (if (and (plist-get res :from) (plist-get res :to))
         (message "[arch-elpa] [%d/%d] Upgraded %s from %s to %s (reloaded)"
                  idx total pkg (plist-get res :from) (plist-get res :to))
       (message "[arch-elpa] [%d/%d] Upgraded %s (reloaded)" idx total pkg)))
    (:failed
     (display-warning 'arch-elpa-bootstrap
                      (format "[%d/%d] Failed %s: %s"
                              idx total pkg (plist-get res :error))
                      :error))
    (_
     (when arch-elpa-verbose
       (message "[arch-elpa] [%d/%d] %s is up to date" idx total pkg)))))

(defun arch-elpa--report-summary (res-list action &optional stats)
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
                     (arch-elpa--format-duration (plist-get stats :wall-time))
                     (arch-elpa--format-duration (plist-get stats :actual-time))
                     (arch-elpa--format-duration (plist-get stats :wait-time))
                     (if (and (plist-member stats :main-time)
                              (plist-member stats :sprite-time))
                         (format " [active: %s, main: %s, sprites: %s]"
                                 (arch-elpa--format-duration (plist-get stats :active-wall-time))
                                 (arch-elpa--format-duration (plist-get stats :main-time))
                                 (arch-elpa--format-duration (plist-get stats :sprite-time)))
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
        (message "[arch-elpa] %s complete: all %d package(s) up to date.%s"
                 op-label up-to-date timing-suffix))
       (failed
        (display-warning 'arch-elpa-bootstrap
                         (format "%s complete: %s.%s"
                                 op-label
                                 (string-join (nreverse parts) ", ")
                                 timing-suffix)))
       (t
        (message "[arch-elpa] %s complete: %s.%s"
                 op-label (string-join (nreverse parts) ", ") timing-suffix))))))

;;; Cooperative Sync & Background Batch Runners

(defun arch-elpa--ensure-archives-initialized (refresh &optional action)
  "Initialize `package.el' and refresh archives for ACTION when REFRESH or empty."
  (unless (bound-and-true-p package-archive-contents)
    (package-initialize))
  (when (or refresh (eq action 'upgrade) (null package-archive-contents))
    (message "[arch-elpa] Refreshing package archive contents...")
    (package-refresh-contents)))

(cl-defun arch-elpa--do-packages (pkgs &key (action 'upgrade) refresh)
  "Perform package operation ACTION for PKGS synchronously.
If REFRESH is non-nil, call `package-refresh-contents' first."
  (let ((target-pkgs (if (eq action 'install)
                         (seq-remove #'package-installed-p pkgs)
                       pkgs)))
    (unless (and (eq action 'install) (null target-pkgs))
      (arch-elpa--ensure-archives-initialized refresh action)
      (let ((results nil)
            (total (length target-pkgs))
            (idx 0))
        (dolist (pkg target-pkgs)
          (cl-incf idx)
          (let ((res (arch-elpa--process-package pkg action nil)))
            (push res results)
            (arch-elpa--log-item-result idx total pkg res)))
        (let ((final-res (nreverse results)))
          (arch-elpa--report-summary final-res action)
          (run-hook-with-args 'arch-elpa-bootstrap-finished-functions final-res action)
          final-res)))))

(defun arch-elpa--remote-eval-form (pkg action parent-user-dir parent-archives refresh)
  "Generate Lisp form for remote sprite execution of PKG with ACTION.
PARENT-USER-DIR and PARENT-ARCHIVES configure the worker environment.
If REFRESH is non-nil, refreshes package contents remotely."
  `(progn
     (eval-when-compile (require 'package))
     (let ((package-user-dir ,parent-user-dir)
           (package-archives ',parent-archives))
       (require 'arch-elpa-bootstrap)
       (arch-elpa--process-package ',pkg ',action ,refresh))))

(defun arch-elpa--on-async-complete (res-list action callback)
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
              (arch-elpa--reload-previously-loaded (cadr (assq pkg package-alist))))
          (error nil))
        (arch-elpa--run-package-updated-hooks
         pkg
         (if (eq (plist-get res :status) :installed) 'installed 'upgraded)
         res))))
  (arch-elpa--report-summary res-list action)
  (run-hook-with-args 'arch-elpa-bootstrap-finished-functions res-list action)
  (when callback (funcall callback res-list)))

(cl-defun arch-elpa--do-packages-async (pkgs &key (action 'upgrade) refresh concurrency delay pool-size callback)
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
                        (arch-elpa--remote-eval-form
                         pkg action parent-user-dir parent-archives refresh))
                      target-pkgs
                      :pool-size pool-size
                      :async t)))
        (message "[arch-elpa] %s %d package(s) asynchronously via sprite pool..."
                 (if (eq action 'install) "Installing" "Bootstrapping")
                 (length target-pkgs))
        (sprite-future-then
         future
         (lambda (res-list)
           (arch-elpa--on-async-complete res-list action callback)))
        (lambda (&optional _)
          (when (and (fboundp 'sprite-future-cancel)
                     (fboundp 'sprite-future-p)
                     (sprite-future-p future))
            (sprite-future-cancel future :user-cancel)))))
     (t
      (arch-elpa--ensure-archives-initialized refresh action)
      (let* ((queue (copy-sequence target-pkgs))
             (total (length queue))
             (idx 0)
             (results nil)
             (step-delay (or delay arch-elpa-yield-delay 0.005))
             (timer nil)
             (cancelled nil)
             (step-fn nil)
             (cancel-fn
              (lambda (&optional _)
                (setq cancelled t)
                (when (timerp timer)
                  (cancel-timer timer)
                  (setq timer nil))
                (setq arch-elpa--active-cancel-handle nil))))
        (setq step-fn
              (lambda ()
                (setq timer nil)
                (unless cancelled
                  (if queue
                      (let* ((pkg (pop queue))
                             (res (arch-elpa--process-package pkg action nil)))
                        (cl-incf idx)
                        (push res results)
                        (arch-elpa--log-item-result idx total pkg res)
                        (setq timer (run-at-time step-delay nil step-fn)))
                    (setq arch-elpa--active-cancel-handle nil)
                    (let ((final-res (nreverse results)))
                      (arch-elpa--report-summary final-res action)
                      (run-hook-with-args 'arch-elpa-bootstrap-finished-functions
                                          final-res action)
                      (when callback (funcall callback final-res)))))))
        (message "[arch-elpa] %s %d package(s) asynchronously..."
                 (if (eq action 'install) "Installing" "Bootstrapping")
                 total)
        (setq arch-elpa--active-cancel-handle cancel-fn)
        (setq timer (run-at-time 0 nil step-fn))
        cancel-fn)))))

;;;###autoload
(defun arch-elpa-cancel ()
  "Cancel any in-flight asynchronous ELPA package operation."
  (interactive)
  (let ((handle arch-elpa--active-cancel-handle))
    (setq arch-elpa--active-cancel-handle nil)
    (when (functionp handle)
      (ignore-errors (funcall handle :cancel)))))

;;; Interactive Progress Mode & Renderer

(defun arch-elpa--icon-string (marker)
  "Return propertized MARKER with a visual icon display property."
  (let ((icon (pcase marker
                ("[x]" "✓ ")
                ("[!]" "✗ ")
                ("[...]" "⏳ ")
                ("[ ]" "○ ")
                ("[-]" "⊘ ")
                (_ nil))))
    (if icon
        (propertize marker 'display icon)
      marker)))

(defun arch-elpa--archives-summary (&optional initial-times refresh-state active-archive)
  "Format string summarizing configured `package-archives'.
INITIAL-TIMES maps archive names to pre-refresh timestamps.  REFRESH-STATE
is the stage marker and ACTIVE-ARCHIVE names the archive being fetched."
  (if (and (boundp 'package-archives) package-archives)
      (let ((lines nil))
        (dolist (archive package-archives)
          (let* ((name (car archive))
                 (archive-dir (and (boundp 'package-user-dir)
                                   (stringp package-user-dir)
                                   (expand-file-name (format "archives/%s" name)
                                                     package-user-dir)))
                 (content-file (and archive-dir
                                    (expand-file-name "archive-contents" archive-dir)))
                 (cur-mtime (when (and content-file (file-exists-p content-file))
                              (format-time-string "%Y-%m-%d %H:%M"
                                                  (file-attribute-modification-time
                                                   (file-attributes content-file)))))
                 (old-mtime (or (cdr (assoc name initial-times)) cur-mtime "not updated"))
                 (new-mtime (or cur-mtime "not updated"))
                 (is-active (equal active-archive name))
                 (marker (cond
                          (is-active "[...]")
                          ((string= refresh-state "[-]") "[-]")
                          ((string= refresh-state "[x]") "[x]")
                          ((string= refresh-state "[...]") "[ ]")
                          (t "[ ]")))
                 (icon (arch-elpa--icon-string marker))
                 (text (cond
                        (is-active
                         (format "  %s %-10s Downloading archive: %s" icon name name))
                        ((string= refresh-state "[-]")
                         (format "  %s %-10s %s" icon name old-mtime))
                        (t
                         (format "  %s %-10s %s -> %s" icon name old-mtime new-mtime)))))
            (push text lines)))
        (concat "Package Archives:\n" (mapconcat #'identity (nreverse lines) "\n") "\n"))
    ""))

(defun arch-elpa--insert-version-link (pkg ver)
  "Insert VER as a Dired button for PKG if installed directory exists."
  (if (and ver (stringp ver) (not (string= ver "not installed")))
      (if-let* ((dir (arch-elpa--package-install-dir pkg ver)))
          (insert-button ver
                         'action (lambda (_) (dired dir))
                         'help-echo (format "Open %s in Dired" dir)
                         'follow-link t)
        (insert ver))
    (insert (or ver ""))))

(defun arch-elpa--package-source (pkg)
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

(defun arch-elpa--reorder-entries (entries)
  "Return ENTRIES reordered with up-to-date packages first and work items last."
  (let ((up-to-date nil)
        (work-items nil))
    (dolist (entry entries)
      (if (plist-get (nth 4 entry) :up-to-date)
          (push entry up-to-date)
        (push entry work-items)))
    (append (nreverse up-to-date) (nreverse work-items))))

(defun arch-elpa--display-progress-buffer (buffer)
  "Display or bury progress BUFFER according to `arch-bury-progress-buffers'."
  (if (bound-and-true-p arch-bury-progress-buffers)
      (bury-buffer buffer)
    (display-buffer buffer)))

(defvar arch-elpa-progress-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'arch-elpa-progress-restart)
    (define-key map (kbd "R") #'arch-elpa-progress-retry-package)
    (define-key map (kbd "c") #'arch-elpa-progress-continue)
    (define-key map (kbd "r") #'arch-elpa-progress-continue)
    (define-key map (kbd "p") #'arch-elpa-progress-toggle-pause)
    (define-key map (kbd "SPC") #'arch-elpa-progress-toggle-pause)
    (define-key map (kbd "P") #'arch-elpa-progress-pause)
    (define-key map (kbd "+") #'arch-elpa-progress-slow-down)
    (define-key map (kbd "=") #'arch-elpa-progress-slow-down)
    (define-key map (kbd ">") #'arch-elpa-progress-slow-down)
    (define-key map (kbd "s") #'arch-elpa-progress-slow-down)
    (define-key map (kbd "-") #'arch-elpa-progress-speed-up)
    (define-key map (kbd "<") #'arch-elpa-progress-speed-up)
    (define-key map (kbd "d") #'arch-elpa-progress-set-delay)
    (define-key map (kbd "i") #'arch-elpa-progress-toggle-confirm)
    (define-key map (kbd "C") #'arch-elpa-progress-toggle-confirm)
    (define-key map (kbd "w") #'arch-elpa-progress-set-workers)
    (define-key map (kbd "C-g") #'arch-elpa-progress-soft-quit)
    (define-key map (kbd "q") #'arch-elpa-progress-quit)
    (define-key map (kbd "x") #'arch-elpa-progress-cancel)
    (define-key map (kbd "k") #'arch-elpa-progress-cancel)
    (define-key map (kbd "m") #'arch-elpa-progress-menu)
    (define-key map (kbd "?") #'arch-elpa-progress-menu)
    map)
  "Keymap for `arch-elpa-progress-mode'.")

;;;###autoload
(define-derived-mode arch-elpa-progress-mode special-mode "Arch-ELPA"
  "Major mode for Arch ELPA package installation and upgrade progress."
  (setq-local truncate-lines t)
  (setq buffer-undo-list t)
  (setq-local revert-buffer-function
              (lambda (_ignore-auto _noconfirm) (arch-elpa-progress-restart)))
  (setq-local mode-line-format
              '(" " mode-line-buffer-identification
                "  [" (:eval (or (and (boundp 'arch-elpa--progress-context)
                                      (plist-get arch-elpa--progress-context :global-state))
                                 "Arch-ELPA"))
                "] "
                mode-line-end-spaces)))

(defun arch-elpa-progress-soft-quit ()
  "Dismiss transient input without canceling the package operation."
  (interactive)
  (message "Operation continues; use x to cancel."))

(defun arch-elpa--progress-query-kill ()
  "Prevent accidental buffer kill during an active ELPA upgrade."
  (if (and (bound-and-true-p arch-elpa--active-cancel-handle)
           (plist-get arch-elpa--progress-context :running))
      (when (yes-or-no-p "An Arch ELPA package operation is in progress; abort? ")
        (arch-elpa-cancel)
        t)
    t))

(defun arch-elpa-progress-quit ()
  "Quit progress window, querying if an operation is active."
  (interactive)
  (if (and (bound-and-true-p arch-elpa--active-cancel-handle)
           (plist-get arch-elpa--progress-context :running))
      (when (yes-or-no-p "An Arch ELPA package operation is in progress; abort? ")
        (arch-elpa-cancel)
        (quit-window))
    (quit-window)))

(defun arch-elpa-progress-cancel ()
  "Cancel the running Arch ELPA package operation."
  (interactive)
  (if (and (bound-and-true-p arch-elpa--active-cancel-handle)
           (plist-get arch-elpa--progress-context :running))
      (when (yes-or-no-p "Cancel current Arch ELPA package operation? ")
        (arch-elpa-cancel)
        (message "[arch-elpa] Operation canceled."))
    (message "[arch-elpa] No active package operation to cancel.")))

(defun arch-elpa-progress-restart (&optional _ignore-auto noconfirm)
  "Restart package operation using stored context.
Ask for confirmation unless NOCONFIRM is non-nil."
  (interactive)
  (if-let* ((ctx arch-elpa--progress-context))
      (when (or noconfirm
                (yes-or-no-p "Restart the Arch ELPA package operation? "))
        (let ((pkgs (plist-get ctx :pkgs))
              (refresh (plist-get ctx :refresh))
              (sync (plist-get ctx :sync))
              (delay (plist-get ctx :delay))
              (callback (plist-get ctx :callback))
              (action (plist-get ctx :action))
              (stream (plist-get ctx :stream))
              (confirm (plist-get ctx :confirm))
              (cleanup (plist-get ctx :cleanup))
              (workers (plist-get ctx :workers))
              (force (plist-get ctx :force)))
          (when (and (bound-and-true-p arch-elpa--active-cancel-handle)
                     (plist-get ctx :running))
            (arch-elpa-cancel))
          (arch-elpa--upgrade-run pkgs refresh sync delay callback action
                                  :stream stream :confirm confirm :cleanup cleanup
                                  :workers workers :force force)))
    (user-error "No previous package operation context found to restart")))

(defun arch-elpa-progress--package-at-point ()
  "Return the package symbol associated with the line at point, or nil."
  (or (get-text-property (point) 'arch-elpa-package)
      (get-text-property (line-beginning-position) 'arch-elpa-package)))

(defun arch-elpa-progress-retry-package (&optional pkg)
  "Retry or reinstall a single package PKG in the progress buffer.
When PKG is nil, uses the package at point or prompts with completion."
  (interactive)
  (let* ((at-point (and (null pkg) (arch-elpa-progress--package-at-point)))
         (ctx arch-elpa--progress-context)
         (entries (when (functionp arch-elpa--progress-control-fn)
                    (funcall arch-elpa--progress-control-fn :list-entries)))
         (target
          (cond
           (pkg (if (symbolp pkg) pkg (intern (format "%s" pkg))))
           (at-point at-point)
           ((null ctx)
            (user-error "No package operation context found"))
           (t
            (let* ((ordered
                    (if entries
                        (append
                         (seq-filter (lambda (e) (string= (nth 1 e) "[!]")) entries)
                         (seq-remove (lambda (e) (string= (nth 1 e) "[!]")) entries))
                      (seq-map (lambda (p) (list p "[ ]" nil nil nil))
                               (plist-get ctx :pkgs))))
                   (table
                    (seq-map (lambda (e)
                               (cons (symbol-name (car e))
                                     (string-trim
                                      (format "%s %s"
                                              (or (nth 1 e) "")
                                              (or (nth 3 e) "")))))
                             ordered)))
              (unless table
                (user-error "No packages available to retry"))
              (let* ((default-pkg (caar table))
                     (choice
                      (annotated-completing-read table
                                                 :prompt "Retry/reinstall package: "
                                                 :default default-pkg
                                                 :require-match t)))
                (intern (string-trim choice))))))))
    (if (functionp arch-elpa--progress-control-fn)
        (funcall arch-elpa--progress-control-fn :retry-package target)
      (unless ctx
        (user-error "No package operation context found"))
      (let* ((action (plist-get ctx :action))
             (retry-act (if (eq action 'repo-install) 'repo-install 'reinstall)))
        (arch-elpa--upgrade-run (list target) nil
                                (plist-get ctx :sync)
                                (plist-get ctx :delay)
                                nil
                                retry-act
                                :stream (plist-get ctx :stream)
                                :confirm (plist-get ctx :confirm)
                                :cleanup (plist-get ctx :cleanup)
                                :workers (plist-get ctx :workers))))))

(defun arch-elpa-progress-pause ()
  "Pause the active Arch ELPA package operation."
  (interactive)
  (if (plist-get arch-elpa--progress-context :running)
      (progn
        (setf (plist-get arch-elpa--progress-context :paused) t)
        (when (functionp arch-elpa--progress-control-fn)
          (funcall arch-elpa--progress-control-fn :pause))
        (message "[arch-elpa] Package operation paused."))
    (message "[arch-elpa] No active package operation to pause.")))

(defun arch-elpa-progress-continue ()
  "Resume or step current package operation immediately."
  (interactive)
  (if (and (or arch-elpa--progress-control-fn arch-elpa--progress-step-fn)
           (plist-get arch-elpa--progress-context :running))
      (progn
        (setf (plist-get arch-elpa--progress-context :paused) nil)
        (message "[arch-elpa] Continuing package operation...")
        (if (functionp arch-elpa--progress-control-fn)
            (funcall arch-elpa--progress-control-fn :resume)
          (funcall arch-elpa--progress-step-fn)))
    (message "[arch-elpa] Operation is not paused or already finished.")))

(defun arch-elpa-progress-toggle-pause ()
  "Toggle pause and resume on the active Arch ELPA package operation."
  (interactive)
  (if (not (plist-get arch-elpa--progress-context :running))
      (message "[arch-elpa] No active package operation.")
    (if (plist-get arch-elpa--progress-context :paused)
        (arch-elpa-progress-continue)
      (arch-elpa-progress-pause))))

(defun arch-elpa-progress-set-delay (delay)
  "Set inter-step yield DELAY (in seconds) for the current operation."
  (interactive
   (list (read-number "Yield delay between steps (seconds): "
                      (or (plist-get arch-elpa--progress-context :delay)
                          arch-elpa-yield-delay
                          0.005))))
  (let ((new-delay (max 0.0 (float delay))))
    (when arch-elpa--progress-context
      (setf (plist-get arch-elpa--progress-context :delay) new-delay))
    (when (functionp arch-elpa--progress-control-fn)
      (funcall arch-elpa--progress-control-fn :set-delay new-delay))
    (message "[arch-elpa] Set inter-step delay to %.3fs." new-delay)
    new-delay))

(defun arch-elpa-progress-slow-down (&optional factor)
  "Increase yield delay between steps, multiplied by FACTOR (default 2.0)."
  (interactive)
  (let* ((cur (or (plist-get arch-elpa--progress-context :delay)
                  arch-elpa-yield-delay
                  0.005))
         (mult (if (numberp factor) (max 1.1 (float factor)) 2.0)))
    (arch-elpa-progress-set-delay (max 0.1 (* cur mult)))))

(defun arch-elpa-progress-speed-up (&optional factor)
  "Decrease yield delay between steps, divided by FACTOR (default 2.0)."
  (interactive)
  (let* ((cur (or (plist-get arch-elpa--progress-context :delay)
                  arch-elpa-yield-delay
                  0.005))
         (div (if (numberp factor) (max 1.1 (float factor)) 2.0))
         (min-delay (min 0.005 (or arch-elpa-yield-delay 0.005))))
    (arch-elpa-progress-set-delay (max min-delay (/ (float cur) div)))))

(defun arch-elpa-progress-toggle-confirm ()
  "Toggle intermediate confirmation prompts for the current operation."
  (interactive)
  (let ((new-val (not (plist-get arch-elpa--progress-context :confirm))))
    (when arch-elpa--progress-context
      (setf (plist-get arch-elpa--progress-context :confirm) new-val))
    (when (functionp arch-elpa--progress-control-fn)
      (funcall arch-elpa--progress-control-fn :set-confirm new-val))
    (message "[arch-elpa] Intermediate confirmation %s."
             (if new-val "enabled" "disabled"))
    new-val))

(defun arch-elpa-progress-set-workers (workers)
  "Set sprite build WORKERS concurrency limit for the current operation."
  (interactive
   (list (read-number "Sprite build workers (1+): "
                      (or (plist-get arch-elpa--progress-context :workers)
                          (arch-elpa--resolve-local-workers)))))
  (let ((new-workers (max 1 (truncate workers))))
    (when arch-elpa--progress-context
      (setf (plist-get arch-elpa--progress-context :workers) new-workers))
    (when (functionp arch-elpa--progress-control-fn)
      (funcall arch-elpa--progress-control-fn :set-workers new-workers))
    (message "[arch-elpa] Set sprite build workers to %d." new-workers)
    new-workers))

(defun arch-elpa-progress-menu ()
  "Action menu for Arch ELPA package progress buffer."
  (interactive)
  (let* ((actions
          '(("Pause / Resume operation" "[p/SPC] Toggle pause state" . arch-elpa-progress-toggle-pause)
            ("Continue / Step operation" "[c/r] Continue from pause or single step" . arch-elpa-progress-continue)
            ("Pause operation" "[P] Immediately pause execution" . arch-elpa-progress-pause)
            ("Slow down execution" "[+/>/s] Increase yield delay" . arch-elpa-progress-slow-down)
            ("Speed up execution" "[-/<] Decrease yield delay" . arch-elpa-progress-speed-up)
            ("Set yield delay" "[d] Set custom yield delay seconds" . arch-elpa-progress-set-delay)
            ("Toggle intermediate confirmation" "[i/C] Step-by-step confirmation" . arch-elpa-progress-toggle-confirm)
            ("Set sprite build workers" "[w] Adjust concurrent sprite builds" . arch-elpa-progress-set-workers)
            ("Toggle reinstall mode" "Force reinstall on subsequent upgrades" . arch-elpa-toggle-reinstall-mode)
            ("Retry / reinstall package" "[R] Reinstall or retry package at point" . arch-elpa-progress-retry-package)
            ("Restart operation" "[g] Restart current package operation" . arch-elpa-progress-restart)
            ("Cancel operation" "[x/k] Cancel package operation" . arch-elpa-progress-cancel)
            ("Install local packages" "Build and install registered recipes" . arch-elpa-install-local-packages)
            ("Clean stale packages" "Remove older duplicate versions" . arch-elpa-clean-stale-packages)
            ("Rebuild local package" "Recompile local recipe directory" . arch-elpa-rebuild-local-package)
            ("Reactivate installed packages" "Reload installed packages in this Emacs" . arch-elpa-reactivate-packages)
            ("Quit progress window" "[q] Dismiss progress window" . arch-elpa-progress-quit)))
         (choice (annotated-completing-read actions :prompt "Arch ELPA Action: "))
         (cmd (if (symbolp choice)
                  choice
                (or (cdr-safe (cdr-safe (assoc choice actions)))
                    (map-elt actions choice)))))
    (when cmd
      (call-interactively cmd))))

(defun arch-elpa--render-progress (buffer entries refresh-state quickstart-state
                                          &optional global-state active-pkg action stats cleanup-state)
  "Render progress ENTRIES and stage states in BUFFER.
REFRESH-STATE and QUICKSTART-STATE are stage markers; GLOBAL-STATE labels
engine status, ACTIVE-PKG marks the active package, ACTION identifies the
operation, STATS provides timing/options, and CLEANUP-STATE labels cleanup."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((inhibit-read-only t)
             (active-pos nil)
             (win (get-buffer-window buffer t))
             (old-point (and win (window-point win)))
             (ctx arch-elpa--progress-context)
             (active-key (or (plist-get ctx :active-archive)
                             active-pkg
                             (and (string= refresh-state "[...]") 'refresh)
                             (and (string= quickstart-state "[...]") 'quickstart)))
             (op-title (pcase action
                         ('install "installation")
                         ('repo-install "repository installation")
                         ('reinstall "reinstallation")
                         (_ "upgrade")))
             (status-lbl (or global-state "Working"))
             (total-count (length entries))
             (utd-count (length (seq-filter (lambda (e) (plist-get (nth 4 e) :up-to-date))
                                            entries)))
             (work-entries (seq-remove (lambda (e) (plist-get (nth 4 e) :up-to-date))
                                       entries))
             (work-total (length work-entries))
             (work-done (length (seq-filter (lambda (e)
                                              (member (nth 1 e) '("[x]" "[!]" "[-]")))
                                            work-entries)))
             (wall-time (or (plist-get stats :wall-time) (plist-get ctx :wall-time) 0.0))
             (actual-time (or (plist-get stats :actual-time) (plist-get ctx :actual-time) 0.0))
             (wait-time (or (plist-get stats :wait-time) (plist-get ctx :wait-time) 0.0))
             (active-wall-time (or (plist-get stats :active-wall-time)
                                   (plist-get ctx :active-wall-time)
                                   (max 0.0 (- wall-time wait-time))))
             (main-time (or (plist-get stats :main-time) (plist-get ctx :main-time) actual-time))
             (sprite-time (or (plist-get stats :sprite-time) (plist-get ctx :sprite-time) 0.0))
             (sprite-times (or (plist-get stats :sprite-times) (plist-get ctx :sprite-times)))
             (cur-delay (or (plist-get stats :delay) (plist-get ctx :delay) arch-elpa-yield-delay 0.005))
             (cur-confirm (if (plist-member stats :confirm)
                              (plist-get stats :confirm)
                            (plist-get ctx :confirm)))
             (cur-workers (if (eq action 'repo-install)
                              (or (plist-get stats :workers) (plist-get ctx :workers) 1)
                            1))
             (active-workers (or (plist-get stats :active-workers) 0)))
        (setq-local header-line-format nil)
        (when (listp ctx)
          (setf (plist-get arch-elpa--progress-context :global-state) status-lbl))
        (erase-buffer)
        (insert (propertize (format "Arch ELPA package %s [%s]\n" op-title status-lbl)
                            'face '(:inherit header-line :weight bold :extend t)))
        (insert "\n")
        (insert (propertize "Duration: " 'face 'bold)
                (format "%s wall (%s actual, %s waiting)\n"
                        (arch-elpa--format-duration wall-time)
                        (arch-elpa--format-duration actual-time)
                        (arch-elpa--format-duration wait-time)))
        (insert (propertize "Threads:  " 'face 'bold)
                (format "%s active | main: %s | sprites: %s%s\n"
                        (arch-elpa--format-duration active-wall-time)
                        (arch-elpa--format-duration main-time)
                        (arch-elpa--format-duration sprite-time)
                        (if sprite-times
                            (format " (%s)"
                                    (mapconcat (lambda (entry)
                                                 (format "%s: %s"
                                                         (car entry)
                                                         (arch-elpa--format-duration (cdr entry))))
                                               sprite-times ", "))
                          "")))
        (insert (propertize "Packages: " 'face 'bold)
                (format "%d total (%d current, %d work item%s: %d done, %d pending)\n"
                        total-count utd-count work-total (if (= work-total 1) "" "s")
                        work-done (max 0 (- work-total work-done))))
        (insert (propertize "Settings: " 'face 'bold)
                (format "delay: %ss | confirm: %s | workers: %d%s\n\n"
                        cur-delay
                        (if cur-confirm "on" "off")
                        cur-workers
                        (if (> active-workers 0) (format " (%d active)" active-workers) "")))
        (dolist (row '((("p/SPC" "pause" 7 7) ("c" "continue" 3 9) ("g" "restart" 3 7))
                       (("+/-" "delay" 7 7) ("d" "set delay" 3 9) ("i" "confirm" 3 7))
                       (("R" "retry" 7 7) ("x" "cancel" 3 9) ("q" "quit" 3 7))
                       (("w" "workers" 7 7) ("?" "menu" 3 9))))
          (insert " ")
          (dolist (cell row)
            (pcase-let ((`(,key ,label ,key-width ,label-width) cell))
              (insert (propertize (string-pad (format "[%s]" key) key-width)
                                  'face 'help-key-binding)
                      "  "
                      (propertize (string-pad label label-width) 'face 'bold)
                      "    ")))
          (insert "\n"))
        (insert "\n")
        (unless (eq action 'repo-install)
          (let ((arch-start (point)))
            (insert (arch-elpa--archives-summary
                     (plist-get ctx :initial-archives)
                     refresh-state
                     (plist-get ctx :active-archive)))
            (when-let* ((active-arch (plist-get ctx :active-archive)))
              (save-excursion
                (goto-char arch-start)
                (when (search-forward (format "Downloading archive: %s" active-arch) nil t)
                  (let ((line-beg (line-beginning-position))
                        (line-end (line-end-position)))
                    (setq active-pos line-beg)
                    (add-face-text-property line-beg line-end 'highlight)))))))
        (dolist (entry entries)
          (let* ((pkg (car entry))
                 (marker (nth 1 entry))
                 (ver (nth 2 entry))
                 (detail (nth 3 entry))
                 (meta (nth 4 entry))
                 (up-to-date-p (plist-get meta :up-to-date))
                 (prev-ver (plist-get meta :prev-version))
                 (to-ver (or (plist-get meta :to) (plist-get meta :target-version)))
                 (pkg-dur (plist-get meta :duration))
                 (sprite-target (plist-get meta :sprite-target))
                 (sprite-dur (plist-get meta :sprite-time))
                 (src (arch-elpa--package-source pkg))
                 (line-beg (point)))
            (insert (format "%s %s: " (arch-elpa--icon-string marker) pkg))
            (arch-elpa--insert-version-link pkg ver)
            (when src (insert (format " [%s]" src)))
            (if up-to-date-p
                (insert " — current")
              (when detail (insert (format " — %s" detail))))
            (let ((has-paren nil))
              (when pkg-dur
                (insert (format " (time: %s" (arch-elpa--format-duration pkg-dur)))
                (setq has-paren t))
              (when sprite-target
                (insert (if has-paren ", " " ("))
                (insert (format "sprite: %s %s"
                                sprite-target
                                (arch-elpa--format-duration (or sprite-dur 0.0))))
                (setq has-paren t))
              (unless up-to-date-p
                (when prev-ver
                  (insert (if has-paren ", " " ("))
                  (insert "prev: ")
                  (arch-elpa--insert-version-link pkg prev-ver)
                  (setq has-paren t))
                (when (and to-ver (not (equal to-ver prev-ver)))
                  (insert (if has-paren ", " " ("))
                  (insert "to: ")
                  (arch-elpa--insert-version-link pkg to-ver)
                  (setq has-paren t)))
              (when has-paren (insert ")")))
            (let ((line-end (point)))
              (insert "\n")
              (put-text-property line-beg (point) 'arch-elpa-package pkg)
              (when up-to-date-p
                (add-face-text-property line-beg line-end 'arch-elpa-up-to-date-face)
                (put-text-property line-beg line-end 'arch-elpa-up-to-date t))
              (when (or (string= marker "[...]") (eq pkg active-pkg))
                (setq active-pos line-beg)
                (put-text-property line-beg (point) 'face 'highlight)))))
        (let ((q-beg (point)))
          (insert (format "%s Rebuild package quickstart\n"
                          (arch-elpa--icon-string quickstart-state)))
          (when (string= quickstart-state "[...]")
            (setq active-pos q-beg)
            (add-face-text-property q-beg (point) 'highlight)))
        (when cleanup-state
          (insert (format "  Clean stale packages: %s\n" cleanup-state)))
        (when (and win (window-live-p win))
          (if active-pos
              (when (not (equal active-key arch-elpa--progress-last-active))
                (set-window-point
                 win
                 (save-excursion
                   (goto-char active-pos)
                   (forward-line (- (round (* 0.6 (window-body-height win)))))
                   (point))))
            (when old-point
              (set-window-point win (min old-point (point-max))))))
        (setq arch-elpa--progress-last-active active-key)))
    (redisplay)))

(defun arch-elpa--rejection-message (reject-val)
  "Return a concise string describing sprite rejection REJECT-VAL."
  (cond
   ((stringp reject-val) reject-val)
   ((and (consp reject-val) (symbolp (car reject-val))
         (get (car reject-val) 'error-conditions))
    (error-message-string reject-val))
   ((consp reject-val) (format "%s" (cdr reject-val)))
   (t (format "%S" reject-val))))

(defun arch-elpa--capture-archive-times ()
  "Capture current archive modification timestamps for progress display."
  (when (and (boundp 'package-archives) package-archives)
    (seq-map
     (lambda (archive)
       (let* ((name (car archive))
              (archive-dir (and (boundp 'package-user-dir)
                                (stringp package-user-dir)
                                (expand-file-name (format "archives/%s" name)
                                                  package-user-dir)))
              (content-file (and archive-dir
                                 (expand-file-name "archive-contents" archive-dir)))
              (mtime (when (and content-file (file-exists-p content-file))
                       (format-time-string "%Y-%m-%d %H:%M"
                                           (file-attribute-modification-time
                                            (file-attributes content-file))))))
         (cons name (or mtime "not updated"))))
     package-archives)))

(cl-defun arch-elpa--upgrade-run (pkgs refresh sync delay callback &optional action
                                       &key stream confirm paused cleanup workers force)
  "Run interactive upgrade/install of PKGS in `*Arch ELPA Progress*'.
REFRESH controls archive refresh, SYNC runs synchronously, DELAY sets
step yield delay, CALLBACK receives result plists, and ACTION is
`upgrade', `install', `reinstall', or `repo-install'.  STREAM, CONFIRM,
PAUSED, CLEANUP, WORKERS, and FORCE configure execution options."
  (ignore cleanup)
  (let* ((buffer (get-buffer-create arch-elpa--progress-buffer-name))
         (act (or action 'upgrade))
         (cur-delay (or delay arch-elpa-yield-delay))
         (cur-confirm (if confirm t arch-elpa-confirm-intermediate))
         (cur-paused paused)
         (cur-workers (arch-elpa--resolve-local-workers workers))
         (cleanup-state "[ ]")
         (entries (seq-map (lambda (pkg)
                             (let* ((ver (arch-elpa--installed-version pkg))
                                    (ts (arch-elpa--package-previous-timestamps pkg ver)))
                               (list pkg "[ ]" ver nil
                                     (append (list :work-item t :up-to-date nil) ts))))
                           pkgs))
         (remaining (copy-sequence pkgs))
         (refresh-state (if refresh "[ ]" "[-]"))
         (quickstart-state "[ ]")
         (global-state (if cur-paused "Paused" "Working"))
         (stage 'refresh)
         (results nil)
         (retry-overrides nil)
         (timer nil)
         (heartbeat nil)
         (step nil)
         (cancel-fn nil)
         (active-builds (make-hash-table :test #'equal))
         (leased-targets nil)
         (idle-targets nil)
         (targets-requested-count 0)
         (targets-initialized nil)
         (start-time (float-time))
         (end-time nil)
         (main-time 0.0)
         (main-work-start nil)
         (active-wall-time 0.0)
         (active-span-start nil)
         (sprite-times (make-hash-table :test #'equal))
         (confirm-wait-time 0.0)
         (begin-main-work
          (lambda (&optional ts)
            (let ((now (or ts (float-time))))
              (unless main-work-start (setq main-work-start now))
              (unless active-span-start (setq active-span-start now))
              now)))
         (end-main-work
          (lambda (&optional ts)
            (let ((now (or ts (float-time))))
              (when main-work-start
                (setq main-time (+ main-time (max 0.0 (- now main-work-start)))
                      main-work-start nil))
              (when (and active-span-start (zerop (map-length active-builds)))
                (setq active-wall-time (+ active-wall-time
                                          (max 0.0 (- now active-span-start)))
                      active-span-start nil))
              now)))
         (record-sprite-time
          (lambda (target elapsed)
            (let ((key (or target "sprite")))
              (setf (map-elt sprite-times key)
                    (+ (or (map-elt sprite-times key) 0.0) (max 0.0 elapsed))))))
         (captured-archives (copy-alist package-archives))
         (captured-priorities (and (boundp 'package-archive-priorities)
                                   (copy-alist package-archive-priorities)))
         (initial-archives (arch-elpa--capture-archive-times))
         (compute-stats
          (lambda ()
            (let* ((now (or end-time (float-time)))
                   (wall (max 0.0 (- now start-time)))
                   (live-main (+ main-time
                                 (if main-work-start (max 0.0 (- now main-work-start)) 0.0)))
                   (live-sprite-alist
                    (let ((tbl (copy-hash-table sprite-times)))
                      (map-do (lambda (_pkg info)
                                (let* ((key (or (plist-get info :target) "sprite"))
                                       (t0 (plist-get info :start-time))
                                       (dt (if t0 (max 0.0 (- now t0)) 0.0)))
                                  (setf (map-elt tbl key) (+ (or (map-elt tbl key) 0.0) dt))))
                              active-builds)
                      (thread-last (map-keys tbl)
                        (seq-sort #'string<)
                        (seq-map (lambda (k) (cons k (map-elt tbl k)))))))
                   (live-sprite-total (seq-reduce (lambda (acc entry) (+ acc (cdr entry)))
                                                  live-sprite-alist 0.0))
                   (live-actual (+ live-main live-sprite-total))
                   (live-active-wall (+ active-wall-time
                                        (if active-span-start
                                            (max 0.0 (- now active-span-start))
                                          0.0)))
                   (wait (max confirm-wait-time (- wall live-active-wall)))
                   (active-wall (max 0.0 (- wall wait)))
                   (active-count (map-length active-builds)))
              (when (buffer-live-p buffer)
                (with-current-buffer buffer
                  (setf (plist-get arch-elpa--progress-context :wall-time) wall
                        (plist-get arch-elpa--progress-context :active-wall-time) active-wall
                        (plist-get arch-elpa--progress-context :actual-time) live-actual
                        (plist-get arch-elpa--progress-context :wait-time) wait
                        (plist-get arch-elpa--progress-context :main-time) live-main
                        (plist-get arch-elpa--progress-context :sprite-time) live-sprite-total
                        (plist-get arch-elpa--progress-context :sprite-times) live-sprite-alist
                        (plist-get arch-elpa--progress-context :delay) cur-delay
                        (plist-get arch-elpa--progress-context :confirm) cur-confirm
                        (plist-get arch-elpa--progress-context :paused) cur-paused
                        (plist-get arch-elpa--progress-context :workers) cur-workers)))
              (list :wall-time wall :active-wall-time active-wall
                    :actual-time live-actual :wait-time wait
                    :main-time live-main :sprite-time live-sprite-total
                    :sprite-times live-sprite-alist :delay cur-delay
                    :confirm cur-confirm :paused cur-paused :cleanup t
                    :workers cur-workers :active-workers active-count))))
         (render (lambda (&optional cur-pkg)
                   (arch-elpa--render-progress
                    buffer entries refresh-state quickstart-state
                    global-state cur-pkg act (funcall compute-stats) cleanup-state)))
         (effective-worker-limit
          (lambda ()
            (cond
             (cur-confirm 1)
             ((and targets-initialized (null leased-targets)) 1)
             (leased-targets (min cur-workers (length leased-targets)))
             (t cur-workers))))
         (compiling-state-label
          (lambda ()
            (let ((n (map-length active-builds)))
              (if (> n 1)
                  (format "Compiling in sprites (%d active)" n)
                "Compiling in sprite"))))
         (schedule-step
          (lambda (&optional delay-override)
            (unless (or sync (eq stage 'done) cur-paused timer)
              (setq timer (run-at-time (or delay-override cur-delay arch-elpa-yield-delay)
                                       nil step)))))
         (ensure-targets
          (lambda ()
            (when (and (not sync)
                       (eq act 'repo-install)
                       (not cur-confirm)
                       (> cur-workers 1)
                       (fboundp 'elpaish-async-acquire-sprite-targets))
              (let ((needed (min cur-workers (+ (length remaining) (map-length active-builds)))))
                (when (and (> needed 1) (> needed targets-requested-count))
                  (setq targets-requested-count needed
                        targets-initialized t)
                  (let ((acquired (condition-case nil
                                      (elpaish-async-acquire-sprite-targets needed)
                                    (error nil))))
                    (dolist (tgt acquired)
                      (unless (member tgt leased-targets)
                        (setq leased-targets (append leased-targets (list tgt)))
                        (unless (seq-some (lambda (info) (equal tgt (plist-get info :target)))
                                          (map-values active-builds))
                          (setq idle-targets (append idle-targets (list tgt)))))))))))))
    (with-current-buffer buffer
      (arch-elpa-progress-mode)
      (setq-local arch-elpa--progress-context
                  (list :pkgs pkgs :refresh refresh :sync sync :delay cur-delay
                        :callback callback :action act :stream stream
                        :confirm cur-confirm :paused cur-paused :cleanup t
                        :workers cur-workers :force force :initial-archives initial-archives
                        :start-time start-time :wall-time 0.0 :active-wall-time 0.0
                        :actual-time 0.0 :wait-time 0.0 :main-time 0.0
                        :sprite-time 0.0 :sprite-times nil :running t
                        :global-state global-state))
      (add-hook 'kill-buffer-query-functions #'arch-elpa--progress-query-kill nil t))
    (funcall render)
    (arch-elpa--display-progress-buffer buffer)
    (setq step
          (lambda ()
            (setq timer nil)
            (let ((package-archives captured-archives)
                  (package-archive-priorities captured-priorities)
                  (is-async-item nil))
              (condition-case err
                  (pcase stage
                    ('refresh
                     (setq global-state "Working"
                           refresh-state (if refresh "[...]" "[-]"))
                     (funcall render)
                     (funcall begin-main-work)
                     (unless (or (eq act 'repo-install)
                                 (bound-and-true-p package-archive-contents))
                       (package-initialize))
                     (when refresh
                       (let ((advice
                              (lambda (original archive file &rest args)
                                (when (equal file "archive-contents")
                                  (with-current-buffer buffer
                                    (setf (plist-get arch-elpa--progress-context :active-archive)
                                          (car archive)))
                                  (funcall render))
                                (unwind-protect
                                    (apply original archive file args)
                                  (with-current-buffer buffer
                                    (setf (plist-get arch-elpa--progress-context :active-archive) nil))
                                  (funcall render)))))
                         (advice-add 'package--download-one-archive :around advice)
                         (unwind-protect (let ((inhibit-quit t) (quit-flag nil))
                                           (package-refresh-contents))
                           (advice-remove 'package--download-one-archive advice))))
                     (dolist (entry entries)
                       (let* ((pkg (car entry))
                              (ver (arch-elpa--installed-version pkg))
                              (ts (arch-elpa--package-previous-timestamps pkg ver))
                              (arch-ver (arch-elpa--archive-version pkg))
                              (utd (and (not force)
                                        (arch-elpa--package-up-to-date-p pkg act stream)))
                              (meta (append (list :up-to-date (and utd t)
                                                  :work-item (not utd)
                                                  :target-version arch-ver)
                                            ts)))
                         (setf (nth 2 entry) ver
                               (nth 4 entry) meta)
                         (when utd
                           (let ((st (if (eq act 'install) :already-installed :up-to-date)))
                             (setf (nth 1 entry) "[x]"
                                   (nth 3 entry) "current")
                             (push (append (list :status st :pkg pkg) ts) results)))))
                     (setq entries (arch-elpa--reorder-entries entries))
                     (setq remaining
                           (thread-last entries
                             (seq-filter (lambda (e) (plist-get (nth 4 e) :work-item)))
                             (seq-map #'car)))
                     (funcall end-main-work)
                     (setq refresh-state (if refresh "[x]" "[-]")
                           stage 'packages
                           global-state (if cur-delay "Yielding" "Working")))
                    ('packages
                     (let ((sprite-async-p (and (not sync)
                                                (eq act 'repo-install)
                                                (fboundp 'elpaish-async-build-package-in-sprite))))
                       (when sprite-async-p
                         (funcall begin-main-work)
                         (funcall ensure-targets))
                       (if sprite-async-p
                           (let ((limit (funcall effective-worker-limit))
                                 (active-count (map-length active-builds)))
                             (cond
                              ((and remaining
                                    (< active-count limit)
                                    (or (null leased-targets) (consp idle-targets)))
                               (let* ((next-pkg (car remaining))
                                      (proceed t))
                                 (when cur-confirm
                                   (funcall end-main-work)
                                   (setq global-state "Waiting for confirmation")
                                   (funcall render next-pkg)
                                   (let ((wait-t0 (float-time)))
                                     (setq proceed
                                           (y-or-n-p
                                            (format "Proceed with repository installation of %s (%d remaining)? "
                                                    next-pkg (length remaining))))
                                     (setq confirm-wait-time (+ confirm-wait-time (- (float-time) wait-t0))))
                                   (when proceed (funcall begin-main-work)))
                                 (if (not proceed)
                                     (progn
                                       (funcall end-main-work)
                                       (setq cur-paused t
                                             global-state "Paused")
                                       (message "[arch-elpa] Paused before %s." next-pkg))
                                   (funcall begin-main-work)
                                   (let* ((pkg (pop remaining))
                                          (entry (assq pkg entries))
                                          (pkg-sym (if (symbolp pkg) pkg (intern (format "%s" pkg))))
                                          (t0 (float-time))
                                          (target (when leased-targets (pop idle-targets)))
                                          (finish-item
                                           (lambda (raw-res &optional schedule-next sprite-target sprite-dur)
                                             (let* ((now (float-time))
                                                    (pkg-dur (- now t0))
                                                    (meta (nth 4 entry))
                                                    (status (plist-get raw-res :status))
                                                    (utd-status (memq status '(:up-to-date :already-installed)))
                                                    (version (or (plist-get raw-res :to)
                                                                 (arch-elpa--installed-version pkg)))
                                                    (res (append raw-res
                                                                 (list :duration pkg-dur
                                                                       :prev-version (plist-get meta :prev-version)
                                                                       :prev-generated (plist-get meta :prev-generated)
                                                                       :prev-local-update (plist-get meta :prev-local-update))
                                                                 (when sprite-target
                                                                   (list :sprite sprite-target
                                                                         :sprite-time sprite-dur)))))
                                               (push res results)
                                               (setf (plist-get meta :duration) pkg-dur)
                                               (when sprite-target
                                                 (setf (plist-get meta :sprite-target) sprite-target
                                                       (plist-get meta :sprite-time) sprite-dur))
                                               (when utd-status
                                                 (setf (plist-get meta :up-to-date) t
                                                       (plist-get meta :work-item) nil))
                                               (setf (nth 1 entry) (if (eq status :failed) "[!]" "[x]")
                                                     (nth 2 entry) version
                                                     (nth 3 entry) (if (eq status :failed)
                                                                       (plist-get res :error)
                                                                     (if utd-status
                                                                         "current"
                                                                       (substring (symbol-name status) 1)))
                                                     (nth 4 entry) meta)
                                               (when utd-status
                                                 (setq entries (arch-elpa--reorder-entries entries)))
                                               (setq global-state
                                                     (cond
                                                      (cur-paused "Paused")
                                                      ((> (map-length active-builds) 0)
                                                       (funcall compiling-state-label))
                                                      ((and remaining cur-delay) "Yielding")
                                                      (t "Working")))
                                               (funcall render pkg)
                                               (funcall end-main-work)
                                               (when (and schedule-next (not (eq stage 'done)) (not cur-paused))
                                                 (when (or remaining (zerop (map-length active-builds)))
                                                   (funcall schedule-step)))))))
                                     (setf (nth 1 entry) "[...]")
                                     (when target (setf (nth 3 entry) (format "building in %s" target)))
                                     (arch-elpa--ensure-recipes-loaded)
                                     (let* ((release-target
                                             (lambda ()
                                               (when (and target (member target leased-targets)
                                                          (not (member target idle-targets)))
                                                 (push target idle-targets))))
                                            (complete-sprite-build
                                             (lambda (sprite-hint handler)
                                               (when-let* ((build-info (map-elt active-builds pkg)))
                                                 (let* ((cb-t0 (float-time))
                                                        (sprite-dur (max 0.0 (- cb-t0 (or (plist-get build-info :start-time) cb-t0))))
                                                        (sprite-key (or target sprite-hint "sprite")))
                                                   (map-delete active-builds pkg)
                                                   (funcall record-sprite-time sprite-key sprite-dur)
                                                   (funcall release-target)
                                                   (unless (eq stage 'done)
                                                     (funcall begin-main-work cb-t0)
                                                     (funcall finish-item (funcall handler) t sprite-key sprite-dur))))))
                                            (recipe (arch-elpa--resolve-recipe pkg)))
                                       (if (null recipe)
                                           (progn
                                             (funcall release-target)
                                             (funcall finish-item
                                                      (list :status :failed :pkg pkg
                                                            :error "No recipe found in repository")))
                                         (let* ((clean-hash (arch-elpa--repo-clean-hash recipe))
                                                (dispatch-t0 (float-time))
                                                (fut (condition-case dispatch-err
                                                         (apply #'elpaish-async-build-package-in-sprite
                                                                (or recipe pkg)
                                                                :stream stream
                                                                (when target (list :sprite target)))
                                                       (error
                                                        (list :status :failed :pkg pkg
                                                              :error (error-message-string dispatch-err))))))
                                           (if (and (fboundp 'sprite-future-p) (sprite-future-p fut)
                                                    (fboundp 'sprite-future-then))
                                               (progn
                                                 (setq is-async-item t)
                                                 (setf (map-elt active-builds pkg)
                                                       (list :future fut :target target
                                                             :start-time dispatch-t0 :entry entry))
                                                 (setq global-state (funcall compiling-state-label))
                                                 (funcall render pkg)
                                                 (funcall end-main-work)
                                                 (sprite-future-then
                                                  fut
                                                  (lambda (build-res)
                                                    (funcall complete-sprite-build
                                                             (plist-get build-res :sprite)
                                                             (lambda ()
                                                               (condition-case install-err
                                                                   (if (eq (plist-get build-res :status) :ok)
                                                                       (progn
                                                                         (setq global-state "Installing in host")
                                                                         (funcall render pkg)
                                                                         (let* ((artifact (plist-get build-res :artifact))
                                                                                (prev-desc (and (boundp 'package-alist)
                                                                                                (cadr (assq pkg-sym package-alist))))
                                                                                (prev-ver (and prev-desc
                                                                                               (package-version-join
                                                                                                (package-desc-version prev-desc)))))
                                                                           (unwind-protect
                                                                               (arch-elpa--install-built-artifact
                                                                                pkg artifact recipe prev-ver clean-hash
                                                                                (or stream 'snapshot) t)
                                                                             (when (and artifact (file-exists-p artifact))
                                                                               (let ((parent-dir (file-name-directory artifact)))
                                                                                 (if (and parent-dir (file-directory-p parent-dir)
                                                                                          (string-match-p "elpaish-sprite-build-" parent-dir))
                                                                                     (delete-directory parent-dir t)
                                                                                   (delete-file artifact)))))))
                                                                     (list :status :failed :pkg pkg
                                                                           :error (or (plist-get build-res :error)
                                                                                      "Build failed in sprite worker")
                                                                           :stage (plist-get build-res :stage)))
                                                                 (error
                                                                  (list :status :failed :pkg pkg
                                                                        :error (error-message-string install-err)))))))
                                                  (lambda (reject-val)
                                                    (funcall complete-sprite-build
                                                             nil
                                                             (lambda ()
                                                               (list :status :failed :pkg pkg
                                                                     :error (arch-elpa--rejection-message reject-val)
                                                                     :stage :sprite-dispatch)))))
                                                 (when (and remaining
                                                            (not cur-paused)
                                                            (not (eq stage 'done))
                                                            (< (map-length active-builds)
                                                               (funcall effective-worker-limit))
                                                            (or (null leased-targets) (consp idle-targets)))
                                                   (funcall schedule-step)))
                                             (funcall release-target)
                                             (funcall finish-item fut)))))))))
                              ((and (null remaining) (zerop (map-length active-builds)))
                               (funcall end-main-work)
                               (setq stage 'quickstart
                                     global-state "Working"))
                              (t
                               (funcall end-main-work)
                               (setq is-async-item t
                                     global-state (if cur-paused "Paused" (funcall compiling-state-label))))))
                         (if remaining
                             (let* ((next-pkg (car remaining))
                                    (proceed t))
                               (when cur-confirm
                                 (setq global-state "Waiting for confirmation")
                                 (funcall render next-pkg)
                                 (let ((wait-t0 (float-time)))
                                   (setq proceed
                                         (y-or-n-p
                                          (format "Proceed with %s of %s (%d remaining)? "
                                                  (pcase act
                                                    ('install "installation")
                                                    ('repo-install "repository installation")
                                                    ('reinstall "reinstallation")
                                                    (_ "upgrade"))
                                                  next-pkg (length remaining))))
                                   (setq confirm-wait-time (+ confirm-wait-time (- (float-time) wait-t0)))))
                               (if (not proceed)
                                   (progn
                                     (setq cur-paused t
                                           global-state "Paused")
                                     (message "[arch-elpa] Paused before %s." next-pkg))
                                 (let* ((pkg (pop remaining))
                                        (entry (assq pkg entries))
                                        (t0 (funcall begin-main-work)))
                                   (setq global-state "Working")
                                   (setf (nth 1 entry) "[...]")
                                   (funcall render pkg)
                                   (let* ((raw-res
                                           (let ((inhibit-quit t) (quit-flag nil))
                                             (if (eq act 'repo-install)
                                                 (arch-elpa--process-repository-package pkg stream)
                                               (let ((eff-act (if (memq pkg retry-overrides)
                                                                  (progn
                                                                    (setq retry-overrides (delq pkg retry-overrides))
                                                                    'reinstall)
                                                                act)))
                                                 (arch-elpa--process-package pkg eff-act nil)))))
                                          (now (float-time))
                                          (pkg-dur (- now t0))
                                          (meta (nth 4 entry))
                                          (status (plist-get raw-res :status))
                                          (utd-status (memq status '(:up-to-date :already-installed)))
                                          (version (or (plist-get raw-res :to)
                                                       (arch-elpa--installed-version pkg)))
                                          (res (append raw-res
                                                       (list :duration pkg-dur
                                                             :prev-version (plist-get meta :prev-version)
                                                             :prev-generated (plist-get meta :prev-generated)
                                                             :prev-local-update (plist-get meta :prev-local-update)))))
                                     (funcall end-main-work now)
                                     (push res results)
                                     (setf (plist-get meta :duration) pkg-dur)
                                     (when utd-status
                                       (setf (plist-get meta :up-to-date) t
                                             (plist-get meta :work-item) nil))
                                     (setf (nth 1 entry) (if (eq status :failed) "[!]" "[x]")
                                           (nth 2 entry) version
                                           (nth 3 entry) (if (eq status :failed)
                                                             (plist-get res :error)
                                                           (if utd-status
                                                               "current"
                                                             (substring (symbol-name status) 1)))
                                           (nth 4 entry) meta)
                                     (when utd-status
                                       (setq entries (arch-elpa--reorder-entries entries)))
                                     (setq global-state (if cur-paused
                                                            "Paused"
                                                          (if (and remaining cur-delay)
                                                              "Yielding"
                                                            "Working")))
                                     (funcall render pkg)))))
                           (setq stage 'quickstart
                                 global-state "Working")))))
                    ('quickstart
                     (setq quickstart-state "[...]"
                           global-state "Working")
                     (funcall render)
                     (funcall begin-main-work)
                     (let* ((final-results (nreverse results))
                            (changed (seq-some (lambda (res)
                                                 (memq (plist-get res :status)
                                                       '(:installed :upgraded)))
                                               final-results))
                            (quickstart-enabled
                             (memq #'arch-elpa--on-bootstrap-finished
                                   arch-elpa-bootstrap-finished-functions))
                            (arch-elpa-bootstrap-finished-functions
                             (remove #'arch-elpa--on-bootstrap-finished
                                     arch-elpa-bootstrap-finished-functions)))
                       (when (and changed quickstart-enabled)
                         (arch-elpa-flush-package-quickstart t))
                       (setq cleanup-state
                             (if changed
                                 (condition-case clean-err
                                     (let ((deleted (arch-elpa-clean-stale-packages t)))
                                       (format "[x] %d legacy package%s cleaned"
                                               deleted (if (= deleted 1) "" "s")))
                                   (error (format "[!] %s" (error-message-string clean-err))))
                               "[x] 0 legacy packages cleaned"))
                       (funcall end-main-work)
                       (setq end-time (float-time))
                       (when (timerp heartbeat)
                         (cancel-timer heartbeat)
                         (setq heartbeat nil))
                       (setq quickstart-state (if (and changed quickstart-enabled) "[x]" "[-]")
                             results final-results
                             stage 'done
                             global-state "Completed"
                             arch-elpa--active-cancel-handle nil)
                       (let ((final-stats (funcall compute-stats)))
                         (with-current-buffer buffer
                           (setf (plist-get arch-elpa--progress-context :running) nil
                                 (plist-get arch-elpa--progress-context :end-time) end-time))
                         (arch-elpa--report-summary results act final-stats)
                         (run-hook-with-args 'arch-elpa-bootstrap-finished-functions results act)
                         (when callback (funcall callback results))))))
                (quit
                 (funcall end-main-work)
                 (setq cur-paused t
                       global-state "Paused")
                 (message "Operation paused; press c to continue."))
                (error
                 (funcall end-main-work)
                 (when (timerp heartbeat)
                   (cancel-timer heartbeat)
                   (setq heartbeat nil))
                 (setq end-time (float-time))
                 (pcase stage
                   ('refresh (setq refresh-state (format "[!] %s" (error-message-string err))))
                   ('quickstart (setq quickstart-state (format "[!] %s" (error-message-string err)))))
                 (unless (eq stage 'done)
                   (setq arch-elpa--active-cancel-handle nil)
                   (with-current-buffer buffer
                     (setf (plist-get arch-elpa--progress-context :running) nil)))
                 (setq stage 'done
                       global-state "Failed")
                 (display-warning 'arch-elpa-bootstrap
                                  (format "%s failed: %s" act (error-message-string err))
                                  :error)
                 (funcall render)
                 (when sync (signal (car err) (cdr err)))))
              (funcall render)
              (unless (or (eq stage 'done) cur-paused is-async-item)
                (funcall schedule-step)))))
    (setq cancel-fn
          (lambda (&optional _)
            (when (timerp timer)
              (cancel-timer timer)
              (setq timer nil))
            (when (timerp heartbeat)
              (cancel-timer heartbeat)
              (setq heartbeat nil))
            (let ((in-flight (map-values active-builds))
                  (cancel-now (float-time)))
              (setq end-time cancel-now)
              (dolist (info in-flight)
                (when-let* ((t0 (plist-get info :start-time)))
                  (funcall record-sprite-time
                           (or (plist-get info :target) "sprite")
                           (max 0.0 (- cancel-now t0)))))
              (clrhash active-builds)
              (funcall end-main-work cancel-now)
              (setq idle-targets (copy-sequence leased-targets)
                    remaining nil
                    stage 'done
                    cur-paused nil
                    global-state "Canceled"
                    arch-elpa--active-cancel-handle nil)
              (dolist (info in-flight)
                (let ((fut (plist-get info :future)))
                  (when (and fut (fboundp 'sprite-future-cancel))
                    (sprite-future-cancel fut :user-cancel)))))
            (with-current-buffer buffer
              (setf (plist-get arch-elpa--progress-context :running) nil
                    (plist-get arch-elpa--progress-context :end-time) end-time))
            (funcall render)
            (message "[arch-elpa] Package operation canceled.")))
    (let ((start-heartbeat
           (lambda ()
             (unless (or sync noninteractive (timerp heartbeat))
               (setq heartbeat
                     (run-at-time
                      1 1
                      (lambda ()
                        (if (and (buffer-live-p buffer)
                                 (buffer-local-value 'arch-elpa--progress-context buffer)
                                 (plist-get (buffer-local-value 'arch-elpa--progress-context buffer) :running))
                            (funcall render)
                          (when (timerp heartbeat)
                            (cancel-timer heartbeat)
                            (setq heartbeat nil))))))))))
      (with-current-buffer buffer
        (setq-local arch-elpa--progress-step-fn step)
        (setq-local arch-elpa--progress-control-fn
                    (lambda (cmd &optional arg)
                      (pcase cmd
                        (:pause
                         (when (timerp timer) (cancel-timer timer) (setq timer nil))
                         (setq cur-paused t
                               global-state "Paused")
                         (funcall render))
                        (:resume
                         (when (timerp timer) (cancel-timer timer) (setq timer nil))
                         (setq cur-paused nil)
                         (if (and (> (map-length active-builds) 0)
                                  (or (null remaining)
                                      (>= (map-length active-builds)
                                          (funcall effective-worker-limit))))
                             (progn
                               (setq global-state (funcall compiling-state-label))
                               (funcall render))
                           (setq global-state "Working")
                           (funcall step)))
                        (:set-delay
                         (setq cur-delay (max 0.0 (float arg)))
                         (when (and timer (not cur-paused) (not (eq stage 'done)))
                           (cancel-timer timer)
                           (setq timer nil)
                           (funcall schedule-step cur-delay))
                         (funcall render))
                        (:set-confirm
                         (setq cur-confirm (and arg t))
                         (funcall render))
                        (:set-workers
                         (setq cur-workers (max 1 (truncate arg)))
                         (when (buffer-live-p buffer)
                           (with-current-buffer buffer
                             (setf (plist-get arch-elpa--progress-context :workers) cur-workers)))
                         (when (and (not (eq stage 'done))
                                    (not cur-paused)
                                    remaining
                                    (< (map-length active-builds) cur-workers))
                           (funcall schedule-step 0))
                         (funcall render))
                        (:list-entries entries)
                        (:retry-package
                         (let* ((target-pkg (if (symbolp arg) arg (intern (format "%s" arg))))
                                (entry (assq target-pkg entries)))
                           (unless entry
                             (user-error "Package %s is not in this progress buffer" target-pkg))
                           (when (or (memq target-pkg remaining)
                                     (map-contains-key active-builds target-pkg))
                             (user-error "Package %s is already queued or running" target-pkg))
                           (when (and (eq stage 'done)
                                      (bound-and-true-p arch-elpa--active-cancel-handle)
                                      (not (eq arch-elpa--active-cancel-handle cancel-fn)))
                             (user-error "Another Arch ELPA package operation is currently running"))
                           (let* ((ver (arch-elpa--installed-version target-pkg))
                                  (ts (arch-elpa--package-previous-timestamps target-pkg ver)))
                             (setf (nth 1 entry) "[ ]"
                                   (nth 2 entry) ver
                                   (nth 3 entry) nil
                                   (nth 4 entry) (append (list :work-item t :up-to-date nil) ts)))
                           (unless (eq act 'repo-install)
                             (cl-pushnew target-pkg retry-overrides))
                           (if (not (eq stage 'done))
                               (progn
                                 (when (eq stage 'quickstart) (setq stage 'packages))
                                 (setq remaining (cons target-pkg remaining))
                                 (funcall render)
                                 (when (and (not cur-paused)
                                            (< (map-length active-builds)
                                               (funcall effective-worker-limit)))
                                   (funcall schedule-step 0)))
                             (setq remaining (list target-pkg)
                                   results nil
                                   idle-targets (copy-sequence leased-targets)
                                   stage 'packages
                                   end-time nil
                                   main-work-start nil
                                   active-span-start nil
                                   cur-paused nil
                                   timer nil
                                   heartbeat nil
                                   quickstart-state "[ ]"
                                   cleanup-state "[ ]"
                                   global-state "Working")
                             (when (buffer-live-p buffer)
                               (with-current-buffer buffer
                                 (setf (plist-get arch-elpa--progress-context :running) t
                                       (plist-get arch-elpa--progress-context :paused) nil
                                       (plist-get arch-elpa--progress-context :end-time) nil)))
                             (funcall render)
                             (if sync
                                 (progn
                                   (while (and (not (eq stage 'done)) (not cur-paused))
                                     (funcall step))
                                   results)
                               (setq arch-elpa--active-cancel-handle cancel-fn)
                               (funcall start-heartbeat)
                               (funcall schedule-step 0)))))
                        (:render (funcall render))))))
      (if sync
          (progn
            (while (and (not (eq stage 'done)) (not cur-paused))
              (funcall step))
            results)
        (unless cur-paused
          (funcall schedule-step 0))
        (funcall start-heartbeat)
        (setq arch-elpa--active-cancel-handle cancel-fn)
        cancel-fn))))

;;; Public Entrypoints

(defun arch-elpa--parse-package-args (args &optional default-refresh)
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
(defun arch-elpa-install-packages (&rest args)
  "Ensure configured or specified ELPA packages in ARGS are installed.
Falls back to `arch-elpa-packages-list', or `elpaish-bootstrap-packages'
when `arch-elpa-packages-list' is nil.  With `:async t', runs quietly in
the background without displaying `*Arch ELPA Progress*'."
  (interactive)
  (let* ((interactive-p (called-interactively-p 'any))
         (opts (arch-elpa--parse-package-args (if interactive-p nil args)))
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
        (apply #'arch-elpa-upgrade-packages
               (append pkgs
                       (list :refresh force-refresh :sync sync
                             :async (if (eq async :unset) t async)
                             :concurrency concurrency :delay delay
                             :pool-size pool-size :callback callback)))
      (when pkgs
        (apply #'arch-elpa-register-packages pkgs))
      (let* ((catalog (or pkgs
                          arch-elpa-packages-list
                          (bound-and-true-p elpaish-bootstrap-packages)))
             (missing (seq-remove #'package-installed-p catalog))
             (is-async (and (eq async t) (not sync))))
        (cond
         ((and (null missing) (not force-refresh))
          (when interactive-p
            (message "[arch-elpa] All %d package(s) are already installed."
                     (length catalog)))
          (when callback (funcall callback nil))
          nil)
         (is-async
          (arch-elpa--do-packages-async
           (if force-refresh catalog missing)
           :action 'install
           :refresh force-refresh
           :concurrency concurrency
           :delay delay
           :pool-size pool-size
           :callback callback))
         ((and interactive-p (not noninteractive))
          (let ((to-install (if force-refresh catalog missing)))
            (arch-elpa--upgrade-run to-install force-refresh sync delay callback 'install)))
         (t
          (arch-elpa--ensure-archives-initialized (or force-refresh missing))
          (let* ((to-install (if force-refresh catalog missing))
                 (results nil)
                 (total (length to-install))
                 (idx 0))
            (dolist (pkg to-install)
              (cl-incf idx)
              (let ((res (arch-elpa--process-package pkg 'install nil)))
                (push res results)
                (arch-elpa--log-item-result idx total pkg res)))
            (let ((final-res (nreverse results)))
              (arch-elpa--report-summary final-res 'install)
              (run-hook-with-args 'arch-elpa-bootstrap-finished-functions final-res 'install)
              (when callback (funcall callback final-res))
              final-res))))))))

;;;###autoload
(defun arch-elpa-upgrade-packages (&rest args)
  "Upgrade on-demand ELPA packages to their latest archive versions.
ARGS accepts package symbols, lists, and keyword options (`:group',
`:sync', `:async', `:refresh', `:force', `:reinstall', `:delay',
`:confirm', `:paused', `:callback')."
  (interactive "P")
  (let* ((interactive-p (called-interactively-p 'any))
         (prefix-arg-val (when interactive-p (car args)))
         (opts (arch-elpa--parse-package-args (if interactive-p nil args) t))
         (pkgs (plist-get opts :pkgs))
         (group (plist-get opts :group))
         (refresh (plist-get opts :refresh))
         (force (or (equal prefix-arg-val '(16))
                    (plist-get opts :force)
                    arch-elpa-reinstall-mode))
         (sync (or (and prefix-arg-val (not (equal prefix-arg-val '(16))))
                   (plist-get opts :sync)))
         (async (let ((a (plist-get opts :async)))
                  (if (eq a :unset) :default a)))
         (delay (plist-get opts :delay))
         (confirm (let ((c (plist-get opts :confirm)))
                    (if (eq c :unset) arch-elpa-confirm-intermediate c)))
         (paused (plist-get opts :paused))
         (callback (plist-get opts :callback)))
    (when group
      (let ((group-pkgs (arch-elpa-get-group-packages group)))
        (unless group-pkgs
          (user-error "Group `%s' not found or has no registered packages" group))
        (setq pkgs (delete-dups (append pkgs group-pkgs)))))
    (when arch-elpa--active-cancel-handle
      (user-error "An Arch ELPA package operation is already running"))
    (when pkgs
      (apply #'arch-elpa-register-upgrade-packages pkgs))
    (let* ((raw-targets (or pkgs (arch-elpa--get-upgrade-packages)))
           (target-pkgs (seq-filter (lambda (p) (memq p arch-elpa-packages-list))
                                    raw-targets))
           (is-sync (or sync (eq async nil))))
      (if (null target-pkgs)
          (progn
            (message "[arch-elpa] No packages configured in `arch-elpa-upgrade-packages-list' to upgrade.")
            (when callback (funcall callback nil))
            nil)
        (arch-elpa--upgrade-run
         target-pkgs refresh is-sync delay callback
         (if force 'reinstall 'upgrade)
         :confirm confirm :paused paused :cleanup t)))))

;;;###autoload
(defun arch-elpa-reinstall-packages (&rest args)
  "Reinstall packages in ARGS (or `arch-elpa-upgrade-packages-list')."
  (interactive "P")
  (if (called-interactively-p 'any)
      (arch-elpa-upgrade-packages :force t :sync (not (null (car args))))
    (apply #'arch-elpa-upgrade-packages (append args '(:force t)))))

;;;###autoload
(defun arch-elpa-upgrade-group (group &optional sync)
  "Upgrade all packages belonging to GROUP.
Interactively, prompt for GROUP among `arch-elpa-package-groups'.
With prefix argument SYNC, run synchronously."
  (interactive
   (let* ((groups (or arch-elpa-package-groups
                      (user-error "No package groups registered")))
          (table (mapcar (lambda (entry)
                           (let* ((g (car entry))
                                  (pol (arch-elpa--group-policy entry))
                                  (pkgs (arch-elpa--group-packages-list entry)))
                             (cons (symbol-name g)
                                   (format "%d packages [%s]" (length pkgs) pol))))
                         groups))
          (choice (annotated-completing-read
                   table :prompt "Upgrade package group: " :require-match t)))
     (list (intern choice) current-prefix-arg)))
  (let ((pkgs (arch-elpa-get-group-packages group)))
    (unless pkgs
      (user-error "Group `%s' has no registered packages" group))
    (arch-elpa-upgrade-packages pkgs :sync (not (null sync)))))

;;;###autoload
(cl-defun arch-elpa-install-local-packages (&optional scope &key stream sync async delay confirm cleanup callback workers force)
  "Build and install packages from local ELPAish recipes into Emacs.
SCOPE may be `installed' (default), `upgrade', `all', a list of package
symbols/strings, or a single symbol/string.  STREAM, SYNC, ASYNC, DELAY,
CONFIRM, CLEANUP, CALLBACK, WORKERS, and FORCE control execution."
  (interactive
   (progn
     (arch-elpa--ensure-recipes-loaded)
     (let* ((installed-pkgs (seq-filter #'arch-elpa--resolve-recipe arch-elpa-packages-list))
            (upgrade-pkgs (seq-filter #'arch-elpa--resolve-recipe
                                      (or (arch-elpa--get-upgrade-packages)
                                          arch-elpa-upgrade-packages-list)))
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
  (arch-elpa--ensure-recipes-loaded)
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
            (seq-filter #'arch-elpa--resolve-recipe
                        (or (arch-elpa--get-upgrade-packages)
                            arch-elpa-upgrade-packages-list)))
           ((eq scope-sym 'installed)
            (seq-filter #'arch-elpa--resolve-recipe arch-elpa-packages-list))
           ((symbolp scope-sym) (list scope-sym))
           (t (seq-filter #'arch-elpa--resolve-recipe arch-elpa-packages-list))))
         (target-pkgs (seq-map (lambda (p) (if (symbolp p) p (intern (format "%s" p))))
                               raw-targets))
         (effective-stream (or stream 'snapshot))
         (is-sync (cond (sync t) (async nil) (t (and noninteractive t)))))
    (if (null target-pkgs)
        (progn
          (display-warning 'arch-elpa-bootstrap
                           (format "No repository package recipes found matching scope '%s'."
                                   scope-sym))
          (when callback (funcall callback nil))
          nil)
      (when (and (not is-sync) arch-elpa--active-cancel-handle)
        (user-error "An Arch ELPA package operation is already running"))
      (let* ((extract-descs
              (lambda (res-list)
                (delq nil (seq-map (lambda (r) (plist-get r :desc)) res-list))))
             (wrapped-cb
              (when callback
                (lambda (res-list)
                  (funcall callback (funcall extract-descs res-list)))))
             (run-res
              (arch-elpa--upgrade-run
               target-pkgs nil is-sync delay wrapped-cb 'repo-install
               :stream effective-stream :confirm confirm
               :cleanup cleanup :workers workers :force force)))
        (if is-sync
            (funcall extract-descs run-res)
          run-res)))))

;;;###autoload
(cl-defun arch-elpa-install-local-package (&optional package &key stream sync async delay confirm cleanup callback workers force)
  "Build and install a PACKAGE (or list) from local ELPAish recipes.
STREAM, SYNC, ASYNC, DELAY, CONFIRM, CLEANUP, CALLBACK, WORKERS, and FORCE
control execution."
  (interactive
   (progn
     (arch-elpa--ensure-recipes-loaded)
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
         (res (arch-elpa-install-local-packages
               targets :stream stream :sync is-sync :async (not is-sync)
               :delay delay :confirm confirm :cleanup cleanup
               :workers workers :force force :callback wrapped-cb)))
    (if is-sync
        (if is-list res
          (or (car res)
              (error "Failed to install repository package: %s" package)))
      res)))

;;;###autoload
(defun arch-elpa-install-local (&optional repository &rest options)
  "Build REPOSITORY and install its package in the current Emacs session.
REPOSITORY may be a local directory, Git URL, `elpaish-recipe', or a scope
symbol (`installed', `upgrade', `all').  OPTIONS are passed to
`elpaish-build-source-artifact' or `arch-elpa-install-local-packages'."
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
      (apply #'arch-elpa-install-local-packages scope options)))
   (t
    (unless (fboundp 'elpaish-build-source-artifact)
      (user-error "Local source builds require `elpaish'; load `elpaish-recipes' first"))
    (let ((temp-dir (make-temp-file "arch-elpa-local-" t)))
      (unwind-protect
          (let* ((built (elpaish-build-source-artifact
                         repository :output-dir temp-dir :stream 'snapshot :options options))
                 (artifact (plist-get built :artifact))
                 (recipe (plist-get built :recipe))
                 (clean-hash (plist-get built :clean-hash))
                 (name (plist-get built :name)))
            (plist-get
             (arch-elpa--install-built-artifact
              (intern name) artifact recipe nil clean-hash 'snapshot nil)
             :desc))
        (when (file-directory-p temp-dir)
          (delete-directory temp-dir t)))))))

;;;###autoload
(defun arch-elpa-upgrade-local (&optional scope &rest options)
  "Build and upgrade local ELPAish repository packages for SCOPE.
SCOPE defaults to `upgrade'; OPTIONS are passed to
`arch-elpa-install-local-packages'.  Interactively, prompt with
`annotated-completing-read' for the scope and execution mode."
  (interactive
   (progn
     (arch-elpa--ensure-recipes-loaded)
     (let* ((upgrade-pkgs (seq-filter #'arch-elpa--resolve-recipe
                                      (or (arch-elpa--get-upgrade-packages)
                                          arch-elpa-upgrade-packages-list)))
            (installed-pkgs (seq-filter #'arch-elpa--resolve-recipe
                                        arch-elpa-packages-list))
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
  (apply #'arch-elpa-install-local-packages (or scope 'upgrade) options))

;;;###autoload
(defun arch-elpa-rebuild-local-package (pkg &optional stream)
  "Rebuild PKG from its local clean Git checkout and reinstall it.
STREAM defaults to `snapshot' (or `elpaish-release-mode')."
  (interactive
   (progn
     (arch-elpa--ensure-recipes-loaded)
     (let* ((pkgs (delete-dups
                   (append (map-keys elpaish-registry)
                           (mapcar #'symbol-name arch-elpa-packages-list))))
            (choice (annotated-completing-read pkgs :prompt "Rebuild local package: ")))
       (list (intern choice)))))
  (arch-elpa--ensure-recipes-loaded)
  (let* ((pkg-sym (if (stringp pkg) (intern pkg) pkg))
         (pkg-name (symbol-name pkg-sym))
         (recipe (or (arch-elpa--resolve-recipe pkg-sym)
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
    (arch-elpa-delete-package-artifacts pkg-name)
    (let* ((clean-hash (arch-elpa--repo-clean-hash recipe))
           (dest-file (elpaish-build-package recipe effective-stream)))
      (unless (and dest-file (file-exists-p dest-file))
        (error "Failed to build package artifact for %s" pkg-name))
      (arch-elpa--install-built-artifact
       pkg-sym dest-file recipe nil clean-hash effective-stream nil)
      (arch-elpa-schedule-quickstart-refresh)
      (message "[arch-elpa] Successfully rebuilt and reinstalled %s from %s"
               pkg-name repo-dir)
      dest-file)))

;;; Programmatic Ops Entrypoint

(defun arch-elpa--ops-upgrade-one (pkg reinstall)
  "Upgrade or reinstall PKG and return a structured ops plist.
When REINSTALL is non-nil, force reinstallation of PKG."
  (let ((old (arch-elpa--installed-version pkg)))
    (condition-case err
        (if reinstall
            (progn
              (if (fboundp 'package-reinstall)
                  (package-reinstall pkg)
                (package-install pkg))
              (list :package (symbol-name pkg)
                    :status "reinstalled"
                    :from (unless (string= old "not installed") old)
                    :to (let ((v (arch-elpa--installed-version pkg)))
                          (unless (string= v "not installed") v))))
          (let ((res (arch-elpa--process-package pkg 'upgrade nil)))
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
(cl-defun arch-elpa-ops-upgrade (&key packages all refresh reinstall async pool-size)
  "Upgrade installed PACKAGES, or all upgradable packages when ALL is non-nil.
REFRESH refreshes archives at most once.  REINSTALL forces reinstallation.
ASYNC runs in the background via `arch-elpa--do-packages-async' with
POOL-SIZE workers and returns immediately.  Returns a structured plist."
  (let* ((start (float-time))
         (to-sym (lambda (x) (if (stringp x) (intern x) x)))
         (names (mapcar to-sym packages))
         (targets (progn
                    (unless (bound-and-true-p package--initialized)
                      (package-initialize))
                    (when (or refresh (null package-archive-contents))
                      (package-refresh-contents))
                    (if (and names (not all))
                        names
                      (seq-remove (lambda (pkg)
                                    (arch-elpa--package-up-to-date-p pkg 'upgrade))
                                  (mapcar #'car package-alist))))))
    (if async
        (progn
          (arch-elpa--do-packages-async
           targets :action 'upgrade :refresh nil :pool-size (or pool-size 4))
          (list :status "started"
                :packages (vconcat (mapcar #'symbol-name targets))))
      (let (upgraded failed (current 0))
        (dolist (pkg targets)
          (let ((res (arch-elpa--ops-upgrade-one pkg reinstall)))
            (pcase (plist-get res :status)
              ((or "upgraded" "installed" "reinstalled") (push res upgraded))
              ("up-to-date" (cl-incf current))
              (_ (push res failed)))))
        (when upgraded
          (arch-elpa-schedule-quickstart-refresh))
        (list :status (if failed "partial_error" "ok")
              :upgraded (vconcat (nreverse upgraded))
              :up_to_date current
              :failed (vconcat (nreverse failed))
              :elapsed_ms (round (* 1000 (- (float-time) start))))))))

(provide 'arch-elpa-bootstrap)

;; Local Variables:
;; package-lint-main-file: "arch.el"
;; End:
;;; arch-elpa-bootstrap.el ends here
