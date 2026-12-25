;;; arch-elp.el --- Package management UI for Emacs Lisp packages -*- lexical-binding: t; -*-
;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (transient "0.4.0") (annotated-completing-read "0.1.0") (yaml "0.5.0") (compat "30.0.0.0"))
;; Keywords: tools, package, arch, elpa
;; URL: https://github.com/tychoish/arch.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; A tabulated-list package manager for ELPA/MELPA packages, mirroring the
;; browsing/search/install/upgrade UX of `arch.el' (persistent package list,
;; ACR-driven search and selection, marks for batch operations) but built
;; directly on `package.el'.  Unlike `arch.el', installs and removals run
;; synchronously in this Emacs process, so there is no compile/progress
;; buffer machinery here; package detail views delegate to the built-in
;; `describe-package' rather than reimplementing one.

;;; Code:

(require 'package)
(require 'seq)
(require 'map)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'annotated-completing-read)
(require 'dashux)
(require 'logx)
(require 'arch)
(require 'arch-elp-bootstrap)
(require 'arch-elp-setup)
(require 'compat)

(declare-function elpaish-recipe-summary "elpaish" (recipe))
(declare-function elpaish-recipe-repository-path "elpaish" (recipe))
(declare-function elpaish-recipe-origin "elpaish" (recipe))
(declare-function elpaish--local-repo-path "elpaish" (recipe))
(defvar elpaish-registry)

(defvar-local arch-elp--view-cached nil
  "Non-nil after this view's scoped package pool has been populated.")

;;; Package info helpers

(defun arch-elp--ensure-initialized ()
  "Ensure `package-alist' and `package-archive-contents' are populated.
This config sets `package-enable-at-startup' to nil and boots via
`package-quickstart' instead, so packages are on `load-path' and active
from startup but `package.el's own bookkeeping tables are never populated
until something asks for them — mirrors what `package-install' does
internally via `package--archives-initialize'."
  (unless package--initialized
    (package-initialize t))
  (unless package-archive-contents
    (condition-case err
        (package-refresh-contents)
      (error (logx-warn :cat 'arch.elp :echo t
                        :msg (format "arch-elp: could not refresh archive contents: %s"
                                     (error-message-string err)))))))

(defun arch-elp--installed-desc (name)
  "Return the active installed `package-desc' for NAME, or nil."
  (car (map-elt package-alist name)))

(defun arch-elp--available-desc (name)
  "Return best available `package-desc' for NAME from archive, or nil."
  (car (map-elt package-archive-contents name)))

(defun arch-elp--upgradeable-p (name)
  "Return non-nil if NAME has an installed version older than available."
  (when-let* ((installed (arch-elp--installed-desc name))
              (available (arch-elp--available-desc name)))
    (version-list-< (package-desc-version installed) (package-desc-version available))))

(defun arch-elp--registry-recipe (name)
  "Return the registered `elpaish-recipe' for NAME when `elpaish' is loaded."
  (when (and (boundp 'elpaish-registry)
             (hash-table-p elpaish-registry))
    (or (map-elt elpaish-registry (symbol-name name))
        (map-elt elpaish-registry name))))

(defun arch-elp--all-names ()
  "Return a sorted list of all known package name symbols.
Union of installed packages, archive packages, and ELPAish registry recipes."
  (arch-elp--ensure-initialized)
  (let ((registry-names
         (when (and (boundp 'elpaish-registry) (hash-table-p elpaish-registry))
           (seq-map (lambda (k) (if (symbolp k) k (intern k)))
                    (map-keys elpaish-registry)))))
    (thread-last (append (map-keys package-alist)
                         (map-keys package-archive-contents)
                         registry-names)
      (delete-dups)
      (seq-sort #'string-lessp))))

(cl-defstruct (arch-elp-pkg (:constructor arch-elp-pkg--make) (:copier nil))
  "Represents an Emacs Lisp package known to `package.el'."
  name                ; symbol
  version             ; string, "-" when unknown
  archive             ; string, e.g. "melpa", "gnu", "builtin", "unknown"
  summary             ; string
  installed-p         ; boolean
  upgradeable-p       ; boolean
  built-in-p          ; boolean — no installed or available desc, but Emacs ships it
  elpaish-recipe-p    ; boolean — registered in `elpaish-registry'
  elpaish-configured-p ; boolean — in `arch-elp-packages-list' or upgrade list
  elpaish-upgrade-p)  ; boolean — in `arch-elp-upgrade-packages-list'

(defun arch-elp--pkg-for-name (name)
  "Build an `arch-elp-pkg' struct for package NAME symbol."
  (let* ((installed (arch-elp--installed-desc name))
         (available (arch-elp--available-desc name))
         (desc (or installed available))
         (recipe (arch-elp--registry-recipe name))
         (archive (cond
                   ((and desc (package-desc-archive desc)))
                   (recipe "elpaish")
                   ((package-built-in-p name) "builtin")
                   (t "unknown")))
         (summary (or (and desc (package-desc-summary desc))
                      (and recipe (fboundp 'elpaish-recipe-summary)
                           (elpaish-recipe-summary recipe))
                      ""))
         (upgrade-tracked (and (memq name arch-elp-upgrade-packages-list) t))
         (configured (and (or upgrade-tracked (memq name arch-elp-packages-list)) t)))
    (arch-elp-pkg--make
     :name name
     :version (if desc (package-version-join (package-desc-version desc)) "-")
     :archive archive
     :summary (or summary "")
     :installed-p (and installed t)
     :upgradeable-p (arch-elp--upgradeable-p name)
     :built-in-p (and (not installed) (not available) (not recipe) (package-built-in-p name) t)
     :elpaish-recipe-p (and recipe t)
     :elpaish-configured-p configured
     :elpaish-upgrade-p upgrade-tracked)))

;;; Tabulated list view

(defconst arch-elp--list-buffer-name "*arch-elp-packages*"
  "Name of the arch-elp package list buffer.")

(defvar-local arch-elp--marked (make-hash-table :test #'equal)
  "Hash table of marked package name symbols in the current arch-elp list buffer.")

(defvar-local arch-elp--filter nil
  "Current filter predicate (arch-elp-pkg → bool), or nil for no filter.")

(defvar-local arch-elp--all-entries nil
  "Full unfiltered tabulated-list entries for the current arch-elp list buffer.")

(defvar-local arch-elp--list-wide t
  "When non-nil, show all known packages; when nil, installed packages only.")

(defun arch-elp--pkg-status (pkg)
  "Return a propertized status string for PKG."
  (cond
   ((arch-elp-pkg-built-in-p pkg) (propertize "built-in" 'face 'arch-face-available))
   ((arch-elp-pkg-installed-p pkg) (propertize "installed" 'face 'arch-face-installed))
   (t (propertize "avail" 'face 'arch-face-available))))

(defun arch-elp--format-archive (pkg)
  "Format Archive column for PKG, surfacing ELPAish recipe provenance."
  (let ((archive (arch-elp-pkg-archive pkg)))
    (if (and (arch-elp-pkg-elpaish-recipe-p pkg)
             (not (equal archive "elpaish")))
        (format "%s [elpaish]" archive)
      archive)))

(defun arch-elp--build-entry (pkg)
  "Build a tabulated-list entry for `arch-elp-pkg' PKG."
  (list pkg
        (vector
         (propertize (symbol-name (arch-elp-pkg-name pkg))
                     'face (if (map-elt arch-elp--marked (arch-elp-pkg-name pkg))
                               'arch-face-pkg-link-marked
                             'arch-face-pkg-link))
         (arch-elp--format-archive pkg)
         (arch-elp--pkg-status pkg)
         (if (arch-elp-pkg-upgradeable-p pkg)
             (propertize (arch-elp-pkg-version pkg) 'face 'arch-face-version-old)
           (arch-elp-pkg-version pkg))
         (arch-elp-pkg-summary pkg))))

(defvar-keymap arch-elp-list-mode-map
  :doc "Keymap for `arch-elp-list-mode'."
  :parent tabulated-list-mode-map
  "i"     #'arch-elp-list-install
  "a"     #'arch-elp-list-actions
  "r"     #'arch-elp-list-remove
  "u"     #'arch-elp-list-upgrade
  "U"     #'arch-elp-list-upgrade-all
  "x u"   #'arch-elp-list-upgrade-marked
  "v i"   #'arch-elp-list-view-installed
  "v u"   #'arch-elp-list-view-upgradeable
  "v t"   #'arch-elp-list-view-tracked
  "v r"   #'arch-elp-list-view-elpaish
  "f"     #'dashux-filter
  "F"     #'arch-elp-list-filter-clear
  "w"     #'arch-elp-list-toggle-wide
  "s"     #'arch-elp-search
  "j"     #'arch-elp-list-find
  "SPC"   #'arch-elp-list-toggle-mark
  "m"     #'arch-elp-list-mark
  "M"     #'arch-elp-list-unmark-all
  "DEL"   #'arch-elp-list-unmark
  "D"     #'arch-elp-search-deps-of-dependents
  "v g"   #'arch-elp-list-view-deps-of-dependents
  "g"     #'arch-elp-list-refresh
  "C"     #'arch-elp-list-refresh-contents
  "RET"   #'arch-elp-list-show-info
  "?"     #'arch-elp-list-menu)

(define-derived-mode arch-elp-list-mode tabulated-list-mode "arch-elp"
  "Major mode for browsing and managing Emacs Lisp packages via `package.el'.

Columns: Name | Archive | Status | Version | Summary
  Status: installed / avail / built-in
  Version: shown in bold red when an upgrade is available

Marks: SPC toggles, m marks, DEL unmarks, M unmarks all.
Marked names appear bold.
Filter: f to set, F to clear.  a for package actions menu.
Wide mode: w toggles all-packages view (installed-only vs installed+available).

\\{arch-elp-list-mode-map}"
  (setq tabulated-list-format
        (vector
         '("Name"     30 t)
         '("Archive"  16 t)
         '("Status"    9 t)
         '("Version"  14 t)
         '("Summary"  44 nil)))
  (setq tabulated-list-sort-key '("Name" . nil))
  (tabulated-list-init-header)
  (setq arch-elp--marked (make-hash-table :test #'equal))
  (dashux-mode 1)
  (let ((map (copy-keymap dashux-mode-map))
        (views (copy-keymap dashux-map)))
    (keymap-set views "i" #'arch-elp-list-view-installed)
    (keymap-set views "u" #'arch-elp-list-view-upgradeable)
    (keymap-set views "t" #'arch-elp-list-view-tracked)
    (keymap-set views "r" #'arch-elp-list-view-elpaish)
    (keymap-set views "g" #'arch-elp-list-view-deps-of-dependents)
    (keymap-set map "v" (cons "views" views))
    (setq-local minor-mode-overriding-map-alist
                (cons (cons 'dashux-mode map) minor-mode-overriding-map-alist))))

(defun arch-elp-list-toggle-wide ()
  "Toggle between installed-only and installed+available package view."
  (interactive)
  (setq arch-elp--list-wide (not arch-elp--list-wide))
  (arch-elp-list-refresh)
  (logx-echo "arch-elp: %s" (if arch-elp--list-wide "showing all packages" "showing installed only")))

(defun arch-elp-list-refresh ()
  "Refresh the arch-elp package list buffer from current package.el state."
  (interactive)
  (arch-depgraph-clear 'elpa)
  (arch-elp--ensure-initialized)
  (let* ((names (if arch-elp--list-wide (arch-elp--all-names) (map-keys package-alist)))
         (pkgs (seq-map #'arch-elp--pkg-for-name names)))
    (setq arch-elp--all-entries (seq-map #'arch-elp--build-entry pkgs))
    (setq arch-elp--view-cached t)
    (if dashux-mode
        (progn
          (setf (dashux-state-scope dashux--current) (list :wide arch-elp--list-wide))
          (arch-elp--view-render dashux--current)
          (dashux--sync-buffer-name))
      (setq tabulated-list-entries
            (if arch-elp--filter
                (seq-filter (lambda (entry) (funcall arch-elp--filter (car entry)))
                            arch-elp--all-entries)
              arch-elp--all-entries))
      (tabulated-list-print t))))

(defun arch-elp-list-refresh-contents ()
  "Refresh archive contents from configured archives, then rebuild the list."
  (interactive)
  (logx-echo "arch-elp: refreshing archive contents...")
  (package-refresh-contents)
  (arch-elp-list-refresh)
  (logx-info :cat 'arch.elp :echo t :msg "arch-elp: archive contents refreshed"))

;;; Dependency analysis & driver graph

(defun arch-elp--installed-third-party-names ()
  "Return list of symbols for third-party packages in `package-user-dir'."
  (arch-elp--ensure-initialized)
  (let ((user-dir (and package-user-dir (file-name-as-directory (expand-file-name package-user-dir))))
        (names nil))
    (dolist (entry package-alist)
      (let* ((name (car entry))
             (desc (cadr entry))
             (dir (and desc (package-desc-dir desc))))
        (when (or (null user-dir)
                  (null dir)
                  (file-in-directory-p dir user-dir)
                  (string-prefix-p user-dir (expand-file-name dir)))
          (push name names))))
    (sort (delete-dups names) (lambda (a b) (string-lessp (symbol-name a) (symbol-name b))))))

(defun arch-elp--package-direct-deps (name)
  "Return direct dependency package symbols for package NAME."
  (when-let* ((desc (or (arch-elp--installed-desc name)
                        (arch-elp--available-desc name)))
              (reqs (package-desc-reqs desc)))
    (thread-last reqs
      (mapcar #'car)
      (seq-remove (lambda (req) (eq req 'emacs)))
      (delete-dups))))

(defun arch-elp-depgraph (&optional force)
  "Return the cached `arch-depgraph' for installed ELPA packages.
When FORCE is non-nil, rebuild the graph from current `package.el' state."
  (arch-depgraph-get
   'elpa
   (lambda ()
     (arch-elp--ensure-initialized)
     (let ((pkgs (arch-elp--installed-third-party-names)))
       (arch-depgraph-build 'elpa pkgs #'arch-elp--package-direct-deps)))
   force))

;;;###autoload
(defun arch-elp-package-dependencies (&optional pkg-name force)
  "Find installed packages and list their dependencies and dependents.
When PKG-NAME is non-nil (symbol or string), return a plist of dependency
analysis for that package:
  (:package               PKG-NAME (symbol)
   :installed-p           boolean
   :dependencies          direct dependencies (list of symbols)
   :dependents            direct dependents (list of symbols)
   :transitive-deps       all recursive dependencies (list of symbols)
   :transitive-dependents all recursive dependents (list of symbols)
   :deps-of-dependents    dependencies of all packages that depend on it
   :zero-dependencies-p   boolean
   :zero-dependents-p     boolean)

When PKG-NAME is nil, return an alist mapping each installed package symbol
to its dependency analysis plist.

When called interactively, prompt for a package using ACR and display its
dependency summary in the echo area (or show info with prefix argument)."
  (interactive
   (list (when current-prefix-arg
           (intern (arch-elp--select-package
                    "Package dependencies: "
                    (seq-map #'arch-elp--pkg-for-name
                             (arch-elp--installed-third-party-names)))))))
  (let* ((graph (arch-elp-depgraph force)))
    (if pkg-name
        (let* ((sym (if (stringp pkg-name) (intern pkg-name) pkg-name))
               (installed-p (and (arch-elp--installed-desc sym) t))
               (deps (arch-depgraph-dependencies graph sym))
               (dependents (arch-depgraph-dependents graph sym))
               (trans-deps (arch-depgraph-dependencies graph sym t))
               (trans-dependents (arch-depgraph-dependents graph sym t))
               (deps-of-deps (arch-depgraph-deps-of-dependents graph sym))
               (result
                (list :package sym
                      :installed-p installed-p
                      :dependencies deps
                      :dependents dependents
                      :transitive-deps trans-deps
                      :transitive-dependents trans-dependents
                      :deps-of-dependents deps-of-deps
                      :zero-dependencies-p (null deps)
                      :zero-dependents-p (null dependents))))
          (when (called-interactively-p 'interactive)
            (logx-echo "%s: %d dependencies, %d dependents, %d deps-of-dependents"
                       sym (length deps) (length dependents) (length deps-of-deps)))
          result)
      (if (called-interactively-p 'interactive)
          (let ((choice (intern (arch-elp--select-package
                                 "Package dependencies: "
                                 (seq-map #'arch-elp--pkg-for-name
                                          (arch-elp--installed-third-party-names))))))
            (arch-elp-show-info choice))
        (mapcar (lambda (name)
                  (cons name (arch-elp-package-dependencies name force)))
                (arch-depgraph-nodes graph))))))

;;; Filter predicates

(defun arch-elp--filter-upgradeable-p (pkg) (arch-elp-pkg-upgradeable-p pkg))
(defun arch-elp--filter-installed-p (pkg)   (arch-elp-pkg-installed-p pkg))
(defun arch-elp--filter-available-p (pkg)   (not (arch-elp-pkg-installed-p pkg)))
(defun arch-elp--filter-built-in-p (pkg)    (arch-elp-pkg-built-in-p pkg))

(defun arch-elp--filter-zero-dependencies-p (pkg)
  "Return non-nil if PKG is installed and has zero dependencies."
  (let* ((name (arch-elp-pkg-name pkg))
         (graph (arch-elp-depgraph)))
    (and (arch-elp-pkg-installed-p pkg)
         (null (arch-depgraph-dependencies graph name)))))

(defun arch-elp--filter-zero-dependents-p (pkg)
  "Return non-nil if PKG is installed and has zero dependents."
  (let* ((name (arch-elp-pkg-name pkg))
         (graph (arch-elp-depgraph)))
    (and (arch-elp-pkg-installed-p pkg)
         (null (arch-depgraph-dependents graph name)))))

(defun arch-elp--filter-tracked-p (pkg)
  "Return non-nil if PKG is registered in the install or upgrade catalog."
  (or (arch-elp-pkg-elpaish-configured-p pkg)
      (let ((name (arch-elp-pkg-name pkg)))
        (or (memq name arch-elp-packages-list)
            (memq name arch-elp-upgrade-packages-list)))))

(defun arch-elp--filter-commit-tracked-p (pkg)
  "Return non-nil if PKG has an installed `.elpaish-commit' marker."
  (and (arch-elp-pkg-installed-p pkg)
       (not (null (arch-elp--read-installed-commit (arch-elp-pkg-name pkg))))))

(defun arch-elp--filter-elpaish-recipe-p (pkg)
  "Return non-nil if PKG has a recipe registered in `elpaish-registry'."
  (or (arch-elp-pkg-elpaish-recipe-p pkg)
      (not (null (arch-elp--registry-recipe (arch-elp-pkg-name pkg))))))

(defconst arch-elp--filter-options
  '(("upgradeable"       arch-elp--filter-upgradeable-p       "has an available upgrade")
    ("installed"         arch-elp--filter-installed-p         "currently installed")
    ("available"         arch-elp--filter-available-p         "available but not installed")
    ("built-in"          arch-elp--filter-built-in-p          "ships with Emacs, no package.el entry")
    ("tracked"           arch-elp--filter-tracked-p           "registered in arch-elp catalog")
    ("commit-tracked"    arch-elp--filter-commit-tracked-p    "has .elpaish-commit marker")
    ("elpaish-recipe"    arch-elp--filter-elpaish-recipe-p    "has recipe in elpaish-registry")
    ("zero-dependencies" arch-elp--filter-zero-dependencies-p "installed with no dependencies (leaf)")
    ("zero-dependents"   arch-elp--filter-zero-dependents-p   "installed with no dependents (top-level)"))
  "Alist of (label predicate-symbol description) for arch-elp-list filters.")

(defun arch-elp-list-filter ()
  "Set a filter on the arch-elp package list via ACR."
  (interactive)
  (dashux-filter))

(defun arch-elp-list-filter-clear ()
  "Remove the active filter and show all packages."
  (interactive)
  (dashux-reset-to-base))

(defun arch-elp-list-set-filter (predicate label)
  "Add the built-in PREDICATE labeled LABEL through the view guard.
Arbitrary closures are unsupported; register a dashux attribute instead."
  (let ((status (car (rassq predicate
                            '((installed . arch-elp--filter-installed-p)
                              (available . arch-elp--filter-available-p)
                              (built-in . arch-elp--filter-built-in-p)
                              (upgradeable . arch-elp--filter-upgradeable-p)
                              (tracked . arch-elp--filter-tracked-p)
                              (commit-tracked . arch-elp--filter-commit-tracked-p)
                              (elpaish-recipe . arch-elp--filter-elpaish-recipe-p)
                              (zero-dependencies . arch-elp--filter-zero-dependencies-p)
                              (zero-dependents . arch-elp--filter-zero-dependents-p))))))
    (unless status (user-error "Unsupported filter %s; register a dashux attribute" label))
    (dashux-add-clause (list 'status '+ status))))

(defun arch-elp-list-view-installed ()
  "Show installed packages in the current list."
  (interactive)
  (dashux-add-clause '(status + installed)))

(defun arch-elp-list-view-upgradeable ()
  "Show upgradeable packages in the current list."
  (interactive)
  (dashux-add-clause '(status + upgradeable)))

(defun arch-elp-list-view-tracked ()
  "Show catalog-tracked packages in the current list."
  (interactive)
  (dashux-add-clause '(status + tracked)))

(defun arch-elp-list-view-elpaish ()
  "Show packages with a recipe in `elpaish-registry'."
  (interactive)
  (dashux-add-clause '(status + elpaish-recipe)))

(defun arch-elp-list-view-zero-dependencies ()
  "Filter the list to installed packages with zero dependencies."
  (interactive)
  (dashux-add-clause '(status + zero-dependencies)))

(defun arch-elp-list-view-zero-dependents ()
  "Filter the list to installed packages with zero dependents."
  (interactive)
  (dashux-add-clause '(status + zero-dependents)))

(defun arch-elp-list-view-deps-of-dependents (&optional target-pkg)
  "Filter the list to show dependencies of dependents of TARGET-PKG."
  (interactive
   (list (if (arch-elp-list--pkg-at-point-p)
             (arch-elp-pkg-name (arch-elp--pkg-at-point))
           (intern (arch-elp--select-package "Package: ")))))
  (dashux-add-clause
   (list 'dep-of '+ (if (stringp target-pkg) (intern target-pkg) target-pkg))))

;;; Package actions

(defun arch-elp--pkg-at-point ()
  "Return arch-elp-pkg at point or signal a user error."
  (or (tabulated-list-get-id)
      (user-error "No package at point")))

(defun arch-elp-list--pkg-at-point-p ()
  "Return non-nil if there is a package at point."
  (tabulated-list-get-id))

(defun arch-elp--select-package (prompt &optional pkgs)
  "ACR-select an elpa package with PROMPT; return selected name or nil.
PKGS restricts the candidate set; defaults to all known packages."
  (let* ((pkgs (or pkgs (seq-map #'arch-elp--pkg-for-name (arch-elp--all-names))))
         (index (map-into (seq-map (lambda (p) (cons (symbol-name (arch-elp-pkg-name p)) p)) pkgs)
                          '(hash-table :test equal))))
    (annotated-completing-read
     (seq-map (lambda (pkg)
                (cons (symbol-name (arch-elp-pkg-name pkg))
                      (format "[%s] %s %s"
                              (arch-elp-pkg-archive pkg)
                              (arch-elp-pkg-version pkg)
                              (arch-elp-pkg-summary pkg))))
              pkgs)
     :prompt prompt
     :require-match t
     :category 'arch-elp-package
     :group-name (lambda (name) (arch-elp-pkg-archive (map-elt index name))))))

;;;###autoload
(defun arch-elp-search ()
  "ACR-search all known elisp packages and show info for the selection."
  (interactive)
  (when-let* ((name (arch-elp--select-package "Search elisp packages: ")))
    (arch-elp-show-info (intern name))))

;;;###autoload
(defun arch-elp-search-deps-of-dependents (&optional target-pkg)
  "ACR-search dependencies of dependents for TARGET-PKG and show info.
If TARGET-PKG is nil, prompt with ACR."
  (interactive
   (list (if (and (derived-mode-p 'arch-elp-list-mode) (arch-elp-list--pkg-at-point-p))
             (arch-elp-pkg-name (arch-elp--pkg-at-point))
           (intern (arch-elp--select-package "Dependencies of dependents for: ")))))
  (let* ((sym (if (stringp target-pkg) (intern target-pkg) target-pkg))
         (graph (arch-elp-depgraph))
         (deps-of-deps (arch-depgraph-deps-of-dependents graph sym)))
    (if (null deps-of-deps)
        (logx-echo "arch-elp: no dependencies of dependents found for %s" sym)
      (let* ((dependents (arch-depgraph-dependents graph sym))
             (table
              (mapcar
               (lambda (dep-sym)
                 (let* ((pkg (arch-elp--pkg-for-name dep-sym))
                        (why (seq-filter (lambda (d)
                                           (memq dep-sym (arch-depgraph-dependencies graph d)))
                                         dependents))
                        (why-str (mapconcat #'symbol-name why ", ")))
                   (cons (symbol-name dep-sym)
                         (format "[%s] %s | required by: %s"
                                 (arch-elp-pkg-archive pkg)
                                 (arch-elp-pkg-version pkg)
                                 why-str))))
               deps-of-deps))
             (selected (annotated-completing-read
                        table
                        :prompt (format "Deps of dependents of %s: " sym)
                        :require-match t
                        :category 'arch-elp-package)))
        (when selected
          (arch-elp-show-info (intern selected)))))))

(defun arch-elp--notify-setup (pkg status)
  "Notify `arch-elp-setup' of PKG lifecycle STATUS."
  (when (fboundp 'arch-elp-setup-handle-package-event)
    (arch-elp-setup-handle-package-event pkg status)))

;;;###autoload
(defun arch-elp-sync-setup (&optional pkg execute)
  "Inspect installed packages with `:elpaish-setup' and stage/run setup.
When PKG is non-nil, inspect only PKG.  With prefix argument EXECUTE, run
the resulting setup plan immediately."
  (interactive
   (list (when (derived-mode-p 'arch-elp-list-mode)
           (when-let* ((pkg (ignore-errors (arch-elp--pkg-at-point))))
             (arch-elp-pkg-name pkg)))
         current-prefix-arg))
  (arch-elp-setup-sync pkg execute))

;;;###autoload
(defun arch-elp-install ()
  "ACR-select and install an elisp package via `package-install'."
  (interactive)
  (let* ((pkgs (seq-remove #'arch-elp-pkg-installed-p
                          (seq-map #'arch-elp--pkg-for-name (arch-elp--all-names))))
         (name (arch-elp--select-package "Install elisp package: " pkgs)))
    (when name
      (let ((sym (intern name)))
        (package-install sym)
        (arch-elp--notify-setup sym 'installed)
        (logx-info :cat 'arch.elp :echo t :msg (format "arch-elp: installed %s" name))))))

(defun arch-elp-list-install ()
  "Install the package at point via `package-install'."
  (interactive)
  (let* ((pkg (arch-elp--pkg-at-point))
         (name (arch-elp-pkg-name pkg)))
    (when (arch-elp-pkg-installed-p pkg)
      (user-error "%s is already installed; use `arch-elp-list-upgrade' instead" name))
    (package-install name)
    (arch-elp--notify-setup name 'installed)
    (arch-elp-list-refresh)
    (logx-info :cat 'arch.elp :echo t :msg (format "arch-elp: installed %s" name))))

(defun arch-elp-list-remove ()
  "Remove the installed package at point via `package-delete'."
  (interactive)
  (let* ((pkg (arch-elp--pkg-at-point))
         (name (arch-elp-pkg-name pkg))
         (desc (or (arch-elp--installed-desc name)
                  (user-error "%s is not installed" name))))
    (when (yes-or-no-p (format "Remove %s? " name))
      (package-delete desc)
      (arch-elp--notify-setup name 'removed)
      (arch-elp-list-refresh)
      (logx-info :cat 'arch.elp :echo t :msg (format "arch-elp: removed %s" name)))))

(defun arch-elp-list-upgrade ()
  "Upgrade the package at point via `package-upgrade'."
  (interactive)
  (let* ((pkg (arch-elp--pkg-at-point))
         (name (arch-elp-pkg-name pkg)))
    (unless (arch-elp-pkg-upgradeable-p pkg)
      (user-error "%s has no available upgrade" name))
    (package-upgrade name)
    (arch-elp--notify-setup name 'upgraded)
    (arch-elp-list-refresh)
    (logx-info :cat 'arch.elp :echo t :msg (format "arch-elp: upgraded %s" name))))

;;;###autoload
(defun arch-elp-list-upgrade-all ()
  "Upgrade all packages with an available upgrade via `arch-elp-bootstrap'."
  (interactive)
  (arch-elp--ensure-initialized)
  (let ((upgradeable (seq-filter #'arch-elp--upgradeable-p (map-keys package-alist)))
        (list-buf (and (derived-mode-p 'arch-elp-list-mode) (current-buffer))))
    (if (null upgradeable)
        (logx-echo "arch-elp: all installed packages are up to date")
      (when (yes-or-no-p (format "Upgrade %d elisp package(s)? " (length upgradeable)))
        (arch-elp--upgrade-run
         upgradeable nil (and noninteractive t) nil
         (lambda (_res)
           (when (buffer-live-p list-buf)
             (with-current-buffer list-buf
               (arch-elp-list-refresh))))
         'upgrade)))))

(defun arch-elp-show-progress ()
  "Switch to the active ELPA `hitl-plan' progress buffer, or resume one."
  (interactive)
  (cond
   ((and arch-elp--active-plan
         (get-buffer (hitl-plan-ui-buffer-name arch-elp--active-plan)))
    (pop-to-buffer (hitl-plan-ui-buffer-name arch-elp--active-plan)))
   (arch-elp--active-plan
    (hitl-plan-review arch-elp--active-plan))
   ((hitl-plan-list nil nil 'arch-elp)
    (hitl-plan-resume nil nil 'arch-elp))
   (t
    (user-error "No Arch ELPA progress buffer is currently open"))))

(defun arch-elp-toggle-quickstart ()
  "Toggle `package-quickstart' and refresh quickstart metadata when enabled."
  (interactive)
  (setq package-quickstart (not (bound-and-true-p package-quickstart)))
  (when package-quickstart
    (arch-elp-refresh-package-quickstart t))
  (logx-info :cat 'arch.elp :echo t
             :msg (format "arch-elp: package-quickstart %s"
                          (if package-quickstart "enabled" "disabled"))))

;;; Package info view

(defconst arch-elp--info-buffer-prefix "*arch-elp-info<"
  "Prefix for arch-elp info buffer names.")

(defun arch-elp--info-buffer-name (pkg-name)
  "Return the buffer name for displaying PKG-NAME info."
  (format "*arch-elp-info<%s>*" pkg-name))

(defvar-local arch-elp--info-package nil
  "Package symbol displayed in the current arch-elp-info buffer.")

(defvar-keymap arch-elp-info-mode-map
  :doc "Keymap for `arch-elp-info-mode'."
  :parent help-mode-map
  "q" #'quit-window
  "d" #'arch-elp-info-describe-package
  "D" #'arch-elp-info-search-deps-of-dependents
  "i" #'arch-elp-info-install
  "r" #'arch-elp-info-remove
  "u" #'arch-elp-info-upgrade
  "s" #'arch-elp-search
  "l" #'arch-elp-list
  "?" #'arch-elp-info-menu)

(define-derived-mode arch-elp-info-mode special-mode "arch-elp-info"
  "Major mode for viewing detailed package information in arch-elp.

\\{arch-elp-info-mode-map}"
  (setq-local revert-buffer-function
              (lambda (_ignore-auto _noconfirm)
                (when arch-elp--info-package
                  (arch-elp-show-info arch-elp--info-package)))))

(defun arch-elp-info-describe-package ()
  "Show built-in `describe-package' for the current package."
  (interactive)
  (when arch-elp--info-package
    (describe-package arch-elp--info-package)))

(defun arch-elp-info-search-deps-of-dependents ()
  "Search dependencies of dependents for the current package."
  (interactive)
  (when arch-elp--info-package
    (arch-elp-search-deps-of-dependents arch-elp--info-package)))

(defun arch-elp-info-install ()
  "Install the current package via `package-install'."
  (interactive)
  (when arch-elp--info-package
    (package-install arch-elp--info-package)
    (arch-elp--notify-setup arch-elp--info-package 'installed)
    (arch-depgraph-clear 'elpa)
    (arch-elp-show-info arch-elp--info-package)
    (logx-info :cat 'arch.elp :echo t
               :msg (format "arch-elp: installed %s" arch-elp--info-package))))

(defun arch-elp-info-remove ()
  "Remove the current package via `package-delete'."
  (interactive)
  (when arch-elp--info-package
    (if-let* ((desc (arch-elp--installed-desc arch-elp--info-package)))
        (when (yes-or-no-p (format "Remove %s? " arch-elp--info-package))
          (package-delete desc)
          (arch-elp--notify-setup arch-elp--info-package 'removed)
          (arch-depgraph-clear 'elpa)
          (arch-elp-show-info arch-elp--info-package)
          (logx-info :cat 'arch.elp :echo t
                     :msg (format "arch-elp: removed %s" arch-elp--info-package)))
      (user-error "%s is not installed" arch-elp--info-package))))

(defun arch-elp-info-upgrade ()
  "Upgrade the current package via `package-upgrade'."
  (interactive)
  (when arch-elp--info-package
    (if (arch-elp--upgradeable-p arch-elp--info-package)
        (progn
          (package-upgrade arch-elp--info-package)
          (arch-elp--notify-setup arch-elp--info-package 'upgraded)
          (arch-depgraph-clear 'elpa)
          (arch-elp-show-info arch-elp--info-package)
          (logx-info :cat 'arch.elp :echo t
                     :msg (format "arch-elp: upgraded %s" arch-elp--info-package)))
      (user-error "%s has no available upgrade" arch-elp--info-package))))

(transient-define-prefix arch-elp-info-menu ()
  "Actions for the arch-elp info buffer."
  [["Actions"
    ("d"  "Describe (help)"     arch-elp-info-describe-package)
    ("D"  "Deps of dependents"  arch-elp-info-search-deps-of-dependents)
    ("i"  "Install"             arch-elp-info-install)
    ("r"  "Remove"              arch-elp-info-remove)
    ("u"  "Upgrade"             arch-elp-info-upgrade)
    ("S"  "Sync setup"          (lambda () (interactive)
                                  (arch-elp-sync-setup arch-elp--info-package)))]
   ["Navigation"
    ("s"  "Search packages"     arch-elp-search)
    ("l"  "Package list"        arch-elp-list)
    ("q"  "Quit"                quit-window)]])

(defun arch-elp--render-pkg-button (pkg-sym)
  "Insert a clickable button for PKG-SYM that opens its info buffer."
  (let ((name-str (symbol-name pkg-sym)))
    (insert-text-button name-str
                        'action (lambda (_b) (arch-elp-show-info pkg-sym))
                        'follow-link t
                        'face 'arch-face-pkg-link
                        'help-echo (format "mouse-1: show info for %s" name-str))))

(defun arch-elp--insert-pkg-list (key pkg-symbols)
  "Insert YAML KEY with clickable buttons for each symbol in PKG-SYMBOLS."
  (insert (arch--yaml-key-str key) "\n")
  (if (null pkg-symbols)
      (insert "  - None\n")
    (dolist (sym pkg-symbols)
      (insert "  - ")
      (arch-elp--render-pkg-button sym)
      (insert "\n"))))

;;;###autoload
(defun arch-elp-show-info (pkg-name)
  "Display detailed info for PKG-NAME in an arch-elp info buffer."
  (interactive
   (list (intern (arch-elp--select-package "Package info: "))))
  (arch-elp--ensure-initialized)
  (let* ((sym (if (stringp pkg-name) (intern pkg-name) pkg-name))
         (pkg (arch-elp--pkg-for-name sym))
         (desc (or (arch-elp--installed-desc sym)
                   (arch-elp--available-desc sym)))
         (dep-info (arch-elp-package-dependencies sym))
         (buf-name (arch-elp--info-buffer-name sym)))
    (with-current-buffer (get-buffer-create buf-name)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (arch-elp-info-mode)
        (setq arch-elp--info-package sym)
        (arch--yaml-insert-pair "name" (symbol-name sym))
        (arch--yaml-insert-pair "version" (arch-elp-pkg-version pkg))
        (arch--yaml-insert-pair "archive" (arch-elp-pkg-archive pkg))
        (arch--yaml-insert-pair "status" (if (arch-elp-pkg-installed-p pkg) "installed" "available"))
        (when-let* ((summary (arch-elp-pkg-summary pkg))
                    ((not (string-empty-p summary))))
          (arch--yaml-insert-pair "summary" summary))
        (when-let* ((desc desc)
                    (extras (package-desc-extras desc))
                    (url (or (alist-get :url extras) (alist-get 'url extras))))
          (arch--yaml-insert-url "url" (format "%s" url)))
        (when-let* ((inst-desc (arch-elp--installed-desc sym))
                    (dir (package-desc-dir inst-desc)))
          (arch--yaml-insert-pair "directory" dir))
        (when-let* ((commit-info (arch-elp--read-installed-commit sym))
                    (commit (plist-get commit-info :commit)))
          (arch--yaml-insert-pair "commit" commit)
          (when-let* ((stream (plist-get commit-info :stream)))
            (arch--yaml-insert-pair "commit-stream" (symbol-name stream))))
        (let ((in-upgrade (memq sym arch-elp-upgrade-packages-list))
              (in-install (memq sym arch-elp-packages-list))
              (groups (delq nil
                            (mapcar (lambda (entry)
                                      (when (memq sym (arch-elp--group-packages-list entry))
                                        (symbol-name (car entry))))
                                    arch-elp-package-groups))))
          (when (or in-upgrade in-install)
            (arch--yaml-insert-pair "catalog" (if in-upgrade "upgrade" "install")))
          (when groups
            (arch--yaml-insert-pair "groups" (string-join groups ", "))))
        (when-let* ((recipe (arch-elp--registry-recipe sym)))
          (arch--yaml-insert-pair "elpaish-recipe" "true")
          (when-let* ((src (or (and (fboundp 'elpaish--local-repo-path)
                                    (elpaish--local-repo-path recipe))
                               (and (fboundp 'elpaish-recipe-repository-path)
                                    (elpaish-recipe-repository-path recipe)))))
            (arch--yaml-insert-pair "elpaish-source" src))
          (when-let* ((origin (and (fboundp 'elpaish-recipe-origin)
                                   (elpaish-recipe-origin recipe))))
            (arch--yaml-insert-pair "elpaish-origin" (format "%s" origin))))
        (arch-elp--insert-pkg-list "depends-on" (plist-get dep-info :dependencies))
        (arch-elp--insert-pkg-list "required-by" (plist-get dep-info :dependents))
        (arch-elp--insert-pkg-list "deps-of-dependents" (plist-get dep-info :deps-of-dependents))
        (arch--yaml-insert-pair "zero-dependencies" (if (plist-get dep-info :zero-dependencies-p) "true" "false"))
        (arch--yaml-insert-pair "zero-dependents" (if (plist-get dep-info :zero-dependents-p) "true" "false"))
        (goto-char (point-min)))
      (pop-to-buffer (current-buffer)))))

(defun arch-elp-list-show-info ()
  "Show package info for the entry at point via `arch-elp-show-info'."
  (interactive)
  (arch-elp-show-info (arch-elp-pkg-name (arch-elp--pkg-at-point))))

(defun arch-elp-list-find ()
  "Jump to a package in the current list using ACR."
  (interactive)
  (let* ((pkg-index (map-into
                     (seq-map (lambda (e) (cons (symbol-name (arch-elp-pkg-name (car e))) (car e)))
                              tabulated-list-entries)
                     '(hash-table :test equal)))
         (candidates
          (seq-map (lambda (e)
                     (let* ((pkg (car e))
                            (name (symbol-name (arch-elp-pkg-name pkg))))
                       (cons name
                             (format "[%s] %s %s"
                                     (arch-elp-pkg-archive pkg)
                                     (arch-elp-pkg-version pkg)
                                     (arch-elp-pkg-summary pkg)))))
                   tabulated-list-entries))
         (name (annotated-completing-read
                candidates
                :prompt "Jump to package: "
                :require-match t
                :category 'arch-elp-package
                :group-name (lambda (n) (arch-elp-pkg-archive (map-elt pkg-index n))))))
    (when name
      (goto-char (point-min))
      (while (and (not (eobp))
                  (not (equal (when-let* ((pkg (tabulated-list-get-id)))
                                (symbol-name (arch-elp-pkg-name pkg)))
                              name)))
        (forward-line 1)))))

;;; Marks & batch operations

(defun arch-elp-list-toggle-mark ()
  "Toggle mark on the package at point without moving point."
  (interactive)
  (when-let* ((pkg (tabulated-list-get-id))
              (name (arch-elp-pkg-name pkg)))
    (if (map-elt arch-elp--marked name)
        (map-delete arch-elp--marked name)
      (setf (map-elt arch-elp--marked name) t))
    (tabulated-list-set-col 0
      (propertize (symbol-name name)
                  'face (if (map-elt arch-elp--marked name)
                            'arch-face-pkg-link-marked
                          'arch-face-pkg-link))
      t)))

(defun arch-elp-list-mark ()
  "Mark the package at point and advance to the next line."
  (interactive)
  (when-let* ((pkg (tabulated-list-get-id)))
    (setf (map-elt arch-elp--marked (arch-elp-pkg-name pkg)) t)
    (tabulated-list-set-col 0
      (propertize (symbol-name (arch-elp-pkg-name pkg)) 'face 'arch-face-pkg-link-marked)
      t)
    (forward-line 1)))

(defun arch-elp-list-unmark ()
  "Unmark the package at point and move to the previous line."
  (interactive)
  (when-let* ((pkg (tabulated-list-get-id)))
    (map-delete arch-elp--marked (arch-elp-pkg-name pkg))
    (tabulated-list-set-col 0
      (propertize (symbol-name (arch-elp-pkg-name pkg)) 'face 'arch-face-pkg-link)
      t)
    (forward-line -1)))

(defun arch-elp-list-unmark-all ()
  "Unmark all packages in the list."
  (interactive)
  (clrhash arch-elp--marked)
  (tabulated-list-print t))

(defun arch-elp-list-install-marked ()
  "Install all marked packages via `arch-elp' `hitl-plan'."
  (interactive)
  (let ((names (or (map-keys arch-elp--marked) (user-error "No packages marked")))
        (list-buf (and (derived-mode-p 'arch-elp-list-mode) (current-buffer))))
    (when (yes-or-no-p (format "Install %d marked packages? " (length names)))
      (arch-elp--upgrade-run
       names nil (and noninteractive t) nil
       (lambda (_res)
         (when (buffer-live-p list-buf)
           (with-current-buffer list-buf
             (clrhash arch-elp--marked)
             (arch-elp-list-refresh))))
       'install))))

(defun arch-elp-list-remove-marked ()
  "Remove all marked, installed packages via `arch-elp' `hitl-plan'."
  (interactive)
  (let ((names (or (map-keys arch-elp--marked) (user-error "No packages marked")))
        (list-buf (and (derived-mode-p 'arch-elp-list-mode) (current-buffer))))
    (when (yes-or-no-p (format "Remove %d marked packages? " (length names)))
      (arch-elp--upgrade-run
       names nil (and noninteractive t) nil
       (lambda (_res)
         (when (buffer-live-p list-buf)
           (with-current-buffer list-buf
             (clrhash arch-elp--marked)
             (arch-elp-list-refresh))))
       'remove))))

(defun arch-elp-list-upgrade-marked ()
  "Upgrade all marked packages via `arch-elp-bootstrap'."
  (interactive)
  (let ((names (or (map-keys arch-elp--marked) (user-error "No packages marked")))
        (list-buf (and (derived-mode-p 'arch-elp-list-mode) (current-buffer))))
    (when (yes-or-no-p (format "Upgrade %d marked packages? " (length names)))
      (arch-elp--upgrade-run
       names nil (and noninteractive t) nil
       (lambda (_res)
         (when (buffer-live-p list-buf)
           (with-current-buffer list-buf
             (clrhash arch-elp--marked)
             (arch-elp-list-refresh))))
       'upgrade))))

(defun arch-elp-list-actions ()
  "ACR interface of actions for the package at point."
  (interactive)
  (let* ((pkg (arch-elp--pkg-at-point))
         (name (arch-elp-pkg-name pkg))
         (actions
          (list
           (cons "show info"          (cons #'arch-elp-list-show-info           "Display package details"))
           (cons "describe (help)"    (cons (lambda () (describe-package name)) "Display standard help buffer"))
           (cons "search deps of deps" (cons (lambda () (arch-elp-search-deps-of-dependents name)) "ACR search deps of dependents"))
           (cons "view deps of deps"  (cons (lambda () (arch-elp-list-view-deps-of-dependents name)) "Filter list to deps of dependents"))
           (cons "install"            (cons #'arch-elp-list-install             "Install this package"))
           (cons "remove"             (cons #'arch-elp-list-remove              "Remove this package"))
           (cons "upgrade"            (cons #'arch-elp-list-upgrade             "Upgrade to latest version"))
           (cons "mark"               (cons #'arch-elp-list-mark                "Add to marked set"))
           (cons "unmark"             (cons #'arch-elp-list-unmark              "Remove from marked set"))))
         (choice (annotated-completing-read
                  (seq-map (lambda (a) (cons (car a) (cddr a))) actions)
                  :prompt (format "[%s]: " name)
                  :require-match t
                  :category 'arch-elp-action)))
    (when-let* ((entry (assoc choice actions)))
      (funcall (cadr entry)))))

;;; Transient menus

(transient-define-prefix arch-elp-list-menu ()
  "Actions for the arch-elp package list buffer."
  [["Package"
    ("a"   "Actions menu"    arch-elp-list-actions
     :inapt-if-not arch-elp-list--pkg-at-point-p)
    ("i"   "Install"         arch-elp-list-install
     :inapt-if-not arch-elp-list--pkg-at-point-p)
    ("r"   "Remove"          arch-elp-list-remove
     :inapt-if-not arch-elp-list--pkg-at-point-p)
    ("u"   "Upgrade"         arch-elp-list-upgrade
     :inapt-if-not arch-elp-list--pkg-at-point-p)
    ("U"   "Upgrade all"     arch-elp-list-upgrade-all)
    ("P"   "Install bootstrap" arch-elp-install-packages)
    ("G"   "Upgrade group"   arch-elp-upgrade-group)]
   ["Marked & Local"
    ("SPC" "Toggle mark"     arch-elp-list-toggle-mark)
    ("m"   "Mark"            arch-elp-list-mark)
    ("DEL" "Unmark"          arch-elp-list-unmark)
    ("M"   "Unmark all"      arch-elp-list-unmark-all)
    ("xi"  "Install marked"  arch-elp-list-install-marked)
    ("xr"  "Remove marked"   arch-elp-list-remove-marked)
    ("xu"  "Upgrade marked"  arch-elp-list-upgrade-marked)
    ("xl"  "Install local"   arch-elp-install-local)
    ("xs"  "Progress buffer" arch-elp-show-progress)
    ("xS"  "Sync setup"      arch-elp-sync-setup)
    ("xq"  "Toggle quickstart" arch-elp-toggle-quickstart)]
   ["View & Filter"
    ("RET" "Package info"    arch-elp-list-show-info
     :inapt-if-not arch-elp-list--pkg-at-point-p)
    ("/"   "Find in list"    arch-elp-list-find)
    ("w"   "Toggle wide"     arch-elp-list-toggle-wide)
    ("f"   "Filter"          arch-elp-list-filter)
    ("vi"  "Installed"       arch-elp-list-view-installed)
    ("vu"  "Upgradeable"     arch-elp-list-view-upgradeable)
    ("vt"  "Tracked"         arch-elp-list-view-tracked)
    ("vr"  "ELPAish recipes" arch-elp-list-view-elpaish)
    ("vc"  "Clean stale"     arch-elp-clean-stale-packages)
    ("ve"  "Refresh quickstart" arch-elp-refresh-package-quickstart)
    ("0d"  "Zero deps view"  arch-elp-list-view-zero-dependencies)
    ("0r"  "Zero dependents view" arch-elp-list-view-zero-dependents)
    ("D"   "Deps of dependents" arch-elp-search-deps-of-dependents)
    ("vg"  "View deps of dependents" arch-elp-list-view-deps-of-dependents)
    ("vdg" "View deps of dependents (alias)" arch-elp-list-view-deps-of-dependents)
    ("xc"  "Clear filter"    arch-elp-list-filter-clear)
    ("s"   "Search"          arch-elp-search)
    ("g"   "Refresh"         arch-elp-list-refresh)
    ("C"   "Refresh archives" arch-elp-list-refresh-contents)]])

;;; Top-level commands

;;;###autoload
(defun arch-elp-list ()
  "Open the arch-elp package list."
  (interactive)
  (let ((buf (get-buffer-create arch-elp--list-buffer-name)))
    (with-current-buffer buf
      (arch-elp-list-mode)
      (arch-elp-list-refresh))
    (pop-to-buffer buf)))

(defun arch-elp--view-render (state)
  "Render cached ELPA rows matching STATE without package discovery."
  (setq tabulated-list-entries
        (dashux-filter-items (dashux-backend-for-mode) state arch-elp--all-entries))
  (tabulated-list-print t))

(dashux-register-backend
 (dashux-backend-create
  :id 'arch-elp :mode 'arch-elp-list-mode
  :format-buffer-name (lambda (tag)
                        (if tag
                            (format "*arch-elp-packages: %s*" tag)
                          "*arch-elp-packages*"))
  :items-fn (lambda () arch-elp--all-entries)
  :attributes
  (list
   (arch--view-attribute
    'status 'multi '(installed available built-in upgradeable tracked commit-tracked elpaish-recipe zero-dependencies zero-dependents marked)
    (lambda (pkg value)
      (if (eq value 'marked)
          (map-elt arch-elp--marked (arch-elp-pkg-name pkg))
        (funcall
         (cdr (assq value '((installed . arch-elp--filter-installed-p)
                            (available . arch-elp--filter-available-p)
                            (built-in . arch-elp--filter-built-in-p)
                            (upgradeable . arch-elp--filter-upgradeable-p)
                            (tracked . arch-elp--filter-tracked-p)
                            (commit-tracked . arch-elp--filter-commit-tracked-p)
                            (elpaish-recipe . arch-elp--filter-elpaish-recipe-p)
                            (zero-dependencies . arch-elp--filter-zero-dependencies-p)
                            (zero-dependents . arch-elp--filter-zero-dependents-p))))
         pkg))))
   (arch--view-attribute 'archive 'single #'arch-elp-pkg-archive
                         (lambda (pkg value) (equal value (arch-elp-pkg-archive pkg))))
   (dashux-attribute-create
    :name 'match :label "regexp" :cardinality 'multi
    :prompt-fn (lambda (_) (read-regexp "Package regexp: "))
    :match-fn (lambda (entry value)
                (string-match-p value
                                (format "%s %s" (arch-elp-pkg-name (car entry))
                                        (arch-elp-pkg-summary (car entry))))))
   (dashux-attribute-create
    :name 'dep-of :label "dependency graph" :cardinality 'single
    :prompt-fn (lambda (_) (intern (arch-elp--select-package "Dependents of: ")))
    :match-fn (lambda (entry value)
                (memq (arch-elp-pkg-name (car entry))
                      (arch-depgraph-deps-of-dependents (arch-elp-depgraph) value)))))
  :default-state-fn (lambda () (dashux-state-create :scope (list :wide arch-elp--list-wide)))
  :apply-fn
  (lambda (state)
    (let ((changed (not (eq arch-elp--list-wide
                            (plist-get (dashux-state-scope state) :wide)))))
      (setq arch-elp--list-wide (plist-get (dashux-state-scope state) :wide))
      (if (or changed (not arch-elp--view-cached))
          (arch-elp-list-refresh)
        (arch-elp--view-render state))))
  :scope-format-fn (lambda (scope) (when (plist-get scope :wide) "all"))
  :capture-extra-fn (lambda () (list :sort tabulated-list-sort-key))
  :restore-extra-fn (lambda (extra)
                      (when (plist-member extra :sort)
                        (setq tabulated-list-sort-key (plist-get extra :sort))))
  :clone-fn
  (lambda (source target _state)
    (with-current-buffer target
      (setq arch-elp--all-entries
            (seq-map (lambda (entry)
                       (list (copy-sequence (car entry)) (copy-sequence (cadr entry))))
                     (buffer-local-value 'arch-elp--all-entries source)))
      (setq arch-elp--marked
            (copy-hash-table (buffer-local-value 'arch-elp--marked source)))
      (setq arch-elp--view-cached t)))
  :open-buffer-fn
  (lambda (state)
    (let ((buffer (generate-new-buffer "*arch-elp-packages*")))
      (with-current-buffer buffer
        (arch-elp-list-mode)
        (setq arch-elp--list-wide (plist-get (dashux-state-scope state) :wide)))
      buffer))))

(provide 'arch-elp)
;;; arch-elp.el ends here
