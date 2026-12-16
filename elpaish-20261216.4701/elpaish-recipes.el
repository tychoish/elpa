;;; elpaish-recipes.el --- Recipe discovery and configuration for ELPAish -*- lexical-binding: t; -*-

;; Author: tychoish
;; Keywords: maint, tools, elpa, package

;;; Commentary:
;; Recipe path resolution, package loading, and monorepo discovery tooling for
;; the ELPAish package repository builder.  Decoupled from specific package
;; manifests — package definitions are loaded from a top-level `packages.el'
;; file or registered dynamically via `elpaish-register-package'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'package)
(require 'seq)
(require 'subr-x)
(require 'logx)

(declare-function elpaish-recipe-p "elpaish" (object))
(declare-function elpaish-recipe-name "elpaish" (recipe))
(declare-function elpaish-recipe-requires "elpaish" (recipe))
(declare-function elpaish-recipe-disabled "elpaish" (recipe))
(declare-function copy-elpaish-recipe "elpaish" (recipe))
(declare-function elpaish-register-package "elpaish" (name repository-path &rest options))
(declare-function elpaish-build-package "elpaish" (recipe &optional stream output-directory-path))
(declare-function elpaish--recipe-source-path "elpaish" (recipe))
(declare-function elpaish--local-repo-path "elpaish" (recipe))
(declare-function elpaish--recipe-source-dir-relative "elpaish" (recipe))
(declare-function elpaish--git-string "elpaish" (dir &rest args))
(declare-function elpaish--current-hash "elpaish" (repo-dir &optional source-dir-rel))

(defvar elpaish-default-branch)
(defvar elpaish-registry)
(defvar elpaish-work-dir)
(defvar elpaish-sign-packages)
(defvar elpaish--resolved-repo-path-cache)

(defcustom elpaish-recipe-local-search-dirs '("~/src/")
  "Local checkout root directories searched by `elpaish-recipe-path'.
Each recipe's bare directory NAME is looked up under every root, in
order (after which \"external/NAME\" is tried under
`user-emacs-directory' and under `default-directory') — the first
match that exists on disk is used.  Falls back to the recipe's
remote URL if no local directory matches.

Customizing this lets a developer work against their personal
local checkouts without baking any assumptions about one
maintainer's personal directory layout into individual recipes."
  :type '(repeat directory)
  :group 'elpaish)

(defcustom elpaish-packages-files '("packages.el")
  "List of filenames or wildcard patterns from which to load package recipes.
Each entry can be an absolute or relative path, or a glob pattern
(e.g. \"packages.el\", \"recipes/*.el\", \"packages.d/*.el\")."
  :type '(repeat string)
  :group 'elpaish)

(defcustom elpaish-packages-file "packages.el"
  "Filename or path of the top-level package definitions file."
  :type 'string
  :group 'elpaish)

;;;###autoload
(defun elpaish-recipe-name-from-url (url)
  "Derive bare package name from remote URL (e.g. \"xtdlib\")."
  (let* ((clean-url (string-trim-right url "/+"))
         (base (file-name-nondirectory clean-url))
         (sans-git (string-remove-suffix ".git" base))
         (sans-el (string-remove-suffix ".el" sans-git)))
    sans-el))

;;;###autoload
(defun elpaish-recipe-path (name-or-url &optional remote-url)
  "Return the first existing local checkout of NAME-OR-URL, or REMOTE-URL.
If REMOTE-URL is omitted, NAME-OR-URL is treated as the remote URL, and the
bare directory name is derived automatically from the URL to avoid stuttering.

Searches `elpaish-recipe-local-search-dirs', then \"external/NAME\" under
`user-emacs-directory' and under `default-directory'."
  (let* ((url (or remote-url name-or-url))
         (name (if remote-url
                   name-or-url
                 (elpaish-recipe-name-from-url name-or-url)))
         (alt-name (unless (string-suffix-p ".el" name) (concat name ".el")))
         (roots (append elpaish-recipe-local-search-dirs
                        (list (expand-file-name "external/" user-emacs-directory)
                              (expand-file-name "external/" default-directory)))))
    (or (seq-some (lambda (root)
                    (let* ((r-dir (expand-file-name root))
                           (cand1 (expand-file-name name r-dir))
                           (cand2 (and alt-name (expand-file-name alt-name r-dir))))
                      (cond
                       ((file-directory-p cand1) cand1)
                       ((and cand2 (file-directory-p cand2)) cand2))))
                  roots)
        url)))

(defun elpaish-find-packages-files (&optional files)
  "Locate package definition files matching FILES or `elpaish-packages-files'.
FILES may be a single path/glob, a list of paths/globs, or nil
(defaulting to `elpaish-packages-files' and `elpaish-packages-file').
Expands wildcards across the current directory hierarchy and returns a
deduplicated list of resolved existing file paths."
  (let* ((patterns (cond
                    ((null files)
                     (if (and (stringp elpaish-packages-file)
                              (not (string-empty-p elpaish-packages-file))
                              (not (string= elpaish-packages-file "packages.el"))
                              (equal elpaish-packages-files '("packages.el")))
                         (list elpaish-packages-file)
                       (or elpaish-packages-files (list elpaish-packages-file))))
                    ((listp files) files)
                    ((stringp files) (list files))
                    (t (list (format "%s" files)))))
         (lib-dir (when-let* ((lib (locate-library "elpaish")))
                    (file-name-directory lib)))
         (roots (delq nil
                      (list default-directory
                            (expand-file-name ".." default-directory)
                            lib-dir
                            (and lib-dir (expand-file-name ".." lib-dir))
                            (and (boundp 'user-emacs-directory) user-emacs-directory))))
         (found nil))
    (dolist (pattern patterns)
      (if (file-name-absolute-p pattern)
          (if (string-match-p "[*?]" pattern)
              (setq found (append found (file-expand-wildcards pattern)))
            (when (file-exists-p pattern)
              (push pattern found)))
        ;; Search across roots
        (dolist (root roots)
          (let ((target (expand-file-name pattern root)))
            (if (string-match-p "[*?]" pattern)
                (setq found (append found (file-expand-wildcards target)))
              (when (file-exists-p target)
                (push target found)))))))
    (seq-uniq (delq nil found))))

(defun elpaish-find-packages-file (&optional file)
  "Locate a primary package definitions FILE across current directory hierarchy.
Defaults to `elpaish-packages-file' or the first file found by
`elpaish-find-packages-files'."
  (car (elpaish-find-packages-files file)))

;;;###autoload
(defun elpaish-load-packages (&optional files)
  "Load package recipe definitions from FILES (`elpaish-packages-files').
FILES can be a single file/glob or a list of files/globs.
Returns the number of registered recipes."
  (interactive)
  (require 'elpaish)
  (let ((resolved (elpaish-find-packages-files files)))
    (if resolved
        (progn
          (dolist (f resolved)
            (load f nil t))
          (let ((count (hash-table-count elpaish-registry)))
            (logx 'info :msg (format "Loaded %d ELPAish package definition(s) from %s"
                                     count (mapconcat #'identity resolved ", "))
                  :count count :files resolved)
            count))
      (logx 'warn :msg (format "No package definitions file found matching %s"
                               (or files (and (boundp 'elpaish-packages-files) elpaish-packages-files) elpaish-packages-file)))
      (hash-table-count elpaish-registry))))


;;; Monorepo Package Discovery Tooling

(defun elpaish--package-header-p (file)
  "Return non-nil if FILE looks like an Emacs Lisp package entry point."
  (and (file-regular-p file)
       (with-temp-buffer
         (insert-file-contents file nil 0 4096)
         (goto-char (point-min))
         (re-search-forward "^;;; [^ ]+\\.el --- .+-\\*-.*-\\*-" nil t))))

(defun elpaish--discover-candidates (root)
  "Return a list of (SOURCE-DIR-REL . MAIN-FILE) for packages nested under ROOT.
A subdirectory is a candidate when it contains a `<dir-name>.el' file with a
recognizable package header comment."
  (thread-last (directory-files root t "\\`[^.]")
    (seq-filter #'file-directory-p)
    (seq-map (lambda (dir)
               (let* ((dir-name (file-name-nondirectory (directory-file-name dir)))
                      (main-file (expand-file-name (format "%s.el" dir-name) dir)))
                 (when (elpaish--package-header-p main-file)
                   (cons (file-relative-name dir root) main-file)))))
    (delq nil)))

;;;###autoload
(cl-defun elpaish-discover-recipes (root &key branch files)
  "Scan ROOT for monorepo subpackages and register a recipe for each.
Looks for immediate subdirectories containing a `<dir-name>.el' file with a
package header, and registers each with the appropriate `:source-dir'.
BRANCH defaults to `elpaish-default-branch'. FILES overrides the default
wildcard `(\"*.el\")' pattern used for every discovered package, so
multi-file packages are picked up automatically at build time without
enumerating every file here."
  (interactive "DMonorepo root directory: ")
  (require 'elpaish)
  (let* ((expanded-root (expand-file-name root))
         (candidates (elpaish--discover-candidates expanded-root)))
    (seq-do
     (lambda (candidate)
       (let* ((source-dir-rel (string-remove-suffix "/" (car candidate)))
              (name (file-name-base (cdr candidate))))
         (elpaish-register-package
          (intern name)
          expanded-root
          :branch (or branch elpaish-default-branch)
          :source-dir source-dir-rel
          :files (or files '("*.el")))))
     candidates)
    (logx 'info :msg (format "Discovered and registered %d monorepo package(s) under %s."
                             (length candidates) expanded-root)
          :count (length candidates) :root expanded-root)
    candidates))

;;; Pure Recipe, Dependency, and Build Primitives

;;;###autoload
(defun elpaish-extract-header-requires (file)
  "Extract package requirements list from FILE header via `package-buffer-info'."
  (require 'package)
  (when (and file (file-exists-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (when-let* ((pkg-info (condition-case nil (package-buffer-info) (error nil))))
        (package-desc-reqs pkg-info)))))

;;;###autoload
(defun elpaish-resolve-recipe (pkg)
  "Return `elpaish-recipe' for PKG (symbol or string) from `elpaish-registry'."
  (when (and (boundp 'elpaish-registry)
             (hash-table-p elpaish-registry))
    (let ((name-str (if (symbolp pkg) (symbol-name pkg) pkg))
          (name-sym (if (symbolp pkg) pkg (intern pkg))))
      (or (map-elt elpaish-registry name-str)
          (map-elt elpaish-registry name-sym)))))

;;;###autoload
(defun elpaish-repo-clean-hash (recipe)
  "Return clean Git HEAD hash for RECIPE, or nil if dirty or non-Git."
  (when-let* ((repo-dir (and recipe
                             (fboundp 'elpaish--local-repo-path)
                             (elpaish--local-repo-path recipe)))
              ((file-directory-p repo-dir))
              ((file-exists-p (expand-file-name ".git" repo-dir))))
    (let* ((rel (and (fboundp 'elpaish--recipe-source-dir-relative)
                     (elpaish--recipe-source-dir-relative recipe)))
           (dirty (if rel
                      (elpaish--git-string repo-dir "status" "--porcelain" "--" rel)
                    (elpaish--git-string repo-dir "status" "--porcelain"))))
      (when (or (null dirty) (string-empty-p (string-trim dirty)))
        (let ((hash (and (fboundp 'elpaish--current-hash)
                         (elpaish--current-hash repo-dir rel))))
          (when (and (stringp hash)
                     (not (string-empty-p hash))
                     (not (equal hash "uncommitted")))
            hash))))))

;;;###autoload
(defun elpaish-ensure-package-dependencies (dir-or-recipe)
  "Ensure dependencies in Package-Requires of DIR-OR-RECIPE are installed.
DIR-OR-RECIPE can be an `elpaish-recipe' struct, a directory string, or a file
string containing package sources.  Extracts dependencies from package header
and invokes `package-install' for any uninstalled dependency."
  (unless package-archives
    (user-error "Cannot ensure package dependencies: `package-archives' is empty"))
  (unless (bound-and-true-p package-archive-contents)
    (package-initialize))
  (let ((recipe (when (and (fboundp 'elpaish-recipe-p)
                           (elpaish-recipe-p dir-or-recipe))
                  dir-or-recipe)))
    (unless (and recipe
                 (elpaish-recipe-disabled recipe)
                 (not (elpaish--local-repo-path recipe)))
      (let ((reqs (cond
                   ((and recipe (elpaish-recipe-requires recipe))
                    (elpaish-recipe-requires recipe))
                   (t
                    (let* ((is-file (and (stringp dir-or-recipe)
                                         (file-regular-p dir-or-recipe)))
                           (source-dir (if recipe
                                           (elpaish--recipe-source-path recipe)
                                         (if is-file
                                             (file-name-directory
                                              (expand-file-name dir-or-recipe))
                                           (file-name-as-directory
                                            (expand-file-name dir-or-recipe)))))
                           (name (if recipe
                                     (elpaish-recipe-name recipe)
                                   (if is-file
                                       (file-name-base dir-or-recipe)
                                     (file-name-nondirectory
                                      (directory-file-name source-dir)))))
                           (main-file (if is-file
                                          (expand-file-name dir-or-recipe)
                                        (expand-file-name (format "%s.el" name)
                                                          source-dir))))
                      (elpaish-extract-header-requires main-file))))))
        (when reqs
          (let ((missing nil))
            (dolist (req reqs)
              (let ((dep-pkg (if (consp req) (car req) req)))
                (unless (or (eq dep-pkg 'emacs)
                            (package-installed-p dep-pkg)
                            (and (boundp 'elpaish-registry)
                                 (hash-table-p elpaish-registry)
                                 (map-elt elpaish-registry (symbol-name dep-pkg))))
                  (push dep-pkg missing))))
            (when missing
              (logx 'info
                    :msg (format "Refreshing package archive contents to install missing dependencies: %S"
                                 missing)
                    :missing missing)
              (package-refresh-contents)
              (dolist (dep-pkg missing)
                (logx 'info
                      :msg (format "Installing missing package dependency: %s" dep-pkg)
                      :pkg dep-pkg)
                (condition-case err
                    (package-install dep-pkg)
                  (error
                   (logx 'warn
                         :msg (format "Warning: Failed to install package dependency %s: %s"
                                      dep-pkg (error-message-string err))
                         :pkg dep-pkg
                         :error (error-message-string err))))))))))))

;;;###autoload
(cl-defun elpaish-build-source-artifact (repository &key output-dir stream options)
  "Build an installable package artifact from REPOSITORY.
REPOSITORY may be a local directory, Git URL, or `elpaish-recipe'.
OUTPUT-DIR receives intermediate clones and build artifacts (caller owns
cleanup when provided).  STREAM defaults to `snapshot'.  OPTIONS are
keyword arguments accepted by `elpaish-register-package' plus `:name'.
Returns plist (:artifact PATH :recipe RECIPE :clean-hash HASH :name NAME)."
  (when (and (elpaish-recipe-p repository) options)
    (error "Recipe objects cannot be combined with registration options"))
  (unless (or (elpaish-recipe-p repository) (stringp repository))
    (signal 'wrong-type-argument (list 'string-or-recipe-p repository)))
  (unless (and (zerop (% (length options) 2))
               (cl-loop for (key _value) on options by #'cddr always (keywordp key)))
    (error "Registration options must be keyword/value pairs"))
  (require 'elpaish)
  (let* ((base-dir (or output-dir (make-temp-file "elpaish-build-src-" t)))
         (effective-stream (or stream 'snapshot))
         (elpaish-work-dir (expand-file-name "repos" base-dir))
         (elpaish-sign-packages nil)
         (elpaish-registry (make-hash-table :test #'equal))
         (elpaish--resolved-repo-path-cache (make-hash-table :test #'eq))
         (recipe
          (if (elpaish-recipe-p repository)
              (copy-elpaish-recipe repository)
            (let ((name (or (plist-get options :name)
                            (elpaish-recipe-name-from-url
                             (directory-file-name repository))))
                  (args nil))
              (while options
                (let ((key (pop options))
                      (value (pop options)))
                  (unless (eq key :name)
                    (setq args (append args (list key value))))))
              (apply #'elpaish-register-package name repository args))))
         (clean-hash (elpaish-repo-clean-hash recipe))
         (artifact (elpaish-build-package recipe effective-stream
                                          (expand-file-name "build" base-dir))))
    (unless (and artifact (file-exists-p artifact))
      (error "Could not build package %s" (elpaish-recipe-name recipe)))
    (list :artifact artifact
          :recipe recipe
          :clean-hash clean-hash
          :name (elpaish-recipe-name recipe)
          :output-dir base-dir)))

(provide 'elpaish-recipes)

;; Local Variables:
;; package-lint-main-file: "elpaish.el"
;; End:
;;; elpaish-recipes.el ends here
