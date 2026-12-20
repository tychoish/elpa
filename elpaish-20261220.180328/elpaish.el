;;; elpaish.el --- ELPA package repository builder and CI automation toolkit -*- lexical-binding: t; -*-

;; Author: tychoish
;; Version: 0.1.0
;; URL: https://github.com/tychoish/elpaish
;; Keywords: maint, tools, local, package, elpa
;; Package-Requires: ((emacs "28.1") (elpaish-keyring "0.1.0") (annotated-completing-read "0.1.0") (compat "30.0.0.0") (gen "0.1.0") (htmlize "1.34") (logx "0.1.0") (map "3.0") (modus-themes "4.0.0") (package-build "0.1") (seq "2.0") (web-server "0.1.2") (transient "0.3.0"))

;;; Commentary:
;; ELPAish is a toolkit for building (and a prototype application of) an
;; Emacs Lisp package archive/repository hosted on GitHub Pages or web servers.
;;
;; Release Streams:
;; - `elpaish`: Primary snapshot archive tracking the TIP of the default branch
;;   with pure date-based version strings (YYYYMMDD.HHMMSS).
;; - `elpaish-stable`: Official releases built strictly from clean semver Git tags
;;   (vX.Y.Z -> X.Y.Z). Repositories lacking clean tags are omitted entirely.
;; - `elpaish-staging`: Pre-release builds and release candidates derived from
;;   non-stable Git tags (e.g. -rc, -pre, -beta) and `git describe` versions.
;;
;; Features:
;; - Pure Emacs Lisp orchestration without external build tool dependencies.
;; - In-memory version header injection and dynamic <pkg>-pkg.el tarball generation
;;   without mutating or dirtying upstream Git trees.
;; - Subkey GPG signing pipeline supporting headless CI with loopback pinentry.
;; - Full GPG key lifecycle tooling, automated secret synchronization via GitHub CLI
;;   (`gh secret set`), and emergency revocation publishing.
;; - Preflight package validation gates (check-parens, checkdoc, package-lint,
;;   isolated byte-compilation, ERT tests) with automatic package quarantine.
;; - Built-in local HTTP preview server for testing in isolated `emacs -Q` sessions.
;; - Interactive `tabulated-list-mode` status UI (`*elpaish-status*`).

;;; Code:

(require 'cl-lib)
(require 'epg)
(require 'map)
(require 'package)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'timer)
(require 'compile)
(require 'web-server)
(require 'logx)
(require 'elpaish-async)

(require 'cl-lib)

(require 'annotated-completing-read)
(require 'gen nil t)
(require 'htmlize)
(require 'compat nil t)
(require 'package-build nil t)
(declare-function package-build--generate-info-files "package-build" (recipe files target-dir))
(declare-function sprite-fleet-mapcar "sprite-fleet" (fn-or-form items &rest args))
(declare-function sprite-future-then "sprite-future" (future on-resolve &optional on-reject))
(defvar elpaish-packages-files)
(defvar elpaish-recipe-local-search-dirs)
(defvar package-build-run-recipe-org-exports)
(defvar package-build--use-sandbox)
(defvar package-build-archive-dir)
(require 'transient)

(require 'elpaish-check)
(require 'elpaish-keyring)

(declare-function elpaish-extract-header-requires "elpaish-recipes" (file))
(declare-function elpaish-ensure-package-dependencies "elpaish-recipes" (recipe))
(declare-function arch-elpa-install-packages "arch-elpa-bootstrap" (&rest args))
(declare-function arch-elpa-upgrade-packages "arch-elpa-bootstrap" (&rest args))
(declare-function arch-elpa-install-local-package "arch-elpa-bootstrap" (&rest args))
(declare-function arch-elpa-install-local-packages "arch-elpa-bootstrap" (&rest args))


(defgroup elpaish nil
  "ELPA package repository builder."
  :group 'development)

(defcustom elpaish-base-url "https://tychoish.github.io/elpaish"
  "Base URL for the ELPAish package repository site."
  :type 'string
  :group 'elpaish)
(defcustom elpaish-output-dir (expand-file-name "public/" default-directory)
  "Root directory where package archives, keys, and indexes are written."
  :type 'directory
  :group 'elpaish)

(defcustom elpaish-work-dir (expand-file-name "repos/" default-directory)
  "Directory where remote Git repositories are cloned."
  :type 'directory
  :group 'elpaish)

(defcustom elpaish-sign-packages nil
  "When non-nil, sign generated package archives and `archive-contents' with GPG."
  :type 'boolean
  :group 'elpaish)

(defcustom elpaish-gpg-key nil
  "GPG key ID, fingerprint, or email used to sign packages.
If nil, checks `ELPAISH_KEY_ID' or `ELPAISH_GPG_KEY' environment variables,
falling back to the first available secret key in the GPG keyring."
  :type '(choice (const :tag "Default / Environment Key" nil)
                 (string :tag "Key ID or Fingerprint"))
  :group 'elpaish)

(defcustom elpaish-gpg-passphrase nil
  "Optional passphrase for GPG signing key (or from `ELPAISH_GPG_PASSPHRASE')."
  :type '(choice (const :tag "None / GPG Agent" nil)
                 (string :tag "Passphrase"))
  :group 'elpaish)

(defcustom elpaish-release-mode 'all
  "Default release mode / track for building packages.
Can be `all' (builds all registered streams), `snapshot' (`elpaish'),
`stable' (`elpaish-stable'), `staging' (`elpaish-staging'), or `eaf'."
  :type '(choice (const :tag "All Streams" all)
                 (const :tag "snapshot (Snapshot date versions)" snapshot)
                 (const :tag "stable (Clean semver tags only)" stable)
                 (const :tag "staging (Pre-release & describe)" staging)
                 (const :tag "eaf (EAF opt-in stream)" eaf)
                 (symbol :tag "Custom stream"))
  :group 'elpaish)

(defcustom elpaish-run-preflight t
  "When non-nil, execute preflight quality gates before building packages."
  :type 'boolean
  :group 'elpaish)

(defcustom elpaish-generate-info-manuals t
  "When non-nil, generate Info manuals and dir index from Org/Texinfo doc files."
  :type 'boolean
  :group 'elpaish)

(defcustom elpaish-default-branch "main"
  "Default Git branch to track for recipes that do not specify one."
  :type 'string
  :group 'elpaish)

(defcustom elpaish-github-repo-slug "tychoish/elpaish"
  "Default \"owner/repo\" slug used by `elpaish-rotate-keys' for `gh secret set'."
  :type 'string
  :group 'elpaish)

(defvar elpaish-streams '(snapshot stable staging eaf)
  "List of registered package archive release stream symbols.
Updated automatically when `elpaish-stream-definitions' changes.")

(defcustom elpaish-stream-definitions
  '((snapshot :aliases (elpaish unstable)
              :strategy snapshot
              :default-member t
              :archive-name "elpaish"
              :label "snapshot"
              :card-heading "Snapshot"
              :card-description "Development builds with date-based versioning."
              :card-button "Browse Snapshot Packages")
    (stable   :aliases (elpaish-stable release)
              :strategy stable
              :default-member t
              :archive-name "elpaish-stable"
              :label "stable"
              :card-heading "Stable"
              :card-description
              "Official release builds with semver tags. Packages without version tags are omitted."
              :card-button "Browse Stable Packages")
    (staging  :aliases (elpaish-staging pre beta rc)
              :strategy staging
              :default-member t
              :archive-name "elpaish-staging"
              :label "staging"
              :card-heading "Staging"
              :card-description
              "Pre-releases and git describe-derived versioning for integration tests."
              :card-button "Browse Staging Packages")
    (eaf      :aliases (elpaish-eaf)
              :strategy snapshot
              :default-member nil
              :archive-name "elpaish-eaf"
              :label "eaf"
              :card-heading "EAF (Opt-in)"
              :card-description
              "Emacs Application Framework core and apps (Python/Qt6 runtime)."
              :card-button "Browse EAF Packages"))
  "Registered ELPAish release stream definitions.
Each entry has the form (STREAM-SYM . PLIST) supporting `:aliases',
`:strategy', `:default-member', `:archive-name', `:label',
`:card-heading', `:card-description', and `:card-button'."
  :type '(alist :key-type symbol :value-type plist)
  :set (lambda (sym val)
         (set-default sym val)
         (setq elpaish-streams (mapcar #'car val)))
  :group 'elpaish)

(defun elpaish-streams ()
  "Return the list of registered release stream symbols."
  (mapcar #'car elpaish-stream-definitions))

(defun elpaish-stream-definition (stream)
  "Return the plist definition for STREAM from `elpaish-stream-definitions'."
  (cdr (assq (elpaish-canonical-stream stream) elpaish-stream-definitions)))

(defun elpaish-stream-strategy (stream)
  "Return the version-derivation strategy symbol for STREAM."
  (let ((canon (elpaish-canonical-stream stream)))
    (or (plist-get (cdr (assq canon elpaish-stream-definitions)) :strategy)
        canon)))

(defun elpaish-stream-default-member-p (stream)
  "Return non-nil if recipes without `:streams' publish to STREAM."
  (let ((canon (elpaish-canonical-stream stream)))
    (not (null (plist-get (cdr (assq canon elpaish-stream-definitions))
                          :default-member)))))

(defcustom elpaish-bootstrap-packages
  '(compat web-server htmlize annotated-completing-read logx transient
    package-lint elpaish-keyring elpaish)
  "Minimal list of package symbols required to bootstrap ELPAish."
  :type '(repeat symbol)
  :group 'elpaish)

;;; Registry Data Structure

(cl-defstruct (elpaish-recipe (:constructor elpaish-recipe-create))
  "Structure representing an ELPA package build recipe."
  (name nil :type string :documentation "Package name.")
  (repository-path nil :type string :documentation "Local directory path or Git URL.")
  (branch "main" :type string :documentation "Git branch to track.")
  (files '("*.el") :type list :documentation "List of file patterns to include.")
  (exclude-files nil :type list :documentation "List of file patterns to exclude.")
  (source-directory-path "." :type string :documentation "Subdirectory within REPOSITORY-PATH holding the package source.")
  (test-directory-path nil :type (choice null string) :documentation "Optional custom test directory path.")
  (preflight-skip nil :type (choice boolean list) :documentation "Checks to skip in preflight.")
  (info-files nil :type (choice null boolean string list) :documentation "Opt-in documentation file or list of files for Info manual generation.")
  (info-skip nil :type boolean :documentation "When non-nil, skip generation of Info manual for this package.")
  (streams nil :type list :documentation "Explicit list of stream symbols for this recipe, or nil for default streams.")
  (disabled-streams nil :type list :documentation "List of stream symbols where this package is suppressed/disabled.")
  (disabled nil :type boolean :documentation "Non-nil to exclude from archive builds while keeping local installs.")
  (hidden nil :type boolean :documentation "Non-nil to omit this package from website catalogs.")
  (external-p nil :type boolean :documentation "Non-nil if package is externally maintained.")
  (fork-p nil :type boolean :documentation "Non-nil if package is a maintained fork.")
  (origin 'tychoish :type symbol :documentation "Package origin: \='fork, \='mirror (or \='third-party), or \='tychoish.")
  (summary nil :type (choice null string) :documentation "Package summary description.")
  (url nil :type (choice null string) :documentation "Upstream homepage or repository URL.")
  (doc nil :type (choice null string) :documentation "Documentation URL or path.")
  (keywords nil :type list :documentation "List of keywords.")
  (requires nil :type list :documentation "Declared dependencies ((dep min-ver) ...).")
  (setup nil :type list :documentation "Declarative post-install setup plist.")
  (setup-manifest nil :type (choice null string) :documentation "Relative path to external dependency manifest.")
  (org-files t :type (choice boolean list)
             :documentation
             "Org documentation files to bundle: t, nil, or list of patterns.")
  (built-versions nil :type list :documentation "Alist of (STREAM . VERSION) built versions.")
  (built-hash nil :type (choice null string) :documentation "Git commit hash when last built.")
  (built-type 'single :type symbol :documentation "Package archive type (\='single or \='tar)."))


(defvar elpaish-registry (make-hash-table :test 'equal)
  "Registry storing package recipes keyed by package name string.")

(defvar elpaish-timer nil
  "Timer object for scheduled repository auto-rebuilds.")
(defvar elpaish-server-process nil
  "Server object or process handle for local preview HTTP server.")

(defvar elpaish--quarantined-packages nil
  "Names of packages quarantined by preflight during the current build run.
Dynamically bound by `elpaish-build-all' and `elpaish-build-single' so
callers can detect and fail on preflight quarantines instead of silently
publishing an incomplete archive.")

;; Compatibility accessors for per-stream and single built-version references
(defun elpaish-recipe-built-version-snapshot (recipe)
  "Return snapshot built version for RECIPE."
  (elpaish-recipe-version-for-stream recipe 'snapshot))

(gv-define-setter elpaish-recipe-built-version-snapshot (val recipe)
  `(setf (elpaish-recipe-version-for-stream ,recipe 'snapshot) ,val))

(defun elpaish-recipe-built-version-stable (recipe)
  "Return stable built version for RECIPE."
  (elpaish-recipe-version-for-stream recipe 'stable))

(gv-define-setter elpaish-recipe-built-version-stable (val recipe)
  `(setf (elpaish-recipe-version-for-stream ,recipe 'stable) ,val))

(defun elpaish-recipe-built-version-staging (recipe)
  "Return staging built version for RECIPE."
  (elpaish-recipe-version-for-stream recipe 'staging))

(gv-define-setter elpaish-recipe-built-version-staging (val recipe)
  `(setf (elpaish-recipe-version-for-stream ,recipe 'staging) ,val))

(defun elpaish-recipe-built-version (recipe)
  "Return most recent built version for RECIPE across streams."
  (or (elpaish-recipe-version-for-stream recipe 'snapshot)
      (elpaish-recipe-version-for-stream recipe 'stable)
      (elpaish-recipe-version-for-stream recipe 'staging)
      (cdar (elpaish-recipe-built-versions recipe))))

(gv-define-setter elpaish-recipe-built-version (val recipe)
  `(setf (elpaish-recipe-version-for-stream ,recipe 'snapshot) ,val))

(defun elpaish--remote-url-p (path)
  "Return non-nil if PATH appears to be a remote repository URL or Git spec."
  (and (stringp path)
       (string-match-p "\\`\\(?:https?://\\|git@\\|git://\\|ssh://\\)" path)))

;;;###autoload
(cl-defun elpaish-register-package (name
				    repository-path
				    &key branch
				    (files '("*.el"))
                                    exclude-files
                                    exclude
                                    source-directory-path
                                    test-directory-path
                                    source-dir
                                    test-dir
				    preflight-skip
                                    info-skip
                                    info-files
                                    info-doc
                                    info-docs
                                    info-manual
                                    info-manuals
                                    disabled
                                    hidden
                                    external
                                    external-p
                                    third-party
                                    mirror
                                    mirror-p
                                    fork
                                    fork-p
                                    origin
				    summary
				    url
				    doc
                                    keywords
				    requires
				    setup
				    setup-manifest
				    streams
				    disabled-streams
                                    suppress-streams
                                    docs-url
                                    (org-files :default)
                                    (include-org :default)
                                    org-exclude
                                    &allow-other-keys)
  "Register package NAME with REPOSITORY-PATH (local directory or Git URL).
BRANCH defaults to `elpaish-default-branch' and FILES to \\='(\"*.el\").
SOURCE-DIRECTORY-PATH (or SOURCE-DIR) is the subdirectory within
REPOSITORY-PATH holding the package (default \".\"), for monorepos or
nested folders.
TEST-DIRECTORY-PATH (or TEST-DIR) is an optional custom test directory path.
EXCLUDE-FILES (or EXCLUDE) is an optional list of file patterns to exclude.
PREFLIGHT-SKIP is t (or \\='t) to skip all checks, or a list of check
symbols to bypass during preflight.
INFO-FILES (or INFO-DOC, INFO-DOCS, INFO-MANUAL, INFO-MANUALS) opts into
Info manual generation; specify a file string, list of file strings, or t.
INFO-SKIP is a boolean; when non-nil, suppresses Info manual generation
for this package.
STREAMS is an optional list of stream symbols to which this recipe is
restricted (nil means all default-member streams).
DISABLED-STREAMS (or SUPPRESS-STREAMS) is a list of suppressed stream
symbols.
DISABLED omits the package from archive publication and website catalogs
while still allowing local installs from its registered checkout.
HIDDEN omits the package from website catalogs without disabling publication.
DOC (or DOCS-URL) is an optional URL or path to documentation.
ORG-FILES (or INCLUDE-ORG) controls org docs inclusion
(t, nil, or list of patterns).
ORG-EXCLUDE adds patterns to exclude from org documentation.
MIRROR (or MIRROR-P, EXTERNAL, EXTERNAL-P, THIRD-PARTY) tags the package
as an upstream mirror.
FORK (or FORK-P) tags the package as a maintained fork.
ORIGIN explicitly specifies origin symbol: \\='mirror, \\='fork, or \\='tychoish.
SUMMARY, URL, KEYWORDS, and REQUIRES provide package metadata.
SETUP is an optional declarative plist emitted as `:elpaish-setup'
metadata; SETUP-MANIFEST is an optional manifest path (e.g.
\"dependencies.json\") merged as `:manifest' when omitted from SETUP."
  (let* ((raw-name (if (symbolp name) (symbol-name name) (string-trim name)))
         (name-str (string-remove-suffix ".el" raw-name))
         (effective-source (or source-directory-path source-dir "."))
         (effective-test (or test-directory-path test-dir))
         (raw-streams (append (when (listp streams) streams)
                              (when (and streams (symbolp streams)) (list streams))))
         (allowed-streams (seq-uniq (mapcar #'elpaish-canonical-stream (delq nil raw-streams))))
         (raw-disabled (append (when (listp disabled-streams) disabled-streams)
                               (when (symbolp disabled-streams) (list disabled-streams))
                               (when (listp suppress-streams) suppress-streams)
                               (when (symbolp suppress-streams) (list suppress-streams))))
         (dis-streams (seq-uniq (mapcar #'elpaish-canonical-stream (delq nil raw-disabled))))
         (repo-target (if (and (stringp repository-path)
                               (not (elpaish--remote-url-p repository-path)))
                          (expand-file-name repository-path)
                        repository-path))
         (is-fork (and (or fork fork-p (eq origin 'fork)) t))
         (is-mirror (and (or mirror mirror-p external external-p third-party
                             (eq origin 'mirror) (eq origin 'third-party) (eq origin 'external)) t))
         (effective-origin (cond
                            (is-fork 'fork)
                            (is-mirror 'mirror)
                            (origin origin)
                            (t 'tychoish)))
         (raw-info (or info-files info-doc info-docs info-manual info-manuals))
         (resolved-info-files (cond
                               ((null raw-info) nil)
                               ((eq raw-info t) t)
                               ((stringp raw-info) (list raw-info))
                               ((listp raw-info) raw-info)
                               (t nil)))
         (resolved-org (cond
                        ((not (eq include-org :default)) include-org)
                        ((not (eq org-files :default)) org-files)
                        (t t)))
         (effective-exclude (append
                             (when (listp exclude-files) exclude-files)
                             (when (stringp exclude-files) (list exclude-files))
                             (when (listp exclude) exclude)
                             (when (stringp exclude) (list exclude))
                             (when (listp org-exclude) org-exclude)
                             (when (stringp org-exclude) (list org-exclude))))
         (recipe (elpaish-recipe-create
                  :name name-str
                  :repository-path repo-target
                  :branch (or branch elpaish-default-branch)
                  :files (or files '("*.el"))
                  :exclude-files effective-exclude
                  :org-files resolved-org
                  :source-directory-path effective-source
                  :test-directory-path effective-test
                  :preflight-skip preflight-skip
                  :info-skip (and info-skip t)
                  :info-files resolved-info-files
                  :disabled (and disabled t)
                  :hidden (and hidden t)
                  :external-p (and (or is-mirror is-fork (not (eq effective-origin 'tychoish))) t)
                  :fork-p is-fork
                  :origin effective-origin
                  :streams allowed-streams
                  :disabled-streams dis-streams
                  :summary (or summary "No description")
                  :url url
                  :doc (or doc docs-url)
                  :keywords (or keywords '("tools"))
                  :requires (elpaish--normalize-requires requires)
                  :setup setup
                  :setup-manifest setup-manifest
                  :built-versions nil
                  :built-hash nil
                  :built-type 'single)))
    (puthash name-str recipe elpaish-registry)
    recipe))


(defun elpaish-recipe-origin-label (recipe)
  "Return origin string label for RECIPE: \"fork\", \"mirror\", or \"tychoish\"."
  (cond
   ((elpaish-recipe-fork-p recipe) "fork")
   ((eq (elpaish-recipe-origin recipe) 'fork) "fork")
   ((or (elpaish-recipe-external-p recipe)
        (eq (elpaish-recipe-origin recipe) 'mirror)
        (eq (elpaish-recipe-origin recipe) 'third-party)
        (eq (elpaish-recipe-origin recipe) 'external))
    "mirror")
   (t "tychoish")))

(defun elpaish-recipe-disabled-for-stream-p (recipe stream)
  "Return non-nil if RECIPE is disabled/suppressed on STREAM."
  (let ((canon (elpaish-canonical-stream stream))
        (dis (elpaish-recipe-disabled-streams recipe)))
    (and dis (memq canon (mapcar #'elpaish-canonical-stream dis)))))

(defun elpaish-recipe-allowed-in-stream-p (recipe stream)
  "Return non-nil if RECIPE is eligible to build on STREAM.
Ignores global `:disabled'; checks `:streams', `:disabled-streams', and
`:default-member' on `elpaish-stream-definitions'."
  (let ((canon (elpaish-canonical-stream stream))
        (allowed (elpaish-recipe-streams recipe)))
    (and (not (elpaish-recipe-disabled-for-stream-p recipe canon))
         (if allowed
             (memq canon (mapcar #'elpaish-canonical-stream allowed))
           (elpaish-stream-default-member-p canon)))))

(defun elpaish-clear-registry ()
  "Clear all registered recipes from the registry."
  (interactive)
  (clrhash elpaish-registry))

;;; Stream & Directory Resolution

(defun elpaish-canonical-stream (stream)
  "Return canonical stream symbol for STREAM.
Resolves registered streams and aliases in `elpaish-stream-definitions',
preserving \\='all and falling back to \\='snapshot for unknown symbols."
  (if (eq stream 'all)
      'all
    (or (cl-loop for (canon . plist) in elpaish-stream-definitions
                 when (or (eq stream canon)
                          (memq stream (plist-get plist :aliases)))
                 return canon)
        'snapshot)))

(defun elpaish-stream-dir (stream &optional root-directory-path)
  "Return destination directory for STREAM under ROOT-DIRECTORY-PATH.
ROOT-DIRECTORY-PATH defaults to `elpaish-output-dir'."
  (let ((base (file-name-as-directory (or root-directory-path elpaish-output-dir)))
        (canon (elpaish-canonical-stream stream)))
    (if (eq canon 'all)
        base
      (expand-file-name (symbol-name canon) base))))


(defun elpaish-recipe-version-for-stream (recipe stream)
  "Return stored built version string for RECIPE on STREAM."
  (let ((canon (elpaish-canonical-stream stream)))
    (alist-get canon (elpaish-recipe-built-versions recipe))))

(gv-define-setter elpaish-recipe-version-for-stream (val recipe stream)
  `(let ((canon (elpaish-canonical-stream ,stream)))
     (setf (alist-get canon (elpaish-recipe-built-versions ,recipe)) ,val)))


(defvar elpaish--resolved-repo-path-cache (make-hash-table :test 'eq)
  "Cache of RECIPE -> resolved local repo directory for current build run.
Avoids redundant `git fetch'/clone operations when the same recipe's path
is resolved more than once (its own preflight/build, plus as a sibling
`load-path' entry for every other recipe's preflight check).")

(defun elpaish--local-repo-path (recipe)
  "Return RECIPE's existing local checkout, or nil.  Never uses the network.
`elpaish--resolve-repo-path' clones or fetches remote recipes, which is
unsuitable for status and up-to-date queries."
  (when recipe
    (or (map-elt elpaish--resolved-repo-path-cache recipe)
        (let ((target (elpaish-recipe-repository-path recipe)))
          (if (and (stringp target)
                   (not (elpaish--remote-url-p target))
                   (file-directory-p (expand-file-name target)))
              (expand-file-name target)
            (when (and (boundp 'elpaish-work-dir) (stringp elpaish-work-dir))
              (let ((clone (expand-file-name (elpaish-recipe-name recipe) elpaish-work-dir)))
                (and (file-exists-p (expand-file-name ".git" clone)) clone))))))))

(defun elpaish--resolve-repo-path (recipe)
  "Return working directory for RECIPE, cloning or fetching if remote Git URL."
  (or (map-elt elpaish--resolved-repo-path-cache recipe)
      (setf (map-elt elpaish--resolved-repo-path-cache recipe)
            (elpaish--resolve-repo-path-1 recipe))))

(defun elpaish--resolve-repo-path-1 (recipe)
  "Uncached implementation of `elpaish--resolve-repo-path' for RECIPE."
  (let ((repo-target (elpaish-recipe-repository-path recipe)))
    (if (and (stringp repo-target)
             (not (elpaish--remote-url-p repo-target))
             (file-directory-p (expand-file-name repo-target)))
        (expand-file-name repo-target)
      ;; Remote Git repository target
      (let* ((name (elpaish-recipe-name recipe))
             (branch (or (elpaish-recipe-branch recipe) elpaish-default-branch))
             (pkg-dir (expand-file-name name elpaish-work-dir)))
        (make-directory elpaish-work-dir t)
        (when (and (file-exists-p pkg-dir)
                   (not (file-exists-p (expand-file-name ".git" pkg-dir))))
          (delete-directory pkg-dir t))
        (when (and (file-exists-p (expand-file-name ".git" pkg-dir))
                   (not (equal (elpaish--git-string pkg-dir "remote" "get-url" "origin")
                               repo-target)))
          (delete-directory pkg-dir t))
        (if (file-exists-p (expand-file-name ".git" pkg-dir))
            (progn
              (elpaish--git-run pkg-dir "fetch" "--tags" "--force" "origin")
              (elpaish--git-run pkg-dir "checkout" branch)
              (elpaish--git-run pkg-dir "reset" "--hard" (concat "origin/" branch)))
          (condition-case err
              (elpaish--git-run elpaish-work-dir "clone" "--branch" branch repo-target pkg-dir)
            (error
             (when (and (file-exists-p pkg-dir)
                        (not (file-exists-p (expand-file-name ".git" pkg-dir))))
               (ignore-errors (delete-directory pkg-dir t)))
             (signal (car err) (cdr err)))))
        pkg-dir))))

(defun elpaish--recipe-source-dir-relative (recipe)
  "Return RECIPE's `:source-dir' relative path, or nil when it is the repo root."
  (let ((source-dir (or (elpaish-recipe-source-directory-path recipe) ".")))
    (unless (string= source-dir ".")
      (string-remove-suffix "/" source-dir))))

(defun elpaish--recipe-source-path (recipe)
  "Return the absolute source directory for RECIPE, honoring `:source-dir'."
  (let ((repo-dir (elpaish--resolve-repo-path recipe))
        (rel (elpaish--recipe-source-dir-relative recipe)))
    (if rel
        (expand-file-name rel repo-dir)
      repo-dir)))

(defun elpaish--git-run (dir &rest args)
  "Run git ARGS in DIR, signaling an error with output on non-zero exit."
  (let ((default-directory (file-name-as-directory (expand-file-name dir))))
    (with-temp-buffer
      (let ((exit (apply #'call-process "git" nil (list t t) nil args)))
        (unless (and (numberp exit) (zerop exit))
          (error "git %s failed (exit %s) in %s: %s"
                 (string-join args " ") exit default-directory
                 (string-trim (buffer-string))))))))

(defun elpaish--git-string (dir &rest args)
  "Execute Git command ARGS in DIR silently into a temporary buffer.
Return trimmed stdout string on exit 0, or nil on failure."
  (let ((default-directory (if (and dir (file-directory-p dir))
                               (file-name-as-directory (expand-file-name dir))
                             default-directory)))
    (with-temp-buffer
      (let ((exit (apply #'call-process "git" nil (list t nil) nil args)))
        (when (and (numberp exit) (zerop exit))
          (string-trim (buffer-string)))))))

(defun elpaish--git-lines (dir &rest args)
  "Execute Git command ARGS in DIR silently.
Return list of non-empty output lines on success, or nil on failure."
  (when-let* ((str (apply #'elpaish--git-string dir args)))
    (split-string str "\n" t)))

(defun elpaish--current-hash (repo-dir &optional source-dir-rel)
  "Get current HEAD hash in REPO-DIR, optionally scoped to SOURCE-DIR-REL."
  (or (if (and source-dir-rel (file-exists-p (expand-file-name ".git" repo-dir)))
          (elpaish--git-string repo-dir "log" "-1" "--format=%H" "--" source-dir-rel)
        (elpaish--git-string repo-dir "rev-parse" "HEAD"))
      "uncommitted"))

(defun elpaish--commit-delta (repo-dir built-hash &optional source-dir-rel)
  "Calculate commit count between BUILT-HASH and HEAD in REPO-DIR.
When SOURCE-DIR-REL is non-nil, scope the count to that subtree."
  (if (seq-contains-p '(nil "" "uncommitted") built-hash)
      "New"
    (or (if source-dir-rel
            (elpaish--git-string repo-dir "rev-list" "--count" (concat built-hash "..HEAD") "--" source-dir-rel)
          (elpaish--git-string repo-dir "rev-list" "--count" (concat built-hash "..HEAD")))
        "0")))

;;; Release Stream Version Derivation Engine

(defun elpaish--get-snapshot-version (repo-dir &optional source-dir-rel)
  "Return pure UTC date version string (YYYYMMDD.HHMMSS) for REPO-DIR.
When SOURCE-DIR-REL is non-nil, scope the Git log query to that subtree so
that unrelated monorepo packages do not bump each other's snapshot version.
Derives deterministic UTC date strings from Git commit timestamps."
  (or (and (file-directory-p (expand-file-name ".git" repo-dir))
           (when-let* ((epoch-str (if source-dir-rel
                                      (elpaish--git-string repo-dir "log" "-1" "--format=%ct" "--" source-dir-rel)
                                    (elpaish--git-string repo-dir "log" "-1" "--format=%ct"))))
             (unless (string-empty-p (string-trim epoch-str))
               (format-time-string "%Y%m%d.%H%M%S" (seconds-to-time (string-to-number epoch-str)) t))))
      (format-time-string "%Y%m%d.%H%M%S" nil t)))
(defun elpaish--stable-tag-p (tag)
  "Return non-nil if TAG is a clean semver release tag (excluding pre-releases)."
  (and (stringp tag)
       (string-match-p "\\`v?[0-9]+\\.[0-9]+\\(?:\\.[0-9]+\\)*\\'" tag)
       (not (string-match-p "[-._]\\(?:rc\\|pre\\|beta\\|alpha\\|dev\\|preview\\)" tag))))

(defun elpaish--clean-semver-string (tag)
  "Strip leading \\='v\\=' from TAG."
  (if (string-prefix-p "v" tag)
      (substring tag 1)
    tag))

(defun elpaish--get-stable-version (repo-dir)
  "Return highest clean stable semver tag version in REPO-DIR, or nil if none."
  (when (file-directory-p (expand-file-name ".git" repo-dir))
    (let* ((all-tags (or (elpaish--git-lines repo-dir "tag" "-l" "--sort=-v:refname") nil))
           (stable-tags (seq-filter #'elpaish--stable-tag-p all-tags)))
      (when stable-tags
        (elpaish--clean-semver-string (car stable-tags))))))
(defun elpaish--normalize-staging-version (raw-ver)
  "Parse and normalize raw Git version string RAW-VER to clean semver format."
  (let ((clean (if (string-prefix-p "v" raw-ver) (substring raw-ver 1) raw-ver)))
    ;; Handle git-describe format: 1.2.0-4-gabcdef -> 1.2.0.4
    (if (string-match "\\`\\([0-9]+\\(?:\\.[0-9]+\\)*\\)[-. ]+\\([0-9]+\\)[-. ]+g[0-9a-fA-F]+\\'" clean)
        (format "%s.%s" (match-string 1 clean) (match-string 2 clean))
      ;; Replace hyphens with dots
      (setq clean (replace-regexp-in-string "-+" "." clean))
      ;; Clean up double dots or dotted pre-release: 1.2.0.rc.1 -> 1.2.0.rc1
      (setq clean (replace-regexp-in-string "\\.\\(rc\\|pre\\|beta\\|alpha\\)\\." ".\\1" clean))
      ;; Validate with version-to-list
      (condition-case nil
          (progn
            (ignore (version-to-list clean))
            clean)
        (error
         (let ((nums (seq-filter (lambda (s) (string-match-p "\\`[0-9]+\\'" s))
                                 (split-string clean "[^0-9a-zA-Z]+" t))))
           (if nums
               (string-join nums ".")
             (format-time-string "%Y%m%d.%H%M%S" nil t))))))))

(cl-defun elpaish--get-staging-version (repo-dir)
  "Return pre-release or git-describe version string for REPO-DIR."
  (let ((default-directory repo-dir))
    (unless (file-directory-p (expand-file-name ".git" repo-dir))
      (cl-return-from elpaish--get-staging-version
        (format "0.0.0.%s" (elpaish--get-snapshot-version repo-dir))))
    ;; 1. Check if any pre-release tags exist
    (let* ((all-tags (or (elpaish--git-lines repo-dir "tag" "-l" "--sort=-v:refname") nil))
           (pre-tags (seq-filter (lambda (tg)
                                   (and (string-match-p "\\`v?[0-9]" tg)
                                        (string-match-p "[-._]\\(?:rc\\|pre\\|beta\\|alpha\\)" tg)))
                                 all-tags)))
      (if pre-tags
          (elpaish--normalize-staging-version (car pre-tags))
        ;; 2. Fall back to git describe or commit count
        (let ((desc (or (elpaish--git-string repo-dir "describe" "--tags" "--always" "--long")
                        (elpaish--git-string repo-dir "describe" "--always"))))
          (cond
           ((and desc (string-match "\\`v?\\([0-9]+\\.[0-9]+\\(?:\\.[0-9]+\\)*\\)-\\([0-9]+\\)-g\\([0-9a-fA-F]+\\)\\'" desc))
            (let ((tag-part (match-string 1 desc))
                  (commits-ahead (match-string 2 desc)))
              (if (string= commits-ahead "0")
                  (elpaish--clean-semver-string tag-part)
                (format "%s.%s" tag-part commits-ahead))))
           ((and desc (string-match "\\`v?\\([0-9]+\\.[0-9]+\\(?:\\.[0-9]+\\)*\\)\\'" desc))
            (match-string 1 desc))
           (t
            (let ((count (or (elpaish--git-string repo-dir "rev-list" "--count" "HEAD") "1")))
              (format "0.0.0.%s" count)))))))))

(defun elpaish-derive-version (recipe &optional stream)
  "Derive package version string for RECIPE on STREAM.
STREAM resolves via `elpaish-stream-strategy'.  Return normalized version
string, or nil for `stable' if no tag is present."
  (let* ((repo-dir (elpaish--resolve-repo-path recipe))
         (source-dir-rel (elpaish--recipe-source-dir-relative recipe))
         (canon (elpaish-canonical-stream (or stream 'snapshot)))
         (strategy (elpaish-stream-strategy canon))
         (raw-ver (pcase strategy
                    ('snapshot
                     (elpaish--get-snapshot-version repo-dir source-dir-rel))
                    ('stable
                     (elpaish--get-stable-version repo-dir))
                    ('staging
                     (elpaish--get-staging-version repo-dir))
                    (_
                     (elpaish--get-snapshot-version repo-dir source-dir-rel)))))
    (when raw-ver
      (condition-case nil
          (package-version-join (version-to-list raw-ver))
        (error raw-ver)))))
;;; In-Memory Version Header Injection & Packaging

(defun elpaish--inject-version-header (version-str)
  "Ensure current buffer has a `;; Version: VERSION-STR' header line."
  (save-excursion
    (goto-char (point-min))
    (if (re-search-forward "^;;\\s-*\\(?:Package-\\)?Version:\\s-*.*$" nil t)
        (replace-match (format ";; Version: %s" version-str))
      (goto-char (point-min))
      (if (re-search-forward "^;;\\s-*Author:" nil t)
          (beginning-of-line)
        (forward-line 1))
      (insert (format ";; Version: %s\n" version-str)))))

(defun elpaish--sibling-main-files (recipe)
  "Return other recipes' main-file basenames sharing RECIPE source directory.
Lets a package's default `:files' pattern (e.g. \"*.el\") safely glob its
whole source directory without also sweeping up a sibling package's entry
point when two recipes are registered against the same directory."
  (when recipe
    (let ((own-path (elpaish--recipe-source-path recipe)))
      (delq nil
            (mapcar (lambda (other)
                      ;; Compare by name, not identity: a recipe deserialized in a
                      ;; sprite worker is `equal' but not `eq' to its registry entry,
                      ;; which would otherwise make a package its own sibling and
                      ;; drop its main file from the build.
                      (when (and (not (equal (elpaish-recipe-name other)
                                             (elpaish-recipe-name recipe)))
                                 (or (not (elpaish-recipe-disabled other))
                                     (elpaish--local-repo-path other))
                                 (equal (elpaish--recipe-source-path other) own-path))
                        (let ((oname (elpaish-recipe-name other)))
                          (if (string-suffix-p ".el" oname) oname (concat oname ".el")))))
                    (hash-table-values elpaish-registry))))))

(defcustom elpaish-include-org-files t
  "Whether to include org documentation files in built packages by default.
When non-nil, .org files in the package directory tree (such as docs/*.org)
are bundled into package archives unless excluded by recipe configuration."
  :type 'boolean
  :group 'elpaish)

(defun elpaish--collect-org-files (repo-dir recipe)
  "Collect relative paths of org documentation files in REPO-DIR for RECIPE."
  (let* ((org-cfg (if recipe (elpaish-recipe-org-files recipe) elpaish-include-org-files))
         (exclude-patterns (when recipe (elpaish-recipe-exclude-files recipe)))
         (test-dir (when recipe (elpaish-recipe-test-directory-path recipe))))
    (when org-cfg
      (let* ((all-org (when (file-directory-p repo-dir)
                        (directory-files-recursively repo-dir "\\.org\\'")))
             (rel-org (mapcar (lambda (p) (file-relative-name p repo-dir)) all-org)))
        (seq-filter
         (lambda (rel)
           (let ((base (file-name-nondirectory rel)))
             (and
              ;; Exclude hidden files and directories (.git, .agent-shell, .#..., etc.)
              (not (string-match-p "\\(?:\\`\\|/\\)\\." rel))
              ;; Exclude autosave and backup files
              (not (string-prefix-p "#" base))
              (not (string-suffix-p "~" base))
              ;; Exclude test directories
              (not (string-match-p "\\`tests?/" rel))
              (not (and test-dir (string-prefix-p (file-name-as-directory test-dir) rel)))
              (not (string-prefix-p "test-" base))
              ;; Exclude build/cache directories
              (not (string-match-p "\\`\\(?:elpa\\|elpa-ci\\|_build\\|public\\|dist\\)/" rel))
              ;; If org-cfg is a list of patterns/prefixes, ensure rel matches at least one
              (or (eq org-cfg t)
                  (seq-some
                   (lambda (pat)
                     (or (string-prefix-p pat rel)
                         (string-prefix-p (file-name-as-directory pat) rel)
                         (string-match-p (wildcard-to-regexp pat) rel)
                         (string-match-p (wildcard-to-regexp pat) base)))
                   (if (listp org-cfg) org-cfg (list org-cfg))))
              ;; Exclude explicit recipe exclude patterns
              (not (and exclude-patterns
                        (seq-some (lambda (epat)
                                    (or (string= rel epat)
                                        (string= base epat)
                                        (string-match-p (wildcard-to-regexp epat) rel)
                                        (string-match-p (wildcard-to-regexp epat) base)))
                                  exclude-patterns))))))
         rel-org)))))

(defconst elpaish-bundled-doc-patterns
  '("README" "README.*" "readme" "readme.*"
    "LICENSE" "LICENSE.*" "license" "license.*"
    "COPYING" "COPYING.*" "copying" "copying.*"
    "UNLICENSE" "UNLICENSE.*")
  "Wildcard patterns for documentation and licensing files bundled into packages.")

(defconst elpaish--excluded-asset-dirs
  '("__pycache__" ".pytest_cache" ".venv" "venv" "node_modules" ".git" ".github")
  "Directory names excluded when collecting recursive asset trees.")

(defun elpaish--excluded-asset-dir-p (dir)
  "Return non-nil if DIR's basename is in `elpaish--excluded-asset-dirs'."
  (member (file-name-nondirectory (directory-file-name dir))
          elpaish--excluded-asset-dirs))

(defun elpaish--recursive-glob-to-regexp (pattern)
  "Convert recursive glob PATTERN (supporting `**') into an anchored regexp."
  (let ((i 0)
        (len (length pattern))
        (rx "\\`"))
    (while (< i len)
      (cond
       ((and (<= (+ i 3) len) (string= (substring pattern i (+ i 3)) "**/"))
        (setq rx (concat rx "\\(?:.*/\\)?")
              i (+ i 3)))
       ((and (<= (+ i 2) len) (string= (substring pattern i (+ i 2)) "**"))
        (setq rx (concat rx ".*")
              i (+ i 2)))
       ((eq (aref pattern i) ?*)
        (setq rx (concat rx "[^/]*")
              i (1+ i)))
       ((eq (aref pattern i) ??)
        (setq rx (concat rx "[^/]")
              i (1+ i)))
       (t
        (setq rx (concat rx (regexp-quote (char-to-string (aref pattern i))))
              i (1+ i)))))
    (concat rx "\\'")))

(defun elpaish--expand-file-pattern (repo-dir pat)
  "Expand file or directory pattern PAT under REPO-DIR to relative paths."
  (let ((clean (directory-file-name pat)))
    (cond
     ((file-directory-p (expand-file-name clean repo-dir))
      (let ((base (expand-file-name clean repo-dir)))
        (mapcar (lambda (p) (file-relative-name p repo-dir))
                (directory-files-recursively
                 base ".*" nil
                 (lambda (dir) (not (elpaish--excluded-asset-dir-p dir)))))))
     ((string-match-p "\\*\\*" pat)
      (let* ((prefix (if (string-match "\\`\\([^[*?]*\\)/" pat)
                         (match-string 1 pat)
                       nil))
             (search-root (if (and prefix (not (string-empty-p prefix))
                                   (file-directory-p (expand-file-name prefix repo-dir)))
                              (expand-file-name prefix repo-dir)
                            repo-dir))
             (rx (elpaish--recursive-glob-to-regexp pat)))
        (seq-filter
         (lambda (rel) (string-match-p rx rel))
         (mapcar (lambda (p) (file-relative-name p repo-dir))
                 (directory-files-recursively
                  search-root ".*" nil
                  (lambda (dir) (not (elpaish--excluded-asset-dir-p dir))))))))
     ((string-match-p "[*?]" pat)
      (file-expand-wildcards pat))
     ((file-exists-p pat)
      (list pat)))))

(defun elpaish--collect-files (repo-dir patterns &optional pkg-name recipe)
  "Collect relative file paths in REPO-DIR matching PATTERNS.
Supports single-level wildcards, `**' recursive globs, and directory
entries.  Also includes README, LICENSE, and org documentation files.
Excludes tests, caches, virtualenvs, and generated descriptor files.
PKG-NAME overrides base name detection.
When RECIPE is given, also excludes any sibling recipe's main file that
shares RECIPE's source directory, other packages' descriptor files,
and any patterns in RECIPE's `:exclude-files'."
  (let* ((default-directory repo-dir)
         (name-str (and pkg-name (if (symbolp pkg-name) (symbol-name pkg-name) pkg-name)))
         (sibling-mains (elpaish--sibling-main-files recipe))
         (user-patterns (or patterns '("*.el")))
         (exclude-patterns (when recipe (elpaish-recipe-exclude-files recipe)))
         (info-files-input (when recipe (elpaish-recipe-info-files recipe)))
         (explicit-info-files
          (when (and info-files-input (not (eq info-files-input t)))
            (seq-filter #'file-exists-p
                        (if (listp info-files-input) info-files-input (list info-files-input)))))
         (explicit-files
          (seq-mapcat (lambda (pat) (elpaish--expand-file-pattern repo-dir pat))
                      user-patterns))
         (doc-files
          (seq-mapcat #'file-expand-wildcards elpaish-bundled-doc-patterns))
         (org-files (elpaish--collect-org-files repo-dir recipe))
         (junk-dir-rx
          "\\(?:\\`\\|/\\)\\(?:__pycache__\\|\\.pytest_cache\\|\\.venv\\|venv\\|node_modules\\|\\.git\\|\\.github\\)\\(?:/\\|\\'\\)"))
    (thread-last (append explicit-files explicit-info-files doc-files org-files)
      (seq-filter #'file-regular-p)
      (seq-remove (lambda (f)
                    (let ((base (file-name-nondirectory f)))
                      (or (string-match-p "\\`\\.#" base)
                          (string-match-p junk-dir-rx f)
                          (string-suffix-p ".elc" base)
                          (string-suffix-p ".pyc" base)
                          (string-suffix-p ".pyo" base)
                          (string-suffix-p "-autoloads.el" base)
                          ;; Exclude own generated pkg.el if not explicitly requested
                          (and name-str (string= base (format "%s-pkg.el" name-str))
                               (not (member base user-patterns)))
                          ;; Exclude any other package's -pkg.el descriptor (unless it is this package's own code file <name>.el)
                          (and (string-suffix-p "-pkg.el" base)
                               (not (and name-str (string= base (format "%s.el" name-str))))
                               (not (and name-str (string= base (format "%s-pkg.el" name-str)))))
                          (string-match-p "\\`tests?/" f)
                          (and (string-prefix-p "test-" base)
                               (string-suffix-p ".el" base))
                          (string-suffix-p "-test.el" base)
                          (string-suffix-p "-tests.el" base)
                          (member base sibling-mains)
                          ;; Exclude explicit exclude patterns
                          (and exclude-patterns
                               (seq-some (lambda (epat)
                                           (or (string= f epat)
                                               (string= base epat)
                                               (string-match-p (wildcard-to-regexp epat) f)
                                               (string-match-p (wildcard-to-regexp epat) base)))
                                         exclude-patterns))))))
      (seq-uniq))))
(defun elpaish--normalize-requires (reqs)
  "Normalize REQS list into canonical `(SYM VERSION-LIST)' pairs."
  (mapcar (lambda (r)
            (let* ((dep (if (consp r) (car r) r))
                   (raw-ver (if (consp r) (cadr r) nil))
                   (ver-list (cond
                              ((null raw-ver) '(0))
                              ((stringp raw-ver) (version-to-list raw-ver))
                              ((listp raw-ver) raw-ver)
                              (t '(0)))))
              (list dep ver-list)))
          reqs))

(defun elpaish--effective-setup-spec (recipe)
  "Return normalized `:elpaish-setup' plist for RECIPE, or nil."
  (when recipe
    (let ((spec (copy-sequence (elpaish-recipe-setup recipe)))
          (manifest (elpaish-recipe-setup-manifest recipe)))
      (when (and manifest (not (plist-member spec :manifest)))
        (setq spec (plist-put spec :manifest manifest)))
      spec)))

(cl-defun elpaish--generate-pkg-file (dest-file name &key version summary reqs url keywords setup)
  "Write `<pkg>-pkg.el' descriptor for NAME at DEST-FILE.
VERSION, SUMMARY, REQS, URL, KEYWORDS, and SETUP provide the descriptor
metadata."
  (with-temp-file dest-file
    (insert ";; -*- no-byte-compile: t -*-\n")
    (let ((req-forms (mapcar (lambda (r)
                               (let ((dep (if (consp r) (car r) r))
                                     (ver (if (consp r) (cadr r) "0")))
                                 (list dep (cond ((null ver) "0")
                                                 ((stringp ver) ver)
                                                 (t (package-version-join ver))))))
                             reqs))
          (extra-parts (delq nil
                             (list (when url (format ":url %S" url))
                                   (when keywords (format ":keywords '%S" keywords))
                                   (when setup (format ":elpaish-setup '%S" setup))))))
      (insert (format "(define-package %S %S %S\n  '%S\n"
                      name version (or summary "No description") req-forms))
      (when extra-parts
        (insert (format "  %s" (string-join extra-parts " "))))
      (insert ")\n"))))

(defvar elpaish--texinfo-warned nil
  "Non-nil if missing texinfo tools warning has already been logged.")

(defun elpaish--texinfo-available-p ()
  "Return non-nil if makeinfo and install-info exist in `exec-path'."
  (and (executable-find "makeinfo")
       (executable-find "install-info")))

(defun elpaish--check-texinfo-prerequisites ()
  "Warn if texinfo executables are missing and info generation is enabled."
  (when (and elpaish-generate-info-manuals
             (not elpaish--texinfo-warned)
             (not (elpaish--texinfo-available-p)))
    (setq elpaish--texinfo-warned t)
    (logx 'warn :msg "Warning: `texinfo' (makeinfo/install-info) not found in PATH; info manual generation will be skipped.")))

(defun elpaish--files-as-package-build-alist (files)
  "Convert list of relative paths FILES into a package-build (SRC . REL) alist."
  (mapcar (lambda (f) (cons f f)) files))

(cl-defun elpaish--create-tar-package (repo-dir dest-file pkg-name-ver name files
                                                 &key version summary reqs url keywords
                                                 setup recipe info-files info-skip)
  "Create a tar package at DEST-FILE for FILES in REPO-DIR named PKG-NAME-VER.
NAME is the package's base name.  VERSION, SUMMARY, REQS, URL, KEYWORDS,
and SETUP are forwarded to `elpaish--generate-pkg-file'.
RECIPE or INFO-SKIP governs whether Info manual generation runs."
  (let* ((temp-dir (make-temp-file "elpaish-pkg-" t))
         (pkg-subdir (expand-file-name pkg-name-ver temp-dir)))
    (unwind-protect
        (progn
          (make-directory pkg-subdir t)
          (dolist (rel-file files)
            (let ((dst (expand-file-name rel-file pkg-subdir)))
              (make-directory (file-name-directory dst) t)
              (copy-file (expand-file-name rel-file repo-dir) dst t)))
          ;; Generate <pkg>-pkg.el inside tarball root
          (elpaish--generate-pkg-file (expand-file-name (format "%s-pkg.el" name) pkg-subdir) name
                                       :version version :summary summary :reqs reqs
                                       :url url :keywords keywords
                                       :setup (or setup (elpaish--effective-setup-spec recipe)))
          ;; Build-time Info manual generation via package-build.el (opt-in)
          (let* ((rec-info (if recipe (elpaish-recipe-info-files recipe) info-files))
                 (skip (or (and recipe (elpaish-recipe-info-skip recipe)) info-skip))
                 (doc-files
                  (when (and elpaish-generate-info-manuals
                             (not skip)
                             rec-info)
                    (if (eq rec-info t)
                        (seq-filter (lambda (f)
                                      (member (file-name-extension f) '("org" "texi" "texinfo")))
                                    files)
                      (let ((specified (mapcar (lambda (f) (string-trim (if (symbolp f) (symbol-name f) f)))
                                               (if (listp rec-info) rec-info (list rec-info)))))
                        (seq-filter (lambda (f)
                                      (or (member f specified)
                                          (member (file-name-nondirectory f) specified)
                                          (member (file-relative-name f) specified)))
                                    files))))))
            (when doc-files
              (cond
               ((not (elpaish--texinfo-available-p))
                (elpaish--check-texinfo-prerequisites))
               ((not (require 'package-build nil t))
                (logx 'warn :msg (format "Warning: `package-build' is not available; info manual generation will be skipped for %s." name)
                      :pkg name))
               (t
                (let* ((doc-staging (expand-file-name "doc-staging" temp-dir))
                       (org-files (seq-filter (lambda (f) (string-suffix-p ".org" f)) doc-files))
                       (rcp (make-instance 'package-recipe
                                           :name (if (symbolp name) (symbol-name name) name)
                                           :org-exports (or org-files doc-files)))
                       (package-build-run-recipe-org-exports t)
                       (package-build--use-sandbox nil)
                       (package-build-archive-dir temp-dir)
                       (default-directory doc-staging))
                  (make-directory doc-staging t)
                  (dolist (df doc-files)
                    (let ((src (expand-file-name df pkg-subdir))
                          (dst (expand-file-name df doc-staging)))
                      (when (file-exists-p src)
                        (make-directory (file-name-directory dst) t)
                        (copy-file src dst t))))
                  (with-demoted-errors "Info generation error: %S"
                    (package-build--generate-info-files
                     rcp
                     (elpaish--files-as-package-build-alist doc-files)
                     pkg-subdir))
                  ;; Clean up converted source doc files from pkg-subdir so only
                  ;; the generated .info and dir files are bundled into the tarball.
                  (dolist (df doc-files)
                    (let ((copied-doc (expand-file-name df pkg-subdir)))
                      (when (file-exists-p copied-doc)
                        (delete-file copied-doc)
                        (let ((parent (file-name-directory copied-doc)))
                          (while (and (not (equal (directory-file-name parent)
                                                  (directory-file-name pkg-subdir)))
                                      (file-directory-p parent)
                                      (null (directory-files parent nil "^[^.]" t)))
                            (delete-directory parent)
                            (setq parent (file-name-directory (directory-file-name parent)))))))))))))
          (let ((default-directory temp-dir))
            (call-process "tar" nil nil nil "-cf" dest-file pkg-name-ver)))
      (delete-directory temp-dir t))))
;;; Dependency Verification

;;;###autoload
(defun elpaish-dependency-valid-p (dep)
  "Return non-nil if dependency DEP is builtin, in MELPA, or in `elpaish-registry'."
  (let* ((sym (cond ((symbolp dep) dep)
                    ((stringp dep) (intern dep))
                    ((consp dep) (if (symbolp (car dep)) (car dep) (intern (car dep))))
                    (t nil))))
    (when sym
      (or (eq sym 'emacs)
          (package-built-in-p sym)
          (package-installed-p sym)
          (and (fboundp 'locate-library) (locate-library (symbol-name sym)))
          (and (boundp 'elpaish-registry)
               (hash-table-p elpaish-registry)
               (or (gethash (symbol-name sym) elpaish-registry)
                   (gethash (concat (symbol-name sym) ".el") elpaish-registry)))
          (and (bound-and-true-p package-archive-contents)
               (assq sym package-archive-contents))
          ;; Known external/MELPA package dependencies fallback
          (memq sym '(a agent-shell alert async cape closql compat consult consult-flycheck
                        consult-flyspell corfu dash deadgrep deferred delight denote denote-org
                        denote-review denote-sequence embark emojify f flycheck flycheck-aspell
                        flycheck-eglot flycheck-vale flyspell-correct ghub gptel ht htmlize kv
                        llama magit magit-section marginalia markdown-mode marshal modus-themes nerd-icons
                        orderless ox-gfm package-build package-lint package-recipe projectile
                        request s telega tempel tracking transient uuidgen vertico web-server
                        yaml))))))

(defun elpaish--recipe-provided-features (recipe)
  "Return list of feature/package symbols provided internally by RECIPE."
  (when (and (fboundp 'elpaish-recipe-p) (elpaish-recipe-p recipe))
    (let ((name (elpaish-recipe-name recipe))
          (files (elpaish-recipe-files recipe))
          (provided nil))
      (push (intern name) provided)
      (dolist (f (or files (list (concat name ".el"))))
        (when (string-suffix-p ".el" f)
          (let ((feat (string-remove-suffix ".el" (file-name-nondirectory f))))
            (push (intern feat) provided))))
      (delete-dups provided))))

;;;###autoload
(defun elpaish-check-recipe-dependencies (recipe)
  "Check that RECIPE dependencies are builtin, in MELPA, ELPAish, or self-provided.
Returns a list of invalid dependency symbols, or nil if all are valid."
  (let* ((recipe-obj (cond ((and (fboundp 'elpaish-recipe-p) (elpaish-recipe-p recipe)) recipe)
                           ((stringp recipe) (and (boundp 'elpaish-registry) (gethash recipe elpaish-registry)))
                           ((symbolp recipe) (and (boundp 'elpaish-registry) (gethash (symbol-name recipe) elpaish-registry)))
                           (t nil)))
         (provided (when recipe-obj (elpaish--recipe-provided-features recipe-obj)))
         (reqs (when recipe-obj
                 (append (when (fboundp 'elpaish-recipe-requires)
                           (elpaish-recipe-requires recipe-obj))
                         (when-let* (((or (not (elpaish-recipe-disabled recipe-obj))
                                          (elpaish--local-repo-path recipe-obj)))
                                     (repo-dir (and (fboundp 'elpaish--recipe-source-path)
                                                    (let ((dir (elpaish--recipe-source-path recipe-obj)))
                                                      (and (file-directory-p dir) dir))))
                                     (name (elpaish-recipe-name recipe-obj))
                                     (main-file (expand-file-name
                                                 (if (string-suffix-p ".el" name) name (concat name ".el"))
                                                 repo-dir)))
                           (when (file-exists-p main-file)
                             (unless (fboundp 'elpaish-extract-header-requires)
                               (require 'elpaish-recipes))
                             (elpaish-extract-header-requires main-file))))))
         (invalid nil))
    (dolist (req reqs)
      (let ((dep-sym (if (consp req) (car req) req)))
        (unless (or (memq dep-sym provided)
                    (elpaish-dependency-valid-p dep-sym))
          (push dep-sym invalid))))
    (nreverse (delete-dups invalid))))
;;;###autoload
(defun elpaish-validate-all-dependencies ()
  "Validate that all dependencies of packages are builtin, MELPA, or ELPAish.
Returns an alist of (package . invalid-deps) for any packages with invalid
dependencies."
  (interactive)
  (let ((invalid-map nil))
    (dolist (recipe (hash-table-values elpaish-registry))
      (when-let* ((invalid (elpaish-check-recipe-dependencies recipe)))
        (push (cons (elpaish-recipe-name recipe) invalid) invalid-map)))
    (if invalid-map
        (progn
          (logx 'error :msg (format "Invalid dependencies found: %S" invalid-map)
                :invalid-deps invalid-map)
          invalid-map)
      (when (called-interactively-p 'any)
        (logx 'info :msg "All registered package dependencies are valid (builtin, MELPA, or ELPAish)."))
      nil)))

(defvar elpaish--preflight-cache (make-hash-table :test 'equal)
  "Cache of recipe name -> preflight result (t or nil) for current build run.
Avoids re-running preflight test suites redundantly across multiple streams.")

(defvar elpaish--preflight-diagnostics (make-hash-table :test 'equal)
  "Cache of recipe name -> preflight diagnostic error list.")

(defvar elpaish--last-build-error nil
  "Last failure diagnostic recorded during `elpaish-build-package'.")

(defun elpaish-preflight-package (recipe)
  "Execute preflight quality gates on RECIPE.
Returns t if checks pass, nil if quarantined."
  (if (not elpaish-run-preflight)
      t
    (let* ((name (elpaish-recipe-name recipe))
           (cached (gethash name elpaish--preflight-cache 'not-found)))
      (if (not (eq cached 'not-found))
          cached
        (let ((result (elpaish-preflight-package-1 recipe)))
          (puthash name result elpaish--preflight-cache)
          result)))))

(defun elpaish-preflight-package-1 (recipe)
  "Internal uncached preflight execution on RECIPE."
  (let ((skip (elpaish-recipe-preflight-skip recipe)))
    (if (or (eq skip t) (eq skip 't) (and (listp skip) (memq 'all skip)))
        t
      (if-let* ((invalid-deps (elpaish-check-recipe-dependencies recipe)))
          (progn
            (logx 'warn :msg (format "PREFLIGHT QUARANTINE for %s: invalid dependency (%s) — must be builtin, in MELPA, or registered in ELPAish"
                                     (elpaish-recipe-name recipe)
                                     (mapconcat #'symbol-name invalid-deps ", "))
                  :pkg (elpaish-recipe-name recipe) :invalid-deps invalid-deps)
            nil)
        (unless (fboundp 'elpaish-ensure-package-dependencies)
          (require 'elpaish-recipes))
        (elpaish-ensure-package-dependencies recipe)
        (dolist (r (hash-table-values elpaish-registry))
          (when (and (not (equal (elpaish-recipe-name r) (elpaish-recipe-name recipe)))
                     (elpaish--local-repo-path r))
            (condition-case err
                (elpaish-ensure-package-dependencies r)
              (error
               (logx 'warn :msg (format "Skipping sibling dependency setup for %s: %s"
                                        (elpaish-recipe-name r)
                                        (error-message-string err))
                     :pkg (elpaish-recipe-name r)
                     :error (error-message-string err))))))
        (unless (featurep 'elpaish-check)
          (require 'elpaish-check nil t))
        (if (fboundp 'elpaish-check-package)
            (let* ((repo-dir (elpaish--recipe-source-path recipe))
                   (name (elpaish-recipe-name recipe))
                   (main-file (if (string-suffix-p ".el" name) name (concat name ".el")))
                   (sibling-dirs
                    (seq-keep (lambda (r)
                                (unless (equal (elpaish-recipe-name r) name)
                                  (when-let* ((local (elpaish--local-repo-path r)))
                                    (if-let* ((rel (elpaish--recipe-source-dir-relative r)))
                                        (expand-file-name rel local)
                                      local))))
                              (hash-table-values elpaish-registry)))
                   (elpa-dirs (elpaish-check--installed-package-dirs name))
                   (extra-dirs (delete-dups (append sibling-dirs elpa-dirs)))
                   (tdir (elpaish-recipe-test-directory-path recipe))
                   (res (elpaish-check-package repo-dir
                                               :main-file (and (file-exists-p (expand-file-name main-file repo-dir)) main-file)
                                               :test-dir tdir
                                               :skip-checks skip
                                               :extra-load-path extra-dirs))
                   (passed (plist-get res :passed))
                   (errs (plist-get res :errors)))
              (unless passed
                (setf (map-elt elpaish--preflight-diagnostics name) errs)
                (logx 'warn :msg (format "PREFLIGHT QUARANTINE for %s: %d error(s)"
                                         name (length errs))
                      :pkg name :error-count (length errs) :errors errs)
                (dolist (e errs)
                  (logx 'warn :msg (format "   - %s" e) :pkg name :error e)))
              passed)
          t)))))

;;; GPG Package & Archive Signing Pipeline

(defun elpaish--detect-secret-key-id ()
  "Return the key ID or fingerprint of the first secret signing key in GPG keyring."
  (when (executable-find "gpg")
    (with-temp-buffer
      (when (zerop (call-process "gpg" nil t nil "--list-secret-keys" "--with-colons"))
        (goto-char (point-min))
        (let (fpr)
          (while (and (not fpr) (re-search-forward "^fpr:::::::::+\\([0-9A-Fa-f]+\\):" nil t))
            (setq fpr (match-string 1)))
          fpr)))))

(defun elpaish--get-signing-key ()
  "Resolve active GPG key ID from custom var, environment, or secret keyring."
  (or (and elpaish-gpg-key (not (string-prefix-p "-----BEGIN" elpaish-gpg-key)) elpaish-gpg-key)
      (let ((k (getenv "ELPAISH_KEY_ID")))
        (and k (not (string-prefix-p "-----BEGIN" k)) (not (string-empty-p k)) k))
      (let ((k (getenv "ELPAISH_GPG_KEY")))
        (and k (not (string-prefix-p "-----BEGIN" k)) (not (string-empty-p k)) k))
      (elpaish--detect-secret-key-id)
      nil))

(defun elpaish--get-signing-passphrase ()
  "Resolve GPG passphrase from custom var or environment."
  (or elpaish-gpg-passphrase
      (getenv "ELPAISH_GPG_PASSPHRASE")
      ""))

(defun elpaish--sign-with-gpg-cli (file sig-file key-id passphrase)
  "Sign FILE generating detached signature SIG-FILE using `gpg' CLI in batch mode.
KEY-ID is the signing key.  PASSPHRASE is the optional passphrase."
  (let* ((pass (or passphrase (elpaish--get-signing-passphrase)))
         (args (list "--batch" "--yes" "--detach-sign" "--pinentry-mode" "loopback"))
         (args (if (and key-id (not (string-prefix-p "-----BEGIN" key-id)))
                   (append args (list "--default-key" key-id))
                 args))
         (args (append args (list "--passphrase-fd" "0" "--output" sig-file file))))
    (with-temp-buffer
      (insert pass "\n")
      (apply #'call-process-region (point-min) (point-max) "gpg" t t nil args))))

(defun elpaish--sign-file (file)
  "Generate a detached GPG signature `FILE.sig' for FILE if signing is enabled.
Strictly non-interactive: executes in batch mode via loopback without prompting.
Signals an error if signing is enabled but the signature cannot be produced,
so a misconfigured key or passphrase fails the build instead of silently
publishing an archive without signatures."
  (when elpaish-sign-packages
    (let ((key-id (elpaish--get-signing-key))
          (passphrase (elpaish--get-signing-passphrase))
          (sig-file (concat file ".sig")))
      (when (file-exists-p sig-file)
        (delete-file sig-file))
      (unless (executable-find "gpg")
        (error "elpaish-sign-packages is enabled but `gpg' was not found in PATH"))
      (let ((exit-code (elpaish--sign-with-gpg-cli file sig-file key-id passphrase)))
        (if (and (numberp exit-code) (zerop exit-code) (file-exists-p sig-file))
            (logx 'info :msg (format "Signed %s -> %s"
                                     (file-name-nondirectory file)
                                     (file-name-nondirectory sig-file))
                  :file file :sig-file sig-file)
          (error "Failed to sign %s (gpg exit code %S)"
                 (file-name-nondirectory file) exit-code))))))

;;;###autoload
(cl-defun elpaish-sign-file-headless (file &key key-id passphrase output-file)
  "Sign FILE headlessly generating detached signature for KEY-ID.
Passphrase is provided non-interactively via PASSPHRASE argument,
`elpaish-gpg-passphrase', or `ELPAISH_GPG_PASSPHRASE' environment variable.
Never triggers interactive terminal or GUI pinentry dialogs.
OUTPUT-FILE defaults to FILE.sig.  Return the signature path, or nil."
  (let* ((sig-file (or output-file (concat file ".sig")))
         (resolved-key (or key-id (elpaish--get-signing-key)))
         (resolved-pass (or passphrase (elpaish--get-signing-passphrase))))
    (when (file-exists-p sig-file)
      (delete-file sig-file))
    (if (not (executable-find "gpg"))
        (progn
          (logx 'error :msg "GPG binary not found in PATH")
          nil)
      (let ((exit-code (elpaish--sign-with-gpg-cli file sig-file resolved-key resolved-pass)))
        (if (and (numberp exit-code) (zerop exit-code) (file-exists-p sig-file))
            (progn
              (logx 'info :msg (format "Headless signature created: %s" sig-file)
                    :sig-file sig-file)
              sig-file)
          (logx 'error :msg (format "Headless signing failed for %s (exit code %S)" file exit-code)
                :file file :exit-code exit-code)
          nil)))))
(defun elpaish--gnupg-dir ()
  "Return the active GnuPG configuration and keyring directory."
  (let ((home (getenv "GNUPGHOME")))
    (if (and home (not (string-empty-p (string-trim home))))
        (expand-file-name home)
      (expand-file-name ".gnupg" (getenv "HOME")))))

(defun elpaish--ensure-gpg-agent-loopback ()
  "Ensure gpg-agent is configured to allow loopback pinentry for batch signing."
  (when (executable-find "gpg")
    (let* ((gnupg-dir (elpaish--gnupg-dir))
           (agent-conf (expand-file-name "gpg-agent.conf" gnupg-dir)))
      (make-directory gnupg-dir t)
      (set-file-modes gnupg-dir #o700)
      (unless (and (file-exists-p agent-conf)
                   (with-temp-buffer
                     (insert-file-contents agent-conf)
                     (search-forward "allow-loopback-pinentry" nil t)))
        (with-temp-file agent-conf
          (when (file-exists-p agent-conf)
            (insert-file-contents agent-conf))
          (goto-char (point-max))
          (insert "\nallow-loopback-pinentry\n"))
        (set-file-modes agent-conf #o600)
        (when (executable-find "gpgconf")
          (call-process "gpgconf" nil nil nil "--kill" "gpg-agent"))
        (when (executable-find "gpg-connect-agent")
          (call-process "gpg-connect-agent" nil nil nil "reloadagent" "/bye"))))))

(defun elpaish--warm-gpg-agent ()
  "Ensure `gpg-agent' is running with loopback pinentry enabled.
Warms the agent prior to parallel dispatch to eliminate keyring lock
contention on pubring.kbx and race conditions during agent initialization."
  (when (and elpaish-sign-packages (executable-find "gpg"))
    (elpaish--ensure-gpg-agent-loopback)
    (when (executable-find "gpg-connect-agent")
      (call-process "gpg-connect-agent" nil nil nil "/bye"))))

(defun elpaish-init-signing-from-env ()
  "Initialize GPG signing from `ELPAISH_SIGNING_KEY' environment variable.
Imports key armor, configures loopback pinentry, detects secret key ID,
and enables signing.  Return the detected signing key ID or nil."
  (let ((key-armor (getenv "ELPAISH_SIGNING_KEY"))
        (passphrase (or (getenv "ELPAISH_GPG_PASSPHRASE") "")))
    (when (and key-armor (not (string-empty-p key-armor)) (executable-find "gpg"))
      (elpaish--ensure-gpg-agent-loopback)
      (with-temp-buffer
        (insert key-armor)
        (call-process-region (point-min) (point-max) "gpg" nil nil nil "--batch" "--import"))
      (setq elpaish-sign-packages t)
      (setq elpaish-gpg-passphrase passphrase)
      (setq elpaish-gpg-key (elpaish--detect-secret-key-id))
      (when elpaish-gpg-key
        (logx 'info :msg (format "GPG signing initialized for key %s" elpaish-gpg-key)
              :key-id elpaish-gpg-key))
      elpaish-gpg-key)))

(defun elpaish-setup-signing ()
  "Interactive wizard to guide the user through selecting a GPG signing key."
  (interactive)
  (unless (executable-find "gpg")
    (user-error "GPG executable not found in system PATH"))
  (let* ((keys (or (epg-list-keys (epg-make-context 'OpenPGP) "" t)
                   (user-error "No secret GPG keys found.  Please generate a GPG key first using `gpg --full-generate-key'")))
         (table (thread-last keys
                  (seq-map (lambda (k)
                             (cons (epg-sub-key-id (car (epg-key-sub-key-list k)))
                                   (epg-user-id-string (car (epg-key-user-id-list k))))))))
         (key-id (annotated-completing-read table
                                            :prompt "Select GPG key for signing ELPA packages: "
                                            :require-match t)))
    (setq elpaish-gpg-key key-id
          elpaish-sign-packages t)
    (logx 'info :msg (format "GPG package signing enabled! Selected Key ID: %s." key-id)
          :key-id key-id)))

;;; Key Lifecycle, Subkey Rotation & Secret Sync

(defun elpaish-export-keyring (&optional output-dir key-id)
  "Export binary `elpaish-keyring.gpg' and armored keys for KEY-ID to OUTPUT-DIR."
  (let* ((target-dir (or output-dir elpaish-output-dir))
         (key (or key-id (elpaish--get-signing-key) ""))
         (gpg-bin (executable-find "gpg"))
         (rev-file (expand-file-name "elpaish.rev.asc" target-dir)))
    (make-directory target-dir t)
    ;; Ensure revocation certificate file exists (empty placeholder if no revocation cert is published yet)
    (unless (file-exists-p rev-file)
      (with-temp-file rev-file
        (insert "")))
    (when gpg-bin
      (let ((binary-ring (expand-file-name "elpaish-keyring.gpg" target-dir))
            (armor-pub (expand-file-name "elpaish.pub.asc" target-dir)))
        (call-process gpg-bin nil nil nil "--batch" "--yes" "--output" binary-ring "--export" key)
        (call-process gpg-bin nil nil nil "--batch" "--yes" "--armor" "--output" armor-pub "--export" key)
        (logx 'info :msg (format "Exported public keyrings to %s and %s" binary-ring armor-pub)
              :binary-ring binary-ring :armor-pub armor-pub)))))

;;;###autoload
(cl-defun elpaish-rotate-keys (&key master-key-id repo-slug (output-dir elpaish-output-dir))
  "Rotate GPG signing subkey [S] for MASTER-KEY-ID and export to OUTPUT-DIR.
Syncs with GitHub secrets on REPO-SLUG."
  (unless (executable-find "gpg")
    (user-error "GPG binary not found in PATH"))
  (let* ((master (or master-key-id
                     (if (called-interactively-p 'interactive)
                         (read-string "Primary / Master GPG Key ID or Fingerprint: " (elpaish--get-signing-key))
                       (elpaish--get-signing-key))
                     (user-error "No master key ID specified")))
         (target-repo (or repo-slug elpaish-github-repo-slug))
         (gpg-bin (executable-find "gpg"))
         (gh-bin (executable-find "gh")))

    (logx 'info :msg (format "Generating new 1-year signing subkey for %s..." master)
          :master master)
    (call-process gpg-bin nil nil nil "--batch" "--quick-add-key" master "ed25519" "sign" "1y")
    (elpaish-export-keyring output-dir master)

    (if (not gh-bin)
        (logx 'warn :msg "GitHub CLI `gh' not found; skipped automated secret sync.")
      (with-temp-buffer
        (let ((export-code (call-process gpg-bin nil t nil "--batch" "--armor" "--export-secret-subkeys" master)))
          (if (not (zerop export-code))
              (logx 'warn :msg "Warning: Failed to export secret subkeys for GitHub secret sync.")
            (let ((secret-str (buffer-string)))
              (with-temp-buffer
                (insert secret-str)
                (let ((gh-code (call-process-region (point-min) (point-max) gh-bin nil nil nil
                                                    "secret" "set" "ELPAISH_SIGNING_KEY" "-R" target-repo)))
                  (if (zerop gh-code)
                      (logx 'info :msg (format "Successfully synchronized ELPAISH_SIGNING_KEY secret to %s!" target-repo)
                            :repo target-repo)
                    (logx 'warn :msg (format "Warning: `gh secret set` failed with exit code %d" gh-code)
                          :exit-code gh-code)))))))))

    (logx 'info :msg (format "Key rotation complete for %s." master)
          :master master)))

;;;###autoload
(defun elpaish-revoke-key (key-id &optional output-dir)
  "Publish revocation certificate for KEY-ID to `elpaish.rev.asc' in OUTPUT-DIR."
  (interactive "sKey ID or Fingerprint to revoke: ")
  (unless (executable-find "gpg")
    (user-error "GPG binary not found in PATH"))
  (unless (and key-id (not (string-empty-p key-id)))
    (user-error "No key ID provided for revocation"))
  (let* ((target-dir (or output-dir elpaish-output-dir))
         (rev-file (expand-file-name "elpaish.rev.asc" target-dir))
         (gpg-bin (executable-find "gpg")))
    (make-directory target-dir t)
    (call-process gpg-bin nil nil nil "--batch" "--yes" "--armor" "--output" rev-file "--gen-revoke" key-id)
    (elpaish-export-keyring target-dir)
    (logx 'info :msg (format "Published revocation certificate to %s" rev-file)
          :file rev-file)))

;;; Package Build Engine

(defun elpaish-read-archive-contents (target-dir)
  "Read and parse `archive-contents' from TARGET-DIR if it exists.
Returns a hash table of package-name -> entry-vector."
  (let ((ac-file (expand-file-name "archive-contents" target-dir))
        (tbl (make-hash-table :test 'equal)))
    (when (file-exists-p ac-file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents ac-file)
            (let ((data (read (current-buffer))))
              (when (and (listp data) (eq (car data) 1))
                (dolist (entry (cdr data))
                  (when (and (consp entry) (symbolp (car entry)) (vectorp (cdr entry)))
                    (puthash (symbol-name (car entry)) (cdr entry) tbl))))))
        (error nil)))
    tbl))
(defun elpaish--extract-buffer-metadata (recipe)
  "Extract package metadata from current buffer or fallback to RECIPE defaults.
Returns a plist with :summary, :reqs, :url, and :keywords."
  (let ((pkg-info (condition-case nil (package-buffer-info) (error nil))))
    (if pkg-info
        (list :summary (or (package-desc-summary pkg-info)
                           (and recipe (elpaish-recipe-summary recipe))
                           "No description")
              :reqs (or (package-desc-reqs pkg-info)
                        (and recipe (elpaish-recipe-requires recipe)))
              :url (or (cdr (assoc :url (package-desc-extras pkg-info)))
                       (and recipe (elpaish-recipe-url recipe)))
              :keywords (or (cdr (assoc :keywords (package-desc-extras pkg-info)))
                            (and recipe (elpaish-recipe-keywords recipe))
                            '("tools")))
      ;; Fallback: try parsing a (define-package ...) form if present in buffer
      (save-excursion
        (goto-char (point-min))
        (let ((form (condition-case nil (read (current-buffer)) (error nil))))
          (if (and (listp form) (eq (car form) 'define-package))
              (let* ((summary (nth 3 form))
                     (reqs (condition-case nil (eval (nth 4 form)) (error nil)))
                     (extras (nthcdr 5 form))
                     (url (plist-get extras :url))
                     (raw-kws (plist-get extras :keywords))
                     (keywords (if (and (listp raw-kws) (eq (car raw-kws) 'quote))
                                   (cadr raw-kws)
                                 raw-kws)))
                (list :summary (or summary (and recipe (elpaish-recipe-summary recipe)) "No description")
                      :reqs (or reqs (and recipe (elpaish-recipe-requires recipe)))
                      :url (or url (and recipe (elpaish-recipe-url recipe)))
                      :keywords (or keywords (and recipe (elpaish-recipe-keywords recipe)) '("tools"))))
            ;; Ultimate fallback: recipe defaults
            (list :summary (or (and recipe (elpaish-recipe-summary recipe)) "No description")
                  :reqs (and recipe (elpaish-recipe-requires recipe))
                  :url (and recipe (elpaish-recipe-url recipe))
                  :keywords (or (and recipe (elpaish-recipe-keywords recipe)) '("tools")))))))))

(defcustom elpaish-build-buffer-name "*elpaish-build*"
  "Buffer name used for ELPAish package build and compilation output."
  :type 'string
  :group 'elpaish)
(defun elpaish--write-sha256-file (file-path)
  "Generate a `.sha256' checksum file for FILE-PATH."
  (when (and file-path (file-exists-p file-path))
    (let ((hash (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file-path)
                  (secure-hash 'sha256 (current-buffer))))
          (base (file-name-nondirectory file-path))
          (sha-file (concat file-path ".sha256")))
      (with-temp-file sha-file
        (insert (format "%s  %s\n" hash base)))
      sha-file)))

(defun elpaish--append-log-to-build-buffer (event)
  "Append EVENT :msg to `elpaish-build-buffer-name' if buffer exists."
  (when-let* ((buf (get-buffer elpaish-build-buffer-name))
              (msg (plist-get event :msg)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (let ((inhibit-read-only t)
              (time-str (format-time-string "%Y-%m-%d %H:%M:%S" (plist-get event :ts))))
          (goto-char (point-max))
          (insert (format "[%s] %s\n" time-str msg))
          (dolist (win (get-buffer-window-list buf nil t))
            (set-window-point win (point-max))))))))

(add-hook 'logx-event-hook #'elpaish--append-log-to-build-buffer)

(defun elpaish--log (format-string &rest args)
  "Log message using FORMAT-STRING and ARGS to `logx' and build buffer."
  (let ((msg (apply #'format format-string args)))
    (logx 'info :msg msg)))

(defvar elpaish-build-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map compilation-mode-map)
    (define-key map (kbd "g") #'elpaish-build-recompile)
    (define-key map (kbd "r") #'elpaish-build-recompile)
    map)
  "Keymap for `elpaish-build-mode'.")

;;;###autoload
(defun elpaish-build-recompile (&optional _ignore-auto _noconfirm)
  "Re-run `elpaish-build-all' from the build compilation buffer."
  (interactive)
  (elpaish-build-all))

;;;###autoload
(define-derived-mode elpaish-build-mode compilation-mode "ELPAish-Build"
  "Major mode for ELPAish package build and compilation logs.
\\{elpaish-build-mode-map}"
  (setq-local revert-buffer-function #'elpaish-build-recompile))

(defmacro elpaish-with-build-buffer (title &rest body)
  "Execute BODY, directing build logs and results into `elpaish-build-buffer-name'.
TITLE is a string describing the build operation."
  (declare (indent 1))
  `(let* ((buf (get-buffer-create elpaish-build-buffer-name))
          (start-time (current-time))
          (op-title ,title))
     (with-current-buffer buf
       (let ((inhibit-read-only t))
         (erase-buffer)
         (unless (eq major-mode 'elpaish-build-mode)
           (elpaish-build-mode))
         (setq-local default-directory (expand-file-name elpaish-output-dir))
         (insert (propertize (format "=== ELPAish Build: %s ===\nStarted: %s\n\n"
                                     op-title
                                     (format-time-string "%Y-%m-%d %H:%M:%S" start-time))
                             'face 'bold))))
     (when (and (not noninteractive) (called-interactively-p 'any))
       (display-buffer buf))
     (unwind-protect
         (prog1 (progn ,@body)
           (with-current-buffer buf
             (let ((inhibit-read-only t)
                   (elapsed (float-time (time-subtract (current-time) start-time))))
               (goto-char (point-max))
               (insert (propertize (format "\n=== Build Finished in %.2fs ===\n" elapsed)
                                   'face 'bold-italic)))))
       nil)))

(cl-defun elpaish-build-package (recipe &optional stream output-directory-path)
  "Build, package, sign, and record status for RECIPE on STREAM.
STREAM is `snapshot', `stable', or `staging'.
OUTPUT-DIRECTORY-PATH defaults to stream directory under `elpaish-output-dir'.
Always regenerates the artifact, even when the source commit is unchanged
since the last build — elpaish's own packaging logic (file collection,
descriptor generation, signing, etc.) can change between builds
independently of the source repository, so a cached artifact from a prior
build's code cannot be trusted to reflect the current implementation.
Version numbers still track the source's last commit (see
`elpaish-derive-version'), not the time of this build."
  (let* ((effective-stream (elpaish-canonical-stream (or stream elpaish-release-mode)))
         (target-dir (or output-directory-path (elpaish-stream-dir effective-stream)))
         (repo-dir (elpaish--recipe-source-path recipe))
         (source-dir-rel (elpaish--recipe-source-dir-relative recipe))
         (name (elpaish-recipe-name recipe))
         (main-file-name
          (cond
           ((and (elpaish-recipe-files recipe)
                 (member (format "%s-pkg.el" name) (elpaish-recipe-files recipe))
                 (not (member (format "%s.el" name) (elpaish-recipe-files recipe))))
            (format "%s-pkg.el" name))
           ((string-suffix-p ".el" name) name)
           (t (concat name ".el"))))
         (main-file (expand-file-name main-file-name repo-dir))
         (current-commit (elpaish--current-hash repo-dir source-dir-rel)))

    ;; Check if package is eligible for this stream
    (unless (elpaish-recipe-allowed-in-stream-p recipe effective-stream)
      (logx 'info :msg (format "Omitting %s from %s: Package is not enabled for this stream."
                               name effective-stream)
            :pkg name :stream effective-stream)
      (cl-return-from elpaish-build-package nil))

    (unless (and main-file (file-exists-p main-file))
      (error "Main file %s not found in %s" main-file-name repo-dir))
    (unless (elpaish-preflight-package recipe)
      (let* ((diag (map-elt elpaish--preflight-diagnostics name))
             (reason (if diag
                         (format "Preflight quarantine (%s)" (if (listp diag) (car diag) diag))
                       "Preflight quarantine")))
        (setq elpaish--last-build-error reason)
        (logx 'warn :msg (format "Skipping %s due to preflight quarantine: %s" name reason)
              :pkg name)
        (push name elpaish--quarantined-packages)
        (cl-return-from elpaish-build-package nil)))

    ;; 2. Derive Version
    (let ((version-str (elpaish-derive-version recipe effective-stream)))
      (unless version-str
        (let ((reason (if (eq effective-stream 'stable)
                          "No clean semver Git tag for stable stream"
                        "Unable to derive version from repository commits")))
          (setq elpaish--last-build-error reason)
          (logx 'info :msg (format "Omitting %s from %s: %s" name effective-stream reason)
                :pkg name :stream effective-stream)
          (cl-return-from elpaish-build-package nil)))
      ;; 3. Build artifact
      (make-directory target-dir t)
      (let* ((files (elpaish--collect-files repo-dir (elpaish-recipe-files recipe) name recipe))
             (_guard (unless (or (member main-file-name files)
                                 (string= main-file-name (format "%s-pkg.el" name)))
                       (error "Refusing to build %s: main file %s missing from collected files %S"
                              name main-file-name files)))
             (is-tar (or (> (length files) 1)
                         (string= main-file-name (format "%s-pkg.el" name))
                         (seq-some (lambda (f)
                                     (or (string-match-p "/" f)
                                         (not (string-suffix-p ".el" f))))
                                   files)))
             (pkg-type (if is-tar 'tar 'single))
             (pkg-name-ver (format "%s-%s" name version-str))
             (dest-file (expand-file-name (format "%s.%s" pkg-name-ver (if is-tar "tar" "el"))
                                          target-dir))
             meta summary reqs url keywords)
        (with-temp-buffer
          (insert-file-contents main-file)
          (unless (string= main-file-name (format "%s-pkg.el" name))
            (elpaish--inject-version-header version-str))
          (setq meta (elpaish--extract-buffer-metadata recipe))
          (setq summary (plist-get meta :summary)
                reqs (plist-get meta :reqs)
                url (plist-get meta :url)
                keywords (plist-get meta :keywords))
          (if is-tar
              (elpaish--create-tar-package repo-dir dest-file pkg-name-ver name files
                                            :version version-str :summary summary
                                            :reqs reqs :url url :keywords keywords
                                            :setup (elpaish--effective-setup-spec recipe)
                                            :recipe recipe)
            (write-region (point-min) (point-max) dest-file nil 'silent)))

        ;; 4. Sign artifact and write SHA256 checksum file
        (elpaish--sign-file dest-file)
        (elpaish--write-sha256-file dest-file)
        ;; 5. Update recipe metadata & status
        (setf (elpaish-recipe-version-for-stream recipe effective-stream) version-str)

        (setf (elpaish-recipe-built-type recipe) pkg-type
              (elpaish-recipe-summary recipe) summary
              (elpaish-recipe-url recipe) url
              (elpaish-recipe-keywords recipe) keywords
              (elpaish-recipe-requires recipe) reqs
              (elpaish-recipe-built-hash recipe) current-commit)

        (logx 'info :msg (format "Successfully built %s version %s on %s" name version-str effective-stream)
              :pkg name :version version-str :stream effective-stream)
        dest-file))))

;;; Archive Contents Generation

(defun elpaish-generate-archive-contents (&optional stream output-directory-path)
  "Generate `archive-contents' and its signature for STREAM.
OUTPUT-DIRECTORY-PATH defaults to stream destination directory."
  (let* ((effective-stream (elpaish-canonical-stream (or stream elpaish-release-mode)))
         (target-dir (or output-directory-path (elpaish-stream-dir effective-stream)))
         (archive-file (expand-file-name "archive-contents" target-dir))
         (recipes (sort (hash-table-values elpaish-registry)
                        (lambda (a b) (string< (elpaish-recipe-name a) (elpaish-recipe-name b)))))
         (entries
          (delq nil
                (mapcar
                 (lambda (recipe)
                   (when (and (not (elpaish-recipe-disabled recipe))
                              (elpaish-recipe-allowed-in-stream-p recipe effective-stream))
                     (when-let* ((ver-str (elpaish-recipe-version-for-stream recipe effective-stream)))
                       (let* ((name (intern (elpaish-recipe-name recipe)))
                              (ver (version-to-list ver-str))
                              (summary (or (elpaish-recipe-summary recipe) "No description"))
                              (pkg-type (or (elpaish-recipe-built-type recipe) 'single))
                              (reqs (elpaish--normalize-requires (elpaish-recipe-requires recipe)))
                              (url (elpaish-recipe-url recipe))
                              (doc (elpaish-recipe-doc recipe))
                              (keywords (elpaish-recipe-keywords recipe))
                              (commit (elpaish-recipe-built-hash recipe))
                              (setup-spec (elpaish--effective-setup-spec recipe))
                              (extras (delq nil
                                            (list (when url (cons :url url))
                                                  (when doc (cons :doc doc))
                                                  (when commit (cons :commit commit))
                                                  (when keywords (cons :keywords keywords))
                                                  (when setup-spec (cons :elpaish-setup setup-spec))))))
                         `(,name . [,ver ,reqs ,summary ,pkg-type ,extras])))))
                 recipes))))
    (make-directory target-dir t)
    (with-temp-file archive-file
      (insert ";; -*- no-byte-compile: t -*-\n")
      (pp `(1 ,@entries) (current-buffer)))
    (elpaish--sign-file archive-file)
    (elpaish--write-sha256-file archive-file)
    archive-file))

(declare-function elpaish-generate-stream-index "elpaish-website" (&optional stream output-dir title))
(declare-function elpaish-generate-top-index "elpaish-website" (&optional output-dir))

;;; Build Orchestration

(defun elpaish--build-all-sync (mode output-directory-path)
  "Execute the synchronous build pipeline for registered packages.
MODE can be `all', `snapshot', `stable', or `staging'.
OUTPUT-DIRECTORY-PATH defaults to `elpaish-output-dir'."
  (clrhash elpaish--resolved-repo-path-cache)
  (clrhash elpaish--preflight-cache)
  (setq elpaish--texinfo-warned nil)
  (elpaish--check-texinfo-prerequisites)
  (elpaish--warm-gpg-agent)
  (let* ((effective-mode (or mode elpaish-release-mode))
         (target-root (or output-directory-path elpaish-output-dir))
         (streams (if (eq effective-mode 'all)
                      (elpaish-streams)
                    (list (elpaish-canonical-stream effective-mode))))
         (server-was-running (elpaish-server-running-p))
         (preview-port (and server-was-running (elpaish--server-port elpaish-server-process)))
         (elpaish--quarantined-packages nil)
         (build-errors nil))
    (elpaish-with-build-buffer (format "Build All (%s)" effective-mode)
      (make-directory target-root t)
      (dolist (stream streams)
        (let* ((stream-dir (elpaish-stream-dir stream target-root))
               (recipes (seq-filter
                         (lambda (r)
                           (and (not (elpaish-recipe-disabled r))
                                (elpaish-recipe-allowed-in-stream-p r stream)))
                         (sort (hash-table-values elpaish-registry)
                               (lambda (a b) (string< (elpaish-recipe-name a) (elpaish-recipe-name b)))))))
          (make-directory stream-dir t)
          (let ((results (elpaish-async-mapcar
                          (lambda (recipe)
                            (condition-case err
                                (cons (elpaish-recipe-name recipe)
                                      (elpaish-build-package recipe stream stream-dir))
                              (error
                               (list :error err :package (elpaish-recipe-name recipe)))))
                          recipes)))
            (dolist (res results)
              (cond
               ((elpaish-async-error-p res)
                (let* ((err (plist-get res :error))
                       (msg (error-message-string err))
                       (pkg (or (plist-get res :package)
                                (let ((tgt (plist-get res :target)))
                                  (if (stringp tgt) tgt (format "%s" tgt)))
                                "unknown")))
                  (push (cons pkg msg) build-errors)
                  (logx 'error :msg (format "Package %s failed to build: %s" pkg msg)
                        :pkg pkg :error msg)))
               ((and (consp res) (elpaish-async-error-p (cdr res)))
                (let* ((pkg (car res))
                       (err (plist-get (cdr res) :error))
                       (msg (error-message-string err)))
                  (push (cons pkg msg) build-errors)
                  (logx 'error :msg (format "Package %s failed to build: %s" pkg msg)
                        :pkg pkg :error msg))))))
          (elpaish-generate-archive-contents stream stream-dir)
          (elpaish-generate-stream-index stream stream-dir)))

      ;; Generate top-level landing page and public keyrings
      (elpaish-generate-top-index target-root)
      (elpaish-export-keyring target-root)

      ;; If preview server was running before build, ensure it remains active
      (when server-was-running
        (unless (elpaish-server-running-p)
          (elpaish-serve-local preview-port target-root)))

      (logx 'info :msg (format "ELPAish repository successfully generated at %s" target-root)
            :target-root target-root)
      (when-let* ((status-buf (get-buffer "*elpaish-status*")))
        (when (buffer-live-p status-buf)
          (with-current-buffer status-buf
            (elpaish-status-refresh))))
      (when (and (eq major-mode 'elpaish-status-mode)
                 (not (get-buffer "*elpaish-status*")))
        (elpaish-status-refresh))
      ;; Surface build errors separately from preflight quarantines so callers
      ;; (including CI) see the underlying failure instead of a false
      ;; preflight quarantine message.
      (when build-errors
        (let* ((uniq (seq-uniq (nreverse build-errors)
                               (lambda (a b) (equal (car a) (car b)))))
               (summary (mapconcat (lambda (e) (format "%s (%s)" (car e) (cdr e)))
                                   uniq ", ")))
          (error "ELPAish build failed for %d package(s): %s"
                 (length uniq) summary)))
      ;; Preflight quarantines are otherwise silent: the archive still builds
      ;; and this function still returns normally, so a caller that only
      ;; checks for an unhandled error (e.g. the CI batch runner) would see a
      ;; false success despite missing packages.
      (when elpaish--quarantined-packages
        (let ((names (delete-dups (nreverse elpaish--quarantined-packages))))
          (logx 'warn :msg (format "Quarantined %d package(s) during preflight: %s"
                                   (length names) (string-join names ", "))
                :count (length names) :packages names)
          (error "ELPAish build quarantined %d package(s) during preflight: %s"
                 (length names) (string-join names ", "))))
      target-root)))

;;;###autoload
(defun elpaish-build-all (&rest args)
  "Build registered packages, generate indexes, and sign archives.
MODE can be `all', `snapshot', `stable', or `staging'.
Defaults to `elpaish-release-mode'.  OUTPUT-DIRECTORY-PATH defaults to
`elpaish-output-dir'.  Every registered package is rebuilt unconditionally
on every call; see `elpaish-build-package'.

When called interactively (or when ASYNC is non-nil), building runs
asynchronously in a background thread so interactive Emacs is not blocked.
CALLBACK is an optional function invoked with target-root upon completion."
  (interactive)
  (let* ((interactive-p (called-interactively-p 'any))
         (positional nil)
         (plist nil))
    (let ((rest args))
      (while (and rest (not (keywordp (car rest))))
        (push (pop rest) positional))
      (setq positional (nreverse positional)
            plist rest))
    (let* ((mode (nth 0 positional))
           (output-directory-path (nth 1 positional))
           (async (plist-get plist :async))
           (callback (plist-get plist :callback)))
      (if (or async (and interactive-p (not noninteractive)))
          (let* ((effective-mode (or mode elpaish-release-mode))
                 (target-root (or output-directory-path elpaish-output-dir))
                 (captured-work-dir (and (boundp 'elpaish-work-dir) elpaish-work-dir))
                 (captured-sign (and (boundp 'elpaish-sign-packages) elpaish-sign-packages))
                 (captured-gpg-key (and (boundp 'elpaish-gpg-key) elpaish-gpg-key))
                 (captured-passphrase (and (boundp 'elpaish-gpg-passphrase) elpaish-gpg-passphrase))
                 (captured-registry (and (boundp 'elpaish-registry) elpaish-registry))
                 (buf (get-buffer-create elpaish-build-buffer-name)))
            (with-current-buffer buf
              (let ((inhibit-read-only t))
                (erase-buffer)
                (unless (eq major-mode 'elpaish-build-mode)
                  (elpaish-build-mode))
                (setq-local default-directory (expand-file-name target-root))
                (insert (propertize (format "=== ELPAish Build: Build All (%s) [Background Thread] ===\nStarted: %s\n\n"
                                            effective-mode
                                            (format-time-string "%Y-%m-%d %H:%M:%S"))
                                    'face 'bold))))
            (unless noninteractive
              (display-buffer buf))
            (logx 'info :msg (format "Starting non-blocking repository build (%s)..." effective-mode)
                  :mode effective-mode :output-dir target-root)
            (make-thread
             (lambda ()
               (let ((elpaish-release-mode effective-mode)
                     (elpaish-output-dir target-root)
                     (elpaish-work-dir (or captured-work-dir elpaish-work-dir))
                     (elpaish-sign-packages (if (boundp 'elpaish-sign-packages) captured-sign t))
                     (elpaish-gpg-key (or captured-gpg-key (and (boundp 'elpaish-gpg-key) elpaish-gpg-key)))
                     (elpaish-gpg-passphrase (or captured-passphrase (and (boundp 'elpaish-gpg-passphrase) elpaish-gpg-passphrase)))
                     (elpaish-registry (or captured-registry elpaish-registry)))
                 (condition-case err
                     (let ((res (elpaish--build-all-sync effective-mode target-root)))
                       (when (and callback (functionp callback))
                         (funcall callback res))
                       res)
                   (error
                    (logx 'error :msg (format "Background repository build failed: %s" (error-message-string err))
                          :error (error-message-string err))
                    nil))))
             "elpaish-build-all-worker"))
        (let ((res (elpaish--build-all-sync mode output-directory-path)))
          (when (and callback (functionp callback))
            (funcall callback res))
          res)))))

;;;###autoload
(defalias 'elpaish-build-repository #'elpaish-build-all)

;;;###autoload
(defun elpaish-build-single (recipe-or-name &optional stream output-directory-path)
  "Interactively build and sign a single package RECIPE-OR-NAME for STREAM.
OUTPUT-DIRECTORY-PATH overrides destination directory."
  (interactive
   (let* ((names (sort (hash-table-keys elpaish-registry) #'string<))
          (table (mapcar (lambda (n)
                           (let* ((r (gethash n elpaish-registry))
                                  (summary (if r (elpaish-recipe-summary r) "")))
                             (cons n summary)))
                         names))
          (picked (annotated-completing-read table :prompt "Build ELPAish package: " :require-match t))
          (stream-table (cons (cons "all" "Build across all applicable release streams")
                              (mapcar (lambda (st)
                                        (let ((def (cdr (assq st elpaish-stream-definitions))))
                                          (cons (symbol-name st)
                                                (or (plist-get def :card-description)
                                                    (format "Build %s release stream" st)))))
                                      (elpaish-streams))))
          (stream-choice (annotated-completing-read
                          stream-table
                          :prompt "Release stream: " :default "all" :require-match t)))
     (list (gethash picked elpaish-registry) (intern stream-choice))))
  (let* ((recipe (cond
                  ((elpaish-recipe-p recipe-or-name) recipe-or-name)
                  ((symbolp recipe-or-name) (gethash (symbol-name recipe-or-name) elpaish-registry))
                  ((stringp recipe-or-name) (gethash recipe-or-name elpaish-registry))
                  (t nil)))
         (effective-stream (or stream 'all))
         (target-root (or output-directory-path elpaish-output-dir))
         (server-was-running (elpaish-server-running-p))
         (preview-port (and server-was-running (elpaish--server-port elpaish-server-process)))
         (elpaish--quarantined-packages nil))
    (unless recipe
      (user-error "Recipe %s not found in registry" recipe-or-name))
    (elpaish-with-build-buffer (format "%s (%s)" (elpaish-recipe-name recipe) effective-stream)
      (let ((streams (if (eq effective-stream 'all)
                         (seq-filter (lambda (st) (elpaish-recipe-allowed-in-stream-p recipe st))
                                     (elpaish-streams))
                       (list (elpaish-canonical-stream effective-stream)))))
        (dolist (st streams)
          (let ((stream-dir (elpaish-stream-dir st target-root)))
            (make-directory stream-dir t)
            (elpaish-build-package recipe st stream-dir)
            (elpaish-generate-archive-contents st stream-dir)
            (elpaish-generate-stream-index st stream-dir)))
        (elpaish-generate-top-index target-root)

        ;; If preview server was running before build, ensure it remains active
        (when server-was-running
          (unless (elpaish-server-running-p)
            (elpaish-serve-local preview-port target-root)))

        (when (eq major-mode 'elpaish-status-mode)
          (elpaish-status-refresh))
        (logx 'info :msg (format "Single build complete for %s on %s."
                                 (elpaish-recipe-name recipe) effective-stream)
              :pkg (elpaish-recipe-name recipe) :stream effective-stream)
        (when elpaish--quarantined-packages
          (logx 'warn :msg (format "Quarantined during preflight: %s" (elpaish-recipe-name recipe))
                :pkg (elpaish-recipe-name recipe))
          (error "ELPAish build of %s quarantined during preflight" (elpaish-recipe-name recipe)))))))

;;;###autoload
(defun elpaish-preflight-single (recipe-or-name)
  "Run preflight quality gates on a single package RECIPE-OR-NAME."
  (interactive
   (let* ((names (sort (hash-table-keys elpaish-registry) #'string<))
          (table (mapcar (lambda (n)
                           (let* ((r (gethash n elpaish-registry))
                                  (summary (if r (elpaish-recipe-summary r) "")))
                             (cons n (if (string-empty-p summary) "registered recipe" summary))))
                         names))
          (picked (annotated-completing-read table :prompt "Preflight package: " :require-match t)))
     (list (gethash picked elpaish-registry))))
  (let ((recipe (cond
                 ((elpaish-recipe-p recipe-or-name) recipe-or-name)
                 ((symbolp recipe-or-name) (gethash (symbol-name recipe-or-name) elpaish-registry))
                 ((stringp recipe-or-name) (gethash recipe-or-name elpaish-registry))
                 (t nil))))
    (unless recipe
      (user-error "Recipe not found"))
    (if (elpaish-preflight-package recipe)
        (logx 'info :msg (format "✓ Preflight passed for %s" (elpaish-recipe-name recipe))
              :pkg (elpaish-recipe-name recipe) :status :passed)
      (logx 'warn :msg (format "✗ Preflight failed for %s" (elpaish-recipe-name recipe))
            :pkg (elpaish-recipe-name recipe) :status :failed))))

;;;###autoload
(defun elpaish-view-build-log ()
  "Switch to the ELPAish build compilation log buffer."
  (interactive)
  (let ((buf (get-buffer-create elpaish-build-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'compilation-mode)
        (elpaish-build-mode)))
    (display-buffer buf)))
;;; Local Preview HTTP Server

(defcustom elpaish-preview-server-port 9001
  "Default TCP port for `elpaish-serve-local' when none is specified."
  :type 'natnum
  :group 'elpaish)

(defconst elpaish--mime-types
  '((".html" . "text/html; charset=utf-8")
    (".el" . "text/plain; charset=utf-8")
    (".sig" . "application/pgp-signature")
    (".asc" . "application/pgp-keys")
    (".gpg" . "application/pgp-keys")
    (".tar" . "application/x-tar"))
  "File suffix to MIME content-type mapping for `elpaish--http-mime-type'.")

(defun elpaish--http-mime-type (path)
  "Return MIME content-type string for PATH."
  (or (cdr (seq-find (lambda (entry) (string-suffix-p (car entry) path)) elpaish--mime-types))
      "text/plain"))

(defun elpaish--server-port (&optional server)
  "Return active port of SERVER or `elpaish-server-process'."
  (let ((s (or server elpaish-server-process)))
    (cond
     ((null s) nil)
     ((and (fboundp 'ws-port) (ws-port s) (> (ws-port s) 0))
      (ws-port s))
     ((and (fboundp 'ws-process) (ws-process s) (process-live-p (ws-process s)))
      (process-contact (ws-process s) :service))
     ((processp s)
      (and (process-live-p s) (process-contact s :service)))
     (t nil))))

(defun elpaish-server-running-p (&optional server)
  "Return non-nil if SERVER or `elpaish-server-process' is currently running."
  (let ((s (or server elpaish-server-process)))
    (cond
     ((null s) nil)
     ((and (fboundp 'ws-process) (ignore-errors (ws-process s)))
      (let ((proc (ws-process s)))
        (and (processp proc) (process-live-p proc))))
     ((processp s)
      (process-live-p s))
     (t nil))))

(defun elpaish--http-resolve-path (req-path doc-root)
  "Resolve HTTP REQ-PATH against DOC-ROOT, preventing directory traversal.
Return resolved file path if valid and within DOC-ROOT, else nil."
  (when (stringp req-path)
    (let* ((clean-path (string-remove-prefix "/" req-path))
           (rel-path (if (or (string-empty-p clean-path) (string-suffix-p "/" clean-path))
                         (concat clean-path "index.html")
                       clean-path))
           (expanded (expand-file-name rel-path doc-root))
           (canon-root (file-name-as-directory (expand-file-name doc-root))))
      (when (string-prefix-p canon-root (expand-file-name expanded))
        expanded))))

(defun elpaish--handle-ws-request (request doc-root)
  "Handler for `web-server' REQUEST serving files from DOC-ROOT."
  (with-slots (process headers) request
    (let* ((get-path (cdr (assoc :GET headers)))
           (head-path (cdr (assoc :HEAD headers)))
           (req-path (or get-path head-path)))
      (if (not req-path)
          (progn
            (ws-response-header process 400
                                (cons "Content-Type" "text/plain; charset=utf-8")
                                (cons "Content-Length" "11"))
            (process-send-string process "Bad Request")
            (throw 'close-connection nil))
        (let ((file-path (elpaish--http-resolve-path req-path doc-root)))
          (if (and file-path (file-exists-p file-path) (file-regular-p file-path))
              (let ((mime (elpaish--http-mime-type file-path))
                    (size (file-attribute-size (file-attributes file-path))))
                (if head-path
                    (progn
                      (ws-response-header process 200
                                          (cons "Content-Type" mime)
                                          (cons "Content-Length" (number-to-string size)))
                      (throw 'close-connection nil))
                  (ws-send-file process file-path mime)))
            (ws-response-header process 404
                                (cons "Content-Type" "text/plain; charset=utf-8")
                                (cons "Content-Length" "9"))
            (process-send-string process "Not Found")
            (throw 'close-connection nil)))))))

(defun elpaish--handle-http-request (request-str doc-root)
  "Process HTTP REQUEST-STR for document root DOC-ROOT.
Returns a cons cell (HEADERS . BODY-BYTES)."
  (if (string-match "\\`\\(GET\\|HEAD\\)[ \t]+\\([^ \t\r\n?]+\\)" request-str)
      (let* ((method (match-string 1 request-str))
             (req-path (match-string 2 request-str))
             (file-path (elpaish--http-resolve-path req-path doc-root)))
        (if (and file-path (file-exists-p file-path) (file-regular-p file-path))
            (let* ((content (with-temp-buffer
                              (set-buffer-multibyte nil)
                              (insert-file-contents-literally file-path)
                              (buffer-string)))
                   (mime (elpaish--http-mime-type file-path))
                   (headers (format "HTTP/1.1 200 OK\r\nContent-Type: %s\r\nContent-Length: %d\r\nConnection: close\r\n\r\n"
                                    mime (length content))))
              (cons headers (if (string= method "HEAD") "" content)))
          (cons "HTTP/1.1 404 Not Found\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 9\r\nConnection: close\r\n\r\n"
                "Not Found")))
    (cons "HTTP/1.1 400 Bad Request\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 11\r\nConnection: close\r\n\r\n"
          "Bad Request")))

;;;###autoload
(defun elpaish-serve-local (&optional port output-dir)
  "Start local HTTP server serving OUTPUT-DIR (defaults to public/) at PORT.
PORT defaults to `elpaish-preview-server-port'."
  (interactive "P")
  (elpaish-stop-server)
  (let* ((preview-port (or port elpaish-preview-server-port))
         (doc-root (file-name-as-directory (or output-dir elpaish-output-dir))))
    (unless (file-directory-p doc-root)
      (make-directory doc-root t))
    (setq elpaish-server-process
          (ws-start
           (lambda (req)
             (elpaish--handle-ws-request req doc-root))
           preview-port))
    (logx 'info :msg (format "ELPAish preview server running at http://127.0.0.1:%d/ (root: %s)" preview-port doc-root)
          :port preview-port :doc-root doc-root)))

;;;###autoload
(defun elpaish-stop-server ()
  "Stop local preview HTTP server if active."
  (interactive)
  (when elpaish-server-process
    (cond
     ((and (fboundp 'ws-stop)
           (or (and (boundp 'ws-server) (cl-typep elpaish-server-process 'ws-server))
               (and (fboundp 'ws-process) (ignore-errors (ws-process elpaish-server-process)))))
      (ws-stop elpaish-server-process))
     ((processp elpaish-server-process)
      (when (process-live-p elpaish-server-process)
        (delete-process elpaish-server-process))))
    (setq elpaish-server-process nil)
    (logx 'info :msg "ELPAish preview server stopped.")))

(defun elpaish--resolve-signing-p (sign)
  "Resolve SIGN policy (`auto', `if-possible', t, or nil) to a boolean.
When SIGN is `auto' or `if-possible', return non-nil only if `gpg' is
installed and a signing key is available via `elpaish--get-signing-key'."
  (pcase sign
    ((or 'auto 'if-possible)
     (and (executable-find "gpg")
          (elpaish--get-signing-key)
          t))
    (_ (and sign t))))

;;;###autoload
(defun elpaish-test-server-url (&optional stream)
  "Return the localhost archive URL for STREAM on the local test server.
STREAM defaults to `snapshot'."
  (let* ((port (or (elpaish--server-port) elpaish-preview-server-port))
         (canon (elpaish-canonical-stream (or stream 'snapshot)))
         (target-stream (if (eq canon 'all) 'snapshot canon)))
    (format "http://127.0.0.1:%d/%s/" port target-stream)))

(defun elpaish--test-server-sprite-form (opts)
  "Build a self-contained Lisp form to rebuild ELPAish in a sprite using OPTS."
  `(progn
     (dolist (p ',(plist-get opts :load-path))
       (add-to-list 'load-path p))
     (add-to-list 'load-path ,(plist-get opts :elpaish-dir))
     (require 'elpaish)
     (require 'elpaish-recipes)
     (let ((default-directory ,(plist-get opts :work-cwd))
           (elpaish-output-dir ,(plist-get opts :output-dir))
           (elpaish-work-dir ,(plist-get opts :work-dir))
           (elpaish-sign-packages ,(plist-get opts :sign))
           (elpaish-gpg-key ,(plist-get opts :gpg-key))
           (elpaish-gpg-passphrase ,(plist-get opts :gpg-passphrase))
           (elpaish-recipe-local-search-dirs ',(plist-get opts :search-dirs))
           (elpaish-packages-files ',(plist-get opts :packages-files))
           (elpaish-parallel-jobs 1))
       (elpaish-load-packages)
       (elpaish-build-all ',(plist-get opts :mode) ,(plist-get opts :output-dir))
       (list :status 'ok
             :url ,(plist-get opts :url)
             :output-dir ,(plist-get opts :output-dir)
             :mode ',(plist-get opts :mode)
             :signed ,(plist-get opts :sign)
             :packages (hash-table-count elpaish-registry)))))

;;;###autoload
(cl-defun elpaish-test-server (&key port output-dir mode (sign 'auto) sync (sprite t) packages-files callback)
  "Rebuild configured packages and run a local ELPAish `web-server'.
PORT defaults to `elpaish-preview-server-port'.  OUTPUT-DIR defaults to
`elpaish-output-dir'.  MODE defaults to `elpaish-release-mode'.
SIGN controls GPG signing: `auto' (default) signs if a GPG key is
available, t requires signing, and nil builds unsigned packages.
When SPRITE is non-nil (default) and SYNC is nil, the full package
rebuild is delegated to a background `sprite' worker via `sprite-fleet'.
CALLBACK, if non-nil, is invoked with the result plist once ready."
  (interactive (list :sync current-prefix-arg))
  (require 'elpaish-recipes)
  (let* ((effective-port (or port elpaish-preview-server-port))
         (effective-dir (file-name-as-directory
                         (expand-file-name (or output-dir elpaish-output-dir))))
         (effective-mode (or mode elpaish-release-mode))
         (resolved-sign (elpaish--resolve-signing-p sign))
         (effective-pkg-files (or packages-files elpaish-packages-files))
         (use-sprite (and sprite
                          (not sync)
                          (require 'sprite nil t)
                          (require 'sprite-fleet nil t)
                          (require 'sprite-future nil t)
                          (fboundp 'sprite-fleet-mapcar)
                          (fboundp 'sprite-future-then))))
    (elpaish-serve-local effective-port effective-dir)
    (let* ((actual-port (or (elpaish--server-port) effective-port))
           (server-url (format "http://127.0.0.1:%d/snapshot/" actual-port)))
      (if use-sprite
          (let* ((elpaish-lib (locate-library "elpaish"))
                 (elpaish-dir (if elpaish-lib
                                  (file-name-directory elpaish-lib)
                                (expand-file-name "pkg/" default-directory)))
                 (opts (list :load-path load-path
                             :elpaish-dir elpaish-dir
                             :work-cwd default-directory
                             :output-dir effective-dir
                             :work-dir (expand-file-name elpaish-work-dir)
                             :sign resolved-sign
                             :gpg-key elpaish-gpg-key
                             :gpg-passphrase elpaish-gpg-passphrase
                             :search-dirs elpaish-recipe-local-search-dirs
                             :packages-files effective-pkg-files
                             :mode effective-mode
                             :url server-url))
                 (future (sprite-fleet-mapcar
                          (elpaish--test-server-sprite-form opts)
                          (list t)
                          :fleet-size 1
                          :timeout elpaish-build-timeout
                          :async t
                          :order 'preserve
                          :error-policy :collect-error)))
            (logx 'info :msg (format "Rebuilding test server archive in sprite (port %d, signed: %s)..."
                                     actual-port (if resolved-sign "yes" "no"))
                  :port actual-port :signed resolved-sign)
            (sprite-future-then
             future
             (lambda (results)
               (let ((res (car results)))
                 (if (elpaish-async-error-p res)
                     (logx 'error :msg (format "Test server sprite build failed: %s"
                                               (error-message-string (plist-get res :error)))
                           :error (plist-get res :error))
                   (unless (elpaish-server-running-p)
                     (elpaish-serve-local actual-port effective-dir))
                   (logx 'info :msg (format "Test server ready at %s (packages: %d, signed: %s)"
                                            server-url
                                            (or (plist-get res :packages) 0)
                                            (if resolved-sign "yes" "no"))
                         :url server-url :packages (or (plist-get res :packages) 0) :signed resolved-sign))
                 (when callback (funcall callback res)))))
            future)
        (let ((elpaish-sign-packages resolved-sign)
              (elpaish-packages-files effective-pkg-files))
          (elpaish-load-packages)
          (elpaish-build-all effective-mode effective-dir)
          (unless (elpaish-server-running-p)
            (elpaish-serve-local actual-port effective-dir))
          (let ((res (list :status 'ok
                           :url server-url
                           :output-dir effective-dir
                           :mode effective-mode
                           :signed resolved-sign
                           :packages (hash-table-count elpaish-registry))))
            (logx 'info :msg (format "Test server ready at %s (packages: %d, signed: %s)"
                                     server-url
                                     (plist-get res :packages)
                                     (if resolved-sign "yes" "no"))
                  :url server-url :packages (plist-get res :packages) :signed resolved-sign)
            (when callback (funcall callback res))
            res))))))

(defun elpaish--require-arch-elpa (fn)
  "Ensure `arch-elpa-bootstrap' command or function FN is available."
  (unless (fboundp fn)
    (if (locate-library "arch-elpa-bootstrap")
        (require 'arch-elpa-bootstrap)
      (user-error "Operation `%s' requires `arch' (`arch-elpa-bootstrap')" fn))))

;;;###autoload
(defun elpaish-test-server-upgrade (&rest args)
  "Upgrade configured packages against the local ELPAish test server.
Temporarily prepends the local test server archive to `package-archives'
with highest priority and delegates to `arch-elpa-upgrade-packages'.

When called interactively, a prefix argument forces synchronous execution.
ARGS accepts all arguments supported by `arch-elpa-upgrade-packages',
plus `:stream' (default `snapshot'), `:archive-name' (default
\"elpaish-local\"), and `:url' to override the local archive URL."
  (interactive "P")
  (let* ((interactive-p (called-interactively-p 'any))
         (prefix-arg-val (when interactive-p (car args)))
         (remaining (if interactive-p nil args))
         (stream 'snapshot)
         (archive-name "elpaish-local")
         (url nil)
         (passthrough nil))
    (while remaining
      (let ((arg (pop remaining)))
        (pcase arg
          (:stream (setq stream (pop remaining)))
          (:archive-name (setq archive-name (pop remaining)))
          (:url (setq url (pop remaining)))
          (_ (push arg passthrough)))))
    (setq passthrough (nreverse passthrough))
    (unless (or url (elpaish-server-running-p))
      (user-error "ELPAish test server is not running; start it with `M-x elpaish-test-server'"))
    (elpaish--require-arch-elpa #'arch-elpa-upgrade-packages)
    (let* ((local-url (or url (elpaish-test-server-url stream)))
           (local-archive (cons archive-name local-url))
           (package-archives (append (list local-archive) package-archives))
           (package-archive-priorities
            (append (list (cons archive-name 1000))
                    (and (boundp 'package-archive-priorities)
                         package-archive-priorities))))
      (if interactive-p
          (arch-elpa-upgrade-packages :sync (not (null prefix-arg-val)))
        (apply #'arch-elpa-upgrade-packages passthrough)))))

;;; Automated Rebuild Timer

(defconst elpaish-auto-build-intervals
  '("1 min" "5 mins" "10 mins" "30 mins" "1 hour" "2 hours" "4 hours" "8 hours" "12 hours")
  "Preset interval options for `elpaish-start-auto-build'.")

;;;###autoload
(defun elpaish-start-auto-build (interval &optional idle)
  "Start scheduled background rebuilds of the ELPA repository.
INTERVAL can be seconds or a time string (e.g. \"1 hour\").
If IDLE is non-nil, run rebuilds when Emacs is idle for INTERVAL."
  (interactive
   (list (annotated-completing-read
          (thread-last elpaish-auto-build-intervals
            (seq-map (lambda (i) (cons i (format "Rebuild every %s" i)))))
          :prompt "Auto-build interval: "
          :require-match nil
          :default "1 hour")
         current-prefix-arg))
  (elpaish-stop-auto-build)
  (let* ((secs (cond
                ((numberp interval) interval)
                ((and (stringp interval) (string-match-p "^[0-9]+$" interval))
                 (string-to-number interval))
                ((stringp interval)
                 (or (timer-duration interval) (string-to-number interval)))
                (t (error "Invalid interval: %S" interval)))))
    (setq elpaish-timer
          (if idle
              (run-with-idle-timer secs t #'elpaish-build-all)
            (run-at-time secs secs #'elpaish-build-all)))
    (logx 'info :msg (format "ELPA auto-build started (%s, running every %s)."
                             (if idle "when idle" "periodic")
                             interval)
          :interval interval :idle idle)))

;;;###autoload
(defun elpaish-stop-auto-build ()
  "Stop the periodic background rebuild timer if active."
  (interactive)
  (when (timerp elpaish-timer)
    (cancel-timer elpaish-timer)
    (setq elpaish-timer nil)
    (logx 'info :msg "ELPA auto-build timer stopped.")))

(defvar elpaish-status-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'elpaish-status-refresh)
    (define-key map (kbd "b") #'elpaish-status-build-at-point)
    (define-key map (kbd "B") #'elpaish-build-single)
    (define-key map (kbd "a") #'elpaish-build-all)
    (define-key map (kbd "p") #'elpaish-status-preflight-at-point)
    (define-key map (kbd "P") #'elpaish-status-preflight-all)
    (define-key map (kbd "l") #'elpaish-view-build-log)
    (define-key map (kbd "s") #'elpaish-setup-signing)
    (define-key map (kbd "r") #'elpaish-rotate-keys)
    (define-key map (kbd "w") #'elpaish-serve-local)
    (define-key map (kbd "?") #'elpaish-menu)
    (define-key map (kbd "m") #'elpaish-menu)
    map)
  "Keymap for `elpaish-status-mode'.")

(define-derived-mode elpaish-status-mode tabulated-list-mode "ELPAish-Builder"
  "Major mode for inspecting and managing ELPAish package tracks."
  (setq tabulated-list-format
        [("Package Name" 24 t)
         ("Path / Repository" 30 t)
         ("Snapshot" 18 t)
         ("Stable" 10 t)
         ("Staging" 14 t)
         ("Hash" 9 nil)
         ("Delta" 10 nil)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

;;;###autoload
(defun elpaish-status-refresh ()
  "Refresh the package registry status table."
  (interactive)
  (require 'elpaish-ops)
  (setq tabulated-list-entries
        (mapcar
         (lambda (entry)
           (pcase-let* ((`(,recipe ,_repo ,hash ,delta) entry)
                        (name (elpaish-recipe-name recipe)))
             (list name
                   (vector name
                           (elpaish-recipe-repository-path recipe)
                           (or (elpaish-recipe-built-version-snapshot recipe) "—")
                           (or (elpaish-recipe-built-version-stable recipe) "—")
                           (or (elpaish-recipe-built-version-staging recipe) "—")
                           (if hash (substring hash 0 (min 7 (length hash))) "N/A")
                           (format "+%s" delta)))))
         (elpaish-ops-status-entries #'elpaish--resolve-repo-path)))
  (tabulated-list-print t))
;;;###autoload
(defun elpaish-status-build-at-point ()
  "Build the package at point across all release streams."
  (interactive)
  (if-let* ((name (tabulated-list-get-id))
            (recipe (gethash name elpaish-registry)))
      (progn
        (dolist (stream (elpaish-streams))
          (when (elpaish-recipe-allowed-in-stream-p recipe stream)
            (elpaish-build-package recipe stream)
            (elpaish-generate-archive-contents stream)
            (elpaish-generate-stream-index stream)))
        (elpaish-generate-top-index)
        (elpaish-status-refresh))
    (user-error "No recipe at point")))

;;;###autoload
(defun elpaish-status-preflight-at-point ()
  "Execute preflight check for package at point."
  (interactive)
  (if-let* ((name (tabulated-list-get-id))
            (recipe (gethash name elpaish-registry)))
      (if (elpaish-preflight-package recipe)
          (logx 'info :msg (format "✓ Preflight checks passed for %s" name)
                :pkg name :status :passed)
        (logx 'warn :msg (format "✗ Preflight checks failed for %s" name)
              :pkg name :status :failed))
    (user-error "No recipe found at point")))

;;;###autoload
(defun elpaish-status-preflight-all ()
  "Execute preflight check suite for all registered packages."
  (interactive)
  (let ((passed-count 0)
        (failed-count 0))
    (dolist (recipe (hash-table-values elpaish-registry))
      (if (elpaish-preflight-package recipe)
          (cl-incf passed-count)
        (cl-incf failed-count)))
    (logx 'info :msg (format "Preflight results: %d passed, %d quarantined." passed-count failed-count)
          :passed passed-count :quarantined failed-count)))

;;;###autoload
(defun elpaish-status ()
  "Open the ELPAish Builder management buffer."
  (interactive)
  (let ((buf (get-buffer-create "*elpaish-status*")))
    (with-current-buffer buf
      (elpaish-status-mode)
      (elpaish-status-refresh))
    (switch-to-buffer buf)))

;;;###autoload
(defun elpaish-run-checks (&optional dir)
  "Execute package quality check suite for current repository or DIR."
  (interactive)
  (require 'elpaish-check)
  (elpaish-check-all dir))


;;;###autoload
(defun elpaish-view-check-log (&optional dir)
  "Switch to the ELPAish check compilation log buffer for DIR."
  (interactive)
  (require 'elpaish-check)
  (let ((buf (get-buffer-create (elpaish-check--get-buffer-name dir))))
    (with-current-buffer buf
      (unless (derived-mode-p 'compilation-mode)
        (elpaish-check-mode)))
    (display-buffer buf)))

(declare-function elpaish-load-packages "elpaish-recipes" (&optional files))
(declare-function elpaish-ops-status-entries "elpaish-ops" (&optional resolver))

(defun elpaish--call-arch-command (fn)
  "Interactively invoke `arch-elpa-bootstrap' command FN."
  (elpaish--require-arch-elpa fn)
  (call-interactively fn))

;;;###autoload (autoload 'elpaish-menu "elpaish" nil t)
(transient-define-prefix elpaish-menu ()
  "Transient dispatch menu for ELPAish package repository management."
  [:description "ELPAish Repository Builder"
   ["Build Actions"
    ("b" "Build single package" elpaish-build-single)
    ("a" "Build all packages (all streams)" (lambda () (interactive) (elpaish-build-all 'all)))
    ("rd" "Build snapshot stream" (lambda () (interactive) (elpaish-build-all 'snapshot)))
    ("rl" "Build stable stream" (lambda () (interactive) (elpaish-build-all 'stable)))
    ("rs" "Build staging stream" (lambda () (interactive) (elpaish-build-all 'staging)))
    ("re" "Build eaf stream" (lambda () (interactive) (elpaish-build-all 'eaf)))]
   ["Quality & Inspection"
    ("po" "Preflight single package" elpaish-preflight-single)
    ("pa" "Preflight all packages" elpaish-status-preflight-all)
    ("v" "Status overview" elpaish-status)
    ("c" "Run quality check suite" elpaish-run-checks)
    ("l" "View build log" elpaish-view-build-log)
    ("e" "View check log" elpaish-view-check-log)]
   ["Website & Preview"
    ("g" "Rebuild website only" elpaish-build-website)
    ("wo" "Start local preview server" elpaish-serve-local)
    ("wc" "Stop preview server" elpaish-stop-server)
    ("wt" "Build & start local test server" elpaish-test-server)
    ("wu" "Upgrade packages from local server" elpaish-test-server-upgrade)
    ("rr" "Reload package recipes" (lambda () (interactive) (elpaish-load-packages) (logx 'info :msg "Reloaded package recipes.")))]
   ["Keyring & Operations"
    ("k" "Export GPG keyring" elpaish-export-keyring)
    ("TKO" "Rotate GPG signing keys" elpaish-rotate-keys)]
   ["Package Operations"
    ("im" "Install missing packages"
     (lambda () (interactive) (elpaish--call-arch-command #'arch-elpa-install-packages)))
    ("ip" "Install local package"
     (lambda () (interactive) (elpaish--call-arch-command #'arch-elpa-install-local-package)))
    ("ir" "Install local packages"
     (lambda () (interactive) (elpaish--call-arch-command #'arch-elpa-install-local-packages)))
    ("u" "Upgrade packages (background)"
     (lambda () (interactive) (elpaish--call-arch-command #'arch-elpa-upgrade-packages)))]])

(provide 'elpaish)
;;; elpaish.el ends here
