;;; builder-elisp.el --- Emacs Lisp package management, test, and reload -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, lisp, elpa

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Tools for developing, testing, linting, packaging, and in-session reloading
;; of Emacs Lisp packages.

;;; Code:

(require 'compile)
(require 'package)
(require 'lisp-mnt)
(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'map)
(require 'cl-lib)
(require 'f)
(require 'builder-core)

(declare-function builder--project-root "builder-core" ())
(declare-function lm-header "lisp-mnt")
(declare-function ewoc-buffer "ewoc" (ewoc))
(declare-function package-build-archive "package-build")
(declare-function package-lint-buffer "package-lint")
(defvar package-build-working-dir)
(defvar package-build-archive-dir)
(defvar package-build-recipes-dir)
(defvar package-build-verbose)
(defvar package-build-releases)
(defvar byte-compile-warnings)
(defvar checkdoc-force-docstrings-flag)
(defvar checkdoc-spellcheck-documentation-flag)
(defvar checkdoc-diagnostic-buffer)

(defgroup builder-elisp nil
  "Emacs Lisp development and package tools for builder."
  :group 'builder
  :prefix "builder-elisp-")

(defcustom builder-elisp-byte-compile-warnings
  '(callargs
    constants
    docstrings
    docstrings-non-ascii-quotes
    docstrings-control-chars
    empty-body
    ignored-return-value
    interactive-only
    lexical
    lexical-dynamic
    make-local
    mutate-constant
    noruntime
    not-unused
    obsolete
    redefine
    suspicious
    unresolved)
  "List of byte-compiler warnings enabled for Emacs Lisp development.
Omitted warnings: `free-vars', `docstrings-wide'."
  :type '(repeat symbol)
  :group 'builder-elisp)

(defcustom builder-elisp-checkdoc-force-docstrings-flag nil
  "Non-nil means `builder-elisp-mode' enables forced docstrings in checkdoc.
The value is used for `checkdoc-force-docstrings-flag'."
  :type 'boolean
  :group 'builder-elisp)

(defcustom builder-elisp-checkdoc-spellcheck-documentation-flag t
  "Non-nil means `builder-elisp-mode' enables checkdoc spellchecking.
The value is used for `checkdoc-spellcheck-documentation-flag'."
  :type 'boolean
  :group 'builder-elisp)

(defcustom builder-elisp-ert-prevent-focus t
  "Whether to prevent interactive ERT runs from stealing window focus."
  :type 'boolean
  :group 'builder-elisp)

(defcustom builder-elisp-max-nesting-depth 4
  "Maximum recommended control-flow nesting depth inside a function."
  :type 'integer
  :group 'builder-elisp)

(defcustom builder-elisp-max-boolean-depth 2
  "Maximum recommended nesting depth of `and'/`or'/`not' in a guard."
  :type 'integer
  :group 'builder-elisp)

(defcustom builder-elisp-max-boolean-clauses 4
  "Maximum recommended operand count in one `and'/`or' guard expression."
  :type 'integer
  :group 'builder-elisp)

(defcustom builder-elisp-max-cyclomatic-branches 12
  "Maximum recommended decision branches in a single function."
  :type 'integer
  :group 'builder-elisp)

(defcustom builder-elisp-lint-complexity-severity 'warning
  "Severity emitted by complexity and style lint checks.
Set to `error' to fail `builder-elisp-check-package' on violations."
  :type '(choice (const warning) (const error))
  :group 'builder-elisp)

(defcustom builder-elisp-elpaish-packages
  '(agent-shell
    agent-shell-menu
    agent-shell-notifications
    agent-shell-queue
    agent-shell-workflow
    annotated-completing-read
    arch
    builder
    chex
    clix
    cmdr
    code-review
    dbx
    denote-convert
    denote-dash
    denote-mcp
    denote-review
    denote-sequence
    denote-sync
    denote-tree
    efrit
    eglot-test-at-point
    eglox
    elpaish
    fun
    gen
    gptel-mcp
    gptel-pup
    grepx
    grip
    hitl
    hud-modeline
    jasper
    logx
    magit-dash
    mcpkit
    minaid
    odem
    ollama-tailnet
    org-docsgen
    orgx
    overmark
    sprite
    sprite-mcp
    tailscale
    telega-bot
    telegax
    xlib
    xtdlib)
  "List of package symbols hosted on the ELPAish repository."
  :type '(repeat symbol)
  :group 'builder-elisp)

(defvar-keymap builder-elisp-mode-map
  :doc "Keymap for `builder-elisp-mode'.")

;;;###autoload
(define-minor-mode builder-elisp-mode
  "Buffer-local mode managing Elisp development settings.
This covers byte-compile warnings, checkdoc, and ERT settings."
  :keymap builder-elisp-mode-map
  :group 'builder-elisp
  (if builder-elisp-mode
      (progn
        (setq-local byte-compile-warnings builder-elisp-byte-compile-warnings)
        (setq-local checkdoc-force-docstrings-flag builder-elisp-checkdoc-force-docstrings-flag)
        (setq-local checkdoc-spellcheck-documentation-flag builder-elisp-checkdoc-spellcheck-documentation-flag)
        (when builder-elisp-ert-prevent-focus
          (builder-elisp-enable-ert-advice)))
    (kill-local-variable 'byte-compile-warnings)
    (kill-local-variable 'checkdoc-force-docstrings-flag)
    (kill-local-variable 'checkdoc-spellcheck-documentation-flag)
    (unless (or (bound-and-true-p builder-mode)
                (seq-some (lambda (buf)
                            (buffer-local-value 'builder-elisp-mode buf))
                          (buffer-list)))
      (builder-elisp-disable-ert-advice))))

(defconst builder-elisp-package--worktree-regexp
  "\\`\\(.+?\\)/\\(?:\\.wt\\|\\.claude/worktrees\\)/[^/]+\\'"
  "Match a git worktree directory nested under its repository root.
Group 1 is the repository root, whose name is the package name.")

(defun builder-elisp-package--name (root)
  "Return the package name for the elisp project at ROOT.
Strips a trailing \".el\" from the directory name so a project in
\"xtdlib.el/\" packages as \"xtdlib\".  A worktree under
\"<repo>/.wt/<topic>\" (or \"<repo>/.claude/worktrees/<topic>\") has a
directory name unrelated to the package, so when that name has no
matching <NAME>.el there, the repository's name is used instead."
  (let* ((dir (directory-file-name root))
         (basename (file-name-nondirectory dir))
         (name (string-remove-suffix ".el" basename)))
    (or (and (string-match builder-elisp-package--worktree-regexp dir)
             (not (seq-some (lambda (d) (file-regular-p (f-join d (concat name ".el"))))
                            (builder-elisp-package-directories root name)))
             (let ((repo (string-remove-suffix
                          ".el" (file-name-nondirectory (match-string 1 dir)))))
               (and (seq-some (lambda (d) (file-regular-p (f-join d (concat repo ".el"))))
                              (builder-elisp-package-directories root repo))
                    repo)))
        name)))

(defvar builder-elisp-package-path-resolvers
  (list (lambda (root &optional _name) root)
        (lambda (root &optional _name) (f-join root "pkg"))
        (lambda (root &optional _name) (f-join root "lisp"))
        (lambda (root &optional _name) (f-join root "src")))
  "List of functions to resolve candidate elisp package paths for ROOT.
Each function is called with (ROOT &optional NAME), where ROOT is the
directory of the repository or project and NAME is the string package name.
A resolver may return a directory path, a regular file path, a list of
paths, or nil if not applicable.")

(defun builder-register-elisp-package-path-resolver (fn &optional append)
  "Register FN as an elisp package path resolver.
FN is added to `builder-elisp-package-path-resolvers'.
If APPEND is non-nil, add FN to the end of the list."
  (if append
      (setq builder-elisp-package-path-resolvers
            (append builder-elisp-package-path-resolvers (list fn)))
    (add-to-list 'builder-elisp-package-path-resolvers fn)))

(defun builder-elisp-package-resolve-paths (root &optional name)
  "Return existing candidate package paths for ROOT.
Evaluates `builder-elisp-package-path-resolvers' with ROOT and package NAME,
returning a deduplicated list of existing directories or files."
  (let* ((pkg-name (or name (builder-elisp-package--name root)))
         (raw-paths (seq-mapcat
                     (lambda (fn)
                       (let ((res (funcall fn root pkg-name)))
                         (cond
                          ((null res) nil)
                          ((listp res) res)
                          (t (list res)))))
                     builder-elisp-package-path-resolvers)))
    (seq-uniq (seq-filter (lambda (p)
                            (or (file-directory-p p)
                                (file-regular-p p)))
                          raw-paths))))

(defun builder-elisp-package-directories (root &optional name)
  "Return existing package directories for ROOT.
Paths are resolved by `builder-elisp-package-path-resolvers'.
NAME is passed through to the resolvers."
  (seq-filter #'file-directory-p (builder-elisp-package-resolve-paths root name)))

(defun builder-elisp-package--locate-file (root suffix)
  "Return the path to the package file matching SUFFIX under ROOT, or nil.
Computes the package name for ROOT, appends SUFFIX, and resolves
candidate paths via `builder-elisp-package-path-resolvers'."
  (let* ((name (builder-elisp-package--name root))
         (target (concat name suffix)))
    (seq-some (lambda (path)
                (cond
                 ((file-regular-p path)
                  (when (string-equal (file-name-nondirectory path) target)
                    path))
                 ((file-directory-p path)
                  (let ((candidate (f-join path target)))
                    (when (file-regular-p candidate)
                      candidate)))))
              (builder-elisp-package-resolve-paths root name))))

(defun builder-elisp-package--main-file (root)
  "Return the absolute path to the main .el file under ROOT, or nil.
Resolves candidate paths via `builder-elisp-package-path-resolvers'."
  (builder-elisp-package--locate-file root ".el"))

(defun builder-elisp-package--resolve (&optional root require-main)
  "Resolve package metadata for ROOT (defaults to `builder--project-root').
Returns a list (ROOT NAME MAIN-FILE).
When REQUIRE-MAIN is non-nil and MAIN-FILE is nil, signals an error
\(`error' if REQUIRE-MAIN is `error', `user-error' otherwise)."
  (let* ((resolved-root (file-name-as-directory (or root (builder--project-root))))
         (name (builder-elisp-package--name resolved-root))
         (main-file (builder-elisp-package--main-file resolved-root)))
    (when (and require-main (not main-file))
      (funcall (if (eq require-main 'error) #'error #'user-error)
               "no <%s>.el at %s" name resolved-root))
    (list resolved-root name main-file)))

(defun builder-elisp-package-p (&optional root)
  "Return non-nil if ROOT looks like an elisp package.
ROOT defaults to `builder--project-root'."
  (and (builder-elisp-package--main-file (or root (builder--project-root))) t))

(defun builder-elisp-package--pkg-file (root)
  "Return absolute path to <NAME>-pkg.el under ROOT, or nil if absent.
Resolves candidate paths via `builder-elisp-package-path-resolvers'."
  (builder-elisp-package--locate-file root "-pkg.el"))

(defun builder-elisp-package--source-files (root)
  "Return the list of top-level .el source files under ROOT.
Excludes test/ (not at top level), the generated <NAME>-pkg.el package
descriptor, and any <NAME>-autoloads.el file — none of which should be
byte-compiled as ordinary sources."
  (when (file-directory-p root)
    (let* ((name (builder-elisp-package--name root))
           (skip (list (concat name "-pkg.el")
                       (concat name "-autoloads.el")))
           (dirs (builder-elisp-package-directories root name))
           (entries (seq-mapcat (lambda (d) (f-entries d #'file-regular-p)) dirs)))
      (seq-remove (lambda (it)
                    (or (member (file-name-nondirectory it) skip)
                        (string-suffix-p "-pkg.el" it)
                        (string-suffix-p "-autoloads.el" it)))
                  (seq-filter (lambda (it) (string-equal (file-name-extension it) "el"))
                              entries)))))

(defun builder-elisp-package--test-files (root)
  "Return the list of test files under ROOT (test/, tests/, or root directory)."
  (let ((dirs (seq-filter #'file-directory-p
                          (list (f-join root "test")
                                (f-join root "tests")
                                root))))
    (thread-last dirs
                 (seq-mapcat
                  (lambda (dir)
                    (seq-filter
                     (lambda (it)
                       (and (string-equal (file-name-extension it) "el")
                            (let ((name (file-name-nondirectory it)))
                              (or (string-prefix-p "test-" name)
                                  (string-suffix-p "-test.el" name)
                                  (string-suffix-p "-tests.el" name)
                                  (not (f-equal-p dir root))))))
                     (f-entries dir #'file-regular-p))))
                 seq-uniq)))

(defun builder-elisp-package--read-pkg-deps (pkg-file)
  "Return dep symbols from a multi-file package's <NAME>-pkg.el descriptor.
PKG-FILE is the path to the descriptor.
Reads the `define-package' form's fourth argument (the requires list).
The pseudo-package `emacs' is omitted."
  (with-temp-buffer
    (insert-file-contents pkg-file)
    (goto-char (point-min))
    (let ((form (ignore-errors (read (current-buffer)))))
      (when (and (consp form) (eq (car form) 'define-package))
        (let ((reqs (nth 4 form)))
          (when (and (consp reqs) (eq (car reqs) 'quote))
            (setq reqs (cadr reqs)))
          (seq-remove (lambda (it) (eq it 'emacs))
                      (seq-map #'car reqs)))))))

(defun builder-elisp-package--read-deps (file-or-root)
  "Return list of dep package symbols for the package at FILE-OR-ROOT.
If FILE-OR-ROOT is a directory, prefer <NAME>-pkg.el's `define-package'
requires and fall back to the main file's `Package-Requires' header.
If it is a file, read `Package-Requires' from that file.  The pseudo-
package `emacs' is omitted, since it is not installable."
  (require 'lisp-mnt)
  (cond
   ((and file-or-root (file-directory-p file-or-root))
    (or (when-let* ((pkg (builder-elisp-package--pkg-file file-or-root)))
          (builder-elisp-package--read-pkg-deps pkg))
        (when-let* ((main (builder-elisp-package--main-file file-or-root)))
          (builder-elisp-package--read-deps main))))
   ((and file-or-root (file-regular-p file-or-root))
    (with-temp-buffer
      (insert-file-contents file-or-root)
      (when-let* ((line (lm-header "Package-Requires")))
        (seq-remove (lambda (it) (eq it 'emacs))
                    (seq-map #'car (read line))))))))

(defun builder-elisp-package--require-deps (deps)
  "Require each symbol in DEPS, signaling a `user-error' if any cannot load.
Use this from contexts that assume the user's `load-path' already provides them
\(direct interactive invocation, or batch with `-L' flags pointing into the
elpa directory)."
  (seq-do (lambda (it)
            (unless (require it nil t)
              (user-error "Elisp-package dependency not on load-path: %s" it)))
          deps))

;;;###autoload
(defun builder-elisp-package-test ()
  "Run ert tests for the elisp package at `builder--project-root'.
Loads package sources and any test/test-*.el or test/*-test.el files,
then runs ert.  In batch mode exits with the test status; otherwise
opens the *ert* selector."
  (interactive)
  (require 'ert)
  (pcase-let* ((`(,root ,_name ,main-file) (builder-elisp-package--resolve))
               (test-files (builder-elisp-package--test-files root)))
    (unless (or main-file test-files)
      (user-error "No test files or package found at %s" root))
    (builder-elisp-package--require-deps (builder-elisp-package--read-deps root))
    (let* ((test-dirs (seq-filter #'file-directory-p
                                  (list (f-join root "test") (f-join root "tests"))))
           (load-path (append (cons root test-dirs) load-path)))
      (when main-file
        (load main-file nil t)
        (seq-do (lambda (it)
                  (unless (f-equal-p it main-file)
                    (load it nil t)))
                (builder-elisp-package--source-files root)))
      (seq-do (lambda (it) (load it nil t)) test-files))
    (if noninteractive
        (ert-run-tests-batch-and-exit)
      (ert t))))


(defun builder--ert-test-names ()
  "Return the sorted names (strings) of every currently defined ert test."
  (thread-last (ert-select-tests t t)
               (seq-map (lambda (test) (symbol-name (ert-test-name test))))
               (seq-sort #'string<)))

(defconst builder--ert-prefix-separator-regexp "[-/:]+"
  "Regexp for a run of separator characters used to derive ert test-name prefixes.")

(defun builder--ert-test-name-prefixes (name)
  "Return every separator-terminated prefix of ert test NAME."
  (let (prefixes (start 0))
    (while (string-match builder--ert-prefix-separator-regexp name start)
      (setq start (match-end 0))
      (push (substring name 0 start) prefixes))
    (nreverse prefixes)))

(defun builder--ert-known-prefixes ()
  "Return each prefix shared by two or more currently defined ert test names.
Derived generically from whichever separator convention (\"/\", \"-\", \"--\")
a given test suite happens to use, rather than hardcoding module names."
  (let ((counts (make-hash-table :test #'equal)))
    (seq-do (lambda (name)
              (seq-do (lambda (prefix) (cl-incf (map-elt counts prefix 0)))
                      (builder--ert-test-name-prefixes name)))
            (builder--ert-test-names))
    (thread-last (map-keys counts)
                 (seq-filter (lambda (prefix) (> (map-elt counts prefix) 1)))
                 (seq-sort #'string<))))

(defun builder--ert-prefix-candidates (&optional suffix)
  "Return an ACR table of known ert test-name prefixes.
Each candidate is annotated with how many currently loaded tests it
matches, and has SUFFIX (e.g. \"*\" for a glob prompt) appended after
counting so the annotation still reflects the bare prefix's matches."
  (let ((names (builder--ert-test-names)))
    (seq-map (lambda (prefix)
               (cons (concat prefix suffix)
                     (format "%d tests"
                             (length (seq-filter (lambda (name) (string-prefix-p prefix name))
                                                  names)))))
             (builder--ert-known-prefixes))))

(defun builder--ert-run-tests-matching (predicate description)
  "Run every currently loaded ert test whose name satisfies PREDICATE.
DESCRIPTION appears in the `user-error' raised when nothing matches."
  (require 'ert)
  (let ((matching (seq-filter predicate (builder--ert-test-names))))
    (unless matching
      (user-error "No ert tests match %s" description))
    (ert (cons 'member (seq-map #'intern matching)))))

;;;###autoload
(defun builder-run-ert-tests-with-prefix (prefix)
  "Run every currently loaded ert test whose name starts with PREFIX.
PREFIX is read via `annotated-completing-read', offering every prefix
shared by two or more loaded test names (see `builder--ert-known-prefixes')
as a suggestion, annotated with its match count.  Any string works —
matching is a plain `string-prefix-p' test, not restricted to what's listed."
  (interactive
   (list (annotated-completing-read
          (builder--ert-prefix-candidates)
          :prompt "Test prefix: "
          :category 'ert-test-prefix)))
  (builder--ert-run-tests-matching
   (lambda (name) (string-prefix-p prefix name))
   (format "prefix %S" prefix)))

;;;###autoload
(defun builder-run-ert-tests-with-glob (pattern)
  "Run every currently loaded ert test whose name matches glob PATTERN.
PATTERN is read via `annotated-completing-read' the same way as
`builder-run-ert-tests-with-prefix' (candidates are the known prefixes
with a trailing \"*\"), but matching translates PATTERN through
`wildcard-to-regexp' first, so \"*\" and \"?\" work as wildcards
instead of literal characters."
  (interactive
   (list (annotated-completing-read
          (builder--ert-prefix-candidates "*")
          :prompt "Test name glob: "
          :category 'ert-test-glob)))
  (let ((regexp (wildcard-to-regexp pattern)))
    (builder--ert-run-tests-matching
     (lambda (name) (string-match-p regexp name))
     (format "glob %S" pattern))))

(defun builder--ert-results-update-stats-display-advice (orig-fn ewoc stats)
  "Ensure `ert--results-update-stats-display' executes in the EWOC buffer.
ORIG-FN is called with EWOC and STATS."
  (with-current-buffer (ewoc-buffer ewoc)
    (funcall orig-fn ewoc stats)))

(defun builder--ert-no-focus-advice (orig-fn &rest args)
  "Run ERT without letting the results buffer or tests steal window focus.
ORIG-FN and ARGS identify the original ERT invocation."
  (if (not builder-elisp-ert-prevent-focus)
      (apply orig-fn args)
    (save-selected-window
      (let ((original-pop (symbol-function 'pop-to-buffer)))
        (cl-letf (((symbol-function 'pop-to-buffer)
                   (lambda (buffer-or-name &optional action norecord)
                     (if (and (get-buffer buffer-or-name)
                              (with-current-buffer buffer-or-name
                                (derived-mode-p 'ert-results-mode)))
                         (display-buffer buffer-or-name action)
                       (funcall original-pop buffer-or-name action norecord)))))
          (apply orig-fn args))))))

(defun builder-elisp-enable-ert-advice ()
  "Enable ERT focus-prevention and EWOC buffer advice."
  (advice-add 'ert--results-update-stats-display :around #'builder--ert-results-update-stats-display-advice)
  (advice-add 'ert-run-tests-interactively :around #'builder--ert-no-focus-advice))

(defun builder-elisp-disable-ert-advice ()
  "Disable ERT focus-prevention and EWOC buffer advice."
  (advice-remove 'ert--results-update-stats-display #'builder--ert-results-update-stats-display-advice)
  (advice-remove 'ert-run-tests-interactively #'builder--ert-no-focus-advice))

(defun builder-elisp-check-alias-order (file-or-buffer)
  "Check that `defvaralias' declarations appear before their `defcustom' referents.
FILE-OR-BUFFER is a file path or live buffer.  Returns a list of error strings."
  (let (defcustoms errors)
    (with-current-buffer (if (bufferp file-or-buffer)
                             file-or-buffer
                           (find-file-noselect file-or-buffer))
      (save-excursion
        (goto-char (point-min))
        (let ((form nil))
          (while (setq form (ignore-errors (read (current-buffer))))
            (pcase form
              (`(defcustom ,sym . ,_)
               (push sym defcustoms))
              (`(defvaralias ,alias ,referent . ,_)
               (let ((ref-sym (cond ((and (consp referent) (eq (car referent) 'quote)) (cadr referent))
                                    ((symbolp referent) referent)
                                    (t nil)))
                     (alias-sym (cond ((and (consp alias) (eq (car alias) 'quote)) (cadr alias))
                                      ((symbolp alias) alias)
                                      (t nil))))
                 (when (and ref-sym (memq ref-sym defcustoms))
                   (push (format "Alias `%s' should be declared before referent defcustom `%s'"
                                 alias-sym ref-sym)
                         errors)))))))))
    (nreverse errors)))

(defun builder-elisp-check-docstrings (file-or-buffer &optional max-col)
  "Check docstrings in FILE-OR-BUFFER for width violations.
Width violations are lines exceeding MAX-COL (default 80).
Checks every line of docstrings in `defun', `defmacro', `cl-defun',
`cl-defmacro', `defvar', and `defcustom', matching Emacs 29+
`docstrings-wide'.  Returns a list of error strings."
  (let ((limit (or max-col 80))
        errors)
    (with-current-buffer (if (bufferp file-or-buffer)
                             file-or-buffer
                           (find-file-noselect file-or-buffer))
      (save-excursion
        (goto-char (point-min))
        (let ((form nil))
          (while (setq form (ignore-errors (read (current-buffer))))
            (pcase form
              (`(,(and type (or 'defcustom 'defvar 'defun 'defmacro 'cl-defun 'cl-defmacro)) ,sym . ,_)
               (let ((doc (nth 3 form)))
                 (when (stringp doc)
                   (seq-do-indexed
                    (lambda (line idx)
                      (when (> (length line) limit)
                        (push (if (zerop idx)
                                  (format "Docstring first line for `%s' exceeds %d characters (%d chars)"
                                          sym limit (length line))
                                (format "%s `%s' docstring line %d exceeds %d characters (%d chars)"
                                        (capitalize (symbol-name type))
                                        sym (1+ idx) limit (length line)))
                              errors)))
                    (split-string doc "\n"))))))))))
    (nreverse errors)))

(defun builder-elisp--ci-loads-test-dir-p (root)
  "Return non-nil if ROOT's CI workflows put `test' in `load-paths'."
  (let ((workflow-dir (f-join root ".github" "workflows"))
        found)
    (when (file-directory-p workflow-dir)
      (seq-do (lambda (file)
                (with-temp-buffer
                  (insert-file-contents file)
                  (when (re-search-forward
                         "load-paths[[:space:]]*:[^\n]*\\btest\\b" nil t)
                    (setq found t))))
              (f-entries workflow-dir
                         (lambda (f) (member (file-name-extension f) '("yml" "yaml"))))))
    found))

(defun builder-elisp-check-test-files (root)
  "Check that test files under ROOT/test load local helpers safely in CI.
Flags `test/*.el' files that `require' a local helper in `test/' without
adding their directory to `load-path', when CI workflows do not pass
`test' in `load-paths'.  Returns a list of (:file FILE :message MSG) plists."
  (let* ((test-dir (f-join root "test"))
         findings)
    (when (and (file-directory-p test-dir)
               (not (builder-elisp--ci-loads-test-dir-p root)))
      (let* ((all-el (f-entries test-dir (lambda (f) (string-suffix-p ".el" f))))
             (helpers (thread-last all-el
                        (seq-remove (lambda (f)
                                      (string-prefix-p "test-" (file-name-nondirectory f))))
                        (seq-map (lambda (f) (intern (file-name-base f))))))
             (helper-set (if (file-exists-p (f-join test-dir "test-helper.el"))
                             (cons 'test-helper helpers)
                           helpers)))
        (when helper-set
          (seq-do
           (lambda (file)
             (unless (equal (file-name-nondirectory file) "test-helper.el")
               (with-temp-buffer
                 (insert-file-contents file)
                 (goto-char (point-min))
                 (let ((form nil)
                       (sets-load-path nil))
                   (while (setq form (ignore-errors (read (current-buffer))))
                     (cond
                      ((and (consp form)
                            (memq (car form) '(add-to-list push setq))
                            (string-match-p "load-path" (format "%S" form)))
                       (setq sets-load-path t))
                      ((and (not sets-load-path)
                            (consp form)
                            (eq (car form) 'require)
                            (consp (cadr form))
                            (eq (car (cadr form)) 'quote)
                            (memq (cadr (cadr form)) helper-set))
                       (push (list :file file
                                   :message (format "Requires local test helper `%s' without adding test dir to `load-path'"
                                                    (cadr (cadr form))))
                             findings))))))))
           all-el))))
    (nreverse findings)))

(defun builder-elisp-check-ci-workflows (root)
  "Check that ROOT's CI workflows opt into ELPAish when required.
This applies if ELPAish packages are required.
Returns a list of error strings."
  (let* ((deps (builder-elisp-package--read-deps root))
         (elpaish-deps (seq-filter (lambda (dep) (memq dep builder-elisp-elpaish-packages)) deps))
         (workflow-dir (f-join root ".github" "workflows"))
         errors)
    (when (and elpaish-deps (file-directory-p workflow-dir))
      (let* ((yaml-files (f-entries workflow-dir
                                    (lambda (f) (member (file-name-extension f) '("yml" "yaml")))))
             (configured nil))
        (seq-do (lambda (file)
                  (with-temp-buffer
                    (insert-file-contents file)
                    (when (re-search-forward "\\(ELISP_CI_ELPAISH\\|elpaish[[:space:]]*:[[:space:]]*[\"']?true[\"']?\\|include-elpaish[[:space:]]*:[[:space:]]*[\"']?true[\"']?\\|elpaish/snapshot\\)" nil t)
                      (setq configured t))))
                yaml-files)
        (unless configured
          (push (format "Package requires ELPAish dependencies %S, but .github/workflows does not enable ELPAish (set `elpaish: true' or `ELISP_CI_ELPAISH: \"true\"')"
                        elpaish-deps)
                errors))))
    errors))

(defconst builder-elisp--control-flow-heads
  '(if when unless cond pcase pcase-let pcase-let* when-let when-let*
       if-let if-let* while dolist dotimes condition-case catch cl-case)
  "Special forms and macros counted toward control-flow nesting depth.")

(defconst builder-elisp--transparent-root-heads
  '(let let* with-current-buffer save-excursion save-restriction
        unwind-protect progn)
  "Outer wrapper forms exempt from root-level control-flow depth counting.")

(defconst builder-elisp--banned-cl-forms
  '(cl-flet cl-labels cl-loop cl-some cl-every cl-find-if
            cl-remove-if cl-remove-if-not cl-reduce)
  "Disallowed `cl-lib' forms under repo Elisp style guidelines.")

(defun builder-elisp--ast-defun-info (form)
  "Extract (SYM . BODY) when FORM defines a function or macro."
  (pcase form
    (`(,(or 'defun 'cl-defun 'defmacro 'cl-defmacro) ,sym ,_args . ,rest)
     (when (and (symbolp sym) (listp rest))
       (when (stringp (car rest))
         (setq rest (cdr rest)))
       (while (and (consp (car rest))
                   (memq (car (car rest)) '(declare interactive)))
         (setq rest (cdr rest)))
       (cons sym rest)))
    (_ nil)))

(defun builder-elisp--ast-list-max (items fn)
  "Return the maximum integer returned by FN across proper/dotted ITEMS."
  (let ((best 0)
        (cur items))
    (while (consp cur)
      (setq best (max best (funcall fn (car cur))))
      (setq cur (cdr cur)))
    (if cur (max best (funcall fn cur)) best)))

(defun builder-elisp--ast-max-depth (form &optional depth root-p)
  "Return maximum control-flow nesting depth inside FORM.
DEPTH is the enclosing control-flow level; ROOT-P exempts outer
binding wrappers from adding depth."
  (let ((d (or depth 0)))
    (cond
     ((or (not (consp form)) (eq (car form) 'quote))
      d)
     ((memq (car form) builder-elisp--control-flow-heads)
      (builder-elisp--ast-list-max
       (cdr form)
       (lambda (sub) (builder-elisp--ast-max-depth sub (1+ d) nil))))
     ((and root-p (memq (car form) builder-elisp--transparent-root-heads))
      (builder-elisp--ast-list-max
       (cdr form)
       (lambda (sub) (builder-elisp--ast-max-depth sub d t))))
     (t
      (builder-elisp--ast-list-max
       (cdr form)
       (lambda (sub) (builder-elisp--ast-max-depth sub d nil)))))))

(defun builder-elisp--ast-boolean-metrics (expr)
  "Return (DEPTH . MAX-CLAUSES) for boolean expression EXPR."
  (if (or (not (consp expr)) (eq (car expr) 'quote))
      (cons 0 0)
    (let ((head (car expr))
          (tail (cdr expr)))
      (if (memq head '(and or not))
          (let ((sub-depth 0)
                (max-clauses (if (memq head '(and or)) (safe-length tail) 0))
                (cur tail))
            (while (consp cur)
              (pcase-let ((`(,cd . ,cc)
                           (builder-elisp--ast-boolean-metrics (car cur))))
                (setq sub-depth (max sub-depth cd))
                (setq max-clauses (max max-clauses cc)))
              (setq cur (cdr cur)))
            (cons (1+ sub-depth) max-clauses))
        (cons 0 0)))))

(defun builder-elisp--ast-if-depth (form)
  "Return maximum nested `if' depth inside FORM."
  (cond
   ((or (not (consp form)) (eq (car form) 'quote)) 0)
   ((eq (car form) 'if)
    (1+ (builder-elisp--ast-list-max (cdr form) #'builder-elisp--ast-if-depth)))
   (t
    (builder-elisp--ast-list-max (cdr form) #'builder-elisp--ast-if-depth))))

(defun builder-elisp--ast-has-complex-rhs-p (form)
  "Return non-nil if binding initializer FORM contains branching or loops."
  (when (and (consp form) (not (eq (car form) 'quote)))
    (or (memq (car form) '(cond pcase while dolist seq-do))
        (>= (builder-elisp--ast-if-depth form) 2)
        (let ((cur (cdr form))
              (hit nil))
          (while (and (consp cur) (not hit))
            (setq hit (builder-elisp--ast-has-complex-rhs-p (car cur)))
            (setq cur (cdr cur)))
          hit))))

(defun builder-elisp--ast-form-branches (head form)
  "Count decision branches contributed directly by HEAD in FORM."
  (pcase head
    ((or 'if 'when 'unless 'while 'condition-case) 1)
    ((or 'cond 'pcase 'cl-case)
     (let ((n 0)
           (arms (if (eq head 'cond) (cdr form) (cddr form))))
       (when (listp arms)
         (seq-do (lambda (arm)
                   (when (and (consp arm) (not (memq (car arm) '(t _))))
                     (setq n (1+ n))))
                 arms))
       n))
    (_ 0)))

(defun builder-elisp--ast-branch-count (form)
  "Count control-flow decision branches in FORM."
  (if (or (not (consp form)) (eq (car form) 'quote))
      0
    (let ((head (car form))
          (sub 0)
          (cur (if (consp (car form)) form (cdr form))))
      (while (consp cur)
        (setq sub (+ sub (builder-elisp--ast-branch-count (car cur))))
        (setq cur (cdr cur)))
      (+ (builder-elisp--ast-form-branches head form) sub))))

(defun builder-elisp--ast-check-guard (expr line sym)
  "Return boolean-complexity finding if EXPR at LINE in SYM exceeds limits."
  (pcase-let ((`(,bdepth . ,bclauses) (builder-elisp--ast-boolean-metrics expr)))
    (when (or (> bdepth builder-elisp-max-boolean-depth)
              (> bclauses builder-elisp-max-boolean-clauses))
      (list (list :line line
                  :rule 'boolean-complexity
                  :message (format "Guard in `%s' has boolean depth %d and %d clauses (consider extracting a `-p' predicate)"
                                   sym bdepth bclauses))))))

(defun builder-elisp--ast-check-let (bindings line sym)
  "Return complex-let-binding findings for BINDINGS at LINE in SYM."
  (let (out)
    (when (listp bindings)
      (seq-do (lambda (entry)
                (when (and (consp entry) (consp (cdr entry))
                           (symbolp (car entry))
                           (builder-elisp--ast-has-complex-rhs-p (cadr entry)))
                  (push (list :line line
                              :rule 'complex-let-binding
                              :message (format "Binding `%s' in `%s' embeds multi-branch logic or loops; extract a helper"
                                               (car entry) sym))
                        out)))
              bindings))
    (nreverse out)))

(defun builder-elisp--ast-style-finding (line rule msg)
  "Construct a raw static finding plist at LINE for RULE with MSG."
  (list :line line :rule rule :message msg))

(defun builder-elisp--append-in-loop-p (form in-while)
  "Return non-nil when FORM accumulates via `append' inside `while'."
  (when in-while
    (pcase form
      (`(setq ,var (append ,target . ,_))
       (and (symbolp var) (eq var target))))))

(defun builder-elisp--ast-node-findings (form line sym in-while)
  "Collect findings for list FORM's head at LINE in SYM.
IN-WHILE is non-nil inside a `while' body."
  (let ((head (car form))
        (tail (cdr form)))
    (cond
     ((memq head '(if when unless while))
      (append
       (when (consp tail)
         (builder-elisp--ast-check-guard (car tail) line sym))
       (when (and (eq head 'if) (= (safe-length tail) 2))
         (list (builder-elisp--ast-style-finding
                line 'style-if-without-else
                (format "`%s' uses single-branch `if'; use `when' or `unless'" sym))))))
     ((eq head 'cond)
      (seq-mapcat (lambda (arm)
                    (when (consp arm)
                      (builder-elisp--ast-check-guard (car arm) line sym)))
                  tail))
     ((memq head '(let let* when-let* if-let* pcase-let*))
      (builder-elisp--ast-check-let (car-safe tail) line sym))
     ((memq head '(when-let if-let))
      (list (builder-elisp--ast-style-finding
             line 'style-deprecated-let
             (format "`%s' uses deprecated `%s'; use `%s*'" sym head head))))
     ((memq head builder-elisp--banned-cl-forms)
      (list (builder-elisp--ast-style-finding
             line 'style-banned-cl
             (format "`%s' uses disallowed `%s'; prefer `seq' or named functions" sym head))))
     ((memq head '(gethash puthash))
      (list (builder-elisp--ast-style-finding
             line 'style-gethash
             (format "`%s' uses `%s'; use `map-elt'" sym head))))
     ((builder-elisp--append-in-loop-p form in-while)
      (list (builder-elisp--ast-style-finding
             line 'style-append-in-loop
             (format "`%s' accumulates via `append' in `while'; use `push'+`nreverse' or `seq-mapcat'" sym)))))))

(defun builder-elisp--ast-walk-details (form line sym &optional in-while)
  "Collect boolean, binding, and style findings in FORM at LINE for SYM.
IN-WHILE is non-nil inside a `while' body."
  (when (and (consp form) (not (eq (car form) 'quote)))
    (let* ((head (car form))
           (sub-while (or in-while (eq head 'while)))
           (chunks (when (symbolp head)
                     (list (builder-elisp--ast-node-findings
                            form line sym in-while))))
           (cur (if (consp head) form (cdr form))))
      (while (consp cur)
        (when-let* ((sub (builder-elisp--ast-walk-details
                          (car cur) line sym sub-while)))
          (push sub chunks))
        (setq cur (cdr cur)))
      (apply #'append (nreverse chunks)))))

(defun builder-elisp--parse-ignore-rules (comment)
  "Return suppressed rule symbols parsed from COMMENT above a form."
  (when (and (stringp comment)
             (string-match "builder-lint:[[:space:]]*ignore\\([^\n]*\\)" comment))
    (seq-map #'intern (split-string (match-string 1 comment) nil t))))

(defun builder-elisp--read-forms-with-lines ()
  "Read top-level forms from current buffer as (LINE IGNORE-RULES . FORM)."
  (save-excursion
    (with-syntax-table emacs-lisp-mode-syntax-table
      (goto-char (point-min))
      (let (entries done)
        (while (not done)
          (let ((comment-start (point)))
            (forward-comment most-positive-fixnum)
            (let* ((ignore (builder-elisp--parse-ignore-rules
                            (buffer-substring-no-properties comment-start (point))))
                   (line (line-number-at-pos))
                   (form (condition-case nil
                             (read (current-buffer))
                           (end-of-file (setq done t) nil)
                           (invalid-read-syntax (setq done t) nil))))
              (when form
                (push (cons line (cons ignore form)) entries)))))
        (nreverse entries)))))

(defun builder-elisp--analyze-defun-entry (sym body line severity ignore)
  "Analyze function SYM's BODY at LINE with SEVERITY, skipping IGNORE rules."
  (let* ((depth (builder-elisp--ast-max-depth (cons 'progn body) 0 t))
         (branches (builder-elisp--ast-branch-count (cons 'progn body)))
         (raw (append
               (when (> depth builder-elisp-max-nesting-depth)
                 (list (builder-elisp--ast-style-finding
                        line 'max-nesting-depth
                        (format "Function `%s' has control-flow nesting depth %d (limit %d)"
                                sym depth builder-elisp-max-nesting-depth))))
               (when (> branches builder-elisp-max-cyclomatic-branches)
                 (list (builder-elisp--ast-style-finding
                        line 'cyclomatic-branches
                        (format "Function `%s' has %d decision branches (limit %d)"
                                sym branches builder-elisp-max-cyclomatic-branches))))
               (seq-mapcat (lambda (f)
                             (builder-elisp--ast-walk-details f line sym))
                           body)))
         (filtered (seq-remove (lambda (f)
                                 (or (memq 'all ignore)
                                     (memq (plist-get f :rule) ignore)))
                               raw)))
    (seq-map (lambda (f) (plist-put f :severity severity)) filtered)))

(defun builder-elisp-check-complexity (file-or-buffer)
  "Check FILE-OR-BUFFER for flow-control complexity and style issues.
Returns structured finding plists with :line, :rule, :severity, and
:message.  Supports `;; builder-lint: ignore <rule>' comments above forms."
  (let ((sev (symbol-name builder-elisp-lint-complexity-severity)))
    (with-current-buffer (if (bufferp file-or-buffer)
                             file-or-buffer
                           (find-file-noselect file-or-buffer))
      (seq-mapcat
       (pcase-lambda (`(,line ,ignore . ,form))
         (when-let* ((info (builder-elisp--ast-defun-info form)))
           (builder-elisp--analyze-defun-entry
            (car info) (cdr info) line sev ignore)))
       (builder-elisp--read-forms-with-lines)))))

(defun builder-elisp-lint-findings (file-or-buffer)
  "Return structured static findings for FILE-OR-BUFFER.
Includes `defvaralias' order, docstring widths (errors), and flow-control
complexity and style checks (per `builder-elisp-lint-complexity-severity').
Each finding is a plist (:line LINE :severity STR :rule SYM :message MSG)."
  (append
   (seq-map (lambda (msg)
              (list :line 0 :severity "error" :rule 'alias-order :message msg))
            (builder-elisp-check-alias-order file-or-buffer))
   (seq-map (lambda (msg)
              (list :line 0 :severity "error" :rule 'docstrings-wide :message msg))
            (builder-elisp-check-docstrings file-or-buffer))
   (builder-elisp-check-complexity file-or-buffer)))

;;;###autoload
(defun builder-elisp-check-complexity-report (&optional file-or-buffer)
  "Display complexity and style findings for FILE-OR-BUFFER."
  (interactive)
  (let* ((target (or file-or-buffer (current-buffer)))
         (findings (builder-elisp-check-complexity target))
         (label (if (bufferp target) (buffer-name target) target)))
    (if (null findings)
        (message "[builder-lint] %s: no complexity or style issues found" label)
      (seq-do (lambda (f)
                (message "%s:%d [%s/%s]: %s"
                         label
                         (plist-get f :line)
                         (plist-get f :severity)
                         (plist-get f :rule)
                         (plist-get f :message)))
              findings))
    findings))

(defun builder-elisp-lint-file (file-or-buffer)
  "Run static analysis checks on FILE-OR-BUFFER.
Checks docstrings and alias order.  Returns a list of error strings."
  (append (builder-elisp-check-alias-order file-or-buffer)
          (builder-elisp-check-docstrings file-or-buffer)))

(defun builder-elisp-static-findings (root sources)
  "Return static-analysis findings for the package at ROOT.
SOURCES is the list of source files to lint.  Each finding is a plist
with :message, and :file (absolute) for file-level findings; workflow
configuration findings have no :file.  This is the single implementation
behind `builder-elisp-package-lint', `builder-elisp-package-preflight'
and `builder-elisp-check-package'."
  (append
   (mapcar (lambda (msg) (list :message msg))
           (builder-elisp-check-ci-workflows root))
   (builder-elisp-check-test-files root)
   (mapcan (lambda (src)
             (mapcar (lambda (msg) (list :file src :message msg))
                     (builder-elisp-lint-file src)))
           sources)))

(defun builder-elisp--finding-text (finding)
  "Return FINDING (see `builder-elisp-static-findings') as one line of text."
  (if-let* ((file (plist-get finding :file)))
      (format "%s: %s" (file-name-nondirectory file) (plist-get finding :message))
    (plist-get finding :message)))

;;;###autoload
(defun builder-elisp-package-preflight (&optional root)
  "Run preflight validation on the package at ROOT (or project root).
Validates CI workflow configurations, file-level static checks, and
byte-compilation.
Returns t if all checks pass, nil otherwise."
  (interactive)
  (pcase-let* ((`(,pkg-root ,name ,_main) (builder-elisp-package--resolve root t))
               (sources (builder-elisp-package--source-files pkg-root))
               (failed 0))
    (message "[builder-preflight] running preflight checks for %s..." name)
    (seq-do (lambda (finding)
              (message "[builder-preflight] [%s] %s"
                       (if (plist-get finding :file) "LINT ERROR" "CI CONFIG ERROR")
                       (builder-elisp--finding-text finding))
              (cl-incf failed))
            (builder-elisp-static-findings pkg-root sources))
    (let ((byte-compile-error-on-warn t)
          (byte-compile-warnings (if (memq 'docstrings-wide (bound-and-true-p byte-compile-warning-types))
                                     (cons 'docstrings-wide builder-elisp-byte-compile-warnings)
                                   builder-elisp-byte-compile-warnings))
          (load-path (cons pkg-root load-path)))
      (seq-do (lambda (src)
                (unless (byte-compile-file src)
                  (message "[builder-preflight] [COMPILE ERROR] failed to compile %s"
                           (file-name-nondirectory src))
                  (cl-incf failed))
                (let ((elc (concat (file-name-sans-extension src) ".elc")))
                  (when (file-exists-p elc)
                    (delete-file elc))))
              sources))
    (if (zerop failed)
        (progn
          (message "[builder-preflight] all preflight checks passed for %s" name)
          t)
      (message "[builder-preflight] preflight failed with %d error(s)" failed)
      nil)))

;;;###autoload
(defun builder-elisp-package-compile ()
  "Byte-compile every top-level .el source file in the elisp package at point.
In batch mode exits with status 1 if any file fails to compile."
  (interactive)
  (pcase-let ((`(,root ,_name ,_main-file) (builder-elisp-package--resolve nil t)))
    (builder-elisp-package--require-deps (builder-elisp-package--read-deps root))
    (let* ((load-path (cons root load-path))
           (byte-compile-warnings builder-elisp-byte-compile-warnings)
           (failed 0))
      (seq-do (lambda (it)
                (unless (byte-compile-file it)
                  (cl-incf failed)))
              (builder-elisp-package--source-files root))
      (when noninteractive
        (kill-emacs (if (zerop failed) 0 1)))
      (zerop failed))))

;;;###autoload
(defun builder-elisp-package-lint ()
  "Run linters (byte-compile, checkdoc, package-lint) for the package at point.
In batch mode exits with status 1 if any file fails linting or compilation."
  (interactive)
  (pcase-let* ((`(,root ,_name ,_main-file) (builder-elisp-package--resolve nil t))
               (sources (builder-elisp-package--source-files root))
               (failed 0))
    (builder-elisp-package--require-deps (builder-elisp-package--read-deps root))
    ;; 1. Static and workflow checks
    (seq-do (lambda (finding)
              (message "[builder-lint] [%s]: %s"
                       (if (plist-get finding :file) "STATIC ERROR" "CI ERROR")
                       (builder-elisp--finding-text finding))
              (cl-incf failed))
            (builder-elisp-static-findings root sources))
    (let* ((load-path (cons root load-path))
           (byte-compile-warnings (if (memq 'docstrings-wide (bound-and-true-p byte-compile-warning-types))
                                      (cons 'docstrings-wide builder-elisp-byte-compile-warnings)
                                    builder-elisp-byte-compile-warnings))
           (checkdoc-force-docstrings-flag builder-elisp-checkdoc-force-docstrings-flag)
           (checkdoc-spellcheck-documentation-flag builder-elisp-checkdoc-spellcheck-documentation-flag)
           (byte-compile-error-on-warn t))
      ;; 2. Byte-compilation
      (seq-do (lambda (it)
                (message "[builder-lint] byte-compiling %s..." (file-name-nondirectory it))
                (unless (byte-compile-file it)
                  (cl-incf failed))
                (let ((elc (concat (file-name-sans-extension it) ".elc")))
                  (when (file-exists-p elc)
                    (delete-file elc))))
              sources)
      ;; 3. Checkdoc
      (require 'checkdoc)
      (seq-do (lambda (it)
                (message "[builder-lint] checkdoc %s..." (file-name-nondirectory it))
                (with-current-buffer (find-file-noselect it)
                  (let ((checkdoc-diagnostic-buffer "*checkdoc-diagnostics*"))
                    (checkdoc-current-buffer t))))
              sources)
      ;; 4. Package-lint (when available)
      (when (require 'package-lint nil t)
        (seq-do (lambda (it)
                  (message "[builder-lint] package-lint %s..." (file-name-nondirectory it))
                  (with-current-buffer (find-file-noselect it)
                    (let ((errs (package-lint-buffer)))
                      (when errs
                        (seq-do (lambda (e)
                                  (message "[builder-lint] %s:%s:%s [%s]: %s"
                                           (file-name-nondirectory it)
                                           (nth 0 e) (nth 1 e) (nth 2 e) (nth 3 e)))
                                errs)
                        (cl-incf failed (length (seq-filter (lambda (e) (eq (nth 2 e) 'error)) errs)))))))
                sources))
      (message "[builder-lint] completed with %d error(s)" failed)
      (when noninteractive
        (kill-emacs (if (zerop failed) 0 1)))
      (zerop failed))))

;;;###autoload
(defun builder-elisp-package-build ()
  "Build an installable .tar via `package-build' for the elisp package at point.
The recipe is generated at build time and uses a file:// URL pointing at the
local repository, so the package contents reflect HEAD; uncommitted changes
are not included.  The tarball lands in <root>/build/packages/."
  (interactive)
  (unless (and (require 'package-build nil t)
               (require 'package-recipe nil t))
    (user-error "Package-build is required to build package archives"))
  (pcase-let ((`(,root ,name ,_main-file) (builder-elisp-package--resolve nil t)))
    (unless (file-directory-p (f-join root ".git"))
      (user-error "Package build requires a git repository at %s" root))
    (unless (zerop (call-process "git" nil nil nil "-C" root
                                 "rev-parse" "--verify" "HEAD"))
      (user-error "Package build requires at least one commit in %s" root))
    (let* ((build-root (f-join root "build"))
           (working-dir (f-join build-root "working"))
           (archive-dir (f-join build-root "packages"))
           (recipes-dir (f-join build-root "recipes"))
           (recipe-path (f-join recipes-dir name)))
      (seq-do (lambda (it) (make-directory it t))
              (list build-root working-dir archive-dir recipes-dir))
      (with-temp-file recipe-path
        (let ((print-quoted t))
          (prin1 `(,(intern name)
                   :fetcher git
                   :url ,(concat "file://" (directory-file-name root))
                   :files ("*.el"))
                 (current-buffer)))
        (insert "\n"))
      (let ((package-build-working-dir (file-name-as-directory working-dir))
            (package-build-archive-dir (file-name-as-directory archive-dir))
            (package-build-recipes-dir (file-name-as-directory recipes-dir))
            (package-build-verbose t)
            (package-build-releases nil))
        (package-build-archive name))
      (when noninteractive (kill-emacs 0)))))

;;;###autoload
(defun builder-elisp-package-clean (&optional directory)
  "Remove build artifacts for the package in DIRECTORY or at point."
  (interactive)
  (let ((root (file-name-as-directory (or directory (builder--project-root)))))
    (seq-do (lambda (it)
              (when (file-directory-p it)
                (delete-directory it t)
                (message "removed %s" it)))
            (list (f-join root "build") (f-join root ".cache")))
    (seq-do (lambda (it)
              (delete-file it)
              (message "removed %s" it))
            (seq-filter (lambda (it) (string-equal (file-name-extension it) "elc"))
                        (f-entries root #'file-regular-p t)))
    (when noninteractive (kill-emacs 0))))

;;;###autoload
(defun builder-elisp-package-reload (&optional directory)
  "Reload the Emacs Lisp package in DIRECTORY into the current Emacs session.
DIRECTORY defaults to `builder--project-root' or `default-directory'.
Adds package directories to `load-path', loads declared dependencies,
reloads all package source files into the running Emacs process, and provides
the package feature."
  (interactive
   (list (if current-prefix-arg
             (read-directory-name "Reload package in directory: ")
           (or (builder--project-root) default-directory))))
  (pcase-let* ((target-dir (expand-file-name (or directory (builder--project-root) default-directory)))
               (`(,root ,name ,main-file) (builder-elisp-package--resolve target-dir))
               (source-files (builder-elisp-package--source-files root))
               (dirs (builder-elisp-package-directories root name)))
    (unless (file-directory-p root)
      (user-error "Directory does not exist: %s" root))
    (unless (or main-file source-files)
      (when-let* ((scripts-dir (f-join root "scripts"))
                  (_ (file-directory-p scripts-dir)))
        (setq source-files (seq-filter (lambda (it) (string-equal (file-name-extension it) "el"))
                                       (f-entries scripts-dir #'file-regular-p)))))
    (unless (or main-file source-files)
      (user-error "No Emacs Lisp package or source files found in %s" root))
    (seq-do (lambda (d)
              (add-to-list 'load-path (file-name-as-directory d)))
            (or dirs (list root)))
    (when-let* ((deps (builder-elisp-package--read-deps root)))
      (builder-elisp-package--require-deps deps))
    (let* ((files (seq-uniq
                   (if main-file
                       (cons main-file (seq-remove (lambda (f) (f-equal-p f main-file)) source-files))
                     source-files)))
           (load-prefer-newer t)
           (count 0))
      (seq-do (lambda (file)
                (load (file-name-sans-extension file) nil t)
                (cl-incf count))
              files)
      (seq-do (lambda (al)
                (when (file-regular-p al)
                  (load (file-name-sans-extension al) nil t)))
              (list (f-join root (concat name "-autoloads.el"))
                    (f-join root "loaddefs.el")))
      (when name
        (provide (intern name)))
      (when (fboundp 'builder-clear-all-caches)
        (builder-clear-all-caches))
      (message "Reloaded %s (%d file%s) into current Emacs session"
               name count (if (= count 1) "" "s"))
      count)))

;; package dependency analysis — builds on the private `package--get-deps'
;; (transitive closure) and `package-desc-reqs' (direct deps from local
;; metadata) primitives in package.el.  `package--removable-packages' is a
;; near-cousin but is hard-wired to `package-selected-packages'; these
;; helpers accept an arbitrary root list.

(defun builder-package--direct-deps (package)
  "Return the list of direct dependency symbols declared by PACKAGE.
Reads `Package-Requires' via `package-desc-reqs' on the entry in
`package-alist'; filters the `emacs' pseudo-dependency.  Returns nil
when PACKAGE is not installed."
  (when-let* ((desc (cadr (assq package package-alist))))
    (seq-remove (lambda (it) (eq it 'emacs))
                (seq-map #'car (package-desc-reqs desc)))))

(defun builder-package-deps-map (packages)
  "Return a hash-table mapping each symbol in PACKAGES to its direct deps.
Values are lists of dependency symbols read from local package
metadata.  Packages not present in `package-alist' map to nil."
  (let ((table (make-hash-table :test 'eq)))
    (seq-do (lambda (pkg)
              (setf (map-elt table pkg) (builder-package--direct-deps pkg)))
            packages)
    table))

(defun builder-package-deps-closure (packages)
  "Return the de-duplicated transitive closure of PACKAGES.
Includes the roots themselves even when they have no entry in
`package-alist' (e.g. packages loaded via `:load-path').
Walks `builder-package--direct-deps' transitively from PACKAGES so this
works across Emacs 29 and 30+ (where `package--get-deps' was removed)."
  (let ((seen nil)
        (to-visit (copy-sequence packages)))
    (while to-visit
      (let ((pkg (pop to-visit)))
        (unless (memq pkg seen)
          (push pkg seen)
          (seq-do (lambda (dep)
                    (unless (memq dep seen)
                      (push dep to-visit)))
                  (builder-package--direct-deps pkg)))))
    (nreverse seen)))

(defcustom builder-package-installed-exclude '(archives gnupg)
  "Directory-name symbols under `package-user-dir' to ignore.
These are subdirectories created by `package.el' that are not
packages (archive metadata, gpg keyring).  Consumed by
`builder-package--installed-on-disk'."
  :type '(repeat symbol)
  :group 'builder-elisp)

(defun builder-package--installed-on-disk ()
  "Return package-name symbols rooted in `package-user-dir'.
Reads the directory directly so packages without a `package-alist'
entry are still surfaced.  A trailing `-<digits-and-dots>' version
suffix (as written by package.el) is stripped so the result is
comparable with `package-alist' keys."
  (when (file-directory-p package-user-dir)
    (thread-last (directory-files package-user-dir nil "\\`[^.]")
      (seq-filter (lambda (it) (file-directory-p (expand-file-name it package-user-dir))))
      (seq-map (lambda (it) (replace-regexp-in-string "-[0-9.]+\\'" "" it)))
      (seq-map #'intern)
      (seq-remove (lambda (it) (memq it builder-package-installed-exclude)))
      seq-uniq)))

(defun builder-package--walk-use-package-form (form)
  "Return a list of package symbols declared via `use-package' in FORM.
Recurses into top-level `progn' and similar wrapper forms."
  (when (consp form)
    (cond
     ((and (eq (car form) 'use-package) (symbolp (cadr form)))
      (list (cadr form)))
     ((memq (car form) '(progn prog1 prog2 eval-and-compile
                              eval-when-compile with-eval-after-load
                              when unless if))
      (seq-mapcat #'builder-package--walk-use-package-form (cdr form))))))

(defun builder-package--declared-use-packages (&optional dir)
  "Return symbols declared via `use-package' in init source files.
Walks .el files under DIR (defaults to `user-emacs-directory'/lisp) by
`read'ing top-level forms and collecting the NAME from every
\(use-package NAME ...) form, including those nested inside top-level
`progn'/`with-eval-after-load'/`eval-when-compile' wrappers.  Used to
augment `builder-package-unused' so packages loaded via `:load-path'
are not misclassified as unused."
  (let ((dir (or dir (expand-file-name "lisp" user-emacs-directory))))
    (when (file-directory-p dir)
      (thread-last (directory-files-recursively dir "\\.el\\'")
        (seq-mapcat (lambda (file)
                      (let ((forms '()))
                        (with-temp-buffer
                          (insert-file-contents file)
                          (goto-char (point-min))
                          (condition-case nil
                              (while t
                                (push (read (current-buffer)) forms))
                            (end-of-file nil)
                            (invalid-read-syntax nil)))
                        (seq-mapcat #'builder-package--walk-use-package-form
                                    (nreverse forms)))))
        seq-uniq))))

;;;###autoload
(defun builder-package-unused (packages)
  "Return packages on disk under `package-user-dir' not reachable from PACKAGES.
The reachable set is `builder-package-deps-closure' of PACKAGES *plus*
every name declared via `use-package' in user init files (see
`builder-package--declared-use-packages') — this keeps `:load-path'
installs out of the unused list.  The installed set comes from
`builder-package--installed-on-disk'.  Called interactively, defaults
PACKAGES to `package-selected-packages' and echoes the result."
  (interactive (list package-selected-packages))
  (let* ((roots (seq-uniq (append packages
                                  (builder-package--declared-use-packages))))
         (needed (builder-package-deps-closure roots))
         (unused (seq-sort (lambda (a b) (string-lessp (symbol-name a)
						    (symbol-name b)))
			  (seq-remove (lambda (it) (memq it needed))
				      (builder-package--installed-on-disk)))))
    (when (called-interactively-p 'interactive)
      (if unused
          (message "%d unused under %s: %s"
                   (length unused) package-user-dir
                   (mapconcat #'symbol-name unused " "))
        (message "no unused packages under %s" package-user-dir)))
    unused))

(provide 'builder-elisp)
;;; builder-elisp.el ends here
