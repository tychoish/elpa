;;; builder-tasks.el --- Candidate generators and language task discovery -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, compilation

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Declarative candidate generators for build, test, and lint operations across
;; Go, Python, Rust, Org-Babel, Makefiles, Justfiles, Markdown, and Emacs Lisp.

;;; Code:

(require 'compile)
(require 'seq)
(require 'subr-x)
(require 'map)
(require 'cl-lib)
(require 'f)
(require 'clix)
(require 'eglot-test-at-point nil t)
(declare-function eglot-test-at-point--go-names-in-buffer "eglot-test-at-point")
(declare-function org-babel-execute-buffer "ob-core")
(declare-function org-agenda-files "org")
(defvar org-confirm-babel-evaluate)
(require 'builder-core)
(require 'builder-elisp)
(require 'builder-isolate-elisp)
(require 'builder-rust)

(declare-function builder--trimmed-or-nil "builder-core" (value))
(declare-function builder--mode-buffers-for-project "builder-core" (&optional mode))
(declare-function builder--buffer-name-function "builder-core" (name))
(declare-function builder--add-finish-hook "builder-core" (buffer fn))
(declare-function builder-elisp-package-directories "builder-elisp" (root &optional name))
(declare-function builder-emacs-conf--builder-library-dir "builder-isolate-elisp" ())

(defun builder--shortest-string (a b)
  "Return the shorter of strings A and B, preferring A on a tie."
  (if (>= (length b) (length a)) a b))

(defun builder--join-non-empty (separator &rest parts)
  "Join non-empty trimmed strings in PARTS using SEPARATOR."
  (mapconcat #'identity
             (thread-last
               parts
               (seq-filter #'stringp)
               (seq-map #'string-trim)
               (seq-remove #'string-empty-p))
             separator))

(defun builder--compress-path (path &optional max-len)
  "Truncate each component of PATH to at most MAX-LEN characters (default 5)."
  (let ((limit (or max-len 5))
        (sep (f-path-separator)))
    (mapconcat #'identity
               (thread-last
                 (f-split path)
                 (seq-map (lambda (part)
                            (cond
                             ((string-equal part sep) "")
                             ((length> part limit) (substring part 0 limit))
                             (t part)))))
               sep)))

(defun builder--directory-regular-files (path)
  "Return regular files inside PATH (a directory, file's parent, or list)."
  (cond
   ((stringp path)
    (cond
     ((file-directory-p path) (f-entries path #'file-regular-p))
     ((file-regular-p path) (f-entries (f-dirname path) #'file-regular-p))))
   ((listp path)
    (seq-mapcat #'builder--directory-regular-files path))))

(defun builder--directories-with-extension (paths extension)
  "Return unique directories in PATHS containing a file with EXTENSION.
PATHS may be a path string or a list of paths."
  (let ((ext (string-trim-left extension "\\.")))
    (thread-last
      (builder--directory-regular-files paths)
      (seq-filter (lambda (file) (equal (file-name-extension file) ext)))
      (seq-map #'f-dirname)
      (seq-uniq))))

(defun builder--directories-with-file (paths &rest filenames)
  "Return unique directories in PATHS containing any file in FILENAMES.
PATHS may be a path string or a list of paths."
  (thread-last
    (builder--directory-regular-files paths)
    (seq-filter (lambda (file) (member (file-name-nondirectory file) filenames)))
    (seq-map #'f-dirname)
    (seq-uniq)))

(defun builder--directory-contains-file-p (path filename)
  "Return the first regular file in PATH whose basename equals FILENAME."
  (seq-find (lambda (file)
              (f-equal-p filename (file-name-nondirectory file)))
            (builder--directory-regular-files path)))


(defcustom builder-candidate-functions
  '(builder-candidates-for-current-buffer-text-file
    builder-candidates-for-minibuffer-shell-commands
    builder-candidates-for-project-compilation-buffer-commands
    builder-candidates-for-makefiles
    builder-candidates-for-go-packages
    builder-candidates-for-go-files
    builder-candidates-for-go-test-file
    builder-candidates-for-go-modules
    builder-candidates-for-py-projects
    builder-candidates-for-python
    builder-candidates-for-rust-project
    builder-candidates-for-justfile
    builder-candidates-for-emacs-lisp-file
    builder-candidates-for-emacs-lisp-project
    builder-candidates-for-org-babel-file
    builder-candidates-for-org-babel-directory
    builder-candidates-for-emacs-lisp-package
    builder-candidates-for-emacs-lisp-test-files
    builder-candidates-for-emacs-lisp-project-test
    builder-candidates-for-emacs-lisp-cask
    builder-candidates-for-emacs-lisp-file-isolated-check
    builder-candidates-for-emacs-lisp-package-isolated-test
    builder-candidates-for-emacs-conf-ci-tasks
    builder-candidates-for-elpaish-build-tasks)
  "List of functions that populate a table of possible compilation commands.
Each function is called with four arguments:
  PROJECT-ROOT-DIRECTORY — absolute path to the project root.
  PROJECT-NAME           — short name of the project (directory basename).
  DIRECTORIES            — list of directories derived from open project
                           buffers; this is what drives language-specific
                           discovery (e.g. finding go.mod or Cargo.toml files
                           near files the user actually has open).
  TABLE                  — a hash table of `builder-candidate' objects;
                           functions should call `builder--add-candidates' to
                           populate it and return t."
  :type 'hook
  :group 'builder)

;; candidate discovery/generator registration

(builder-register-candidates
 :no-hook t
 :name "current-buffer-text-file"
 :predicate (when (and (buffer-file-name)
		       (derived-mode-p '(org-mode markdown-mode rst-mode)))
	      (save-buffer) t)
 :pipeline (let ((filename (buffer-file-name)))
	     (list (make-builder-candidate
		  :directory default-directory
		  :command (format "vale --output=line %s" filename)
		  :name (format "vale check %s" (abbreviate-file-name filename))
		  :annotation "find errors in the current file"
		  :priority 0
		  :hook (lambda (buffer msg) (builder--vale-insert-statistics buffer msg :filename filename)))
		 (make-builder-candidate
		  :directory default-directory
		  :command (format "vale --ls-metrics %s" filename)
		  :name (format "vale report %s" (abbreviate-file-name filename))
		  :annotation "report statistics about the current file"
		  :priority 0))))

(builder-register-candidates
 :no-hook t
 :name "minibuffer-shell-commands"
 :pipeline (seq-map
		 (lambda (it)
		   (let ((command (car it))
			 (source (cdr it))
			 (annotation-tag (if (string-equal default-directory project-root-directory) "project root" "working directory")))
		     (make-builder-candidate
		      :name (builder--truncate-command command)
		      :command command
		      :directory project-root-directory
		      :annotation (format "operation from `%s' in the %s (%s)" source annotation-tag default-directory)
		      :priority 3)))
		 (append (seq-map (lambda (it) (cons it "minibuffer-history")) (minibuffer-default-add-shell-commands))
			(seq-map (lambda (it) (cons it "shell-command-history")) shell-command-history))))

(builder-register-candidates
 :no-hook t
 :name "project-compilation-buffer-commands"
 :pipeline (seq-mapcat
		 (lambda (it)
		   (let ((command (car it))
			 (buf (cdr it)))
		     (seq-map (lambda (it)
				(let ((operation-directory it))
				  (make-builder-candidate
				   :name (format "rerun from %s [%s]" buf (builder--compress-path operation-directory))
				   :command command
				   :directory operation-directory
				   :annotation (format "command '%s' from %s in %s" command buf operation-directory)
				   :priority 1)))
			      (seq-filter #'identity
					 (seq-uniq
					  (list project-root-directory (builder--buffer-directory buf) default-directory))))))
		 (seq-keep
		  (lambda (it) (with-current-buffer it
				 (when-let* ((command (builder--trimmed-or-nil (car compilation-arguments))))
				   (cons command it))))
		  (builder--mode-buffers-for-project 'compilation-mode))))

(builder-register-candidates
 :no-hook t
 :name "makefiles"
 :pipeline (seq-mapcat
		 (lambda (it)
		   (let* ((directory (alist-get 'directory it))
			  (target (alist-get 'target it))
			  (is-current-directory (f-equal-p default-directory directory))
			  (is-project-root (f-equal-p project-root-directory directory))
			  (display-directory (builder--shortest-string
					     (string-remove-suffix project-root-directory directory)
					     (if is-project-root
						 (concat "<" project-name ">")
					       (abbreviate-file-name directory))))
			  (annotation-template (cond
					       (is-project-root (format "build target %s in project root (%s)" target display-directory))
					       (is-current-directory (format "build target %s in current directory (%s)" target display-directory))
					       (t (format "build target %s in %s" target display-directory)))))
		     (seq-map (lambda (it)
				(let ((flag (car it))
				      (annotation-suffix (cdr it)))
				  (make-builder-candidate
				   :name (if is-current-directory
					     (format "make %s%s" flag target)
					   (format "make %s-C %s %s" flag display-directory target))
				   :command (if is-current-directory
						(format "make %s%s" flag (shell-quote-argument target))
					      (format "make %s-C %s %s"
						      flag
						      (shell-quote-argument directory)
						      (shell-quote-argument target)))
				   :directory directory
				   :annotation (builder--join-non-empty " " annotation-template annotation-suffix))))
			      '((""	  "")
				("-k "	  ", continuing on error")
				("-B "	  ", unconditionally")
				("-k -B " ", unconditionally while continuing on error")))))
		 (seq-mapcat
		  (lambda (it)
		    (let* ((default-directory it)
			   (makefile-report (process-lines "bash" "-c" "make --dry-run --print-data-base | grep -E '^[a-zA-Z0-9_-]+:' | sed 's/:.*//'")))
		      (unless (string-prefix-p "make: ***" (car makefile-report))
			(seq-filter (lambda (it) (and it (alist-get 'directory it) (alist-get 'target it)))
				    (seq-map (lambda (it)
					      (let ((target it))
						`((target . ,target)
						  (directory . ,default-directory))))
					    makefile-report)))))
		  (builder--directories-with-file directories "makefile" "Makefile" "GNUmakefile"))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; go -- test, coverage, and tools

(defun builder-go-project-root (&optional directory)
  "Return the Go module or workspace root for DIRECTORY.
DIRECTORY defaults to `default-directory`.
Looks for `go.work` first, then `go.mod`."
  (let ((dir (or directory default-directory)))
    (or (locate-dominating-file dir "go.work")
        (locate-dominating-file dir "go.mod"))))

(defun builder-go-coverage--ensure-git-exclude (root)
  "Ensure coverage/ is listed in .git/info/exclude if .git exists under ROOT."
  (let* ((git-dir (expand-file-name ".git" root)))
    (when (file-directory-p git-dir)
      (let* ((info-dir (expand-file-name "info" git-dir))
             (exclude-file (expand-file-name "exclude" info-dir)))
        (unless (file-directory-p info-dir)
          (make-directory info-dir t))
        (let ((contents (if (file-exists-p exclude-file)
                            (with-temp-buffer
                              (insert-file-contents exclude-file)
                              (buffer-string))
                          "")))
          (unless (string-match-p "\\(^\\|\n\\)coverage/?\\($\\|\n\\)" contents)
            (with-temp-file exclude-file
              (insert contents)
              (unless (or (string-empty-p contents) (string-suffix-p "\n" contents))
                (insert "\n"))
              (insert "coverage/\n"))))))))

(defun builder-go-coverage--refresh-buffers (root)
  "Refresh `cov-mode` overlays in open Go buffers under ROOT."
  (seq-do (lambda (buf)
            (with-current-buffer buf
              (when (and (derived-mode-p 'go-mode 'go-ts-mode)
                         (buffer-file-name)
                         (file-in-directory-p (buffer-file-name) root))
                (if (bound-and-true-p cov-mode)
                    (when (fboundp 'cov-update)
                      (cov-update))
                  (when (fboundp 'cov-turn-on)
                    (cov-turn-on))))))
          (buffer-list)))

;;;###autoload
(defun builder-go-coverage-and-convert (&optional target directory)
  "Run `go test' with coverage and convert the profile to lcov.info.
Conversion uses `gcov2lcov'.
TARGET specifies the package pattern to test (defaults to \"./...\").
DIRECTORY is the directory from which to run tests (defaults to
`default-directory`).
With a prefix argument, prompt for TARGET among common scopes.

Coverage files are placed in <project-root>/coverage/:
- cover.out (Go test coverage profile)
- lcov.info (lcov-format report for `cov-mode`)

Signals `user-error` if not in a Go module/project or if `go` or
`gcov2lcov` is not found in PATH."
  (interactive
   (list (when current-prefix-arg
           (completing-read "Coverage target: "
                            '("./..." "." "project root (./...)")
                            nil t nil nil "./..."))
         nil))
  (let* ((root (builder-go-project-root directory)))
    (unless root
      (user-error "Not in a Go module or project: no go.mod or go.work found"))
    (unless (executable-find "go")
      (user-error "Could not find 'go' executable in PATH"))
    (unless (executable-find "gcov2lcov")
      (user-error "The gcov2lcov executable was not found.  Install it with: go install github.com/jandelgado/gcov2lcov@latest"))
    (let* ((root-dir (file-name-as-directory (expand-file-name root)))
           (effective-dir (cond
                           ((equal target "project root (./...)") root-dir)
                           (directory (file-name-as-directory (expand-file-name directory)))
                           (t default-directory)))
           (effective-target (if (or (null target) (equal target "project root (./...)"))
                                 "./..."
                               target))
           (coverage-dir (expand-file-name "coverage" root-dir))
           (cover-out (expand-file-name "cover.out" coverage-dir))
           (lcov-info (expand-file-name "lcov.info" coverage-dir))
           (proj-name (file-name-nondirectory (directory-file-name root-dir)))
           (buf-name (format "*%s-go-coverage*" proj-name))
           (cmd (format "go test -coverprofile=%s %s && gcov2lcov -infile %s -outfile %s"
                        (shell-quote-argument cover-out)
                        (shell-quote-argument effective-target)
                        (shell-quote-argument cover-out)
                        (shell-quote-argument lcov-info))))
      (make-directory coverage-dir t)
      (builder-go-coverage--ensure-git-exclude root-dir)
      (let ((default-directory effective-dir))
        (let ((comp-buf (compilation-start
                         cmd
                         'compilation-mode
                         (builder--buffer-name-function buf-name))))
          (builder--add-finish-hook
           comp-buf
           (lambda (_buffer msg)
             (when (string-match-p "finished" msg)
               (message "Go coverage converted to %s" lcov-info)
               (builder-go-coverage--refresh-buffers root-dir))))
          comp-buf)))))

(builder-register-candidates
 :no-hook t
 :name "go-packages"
 :pipeline (seq-mapcat
		 (lambda (it)
		   (let* ((prefix (concat "." (f-path-separator)))
			  (directory it)
			  (operation-directory (cond
				((or (f-equal-p directory project-root-directory) (builder--directory-contains-file-p directory "go.mod")) "./")
				((string-prefix-p prefix directory) directory)
				((string-prefix-p (f-path-separator) directory) directory)
				(t (concat prefix directory))))
			  (operation-directory-tree (f-join operation-directory "..."))
			  (operation-directory-tree (if (string-equal "..." operation-directory-tree) "./..." operation-directory-tree))
			  (short-path (abbreviate-file-name operation-directory))
			  (package-path (string-replace project-root-directory "" operation-directory))
			  (path-for-project-tag (cond ((f-equal-p operation-directory project-root-directory) "")
						      ((equal short-path package-path) "")
						      (t package-path)))
			  (proj-path-for-name (builder--join-non-empty " " (format "<%s>/%s" project-name
									           (builder--compress-path path-for-project-tag)))))
		     (append
		      (list (make-builder-candidate
			   :name (builder--join-non-empty " " "go build" (f-join proj-path-for-name "..."))
			   :command (builder--join-non-empty " " "go build" operation-directory-tree)
			   :directory directory
			   :annotation (builder--join-non-empty " " "build in" project-name "at" short-path "recursively"))
			  (make-builder-candidate
			   :name (builder--join-non-empty " " "go build +tests" (f-join proj-path-for-name "..."))
			   :command (builder--join-non-empty " " "go test -run=NOOP" operation-directory-tree)
			   :directory directory
			   :annotation (builder--join-non-empty " " "build in (including tests) for" project-name "at" short-path "recursively"))
			  (make-builder-candidate
			   :name (builder--join-non-empty " " "go test +race +coverage +gaps" proj-path-for-name)
			   :directory directory
			   :command (builder--join-non-empty
				     " "
				     "go test -coverprofile=coverage.out -race" operation-directory ";"
				     "go tool cover -html=coverage.out -o=coverage.html;"
				     (builder--join-non-empty
				      " | "
				      "go tool cover -func=coverage.out"
				      "sed -r \"$(go list -f='s%{{.ImportPath}}%{{.Dir}}%')\""
				      "grep -v '100.0%'"
				      "column -t;"))
			   :annotation (builder--join-non-empty " " "collect and report coverage data for" short-path))
			  (make-builder-candidate
			   :name (builder--join-non-empty " " "go test +cov2lcov" proj-path-for-name)
			   :directory directory
			   :command (format "go test -coverprofile=%s %s && gcov2lcov -infile %s -outfile %s"
					    (shell-quote-argument (expand-file-name "coverage/cover.out" project-root-directory))
					    (shell-quote-argument operation-directory)
					    (shell-quote-argument (expand-file-name "coverage/cover.out" project-root-directory))
					    (shell-quote-argument (expand-file-name "coverage/lcov.info" project-root-directory)))
			   :hook (lambda (_buf msg)
				   (when (string-match-p "finished" msg)
				     (builder-go-coverage--refresh-buffers project-root-directory)))
			   :annotation (builder--join-non-empty " " "collect coverage and generate lcov.info for" short-path)))
		      (seq-mapcat
		       (lambda (it)
			 (let ((command-prefix (car it))
			       (annotation-prefix (cadr it)))
			   (seq-map
			    (lambda (it)
			      (let* ((timeout-spec it)
				     (is-default (equal timeout-spec ""))
				     (timeout-arg (unless is-default (concat "--timeout=" timeout-spec)))
				     (timeout-name (if is-default "no timeout" (builder--join-non-empty " " "a" timeout-spec "timeout"))))
				(make-builder-candidate
				 :name (builder--join-non-empty " " command-prefix timeout-spec (f-join proj-path-for-name "..."))
				 :command (builder--join-non-empty " " command-prefix timeout-arg operation-directory-tree)
				 :directory directory
				 :annotation (format "run go test in %s recursively with %s and %s" short-path annotation-prefix timeout-name))))
			    '("10s" "30s" "1m"))))
		       '(("go test -cover"  "the code coverage collector")
			 ("go test -race"   "the race detector")
			 ("go test"         "default options")))
		      (seq-map
		       (lambda (it)
			 (make-builder-candidate
			  :name (format "lint %s %s" it proj-path-for-name)
			  :command (format "golangci-lint run --enable-only=%s %s" it operation-directory)
			  :directory directory
			  :annotation (format "run (only) the %s linter in %s" it short-path)))
		       '("revive" "makezero" "exhaustruct")))))
		 (seq-uniq
		  (seq-filter #'identity
			      (append
			       (builder--directories-with-extension directories "go")
			       (builder--directories-with-file project-root-directory "go.mod"))))))
(builder-register-candidates
 :no-hook t
 :name "go-files"
 :pipeline (when-let* ((filename (if (and (buffer-file-name) (derived-mode-p '(go-mode go-ts-mode)))
				     (buffer-file-name)
				   (thing-at-point 'filename)))
		       (exists (file-exists-p filename))
		       (is-golang (string-equal (file-name-extension filename) "go"))
		       (short-filename (abbreviate-file-name filename))
		       (basename (file-name-nondirectory filename)))
	     (list (make-builder-candidate
		  :name (format "gofumpt +extra %s" basename)
		  :directory (f-dirname filename)
		  :command (format "gofumpt -extra -w %s" filename)
		  :annotation (format "run gofumpt with non-extra constraints on %s" short-filename)
		  :priority 0)
		 (make-builder-candidate
		  :name (format "gofumpt %s" basename)
		  :directory (f-dirname filename)
		  :command (format "gofumpt -w %s" filename)
		  :annotation (format "run gofumpt with standard gofmt constraints on %s" short-filename)
		  :priority 0)
		 (make-builder-candidate
		  :name (format "gci %s <import sort>" basename)
		  :directory (f-dirname filename)
		  :command (format "golangci-lint fmt --enable gci %s" filename)
		  :annotation (format "sort imports with gci for %s" short-filename)
		  :priority 0)
		 (make-builder-candidate
		  :name (format "meta fmt %s" basename)
		  :directory (f-dirname filename)
		  :command (format "golangci-lint fmt %s" filename)
		  :annotation (format "run meta formatter on %s" short-filename)
		  :priority 0))))

(builder-register-candidates
 :no-hook t
 :name "go-test-file"
 :pipeline
 (when-let* ((filename  (buffer-file-name))
             (_         (derived-mode-p '(go-mode go-ts-mode)))
             (_         (string-suffix-p "_test.go" filename))
             (directory (f-dirname filename))
             (basename  (file-name-nondirectory filename))
             (short-path (abbreviate-file-name directory))
             ((fboundp 'eglot-test-at-point--go-names-in-buffer))
             (test-names (eglot-test-at-point--go-names-in-buffer)))
   (seq-mapcat
    (lambda (it)
      (let* ((test-name (car it))
             (is-bench  (eq (cdr it) 'benchmark))
             (run-flags (if is-bench
                            (format "-bench=^%s$ -run=^$" test-name)
                          (format "-run=^%s$" test-name)))
             (type-name (if is-bench "benchmark" "test")))
        (seq-mapcat
         (lambda (it)
           (let ((race-flag  (car it))
                 (race-label (cadr it)))
             (seq-map
              (lambda (it)
                (let ((timeout-flag (format "-timeout=%s" it))
                      (timeout-label it))
                  (make-builder-candidate
                   :name       (builder--join-non-empty " " "go test -v" race-label timeout-label test-name basename)
                   :command    (builder--join-non-empty " " "go test -v" race-flag timeout-flag run-flags ".")
                   :directory  directory
                   :annotation (format "run %s %s in %s" type-name test-name short-path)
                   :priority   0)))
              '("10s" "30s" "1m"))))
         '(("" "")
           ("-race" "+race")))))
    test-names)))

(builder-register-candidates
 :no-hook t
 :name "go-modules"
 :pipeline (let ((go-mod-directories (builder--directories-with-file directories "go.mod")))
	     (seq-mapcat
	      (lambda (it)
		(let ((filename (file-name-nondirectory it))
		      (directory it))
		  (seq-filter
		   #'identity
		   (seq-map
		    (lambda (it)
		      (let ((name (if (car it) (car it) (cadr it)))
			    (command (cadr it))
			    (annotation (caddr it)))
			(make-builder-candidate
			 :name name
			 :command command
			 :directory directory
			 :annotation (builder--join-non-empty " " annotation filename))))
		    (append
		     '(("lint run"         "golangci-lint run"        "run `golangci-lint' in package")
		       ("lint fix"         "golangci-lint run --fix"  "run `golangci-lint' and fix trivial errors in package")
		       (nil                "go mod tidy"              "run `go mod tidy' in package")
		       (nil                "go doc -all"              "go doc for entire package")
		       ("go doc -outline"  "go doc --"                "go doc outline for package")
		       		       ("<pkgs> | go test +cov2lcov"
			    "go test -coverprofile=coverage/cover.out ./... && gcov2lcov -infile coverage/cover.out -outfile coverage/lcov.info"
			    "generate lcov coverage for all submodules of")
("<pkgs> | xargs go test +race +coverage"
			    "go list -f '{{ if (or .TestGoFiles .XTestGoFiles) }}{{ .ImportPath }}{{ end }}' ./... | xargs --verbose go test -race -cover"
			    "run all tests (with the race detector) for all submodules of")
		       ("<pkgs> | xargs go build +test ./..."
			    "go list -f '{{ if (or .TestGoFiles .XTestGoFiles) }}{{ .ImportPath }}{{ end }}' ./... | xargs --verbose go build"
			   "build all tests in all packages and sub-packages for"))
		     (unless (eql 1 (length go-mod-directories))
		       '(("<mod> | xargs go test -race"
			       "find . -name 'go.mod' | xargs --verbose -I{} bash -c 'pushd $(dirname {}); go test -race -cover ./...'"
			      "run tests for all modules and submodules in")
			 ("<mod> | xargs go build ./..."
			       "find . -name 'go.mod' | xargs --verbose -I{} bash -c 'pushd $(dirname {}); go build ./...'"
			      "run builds for all modules and submodules in"))))))))
	      go-mod-directories)))
(builder-register-candidates
 :no-hook t
 :name "py-projects"
 :pipeline (seq-mapcat
	     (lambda (it)
	       (list
		(make-builder-candidate
		 :command "ruff check"
		 :directory it
		 :annotation (format "run `ruff check' in package %s" it))
		(make-builder-candidate
		 :name "ruff check fix"
		 :command "ruff check --fix --show-fixes"
		 :directory it
		 :annotation (format "run `ruff check' and automatically fix lint violations in package %s" it))
		(make-builder-candidate
		 :name "ruff check fix +unsafe"
		 :command "ruff check --fix --unsafe-fixes --show-fixes"
		 :directory it
		 :annotation (format "render all unsafe fixes (which may modify the intent of the code) in package %s" it))
		(make-builder-candidate
		 :name "ruff format"
		 :command "ruff format --respect-gitignore"
		 :directory it
		 :annotation (format "run `ruff format' in package %s" it))
		(make-builder-candidate
		 :command "ruff analyze"
		 :directory it
		 :annotation (format "run `ruff analyze' in package %s" it))))
	     (builder--directories-with-file directories "pyproject.toml")))

(builder-register-candidates
 :no-hook t
 :name "python"
 :pipeline (seq-mapcat
	     (lambda (it)
	       (list
		(make-builder-candidate
		 :command (format "black %s" it)
		 :directory it
		 :annotation (format "run `black' in the directory %s" it))
		(make-builder-candidate
		 :command (format "isort %s" it)
		 :directory it
		 :annotation (format "run `isort' in the directory %s" it))
		(make-builder-candidate
		 :command (format "isort --force-single-line-imports %s" it)
		 :directory it
		 :annotation (format "run `isort' in the directory %s (single line imports)" it))))
	     (builder--directories-with-extension directories "py")))

(builder-register-candidates
 :no-hook t
 :name "rust-project"
 :pipeline (let* ((root project-root-directory)
		  (annotation-root (abbreviate-file-name root))
		  (is-workspace (builder-rust-workspace-p root))
		  (packages (builder-rust-packages root)))
	     (append
	      (if is-workspace
		  (list
		   (make-builder-candidate
		    :id 'rust-build-workspace
		    :action 'build
		    :directory root
		    :command "cargo build --workspace"
		    :annotation (format "build all workspace crates (%s)" annotation-root))
		   (make-builder-candidate
		    :id 'rust-test-workspace
		    :action 'test
		    :directory root
		    :command "cargo test --workspace"
		    :annotation (format "test all workspace crates (%s)" annotation-root))
		   (make-builder-candidate
		    :id 'rust-check-workspace
		    :action 'check
		    :directory root
		    :command "cargo check --workspace"
		    :annotation (format "check all workspace crates (%s)" annotation-root))
		   (make-builder-candidate
		    :id 'rust-clippy-workspace
		    :action 'clippy
		    :directory root
		    :command "cargo clippy --workspace"
		    :annotation (format "clippy lint all workspace crates (%s)" annotation-root))
		   (make-builder-candidate
		    :id 'rust-release-workspace
		    :action 'build
		    :directory root
		    :command "cargo build --workspace --release"
		    :annotation (format "release build workspace (%s)" annotation-root)))
		(when (and (f-exists-p (f-join root "Cargo.toml"))
			   (not (string-empty-p root)))
		  (list
		   (make-builder-candidate
		    :id 'rust-build
		    :action 'build
		    :directory root
		    :command "cargo build"
		    :annotation (format "build project in root (%s)" annotation-root))
		   (make-builder-candidate
		    :id 'rust-test
		    :action 'test
		    :directory root
		    :command "cargo test"
		    :annotation (format "test project in root (%s)" annotation-root))
		   (make-builder-candidate
		    :id 'rust-check
		    :action 'check
		    :directory root
		    :command "cargo check"
		    :annotation (format "check project in root (%s)" annotation-root))
		   (make-builder-candidate
		    :id 'rust-clippy
		    :action 'clippy
		    :directory root
		    :command "cargo clippy"
		    :annotation (format "clippy project in root (%s)" annotation-root)))))
	      (seq-mapcat
	       (lambda (pkg)
		 (seq-map
		  (lambda (target)
		    (make-builder-candidate
		     :id (intern (format "rust-%s-%s" target pkg))
		     :action (intern target)
		     :directory root
		     :name (format "cargo %s <%s>" target pkg)
		     :command (format "cargo %s -p %s" target pkg)
		     :annotation (format "run cargo %s in package %s" target pkg)))
		  '("build" "check" "test" "clippy" "fmt")))
	       packages)
	      (when (builder--directories-with-file root "Cargo.toml")
		(seq-mapcat
		 (lambda (target)
		   (list
		    (make-builder-candidate
		     :id (intern (format "rust-build-%s" target))
		     :action 'build
		     :directory root
		     :command (concat "cargo build --" target)
		     :annotation (format "build %s in project root (%s)" target annotation-root))
		    (make-builder-candidate
		     :id (intern (format "rust-check-%s" target))
		     :action 'check
		     :directory root
		     :command (concat "cargo check --" target)
		     :annotation (format "run static analysis %s in project root (%s)" target annotation-root))))
		 '("libs" "bins" "examples" "tests" "benches" "all-targets"))))))

(builder-register-candidates
 :no-hook t
 :name "justfile"
 :pipeline (seq-mapcat
	     (lambda (it)
	       (let ((directory it)
		     (annotation-directory (abbreviate-file-name it)))
		 (seq-map
		  (lambda (it)
		    (make-builder-candidate
		     :directory directory
		     :command (format "just %s" it)
		     :annotation (format "exec justfile target %s in %s" it annotation-directory)))
		  (when-let* ((default-directory directory)
			      (output (shell-command-to-string "just --summary"))
			      (candidates (split-string output)))
		    candidates))))
	     (builder--directories-with-file directories "justfile")))
(cl-defun builder--vale-insert-statistics (buffer _message &key filename)
  "Insert vale statistics for FILENAME into BUFFER."
  (interactive)
  (let* ((table (json-parse-string (shell-command-to-string (format "vale ls-metrics --output=line %s" filename)))))
    (with-current-buffer buffer
      (insert (format "\nstatistics for %s" (propertize (abbreviate-file-name filename) 'face 'italic)))
      (map-do (lambda (key value) (insert (format "\n%s:%s" (propertize key 'face 'bold) value)))
              table))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; emacs-lisp -- static analysis and linting targets

(defun builder--el-files-in-directory (directory)
  "Return a list of .el files in DIRECTORY, excluding byte-compiled .elc files."
  (seq-filter (lambda (it) (string-equal (file-name-extension it) "el")) (f-entries directory #'file-regular-p)))

(defun builder--elisp-batch-load-flags (project-root &optional include-builder-dir)
  "Return shell-quoted `-L' flags for batch Emacs Lisp commands in PROJECT-ROOT.
Includes `user-emacs-directory'/lisp, package directories under PROJECT-ROOT,
and when INCLUDE-BUILDER-DIR is non-nil, the builder library directory."
  (let* ((lisp-dir (expand-file-name "lisp" user-emacs-directory))
         (dirs (seq-uniq
                (seq-filter (lambda (dir) (and dir (file-directory-p dir)))
                            (append (list lisp-dir
                                          (when include-builder-dir
                                            (builder-emacs-conf--builder-library-dir)))
                                    (builder-elisp-package-directories project-root)))
                #'f-equal-p)))
    (mapconcat (lambda (dir) (format "-L %s" (shell-quote-argument dir)))
               dirs
               " ")))

(defun builder--elisp-batch-candidates (load-flags target-args directory specs)
  "Build `builder-candidate' structs for batch Emacs Lisp tools.
LOAD-FLAGS are `-L' CLI flags, TARGET-ARGS is the shell-quoted target
argument string, DIRECTORY is the working directory, and SPECS is a list
of (NAME REQUIRE-SYM FUNC ANNOTATION) tuples."
  (seq-map
   (lambda (spec)
     (pcase-let ((`(,name ,req ,fn ,anno) spec))
       (make-builder-candidate
        :name name
        :command (builder--join-non-empty
                  " "
                  "emacs --batch"
                  load-flags
                  "-f package-initialize"
                  (when req (format "--eval \"(require '%s)\"" req))
                  "-f" fn
                  target-args)
        :directory directory
        :annotation anno)))
   specs))

(builder-register-candidates
 :no-hook t
 :name "emacs-lisp-file"
 :pipeline
 (when-let* ((filename (buffer-file-name))
             (_ (derived-mode-p 'emacs-lisp-mode))
             (short-name (abbreviate-file-name filename))
             (basename (file-name-nondirectory filename))
             (directory (f-dirname filename))
             (load-flags (builder--elisp-batch-load-flags project-root-directory))
             (quoted-file (shell-quote-argument filename)))
   (builder--elisp-batch-candidates
    load-flags
    quoted-file
    directory
    `((,(format "byte-compile %s" basename) nil "batch-byte-compile"
       ,(format "byte-compile %s" short-name))
      (,(format "relint %s" basename) relint "relint-batch"
       ,(format "check regexps in %s" short-name))
      (,(format "package-lint %s" basename) package-lint "package-lint-batch-and-exit"
       ,(format "lint package metadata in %s" short-name))
      (,(format "elisp-lint %s" basename) elisp-lint "elisp-lint-files-batch"
       ,(format "run elisp-lint on %s" short-name))
      (,(format "elsa %s" basename) elsa "elsa-run"
       ,(format "run elsa type analysis on %s" short-name))))))

(builder-register-candidates
 :no-hook t
 :name "emacs-lisp-project"
 :pipeline
 (when-let* ((_ (derived-mode-p 'emacs-lisp-mode))
             (el-files (builder--el-files-in-directory project-root-directory))
             (_ el-files)
             (file-args (mapconcat #'shell-quote-argument el-files " "))
             (load-flags (builder--elisp-batch-load-flags project-root-directory)))
   (builder--elisp-batch-candidates
    load-flags
    file-args
    project-root-directory
    `((,(format "byte-compile <%s>" project-name) nil "batch-byte-compile"
       ,(format "byte-compile all .el files in %s" project-name))
      (,(format "relint <%s>" project-name) relint "relint-batch"
       ,(format "check regexps across all .el files in %s" project-name))
      (,(format "package-lint <%s>" project-name) package-lint "package-lint-batch-and-exit"
       ,(format "lint package metadata across all .el files in %s" project-name))
      (,(format "elisp-lint <%s>" project-name) elisp-lint "elisp-lint-files-batch"
       ,(format "run elisp-lint across all .el files in %s" project-name))
      (,(format "elsa <%s>" project-name) elsa "elsa-run"
       ,(format "run elsa type analysis across all .el files in %s" project-name))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; org-babel -- execute source blocks in org files

(defun builder--org-babel-select-file ()
  "Prompt for an org file to execute.
Candidates are open `org-mode' buffers first, then `org-agenda-files'.
Falls back to `read-file-name' when the candidate list is empty."
  (let* ((open-org (thread-last (buffer-list)
                     (seq-filter (lambda (b)
                                   (with-current-buffer b
                                     (and (derived-mode-p 'org-mode)
                                          (buffer-file-name)))))
                     (seq-map #'buffer-file-name)))
         (agenda (ignore-errors
                   (seq-filter #'file-exists-p (org-agenda-files))))
         (candidates (seq-uniq (append open-org agenda)))
         (choice (if candidates
                     (completing-read "Execute org file: " candidates)
                   (read-file-name "Execute org file: " default-directory
                                   nil t nil
                                   (lambda (f)
                                     (or (file-directory-p f)
                                         (string-suffix-p ".org" f)))))))
    (if (file-name-absolute-p choice)
        choice
      (expand-file-name choice default-directory))))

;;;###autoload
(defun builder-org-babel-execute-file (&optional file)
  "Execute all Babel source blocks in FILE without confirmation prompts.
When FILE is nil and the current buffer is `org-mode', execute it directly.
Otherwise prompt via `builder--org-babel-select-file' over open org buffers
and `org-agenda-files', falling back to `read-file-name'.
Buffers already visiting the file before this call are left open afterwards."
  (interactive)
  (let* ((target (or file
                     (if (derived-mode-p 'org-mode)
                         (buffer-file-name)
                       (builder--org-babel-select-file))))
         (already-open (find-buffer-visiting target))
         (buf (or already-open (find-file-noselect target))))
    (with-current-buffer buf
      (let ((org-confirm-babel-evaluate nil))
        (org-babel-execute-buffer)))
    (unless already-open
      (kill-buffer buf))))

;;;###autoload
(defun builder-org-babel-execute-directory (directory)
  "Execute all Babel source blocks in every .org file under DIRECTORY.
Calls `builder-org-babel-execute-file' on each file found by
`directory-files-recursively'."
  (interactive (list (read-directory-name "Execute org files in: ")))
  (seq-do #'builder-org-babel-execute-file
          (directory-files-recursively directory "\\.org\\'")))

;;;###autoload
(register-clix-flag org-exec
  :flag "--org-exec"
  :doc "Execute an Org file's Babel blocks."
  :action (progn
            (require 'org)
            (require 'ob)
            (builder-org-babel-execute-file clix-arg-org-exec))
  :final t)

;;;###autoload
(register-clix-flag org-exec-dir
  :flag "--org-exec-dir"
  :doc "Execute Org Babel blocks in a directory."
  :action (progn
            (require 'org)
            (require 'ob)
            (builder-org-babel-execute-directory clix-arg-org-exec-dir))
  :final t)

(builder-register-candidates
 :no-hook t
 :name "org-babel-file"
 :pipeline
 (when-let* ((filename (buffer-file-name))
             (_ (derived-mode-p 'org-mode))
             (short-name (abbreviate-file-name filename))
             (basename (file-name-nondirectory filename))
             (directory (f-dirname filename)))
   (list (make-builder-candidate
        :name (format "org-babel-execute %s (emacsclient)" basename)
        :command (format "emacsclient --eval '(builder-org-babel-execute-file \"%s\")'" filename)
        :directory directory
        :annotation (format "execute all babel blocks in %s via emacsclient" short-name)
        :priority 0)
       (make-builder-candidate
        :name (format "org-babel-execute %s (fresh emacs)" basename)
        :command (format "emacs --org-exec %s" (shell-quote-argument filename))
        :directory directory
        :annotation (format "execute all babel blocks in %s in a fresh Emacs" short-name)
        :priority 0))))

(builder-register-candidates
 :no-hook t
 :name "org-babel-directory"
 :pipeline
 (when-let* ((_ (derived-mode-p 'org-mode))
             (org-files (seq-filter (lambda (f) (string-suffix-p ".org" f))
                                    (f-files project-root-directory nil t)))
             (_ org-files))
   (list (make-builder-candidate
        :name (format "org-babel-execute <%s> (emacsclient)" project-name)
        :command (format "emacsclient --eval '(builder-org-babel-execute-directory \"%s\")'"
                         project-root-directory)
        :directory project-root-directory
        :annotation (format "execute all org babel blocks in %s via emacsclient" project-name))
       (make-builder-candidate
        :name (format "org-babel-execute <%s> (fresh emacs)" project-name)
        :command (format "emacs --org-exec-dir %s"
                         (shell-quote-argument project-root-directory))
        :directory project-root-directory
        :annotation (format "execute all org files in %s in a fresh Emacs" project-name)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(builder-register-candidates
 :no-hook t
 :name "emacs-lisp-package"
 :pipeline
 (when-let* ((_ (derived-mode-p 'emacs-lisp-mode))
             (_ (builder-elisp-package-p project-root-directory))
             (display-name (builder-elisp-package--name project-root-directory))
             (load-flags (builder--elisp-batch-load-flags project-root-directory t)))
   (seq-map
    (lambda (it)
      (let ((op (car it))
	    (fn (cadr it))
	    (desc (caddr it)))
	(make-builder-candidate
	 :name (format "%s-<%s>" op display-name)
	 :command (builder--join-non-empty
		   " "
		   "emacs --batch"
		   load-flags
		   "-f package-initialize"
		   "--eval \"(require 'builder)\""
		   "-f" fn)
	 :directory project-root-directory
	 :annotation (format "%s elisp package <%s>" desc display-name))))
    '(("check-package"     "elpaish-run-checks" "run all checks (lint/test/compile) for")
      ("preflight-package" "builder-elisp-package-preflight" "run preflight static analysis & byte-compile for")
      ("test-package"      "builder-elisp-package-test"    "run ert tests for")
      ("compile-package"   "builder-elisp-package-compile" "byte-compile sources of")
      ("lint-package"      "builder-elisp-package-lint"    "run linters (byte-compile/checkdoc/package-lint) for")
      ("build-package"     "builder-elisp-package-build"   "build installable .tar via package-build for")
      ("clean-package"     "builder-elisp-package-clean"   "remove build artifacts of")))))

(builder-register-candidates
 :no-hook t
 :name "emacs-lisp-test-files"
 :pipeline
 (when-let* ((_ (derived-mode-p 'emacs-lisp-mode))
             (test-files (builder-elisp-package--test-files project-root-directory))
             (load-flags (builder--elisp-batch-load-flags project-root-directory t))
             (test-dir (expand-file-name "test" project-root-directory)))
   (seq-map
    (lambda (file)
      (let* ((rel-file (f-relative file project-root-directory))
             (eval-form (format "(progn (add-to-list 'load-path %S) (when (file-directory-p %S) (add-to-list 'load-path %S)) (load %S) (ert-run-tests-batch-and-exit))"
                                project-root-directory
                                test-dir
                                test-dir
                                file)))
        (make-builder-candidate
         :name (format "ert-test-file <%s>" rel-file)
         :command (builder--join-non-empty
                   " "
                   "emacs --batch"
                   load-flags
                   "-f package-initialize"
                   "--eval \"(require 'builder)\""
                   "--eval"
                   (shell-quote-argument eval-form))
         :directory project-root-directory
         :annotation (format "run ERT tests in %s" rel-file))))
    test-files)))

(builder-register-candidates
 :no-hook t
 :name "emacs-lisp-project-test"
 :pipeline
 (when-let* ((_ (derived-mode-p 'emacs-lisp-mode))
             (_ (not (builder-elisp-package-p project-root-directory)))
             (test-files (builder-elisp-package--test-files project-root-directory))
             (load-flags (builder--elisp-batch-load-flags project-root-directory t)))
   (list (make-builder-candidate
          :name (format "test-project-ert-all-<%s>" project-name)
          :command (builder--join-non-empty
                    " "
                    "emacs --batch"
                    load-flags
                    "-f package-initialize"
                    "--eval \"(require 'builder)\""
                    "-f builder-elisp-package-test")
          :directory project-root-directory
          :annotation (format "run all ERT tests for project <%s>" project-name)))))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; emacs-lisp -- Cask project operations

(builder-register-candidates
 :no-hook t
 :name "emacs-lisp-cask"
 :pipeline
 (when (file-regular-p (f-join project-root-directory "Cask"))
   (list (make-builder-candidate
        :name (format "cask-install <%s>" project-name)
        :command "cask install"
        :directory project-root-directory
        :annotation (format "install Cask dependencies for %s" project-name))
       (make-builder-candidate
        :name (format "cask-test <%s>" project-name)
        :command "cask exec ert-runner"
        :directory project-root-directory
        :annotation (format "run ert tests via ert-runner for %s" project-name))
       (make-builder-candidate
        :name (format "cask-build <%s>" project-name)
        :command "cask build"
        :directory project-root-directory
        :annotation (format "byte-compile sources via Cask for %s" project-name))
       (make-builder-candidate
        :name (format "cask-clean <%s>" project-name)
        :command "cask clean-elc"
        :directory project-root-directory
        :annotation (format "remove compiled .elc files via Cask for %s" project-name)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(builder-register-candidates
 :no-hook t
 :name "emacs-lisp-file-isolated-check"
 :pipeline
 (when-let* ((filename (buffer-file-name))
             (_ (derived-mode-p 'emacs-lisp-mode))
             (short-name (abbreviate-file-name filename))
             (basename (file-name-nondirectory filename))
             (directory (f-dirname filename)))
   (list (make-builder-candidate
        :name (format "isolated-byte-compile %s" basename)
        :command (format "emacsclient --eval '(builder-emacs-conf-byte-compile-and-delete-artifact \"%s\")'" filename)
        :directory directory
        :annotation (format "byte-compile %s in a clean subprocess" short-name))
       (make-builder-candidate
        :name (format "isolated-load-check %s" basename)
        :command (format "emacsclient --eval '(builder-emacs-conf-load-check \"%s\")'" filename)
        :directory directory
        :annotation (format "load %s in a clean subprocess" short-name)))))

(builder-register-candidates
 :no-hook t
 :name "emacs-lisp-package-isolated-test"
 :pipeline
 (when-let* ((_ (derived-mode-p 'emacs-lisp-mode))
             (_ (builder-elisp-package-p project-root-directory))
             (display-name (builder-elisp-package--name project-root-directory)))
   (list (make-builder-candidate
        :name (format "test-package-isolated-<%s>" display-name)
        :command (format "emacsclient --eval '(builder-emacs-conf-elisp-package-test-isolated \"%s\")'" project-root-directory)
        :directory project-root-directory
        :annotation (format "run ert tests for elisp package <%s> in an isolated subprocess" display-name)))))
(builder-register-candidates
 :no-hook t
 :name "emacs-conf-ci-tasks"
 :pipeline
 (when-let* ((root project-root-directory)
             (name project-name)
             (_ (or (string-equal name "dot-emacs")
                    (string-equal root (expand-file-name user-emacs-directory)))))
   (list (make-builder-candidate
        :name "ci-run-tests"
        :command "emacsclient --eval '(builder-emacs-conf-run-ci-tests-isolated)'"
        :directory root
        :priority 0
        :annotation "run full CI ERT test suite in an isolated subprocess (never the live daemon)")
       (make-builder-candidate
        :name "ci-clean-elc"
        :command (format "emacsclient --eval '(builder-emacs-conf-clean-elc %S)'" root)
        :directory root
        :priority 0
        :annotation "delete all .elc files matching CI cleanup step")
       (make-builder-candidate
        :name "startup-profile"
        :command "emacsclient --timeout 10 --eval '(builder-emacs-conf-startup-profile)'"
        :directory root
        :priority 0
        :annotation "profile init in a throwaway daemon (async; report in *builder-startup-profile*)")
       (make-builder-candidate
        :name "ci-docker-tests"
        :command "emacsclient --eval '(builder-run-ci-tests-docker)'"
        :directory root
        :priority 0
        :annotation "run CI test suite in silex/emacs:30.2-ci docker container"))))

(builder-register-candidates
 :no-hook t
 :name "elpaish-build-tasks"
 :pipeline
 (when-let* ((root project-root-directory)
	     (_ (string-equal "elpaish" (file-name-nondirectory root))))
   (list (make-builder-candidate
        :name "build-elpa-all"
        :command "emacsclient --eval '(progn (require (quote elpaish)) (elpaish-build-all))'"
        :directory root
        :annotation "build all ELPAish package release streams (snapshot, stable, staging)")
       (make-builder-candidate
        :name "build-elpa-website"
        :command "emacsclient --eval '(progn (require (quote elpaish-website)) (elpaish-build-website))'"
        :directory root
        :annotation "rebuild ELPAish static website only (catalogs and landing page)")
       (make-builder-candidate
        :name "build-elpa-single"
        :command "emacsclient --eval '(progn (require (quote elpaish)) (call-interactively (function elpaish-build-single)))'"
        :directory root
        :annotation "interactively build a single ELPAish package")
       (make-builder-candidate
        :name "build-elpa-snapshot"
        :command "emacsclient --eval '(progn (require (quote elpaish)) (elpaish-build-all (quote snapshot)))'"
        :directory root
        :annotation "build elpaish development snapshot track (date versions)")
       (make-builder-candidate
        :name "build-elpa-stable"
        :command "emacsclient --eval '(progn (require (quote elpaish)) (elpaish-build-all (quote stable)))'"
        :directory root
        :annotation "build elpaish stable release track (clean semver tags only)")
       (make-builder-candidate
        :name "build-elpa-staging"
        :command "emacsclient --eval '(progn (require (quote elpaish)) (elpaish-build-all (quote staging)))'"
        :directory root
        :annotation "build elpaish staging pre-release & git describe track")
       (make-builder-candidate
        :name "elpa-preflight"
        :command "emacsclient --eval '(progn (require (quote elpaish)) (elpaish-status-preflight-all))'"
        :directory root
        :annotation "run preflight quality validation across all registered recipes")
       (make-builder-candidate
        :name "elpa-rotate-keys"
        :command "emacsclient --eval '(progn (require (quote elpaish)) (call-interactively (function elpaish-rotate-keys)))'"
        :directory root
        :annotation "rotate GPG signing subkey and sync with GitHub secrets")
       (make-builder-candidate
        :name "elpa-serve-local"
        :command "emacsclient --eval '(progn (require (quote elpaish)) (elpaish-serve-local))'"
        :directory root
        :annotation "start local preview HTTP server for public/ repository")
       (make-builder-candidate
        :name "elpaish-menu"
        :command "emacsclient --eval '(progn (require (quote elpaish)) (elpaish-menu))'"
        :directory root
        :annotation "open ELPAish transient dispatch menu")
       (make-builder-candidate
        :name "elpaish-status"
        :command "emacsclient --eval '(progn (require (quote elpaish)) (elpaish-status))'"
        :directory root
        :annotation "open ELPAish status and package track management buffer"))))



(provide 'builder-tasks)
;;; builder-tasks.el ends here
