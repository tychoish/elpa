;;; builder-core.el --- Core candidate registry and compilation driver -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, compilation

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Core candidate registry data structures, caching, minibuffer selection,
;; and compilation driver for builder.

;;; Code:

(require 'compile)
(require 'seq)
(require 'subr-x)
(require 'map)
(require 'cl-lib)
(require 'f)
(require 'project)
(require 'annotated-completing-read)

(declare-function alert "alert" (message &rest args))
(declare-function async-start-process "async" (name program finish-func &rest program-args))
(declare-function projectile-project-root "projectile")
(declare-function projectile-project-name "projectile")
(declare-function projectile-project-buffers "projectile")
(defvar sprite-instance-id)

(defun builder--instance-id ()
  "Return `sprite-instance-id' when bound and non-nil, else function `system-name'."
  (or (bound-and-true-p sprite-instance-id) (system-name)))

(defgroup builder nil
  "Compilation buffer and command runner."
  :group 'tools
  :prefix "builder-")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; internal buffer helpers (self-contained, no external config coupling)

(defun builder--buffer-line-count (&optional buf)
  "Return number of lines in BUF (defaults to current buffer)."
  (with-current-buffer (or buf (current-buffer))
    (count-lines (point-min) (point-max))))

(defun builder--buffer-directory (&optional buf)
  "Return default directory or buffer file directory of BUF."
  (when-let* ((b (or buf (current-buffer))))
    (with-current-buffer b
      (if-let* ((file (buffer-file-name b)))
          (if (file-directory-p file) file (file-name-directory file))
        default-directory))))

(defun builder--trimmed-or-nil (value)
  "Return VALUE trimmed of whitespace if non-empty string, else nil."
  (when (stringp value)
    (let ((trimmed (string-trim value)))
      (unless (string-empty-p trimmed)
        trimmed))))

(defun builder--project-root ()
  "Return current project root, falling back to `default-directory'."
  (or (when (featurep 'projectile)
        (builder--trimmed-or-nil (projectile-project-root)))
      (when-let* ((proj (project-current nil)))
        (project-root proj))
      (expand-file-name default-directory)))

(defun builder--project-name ()
  "Return current project name, falling back to directory basename."
  (let ((raw (or (when (featurep 'projectile)
                   (projectile-project-name))
                 (when-let* ((proj (project-current nil)))
                   (file-name-nondirectory
                    (directory-file-name (project-root proj))))
                 (file-name-nondirectory
                  (directory-file-name
                   (expand-file-name default-directory))))))
    (when (stringp raw)
      (let ((trimmed (string-trim raw "\\W+" "\\W+")))
        (unless (string-empty-p trimmed)
          trimmed)))))

(defun builder--project-buffers ()
  "Return buffers belonging to the current project."
  (or (when (featurep 'projectile)
        (projectile-project-buffers))
      (when-let* ((proj (project-current nil)))
        (project-buffers proj))
      (let ((dir (expand-file-name default-directory)))
        (seq-filter
         (lambda (b)
           (with-current-buffer b
             (file-in-directory-p default-directory dir)))
         (buffer-list)))))

(defun builder--mode-buffers (&optional mode)
  "Return live buffers whose major mode derives from MODE.
MODE defaults to `major-mode' of the calling buffer."
  (let ((target-mode (or mode major-mode)))
    (seq-filter (lambda (b)
                  (provided-mode-derived-p
                   (buffer-local-value 'major-mode b)
                   target-mode))
                (buffer-list))))

(defun builder--mode-buffers-for-project (&optional mode)
  "Return project buffers whose major mode derives from MODE.
MODE defaults to `major-mode' of the calling buffer."
  (let ((target-mode (or mode major-mode)))
    (seq-filter (lambda (b)
                  (provided-mode-derived-p
                   (buffer-local-value 'major-mode b)
                   target-mode))
                (builder--project-buffers))))

(defun builder--buffer-name-function (name)
  "Return a `compilation-buffer-name-function' returning NAME."
  (lambda (&optional _) name))

(defvar-local builder--finish-hook-callbacks nil
  "One-shot callbacks run when compilation finishes in this buffer.")

(defun builder--run-finish-hook-callbacks (buffer msg)
  "Run and clear one-shot finish callbacks in BUFFER with MSG."
  (let ((callbacks (with-current-buffer buffer
                     (prog1 (nreverse builder--finish-hook-callbacks)
                       (setq-local builder--finish-hook-callbacks nil)
                       (remove-hook 'compilation-finish-functions
                                    #'builder--run-finish-hook-callbacks
                                    t)))))
    (dolist (fn callbacks)
      (funcall fn buffer msg))))

(defun builder--add-finish-hook (buffer fn)
  "Register one-shot finish callback FN on compilation BUFFER."
  (with-current-buffer buffer
    (push fn builder--finish-hook-callbacks)
    (add-hook 'compilation-finish-functions
              #'builder--run-finish-hook-callbacks nil t)))


(defun builder--find-candidate (target table)
  "Find candidate matching TARGET in candidate TABLE.
TARGET can be:
- a symbol matching `builder-candidate-id' or `builder-candidate-action'
- a string matching `builder-candidate-name' or `builder-candidate-command'
- a `builder-candidate' struct directly."
  (cond
   ((builder-candidate-p target) target)
   ((null target) nil)
   ((symbolp target)
    (or (seq-find (lambda (c) (eq (builder-candidate-id c) target))
                  (map-values table))
        (let ((action-matches
               (seq-filter (lambda (c) (eq (builder-candidate-action c) target))
                           (map-values table))))
          (car (seq-sort-by #'builder-candidate-priority #'< action-matches)))
        (map-elt table (symbol-name target))
        (seq-find (lambda (c) (string-equal (builder-candidate-command c) (symbol-name target)))
                  (map-values table))))
   ((stringp target)
    (or (map-elt table target)
        (seq-find (lambda (c) (string-equal (builder-candidate-command c) target))
                  (map-values table))
        (let ((sym (intern-soft target)))
          (when sym
            (or (seq-find (lambda (c) (eq (builder-candidate-id c) sym))
                          (map-values table))
                (let ((action-matches
                       (seq-filter (lambda (c) (eq (builder-candidate-action c) sym))
                                   (map-values table))))
                  (car (seq-sort-by #'builder-candidate-priority #'< action-matches))))))))))

;;;###autoload
(cl-defun builder-select (&optional target &key force edit (buffer-name nil) (directory nil))
  "Select and execute a builder compilation candidate.

TARGET can be:
- A candidate symbol ID (e.g. \='rust-test-workspace)
- A semantic action symbol (e.g. \='test, \='build, \='check)
- A string matching command name or text
- Nil, which triggers interactive completion via `annotated-completing-read'.

When FORCE is non-nil, bypass minibuffer editing (`edit command =>`) and compile
immediately.

When EDIT is non-nil, force opening the minibuffer prompt even if TARGET
was given.

DIRECTORY specifies the working directory (defaults to `default-directory').
BUFFER-NAME specifies an optional custom compilation buffer name."
  (interactive)
  (let* ((dir (or directory default-directory))
         (default-directory dir)
         (project-root-directory (builder--project-root))
         (candidates (builder--get-candidates
                      dir (when (stringp target) target)))
         (candidate (when target (builder--find-candidate target candidates))))

    (unless candidate
      (let ((cc-result (builder--read-command (when (stringp target) target) candidates)))
        (setq candidate (car cc-result))))

    (let* ((start-at (current-time))
           (raw-command (builder-candidate-command candidate))
           (compile-command
            (if (or (and force (not edit))
                    (and target (not edit)))
                raw-command
              (read-from-minibuffer "edit command => " raw-command)))
           (op-default-directory (or (builder-candidate-directory candidate) default-directory))
           (prior-buf-name (builder--buffer-for-command compile-command))
           (compilation-buffer-candidates (builder--project-compilation-buffers :name buffer-name))
           (op-name (or buffer-name
                        (if force
                            (or prior-buf-name
                                (format "*compilation*<%s>" (builder--project-name)))
                          (annotated-completing-read
                           compilation-buffer-candidates
                           :prompt "compilation buffer => "
                           :require-match nil
                           :initial-input prior-buf-name))))
           (compile-buf (get-buffer op-name)))

      (save-some-buffers
       t
       (lambda () (let ((filename (buffer-file-name)))
                    (and filename (file-in-directory-p filename project-root-directory)))))

      (let ((active-buf
             (if (and compile-buf
                      (not current-prefix-arg)
                      (builder--buffer-ran-command-p compile-buf compile-command))
                 (progn (with-current-buffer compile-buf (recompile)) compile-buf)
               (let ((default-directory op-default-directory))
                 (compilation-start
                  compile-command
                  'compilation-mode
                  (builder--buffer-name-function op-name)))))
            (force-notify current-prefix-arg)
            (notify-threshold
             (or (builder-candidate-notification-threshold candidate) 120)))

        (builder--add-finish-hook
         active-buf
         (lambda (compilation-buffer msg)
           (builder--compile-post-hook
            compilation-buffer
            msg
            start-at
            :process-name "sardis-notify"
            :program "sardis"
            :args '("notify" "send")
            :notification-threshold notify-threshold
            :send-when (or force-notify
                           (not (get-buffer-window active-buf t))
                           (when-let* ((idle (current-idle-time)))
                             (< 10 (float-time idle)))))))

        (when-let* ((hook (builder-candidate-hook candidate)))
          (builder--add-finish-hook active-buf hook))

        active-buf))))

;;;###autoload
(defun builder ()
  "Run compile operation selecting compile buffer and commands."
  (interactive)
  (builder-select))

(cl-defun builder--compile-post-hook
    (buffer compile-result-message started-at &optional &key process-name program args send-when
     (alert-threshold 60)
     (notification-threshold 120))
  "Report the result of a finished compilation in BUFFER.
COMPILE-RESULT-MESSAGE is the termination string and STARTED-AT is when
the compilation began.  PROCESS-NAME, PROGRAM and ARGS describe the run.
ALERT-THRESHOLD and NOTIFICATION-THRESHOLD are durations in seconds;
SEND-WHEN controls when a notification is sent."
  (let* ((end-at (current-time))
         (duration (time-subtract end-at started-at))
         (elapsed (float-time duration))
         (idle-seconds (if-let* ((idle (current-idle-time)))
                           (float-time idle)
                         0.0))
         (compile-result-message (string-trim compile-result-message))
         (msg (format "build %s in %.06fs -- %s"
                      compile-result-message
                      elapsed
                      (with-current-buffer buffer
                        (string-trim (or (car compilation-arguments) ""))))))

    (when (or send-when
              (> idle-seconds alert-threshold)
              (and (> elapsed notification-threshold) process-name program args))

      (apply #'async-start-process
             process-name
             program
             (lambda (out)
               (message "INFO: notify process for %s completed [%s] with %s"
                        (buffer-name buffer) out compile-result-message))
             (append args (list (format "<%s> %s -- %s"
                                        (builder--instance-id)
                                        (buffer-name buffer)
                                        msg)))))

    (when (or send-when
              (> idle-seconds (/ alert-threshold 2))
              (> elapsed alert-threshold))
      (alert
       msg
       :title (format "%s:%s:%s" (builder--instance-id) (buffer-name buffer) compile-result-message)
       :buffer buffer))

    (with-current-buffer buffer
      (save-excursion
        (setq buffer-read-only nil)
        (goto-char (point-min))
        (when (re-search-forward "\\(^Compilation.*\n$\\|\n\\{2,\\}\\)" nil t)
          (replace-match ""))
        (goto-char (point-max))
        (compilation-insert-annotation
         (format "\n--- %s completed in %.06fs at %s\n\n"
                 compile-result-message elapsed
                 (format-time-string "%Y-%m-%d %H:%M:%S" end-at)))
        (setq buffer-read-only t)))))

(defun builder-reset-finish-hooks ()
  "Clear `compilation-finish-functions' in all compilation buffers."
  (interactive)
  (seq-do (lambda (it) (with-current-buffer it
                 (setq-local compilation-finish-functions nil
                             builder--finish-hook-callbacks nil)))
          (builder--mode-buffers 'compilation-mode)))

(defun builder--buffer-for-command (command)
  "Return the name of a project compilation buffer that last ran COMMAND, or nil."
  (when-let* ((buf (seq-find (lambda (it) (with-current-buffer it
                                     (string-equal (string-trim (or (car compilation-arguments) ""))
                                                   (string-trim command))))
                             (builder--mode-buffers-for-project 'compilation-mode))))
    (buffer-name buf)))

(defun builder--buffer-ran-command-p (buffer command)
  "Return non-nil if BUFFER last ran COMMAND."
  (with-current-buffer buffer
    (string-equal (string-trim (or (car compilation-arguments) ""))
                  (string-trim command))))

;;;###autoload
(defun builder-compile-project (&optional name command)
  "Compile the current project, optionally with a given NAME and COMMAND."
  (interactive)
  (let ((active-buf (builder-select command :edit t :buffer-name name)))
    (if-let* ((op-window (get-buffer-window active-buf (selected-frame))))
        (select-window op-window)
      (switch-to-buffer-other-window active-buf))
    active-buf))

;;;###autoload
(defun builder-change-directory ()
  "Change the directory for the current compilation buffer."
  (interactive)
  (unless (derived-mode-p 'compilation-mode)
    (user-error "Operation is only applicable for COMPILATION-MODE buffers"))
  (let ((directory (or (annotated-completing-read-directory
                        :candidates (seq-uniq
                                     (append (list compilation-directory default-directory)
                                             (annotated-completing-read--directory-default-candidates)
                                             (f-directories (builder--project-root))))
                        :prompt "in directory =>> ")
                       compilation-directory
                       default-directory)))
    (setq-local default-directory directory
                compilation-directory directory)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; builder-compile-project implementation

(defun builder--candidate-priority (candidates name)
  "Return the priority of candidate NAME in CANDIDATES, defaulting to 2."
  (or (when-let* ((c (map-elt candidates name)))
	(builder-candidate-priority c))
      2))

(defun builder--make-sort-fn (candidates history-key)
  "Return a display-sort-function for `annotated-completing-read'.
Candidates that appear in HISTORY-KEY's history list (stored in
`annotated-completing-read-history') sort first by recency (lowest index =
most recent).  Candidates not in history are then ordered by structural
priority from CANDIDATES, with key length as a final tiebreaker."
  (lambda (items)
    (let* ((hist (map-elt annotated-completing-read-history history-key))
           (hist-rank (lambda (name)
                        (or (cl-position name hist :test #'equal)
                            most-positive-fixnum))))
      (sort (copy-sequence items)
        (lambda (a b)
          (let ((ha (funcall hist-rank a))
                (hb (funcall hist-rank b)))
            (cond
             ((< ha hb) t)
             ((> ha hb) nil)
             (t (let ((pa (builder--candidate-priority candidates a))
                      (pb (builder--candidate-priority candidates b)))
                  (or (< pa pb)
                      (and (= pa pb) (< (length a) (length b)))))))))))))

(defun builder--read-command (&optional command table)
  "Read a compilation command, preferring COMMAND, from candidates.
TABLE supplies the candidates; otherwise they are generated."
  (let* ((candidates (or table
			 (builder--get-candidates default-directory command)))
         (selection
          (annotated-completing-read
           (map-into
            (seq-map (lambda (name)
                       (let ((cand (map-elt candidates name)))
                         (cons name (cons (builder-candidate-annotation cand) cand))))
                     (map-keys candidates))
            'hash-table)
           :prompt "compile command => "
           :require-match nil
           :history 'compile-history
           :sort-fn (builder--make-sort-fn candidates 'compile-history)))
	 (candidate (if (builder-candidate-p selection)
			selection
		      (let ((new-candidate (make-builder-candidate
					     :command selection
					     :directory default-directory
					     :annotation "user input")))
			(builder--add-candidate candidates new-candidate)
			new-candidate))))
    (cons candidate candidates)))

(cl-defun builder--project-compilation-buffers (&optional &key name (project (builder--project-name)))
  "Return a hash table of candidate compilation buffer names for PROJECT.
NAME optionally restricts the buffers considered."
  (let ((buffer-table (map-into
                       (seq-map (lambda (it)
                                  (with-current-buffer it
                                    (cons (buffer-name it)
                                          (format "reuse buffer: project=%s errors=%s lines=%s command='%s'"
                                                  project
                                                  compilation-num-errors-found
                                                  (builder--buffer-line-count it)
                                                  (string-trim (or (car compilation-arguments) ""))))))
                                (builder--mode-buffers-for-project 'compilation-mode))
                       '(hash-table :test equal)))
        (default-names (list "push" "gen" "buf" "benchmark" "check" "compile" "run" "lint" "test" "build")))
    (when name
      (cl-pushnew name default-names :test #'equal))

    (seq-do (lambda (it)
              (let ((name (format "*%s-%s*" project it)))
                (if (map-contains-key buffer-table name)
                    (setf (map-elt buffer-table (generate-new-buffer-name name))
                          (format "new %s buffer for project %s" name project))
                  (setf (map-elt buffer-table name)
                        (format "create default compilation buffer for %s" project)))))
            default-names)

    buffer-table))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; compilation candidate struct and table operations

(defun builder--truncate-command (command)
  "Truncate COMMAND to at most 32 characters with a trailing ellipsis."
  (if (> (length command) 32)
      (concat (substring command 0 29) "...")
    command))

(cl-defstruct (builder-candidate
               (:constructor nil)
               (:constructor make-builder-candidate
			     (&key id
				   action
				   command
				   (name (builder--truncate-command command))
				   (directory default-directory)
				   (annotation (if (not (string-equal command name))
						   (format "'%s' in %s" command (f-abbrev directory))
						 command))
				   hook
				   notification-threshold
				   (priority 2))))
  "Structure for compilation candidates."
  (id
   nil
   :documentation "symbol identifying candidate, e.g. \='rust-test, \='elisp-compile"
   :type symbol)
  (action
   nil
   :documentation "semantic action category, e.g. \='test, \='build, \='check, \='clippy, \='clean"
   :type symbol)
  (name
   "build"
   :documentation "name of command, default to using the command"
   :type string)
  (command
   "test"
   :documentation "shell command to run in a compile buffer."
   :type string)
  (directory
   default-directory
   :documentation "directory in which to run the command."
   :type string)
  (annotation
   "compilation command"
   :documentation "description of command, used for annotations."
   :type string)
  (hook
   nil
   :documentation "a function to run when the compilation completes"
   :type function)
  (notification-threshold
   30
   :documentation "if a command runs longer than this number of seconds,
send a notification when the compile completes."
   :type integer)
  (priority
   2
   :documentation "display sort priority: 0=current-file, 1=rerun, 2=project,
3=history (lower = higher priority)"
   :type integer))

(defun builder--add-candidate (table candidate)
  "Add CANDIDATE to TABLE, keyed by its name."
  (setf (map-elt table (builder-candidate-name candidate)) candidate))

(defun builder--add-candidates (table candidates)
  "Add each `builder-candidate' in CANDIDATES to TABLE."
  (seq-do (lambda (it) (builder--add-candidate table it))
	   (seq-filter #'builder-candidate-p candidates)))

(defvar builder-candidate-functions)

(defun builder-add-candidates (fn)
  "Register FN as a candidate generator on `builder-candidate-functions'.
FN is called with (ROOT NAME DIRS TABLE): ROOT is the project root path, NAME
is the project name, DIRS is the set of open-buffer directories that drives
language-specific discovery, and TABLE is a hash table of `builder-candidate'
objects.  FN should call `builder--add-candidates' to populate TABLE and
return t.

This is the plain-function alternative to `builder-register-candidates'.
Use it when you have a plain `defun' and do not need predicate filtering,
named-symbol generation, or mode-hook scoping."
  (add-hook 'builder-candidate-functions fn))

(cl-defmacro builder-register-candidates (&key name (predicate t) (hooks nil) (no-hook nil) pipeline)
  "Define a named candidate generator and register it.
The generator is added to `builder-candidate-functions'.
NAME is used to derive the generated function symbol
`builder-candidates-for-NAME'.  PREDICATE gates execution (default t).
PIPELINE is an expression that evaluates to a list of `builder-candidate'
objects; it runs inside the generated function with PROJECT-ROOT-DIRECTORY,
PROJECT-NAME, DIRECTORIES, and OPERATION-TABLE bound.

When NO-HOOK is non-nil, the candidate function is defined but not registered on
`builder-candidate-functions' (e.g. when pre-populated via `defcustom').
When HOOKS is nil and NO-HOOK is nil, the generator is registered globally via
`builder-add-candidates'.  When HOOKS is a list of hook symbols the generator
is registered buffer-locally when any of those hooks fires, so candidates only
appear for buffers of the relevant major mode.

For simple cases that do not need predicate filtering or mode scoping, prefer
the plain-function API: write a `defun' with the four-argument protocol and
call `builder-add-candidates'."
  (let ((symbol-name (intern (format "builder-candidates-for-%s" name)))
	(hook-registering-function-name (intern (format "builder-candidate-registrar-for-%s" name))))
    `(progn
       (defun ,symbol-name (project-root-directory project-name directories operation-table)
	 ,(format "Candidate generator for `%s'.\nSee `builder-register-candidates'." name)
	 (ignore project-root-directory project-name directories operation-table)
	 (when ,predicate
	   (builder--add-candidates
	    operation-table
	    ,pipeline))
	 t)

       ,(cond
         (no-hook nil)
         ((eql 0 (length hooks))
	  `(builder-add-candidates #',symbol-name))
	 (t
	  `(let ((hooks ,hooks))
	     (defun ,hook-registering-function-name ()
	       (add-hook 'builder-candidate-functions #',symbol-name 0 t))

	     (seq-do (lambda (it) (add-hook it ',hook-registering-function-name)) hooks)))))))

(defvar-local builder--cached-candidates nil)

(defvar builder--cache-bypass nil
  "Disables the compilation candidate cache (per-buffer).")

(defun turn-on-builder--cache-bypass ()
  "Enable `builder--cache-bypass'."
  (interactive)
  (setq builder--cache-bypass t))

(defun turn-off-builder--cache-bypass ()
  "Disable `builder--cache-bypass'."
  (interactive)
  (setq builder--cache-bypass nil))

(defun toggle-builder--cache-bypass ()
  "Toggle `builder--cache-bypass'."
  (interactive)
  (setq builder--cache-bypass (not builder--cache-bypass)))

(defun builder--get-candidates (&optional directory command)
  "Generate candidate compilation commands based on mode and directory.
DIRECTORY is the directory to inspect.  COMMAND is an optional command
used to narrow the candidates."
  (when current-prefix-arg
    (builder--clear-candidate-cache))

  (unless (or builder--cache-bypass
	      builder--cached-candidates)
    (require 'builder-tasks)
    (let* ((project-root-directory (builder--project-root))
	   (project-name (file-name-nondirectory project-root-directory))
	   (default-directory (or directory default-directory))
           (directories (seq-uniq
			    (append
			     (annotated-completing-read--directory-parents default-directory project-root-directory)
			     (seq-map #'f-full
				      (seq-filter #'file-directory-p
						 (seq-keep #'builder--buffer-directory (builder--project-buffers)))))))
	   (operation-table (make-hash-table :test #'equal)))

      (when command
	(builder--add-candidate
	 operation-table
	 (make-builder-candidate
	  :name (builder--truncate-command command)
	  :command command
	  :annotation "runtime suggested candidate"
	  :directory (or directory project-root-directory default-directory))))

      (run-hook-with-args
       'builder-candidate-functions
       project-root-directory
       project-name
       directories
       operation-table)

      (setq-local builder--cached-candidates operation-table)))

  builder--cached-candidates)

(cl-defun builder--candidate-cache-p (&optional (buffer (current-buffer)))
  "Return non-nil if BUFFER has cached candidates."
  (with-current-buffer buffer
    (when builder--cached-candidates t)))

(defun builder-clear-all-caches ()
  "Clear the candidate cache in every buffer that has one."
  (interactive)
  (seq-do #'builder--clear-candidate-cache
	   (seq-filter #'builder--candidate-cache-p (buffer-list))))

(defun builder--after-load-alist-options ()
  "Return (NAME KEY ANNOTATION) tuples for `after-load-alist' entries.
NAME is a display string for KEY (usually a feature symbol, sometimes
a `load-history' regexp cons); ANNOTATION shows how many forms are
queued for it."
  (seq-map (lambda (entry)
             (let* ((key (car entry))
                    (count (length (cdr entry))))
               (list (format "%S" key)
                     key
                     (format "%d pending form%s" count (if (= count 1) "" "s")))))
          after-load-alist))

;;;###autoload
(defun builder-remove-eval-after-load ()
  "Remove all `with-eval-after-load' forms queued for a feature or file.

Picks the target via `annotated-completing-read' from the entries
currently registered in `after-load-alist', annotated with how many
forms are pending for each, then drops every form queued for it via

  (setq after-load-alist (assoc-delete-all KEY after-load-alist))

Useful for clearing stale after-load forms -- for example ones
referencing a function that was renamed or removed -- without
restarting Emacs."
  (interactive)
  (let* ((options (builder--after-load-alist-options))
         (table (seq-map (lambda (e) (cons (car e) (nth 2 e))) options))
         (choice (annotated-completing-read
                  table
                  :prompt "remove eval-after-load for => "
                  :require-match t))
         (key (nth 1 (assoc choice options))))
    (setq after-load-alist (assoc-delete-all key after-load-alist))
    (message "Removed `with-eval-after-load' entries for %S" key)))

(cl-defun builder-clear-cache (&optional (buffer (current-buffer)))
  "Clear the candidate cache of BUFFER, or of all buffers with a prefix."
  (interactive)
  (if current-prefix-arg
      (builder-clear-all-caches)
    (builder--clear-candidate-cache buffer)))

(cl-defun builder--clear-candidate-cache (&optional (buffer (current-buffer)))
  "Clear the cached candidates of BUFFER."
  (with-current-buffer buffer
    (setq-local builder--cached-candidates nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



(provide 'builder-core)
;;; builder-core.el ends here
