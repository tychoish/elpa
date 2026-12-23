;;; elpaish-ops.el --- Status, rebuild and workflow operations for ELPAish -*- lexical-binding: t; -*-

;; Author: tychoish
;; Keywords: tools, package, elpa

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Programmatic, structured operations over the ELPAish registry.
;; Each returns a plist whose collections are vectors, so results serialize
;; directly with `json-serialize'; they back the MCP tools, which `builder'
;; hosts in `builder-elpaish'.
;;
;; - `elpaish-ops-status': per-recipe commit delta against the last build.
;; - `elpaish-ops-rebuild': rebuild one package, all of them, or only those
;;   behind their git HEAD.
;; - `elpaish-ops-workflow-run': dispatch a GitHub Actions workflow.
;; - `elpaish-ops-recipe-snippet': format a registration form.
;;
;; Client package upgrades live in `arch-elp-bootstrap' and `arch-mcp'.
;; Status is designed to be cheap: it never touches the network (a recipe
;; with no local checkout is reported as uncloned rather than cloned), reads
;; HEAD from the repository files instead of spawning git, and runs the
;; remaining per-recipe `git rev-list' counts concurrently.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'elpaish)

(declare-function elpaish-load-packages "elpaish-recipes")
(declare-function magit-dash-gh-workflow-run "magit-dash-gh-actions")

(defgroup elpaish-ops nil
  "Programmatic ELPAish status, rebuild and workflow operations."
  :group 'elpaish
  :prefix "elpaish-ops-")

(defcustom elpaish-ops-github-owner nil
  "GitHub owner used by `elpaish-ops-recipe-snippet' for default URLs.
Nil means the owner part of `elpaish-github-repo-slug'."
  :type '(choice (const :tag "Owner of elpaish-github-repo-slug" nil) string)
  :group 'elpaish-ops)

(defcustom elpaish-ops-workflow "pages.yml"
  "Workflow `elpaish-ops-workflow-run' dispatches by default."
  :type 'string
  :group 'elpaish-ops)

(defun elpaish-ops--symbol (x)
  "Return X as a symbol."
  (if (stringp x) (intern x) x))

(defun elpaish-ops--name (x)
  "Return X as a string."
  (if (symbolp x) (symbol-name x) x))

;;;; Status

(defalias 'elpaish-ops--local-repo #'elpaish--local-repo-path)

(defun elpaish-ops--git-dir (repo)
  "Return the git directory of REPO (following a worktree's .git file), or nil."
  (let ((dot-git (expand-file-name ".git" repo)))
    (cond ((file-directory-p dot-git) dot-git)
          ((file-regular-p dot-git)
           (with-temp-buffer
             (insert-file-contents dot-git)
             (when (looking-at "gitdir: \\(.+\\)")
               (expand-file-name (match-string 1) repo)))))))

(defun elpaish-ops--read-line (file)
  "Return the trimmed first line of FILE, or nil if unreadable."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file nil 0 512)
      (string-trim (buffer-substring (point-min) (line-end-position))))))

(defun elpaish-ops--head-hash (repo)
  "Return the full HEAD hash of REPO without spawning git, or nil."
  (when-let* ((git-dir (elpaish-ops--git-dir repo))
              (head (elpaish-ops--read-line (expand-file-name "HEAD" git-dir))))
    (let ((common (if-let* ((c (elpaish-ops--read-line (expand-file-name "commondir" git-dir))))
                      (expand-file-name c git-dir)
                    git-dir)))
      (cond
       ((string-match-p "\\`[0-9a-f]\\{40,64\\}\\'" head) head)
       ((string-match "\\`ref: \\(.+\\)\\'" head)
        (let ((ref (match-string 1 head)))
          (or (elpaish-ops--read-line (expand-file-name ref git-dir))
              (elpaish-ops--read-line (expand-file-name ref common))
              (when (file-readable-p (expand-file-name "packed-refs" common))
                (with-temp-buffer
                  (insert-file-contents (expand-file-name "packed-refs" common))
                  (when (re-search-forward
                         (concat "^\\([0-9a-f]+\\) " (regexp-quote ref) "$") nil t)
                    (match-string 1)))))))))))

(defun elpaish-ops--current-hash (repo source-dir-rel)
  "Return REPO's current hash, scoped to SOURCE-DIR-REL when non-nil."
  (or (and (null source-dir-rel) (elpaish-ops--head-hash repo))
      (elpaish--current-hash repo source-dir-rel)))

(defun elpaish-ops--git-parallel-async (jobs callback)
  "Run git JOBS concurrently without blocking; call CALLBACK with results.
Each job is (KEY DIRECTORY ARG...).  RESULTS is an alist of (KEY . OUTPUT)
where OUTPUT is trimmed stdout, or nil when git failed or timed out.
At most `elpaish-parallel-jobs' run at once."
  (let ((pending jobs)
        (running 0)
        (limit (max 1 (bound-and-true-p elpaish-parallel-jobs)))
        (procs nil)
        (results nil)
        (done nil)
        (timer nil))
    (cl-labels
        ((finish ()
           (unless done
             (setq done t)
             (when (timerp timer)
               (cancel-timer timer)
               (setq timer nil))
             (dolist (job pending)
               (push (cons (car job) nil) results))
             (setq pending nil)
             (pcase-dolist (`(,process ,buffer ,key) procs)
               (push (cons key nil) results)
               (when (process-live-p process)
                 (delete-process process))
               (when (buffer-live-p buffer)
                 (kill-buffer buffer)))
             (setq procs nil)
             (funcall callback results)))
         (start ()
           (while (and (not done) pending (< running limit))
             (pcase-let* ((`(,key ,dir . ,args) (pop pending))
                          (buf (generate-new-buffer " *elpaish-git*"))
                          (default-directory (file-name-as-directory dir))
                          (proc nil))
               (cl-incf running)
               (condition-case nil
                   (progn
                     (setq proc
                           (make-process
                            :name "elpaish-git" :buffer buf
                            :noquery t :connection-type 'pipe
                            :command (cons "git" args)
                            :sentinel
                            (lambda (p _event)
                              (when (and (not done)
                                         (assq p procs)
                                         (memq (process-status p) '(exit signal)))
                                (push (cons key
                                            (and (zerop (process-exit-status p))
                                                 (buffer-live-p buf)
                                                 (string-trim
                                                  (with-current-buffer buf
                                                    (buffer-string)))))
                                      results)
                                (when (buffer-live-p buf) (kill-buffer buf))
                                (setq procs (assq-delete-all p procs))
                                (cl-decf running)
                                (start)))))
                     (push (list proc buf key) procs))
                 (error
                  (when (buffer-live-p buf) (kill-buffer buf))
                  (push (cons key nil) results)
                  (cl-decf running)))))
           (when (and (not done) (null pending) (zerop running))
             (finish))))
      (if (null jobs)
          (funcall callback nil)
        (setq timer (run-at-time 60 nil #'finish))
        (start)))))

(defun elpaish-ops--git-parallel (jobs)
  "Run git JOBS concurrently and return an alist of (KEY . OUTPUT).
Each job is (KEY DIRECTORY ARG...).  OUTPUT is the trimmed stdout, or nil
when git failed.  At most `elpaish-parallel-jobs' run at once."
  (let ((done nil)
        (results nil))
    (elpaish-ops--git-parallel-async
     jobs
     (lambda (res) (setq results res done t)))
    (while (not done)
      (accept-process-output nil 0.01))
    results))

(defun elpaish-ops--status-prep (resolver)
  "Gather local status entries and pending git jobs using RESOLVER."
  (let* ((resolver (or resolver #'elpaish-ops--local-repo))
         (recipes (seq-sort-by #'elpaish-recipe-name #'string<
                               (hash-table-values elpaish-registry)))
         (entries (mapcar
                   (lambda (recipe)
                     (let* ((repo (let ((dir (funcall resolver recipe)))
                                    (and dir (file-exists-p dir) dir)))
                            (rel (and repo (elpaish--recipe-source-dir-relative recipe))))
                       (list recipe repo
                             (and repo (elpaish-ops--current-hash repo rel))
                             (cond ((null repo) "Uncloned")
                                   ((seq-contains-p '(nil "" "uncommitted")
                                                    (elpaish-recipe-built-hash recipe))
                                    "New"))
                             rel)))
                   recipes))
         (jobs (delq nil
                     (mapcar
                      (lambda (entry)
                        (pcase-let ((`(,recipe ,repo ,_hash ,delta ,rel) entry))
                          (unless delta
                            `(,(elpaish-recipe-name recipe) ,repo "rev-list" "--count"
                              ,(concat (elpaish-recipe-built-hash recipe) "..HEAD")
                              ,@(and rel (list "--" rel))))))
                      entries))))
    (cons entries jobs)))

(defun elpaish-ops--merge-status-counts (entries counts)
  "Combine status ENTRIES with git rev-list COUNTS alist."
  (mapcar (lambda (entry)
            (pcase-let ((`(,recipe ,repo ,hash ,delta ,_rel) entry))
              (list recipe repo hash
                    (or delta
                        (alist-get (elpaish-recipe-name recipe) counts nil nil #'equal)
                        "0"))))
          entries))

(defun elpaish-ops-status-entries-async (callback &optional resolver)
  "Compute status entries asynchronously and pass them to CALLBACK.
See `elpaish-ops-status-entries' for entry format and RESOLVER."
  (pcase-let ((`(,entries . ,jobs) (elpaish-ops--status-prep resolver)))
    (elpaish-ops--git-parallel-async
     jobs
     (lambda (counts)
       (funcall callback (elpaish-ops--merge-status-counts entries counts))))))

(defun elpaish-ops-status-entries (&optional resolver)
  "Return one status entry per registered recipe, sorted by name.
Each entry is (RECIPE REPO CURRENT-HASH DELTA) where REPO is nil when the
recipe has no checkout and DELTA is \"New\", a commit count string, or
\"Uncloned\".  RESOLVER is a function from a recipe to its repository
directory; it defaults to a local-only lookup that never uses the network,
`elpaish--resolve-repo-path' clones and fetches."
  (pcase-let ((`(,entries . ,jobs) (elpaish-ops--status-prep resolver)))
    (elpaish-ops--merge-status-counts entries (elpaish-ops--git-parallel jobs))))

(defun elpaish-ops--behind-p (delta)
  "Return non-nil if DELTA (see `elpaish-ops-status-entries') means behind HEAD."
  (or (equal delta "New") (> (string-to-number delta) 0)))

(defun elpaish-ops--record (entry)
  "Return the status plist for ENTRY from `elpaish-ops-status-entries'."
  (pcase-let ((`(,recipe ,repo ,hash ,delta) entry))
    (let ((stream-versions
           (mapcan (lambda (st)
                     (list (intern (concat ":" (symbol-name st)))
                           (or (elpaish-recipe-version-for-stream recipe st) "—")))
                   (elpaish-streams))))
      (list :package (elpaish-recipe-name recipe)
            :repository (if repo (abbreviate-file-name repo) "")
            :exists (if repo t :json-false)
            :current_hash (if hash (substring hash 0 (min 7 (length hash))) "N/A")
            :built_hash (or (elpaish-recipe-built-hash recipe) "")
            :delta (format "+%s" delta)
            :behind (if (elpaish-ops--behind-p delta) t :json-false)
            :snapshot_version (or (elpaish-recipe-built-version-snapshot recipe) "—")
            :stable_version (or (elpaish-recipe-built-version-stable recipe) "—")
            :staging_version (or (elpaish-recipe-built-version-staging recipe) "—")
            :stream_versions stream-versions))))

(defun elpaish-ops--ensure-recipes ()
  "Load the registered recipes if none are loaded yet."
  (when (zerop (hash-table-count elpaish-registry))
    (require 'elpaish-recipes)
    (elpaish-load-packages)))

;;;###autoload
(cl-defun elpaish-ops-status (&key packages behind-only)
  "Return structured status for the registered ELPAish recipes.
PACKAGES limits the report to those names; BEHIND-ONLY keeps only recipes
whose git HEAD is ahead of their last build.  Returns a plist:
:total_packages, :behind_count (both over the selection before
BEHIND-ONLY), :packages (vector of plists with :package :repository
:exists :current_hash :built_hash :delta :behind and the built versions)
and :elapsed_ms.  Never touches the network."
  (elpaish-ops--ensure-recipes)
  (let* ((start (float-time))
         (names (mapcar #'elpaish-ops--name packages))
         (entries (seq-filter (lambda (entry)
                                (or (null names)
                                    (member (elpaish-recipe-name (car entry)) names)))
                              (elpaish-ops-status-entries)))
         (behind (seq-filter (lambda (entry) (elpaish-ops--behind-p (nth 3 entry))) entries)))
    (list :total_packages (length entries)
          :behind_count (length behind)
          :packages (vconcat (mapcar #'elpaish-ops--record (if behind-only behind entries)))
          :elapsed_ms (round (* 1000 (- (float-time) start))))))

;;;; Rebuild

(defun elpaish-ops--condition-case-error (name thunk)
  "Call THUNK; return nil on success or a plist describing its error for NAME."
  (condition-case err
      (progn (funcall thunk) nil)
    (error (list :package name :error (error-message-string err)))))

;;;###autoload
(cl-defun elpaish-ops-rebuild (&key package (stream 'snapshot) behind-only)
  "Rebuild ELPAish package archives.
PACKAGE (string or symbol) rebuilds one recipe with `elpaish-build-single'.
BEHIND-ONLY rebuilds every recipe whose git HEAD is ahead of its archive,
found with the same status pass as `elpaish-ops-status', and refreshes the
indexes once.  Otherwise everything is rebuilt with `elpaish-build-all'.
STREAM is any registered stream (such as `snapshot', `stable',
`staging', or `eaf') or `all'.  Returns a plist with :status (\"ok\",
\"partial_error\" or \"error\"), :stream, :rebuilt (vector of names),
:errors (vector of plists) and :count."
  (elpaish-ops--ensure-recipes)
  (let* ((stream-sym (elpaish-canonical-stream (or stream 'snapshot)))
         (target-streams (if (eq stream-sym 'all)
                             (elpaish-streams)
                           (list stream-sym)))
         (name (and package (not (equal (elpaish-ops--name package) "all"))
                    (elpaish-ops--name package)))
         rebuilt errors)
    (cond
     (name
      (let ((recipe (or (gethash name elpaish-registry)
                        (user-error "ELPAish recipe `%s' not found" name))))
        (if-let* ((err (elpaish-ops--condition-case-error
                        name (lambda () (elpaish-build-single recipe stream-sym)))))
            (push err errors)
          (push name rebuilt))))
     (behind-only
      (let ((touched-streams nil))
        (dolist (entry (seq-filter (lambda (e)
                                     (and (not (elpaish-recipe-disabled (car e)))
                                          (elpaish-ops--behind-p (nth 3 e))))
                                   (elpaish-ops-status-entries)))
          (let* ((recipe (car entry))
                 (recipe-name (elpaish-recipe-name recipe))
                 (built-any nil))
            (dolist (st target-streams)
              (when (elpaish-recipe-allowed-in-stream-p recipe st)
                (if-let* ((err (elpaish-ops--condition-case-error
                                recipe-name
                                (lambda () (elpaish-build-package recipe st)))))
                    (push err errors)
                  (setq built-any t)
                  (cl-pushnew st touched-streams))))
            (when built-any
              (push recipe-name rebuilt))))
        (dolist (st touched-streams)
          (elpaish-generate-archive-contents st)
          (when (fboundp 'elpaish-generate-stream-index)
            (elpaish-generate-stream-index st)))))
     (t
      (if-let* ((err (elpaish-ops--condition-case-error
                      "all" (lambda () (elpaish-build-all stream-sym)))))
          (push err errors)
        (setq rebuilt
              (nreverse
               (sort
                (mapcar #'elpaish-recipe-name
                        (seq-filter
                         (lambda (r)
                           (and (not (elpaish-recipe-disabled r))
                                (seq-some (lambda (st)
                                            (elpaish-recipe-allowed-in-stream-p r st))
                                          target-streams)))
                         (hash-table-values elpaish-registry)))
                #'string<))))))
    (let ((rebuilt (nreverse rebuilt))
          (errors (nreverse errors)))
      (list :status (cond ((and errors (null rebuilt)) "error")
                          (errors "partial_error")
                          (t "ok"))
            :stream (symbol-name stream-sym)
            :rebuilt (vconcat rebuilt)
            :errors (vconcat errors)
            :count (length rebuilt)))))

;;;; Workflows

(defun elpaish-ops--magit-dash-workflow-p ()
  "Return non-nil if magit-dash can dispatch workflows."
  (and (require 'magit-dash-gh-actions nil t)
       (fboundp 'magit-dash-gh-workflow-run)))

(defun elpaish-ops--gh (&rest args)
  "Run the gh CLI with ARGS; return (EXIT-CODE . OUTPUT), or nil if absent."
  (when (executable-find "gh")
    (with-temp-buffer
      (let ((exit (apply #'call-process "gh" nil t nil args)))
        (cons exit (string-trim (buffer-string)))))))

;;;###autoload
(defun elpaish-ops-workflow-run (&optional workflow repo ref)
  "Dispatch GitHub Actions WORKFLOW on REPO at REF.
WORKFLOW defaults to `elpaish-ops-workflow', REPO to
`elpaish-github-repo-slug' and REF to \"main\".  Uses magit-dash when
available and the gh CLI otherwise.  Returns a plist with :status,
:method, :workflow, :repo and :ref (or :error)."
  (let ((workflow (or workflow elpaish-ops-workflow))
        (repo (or repo elpaish-github-repo-slug))
        (ref (or ref "main")))
    (if (elpaish-ops--magit-dash-workflow-p)
        (progn
          (magit-dash-gh-workflow-run workflow repo ref nil nil)
          (list :status "ok" :method "magit-dash" :workflow workflow :repo repo :ref ref))
      (if-let* ((result (elpaish-ops--gh "workflow" "run" workflow "--ref" ref "-R" repo)))
          (if (zerop (car result))
              (list :status "ok" :method "gh-cli" :workflow workflow :repo repo :ref ref)
            (list :status "error" :method "gh-cli" :exit_code (car result) :error (cdr result)))
        (list :status "error" :error "Neither magit-dash nor the gh CLI is available")))))

;;;; Recipe snippets

;;;###autoload
(cl-defun elpaish-ops-recipe-snippet (package &key summary requires keywords url owner)
  "Return the `elpaish-register-package' form registering PACKAGE.
SUMMARY, REQUIRES (a list of package symbols) and KEYWORDS fill the
recipe.  The repository is OWNER/PACKAGE on GitHub, or URL when given;
OWNER defaults to `elpaish-ops-github-owner' or the owner of
`elpaish-github-repo-slug'."
  (let* ((name (elpaish-ops--name package))
         (owner (or owner elpaish-ops-github-owner
                    (car (split-string elpaish-github-repo-slug "/"))))
         (home (or url (format "https://github.com/%s/%s" owner name))))
    (format "(elpaish-register-package\n '%s\n (elpaish-recipe-path \"%s.git\")\n :branch \"main\"\n :test-dir \"test\"\n :requires '%S\n :summary \"%s\"\n :url \"%s\"\n :keywords '%S)\n"
            name home requires (or summary (format "%s package" name)) home
            (or keywords '("tools" "convenience")))))

(provide 'elpaish-ops)

;; Local Variables:
;; package-lint-main-file: "elpaish.el"
;; End:
;;; elpaish-ops.el ends here
