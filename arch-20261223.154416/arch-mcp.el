;;; arch-mcp.el --- Model Context Protocol service for arch -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, package, arch, elpa, mcp
;; URL: https://github.com/tychoish/arch.el

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Exposes high-level `arch.el' system package and Emacs ELPA package
;; operations as a composable `mcpkit' service under the `arch' namespace:
;;
;; - `arch_elp_upgrade': upgrade/reinstall ELPA packages (`elpaish_upgrade' alias).
;; - `arch_elp_install': install configured or named ELPA packages.
;; - `arch_elp_list': list/filter ELPA packages, versions, and tracking state.
;; - `arch_elp_package_info': inspect metadata, dependencies, and commit tracking.
;; - `arch_elp_clean_stale': find or remove stale duplicate package directories.
;; - `arch_elp_refresh_quickstart': regenerate and optimize `package-quickstart'.
;; - `arch_list_packages': read-only query of `arch.el' OS package backends.
;; - `arch_package_info': detailed info for one OS backend package.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'package)
(require 'seq)
(require 'subr-x)
(require 'mcpkit)
(require 'arch)
(require 'arch-elp)
(require 'arch-elp-bootstrap)

(declare-function arch-debian--register "arch-debian")
(declare-function arch-debian--parse-installed "arch-debian" (output))
(declare-function arch-debian--parse-control "arch-debian" (output))
(declare-function arch-debian--parse-dist-upgrade "arch-debian" (output &optional packages held-names))
(declare-function arch-elp-refresh-archives-async "arch-elp-bootstrap" (callback))
(declare-function arch-elp-refresh-package-quickstart-async "arch-elp-bootstrap" (&optional force callback))

(defcustom arch-mcp-port 8769
  "Default TCP port used when starting the `arch' MCP service standalone."
  :type 'integer
  :group 'arch)

(defvar arch-mcp-service
  (or (mcpkit-get-service 'arch)
      (mcpkit-define-service 'arch
        :port arch-mcp-port
        :description "Arch Linux and Emacs ELPA package management"))
  "The `arch' `mcpkit-service' instance.")

(defun arch-mcp--list (value)
  "Return JSON array VALUE (vector or list) as a list, or nil."
  (cond ((vectorp value) (append value nil))
        ((listp value) value)))

(defun arch-mcp--true (args key)
  "Return non-nil when ARGS has boolean KEY set to JSON true."
  (eq (plist-get args key) t))

(defun arch-mcp--bool-json (val)
  "Encode boolean VAL explicitly for JSON serialization."
  (if val t :json-false))

(defmacro arch-mcp--with-headless-prompts (&rest body)
  "Evaluate BODY without interactive confirmation or local-variable prompts."
  (declare (indent 0) (debug t))
  `(cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
             ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
     (let ((enable-local-variables nil))
       ,@body)))

(defun arch-mcp--elpa-pkg-plist (pkg &optional depgraph)
  "Serialize `arch-elp-pkg' PKG into a JSON-ready plist.
DEPGRAPH is used when present to include dependency counts."
  (let* ((sym (arch-elp-pkg-name pkg))
         (commit-info (arch-elp--read-installed-commit sym))
         (deps (when depgraph (arch-depgraph-dependencies depgraph sym)))
         (dependents (when depgraph (arch-depgraph-dependents depgraph sym))))
    (list :name (symbol-name sym)
          :version (arch-elp-pkg-version pkg)
          :archive (arch-elp-pkg-archive pkg)
          :summary (arch-elp-pkg-summary pkg)
          :installed (arch-mcp--bool-json (arch-elp-pkg-installed-p pkg))
          :upgradeable (arch-mcp--bool-json (arch-elp-pkg-upgradeable-p pkg))
          :built_in (arch-mcp--bool-json (arch-elp-pkg-built-in-p pkg))
          :tracked (arch-mcp--bool-json commit-info)
          :commit (or (plist-get commit-info :commit) "")
          :stream (if-let* ((st (plist-get commit-info :stream)))
                      (format "%s" st)
                    "")
          :in_install_list (arch-mcp--bool-json (memq sym arch-elp-packages-list))
          :in_upgrade_list (arch-mcp--bool-json (memq sym arch-elp-upgrade-packages-list))
          :dependencies_count (length deps)
          :dependents_count (length dependents))))

(defun arch-mcp--elpa-filter-match-p (filter pkg depgraph)
  "Return non-nil if ELPA PKG matches FILTER using DEPGRAPH."
  (let ((sym (arch-elp-pkg-name pkg)))
    (pcase (or filter "all")
      ("all" t)
      ("installed" (arch-elp-pkg-installed-p pkg))
      ("upgradeable" (arch-elp-pkg-upgradeable-p pkg))
      ("tracked" (not (null (arch-elp--read-installed-commit sym))))
      ("zero-dependencies"
       (and (arch-elp-pkg-installed-p pkg)
            depgraph
            (null (arch-depgraph-dependencies depgraph sym))))
      ("zero-dependents"
       (and (arch-elp-pkg-installed-p pkg)
            depgraph
            (null (arch-depgraph-dependents depgraph sym))))
      (_ (user-error "Unknown filter %S" filter)))))

(defun arch-mcp--resolve-backend (backend-name)
  "Resolve BACKEND-NAME or `arch-default-backend' into an `arch-backend'."
  (let ((name (or backend-name arch-default-backend)))
    (when (equal name "apt")
      (require 'arch-debian))
    (or (map-elt arch--backends name)
        (user-error "Unknown arch backend: %S" name))))

(defun arch-mcp--os-pkg-plist (pkg foreign-ht upgrade-ht)
  "Serialize `arch-pkg' PKG using FOREIGN-HT and UPGRADE-HT tables."
  (let ((name (arch-pkg-name pkg)))
    (list :name name
          :version (or (arch-pkg-version pkg) "")
          :repo (or (arch-pkg-repo pkg) "")
          :description (or (arch-pkg-description pkg) "")
          :installed (arch-mcp--bool-json (arch-pkg-installed-p pkg))
          :foreign (arch-mcp--bool-json
                    (or (arch-pkg-aur-p pkg)
                        (and foreign-ht (map-elt foreign-ht name))))
          :upgradeable (arch-mcp--bool-json
                        (or (arch-pkg-upgradeable-p pkg)
                            (and upgrade-ht (map-elt upgrade-ht name)))))))

(defun arch-mcp--normalize-info-plist (plist)
  "Convert backend info PLIST into JSON-serializable key/value pairs."
  (let (out)
    (while plist
      (let* ((k (pop plist))
             (v (pop plist))
             (key-str (cond
                       ((keywordp k) (symbol-name k))
                       ((symbolp k) (concat ":" (symbol-name k)))
                       (t (format ":%s" k))))
             (key (intern (replace-regexp-in-string "[^a-zA-Z0-9_:-]" "_" key-str)))
             (val (cond
                   ((null v) "")
                   ((vectorp v) v)
                   ((listp v) (vconcat (mapcar (lambda (x) (format "%s" x)) v)))
                   ((symbolp v) (symbol-name v))
                   (t v))))
        (push val out)
        (push key out)))
    out))

(defun arch-mcp--defer-done (done err result)
  "Invoke DONE with (ERR RESULT) on the next timer tick."
  (run-at-time 0 nil done err result))

(defun arch-mcp--defer (fn done)
  "Run zero-arg FN on the next timer tick and deliver its result to DONE."
  (run-at-time 0 nil
               (lambda ()
                 (condition-case err
                     (funcall done nil (funcall fn))
                   (error (funcall done (error-message-string err) nil))))))

(defun arch-mcp--ensure-elpa-initialized-async (callback)
  "Ensure `package.el' tables are initialized without blocking.
Calls CALLBACK with (ERR).  When `package-archive-contents' is nil,
refreshes archives in a batch subprocess via
`arch-elp-refresh-archives-async'."
  (unless (bound-and-true-p package--initialized)
    (package-initialize t))
  (if (bound-and-true-p package-archive-contents)
      (run-at-time 0 nil callback nil)
    (arch-elp-refresh-archives-async callback)))

(defun arch-mcp--clean-stale-command (elpa-dir dry-run)
  "Return command line for a batch Emacs scanning or cleaning ELPA-DIR.
When DRY-RUN is non-nil, report stale entries without deleting."
  (list (expand-file-name invocation-name invocation-directory)
        "--batch" "-Q"
        "--eval"
        (format "%S"
                `(progn
                   (setq load-path ',load-path)
                   (setq package-user-dir ,elpa-dir)
                   (setq print-length nil print-level nil)
                   (require 'cl-lib)
                   (require 'package)
                   (require 'seq)
                   (require 'arch-elp-bootstrap)
                   (let ((entries (arch-elp--collect-stale-package-entries ,elpa-dir)))
                     (if ,(not (null dry-run))
                         (prin1 (list :dry_run t
                                      :stale_count (length entries)
                                      :stale_entries
                                      (vconcat (mapcar (lambda (item)
                                                         (list :dir (plist-get item :dir)
                                                               :path (plist-get item :path)))
                                                       entries))))
                       (let ((deleted 0))
                         (dolist (item entries)
                           (let* ((dir-name (plist-get item :dir))
                                  (full-dir (plist-get item :path))
                                  (prefix (expand-file-name dir-name ,elpa-dir))
                                  (associated (seq-filter #'file-exists-p
                                                          (list (concat prefix ".tar")
                                                                (concat prefix ".tar.sig")
                                                                (concat prefix ".signed")
                                                                (concat prefix ".el")))))
                             (delete-directory full-dir t)
                             (seq-do #'delete-file associated)
                             (cl-incf deleted)))
                         (prin1 (list :dry_run :json-false
                                      :deleted_count deleted)))))))))

(defun arch-mcp--run-async-map (specs host callback)
  "Run command SPECS in parallel via `arch--run-async' on HOST.
Each element of SPECS is (KEY . ARGS).  Calls CALLBACK once all finish
with an alist mapping KEY to (EXIT-CODE . STDOUT)."
  (if (null specs)
      (run-at-time 0 nil callback nil)
    (let ((remaining (length specs))
          (results nil)
          (arch-host host))
      (dolist (spec specs)
        (let ((key (car spec))
              (args (cdr spec)))
          (arch--run-async
           args
           (lambda (code out)
             (push (cons key (cons code out)) results)
             (cl-decf remaining)
             (when (zerop remaining)
               (funcall callback results)))))))))

(defun arch-mcp--name-set-from-output (output)
  "Build an equal hash table from first whitespace token on each line of OUTPUT."
  (map-into
   (thread-last (split-string (or output "") "\n" t)
     (seq-map (lambda (line) (car (split-string line " " t))))
     (seq-filter #'identity)
     (seq-map (lambda (name) (cons name t))))
   '(hash-table :test equal)))

(defun arch-mcp--os-list-result (backend filter query limit pkgs foreign-ht upgrade-ht)
  "Filter, slice, and serialize OS PKGS for BACKEND using FILTER, QUERY, LIMIT."
  (let* ((filtered
          (seq-filter
           (lambda (p)
             (let ((name (arch-pkg-name p))
                   (desc (or (arch-pkg-description p) "")))
               (and (pcase filter
                      ((or "installed" "all") t)
                      ("foreign" (or (arch-pkg-aur-p p)
                                     (and foreign-ht (map-elt foreign-ht name))))
                      ("updates" (or (arch-pkg-upgradeable-p p)
                                     (and upgrade-ht (map-elt upgrade-ht name))))
                      (_ (user-error "Unknown filter %S" filter)))
                    (or (null query)
                        (string-match-p (regexp-quote query) (downcase name))
                        (string-match-p (regexp-quote query) (downcase desc))))))
           pkgs))
         (slice (seq-take filtered limit)))
    (list :backend (arch-backend-name backend)
          :total (length filtered)
          :returned (length slice)
          :packages (vconcat (mapcar (lambda (p)
                                       (arch-mcp--os-pkg-plist p foreign-ht upgrade-ht))
                                     slice)))))

(defun arch-mcp--apt-normalize-upgrade-names (packages raw-names native-arch)
  "Normalize apt RAW-NAMES against installed PACKAGES using NATIVE-ARCH."
  (when raw-names
    (let ((native (string-trim (or native-arch "")))
          (installed (seq-map #'arch-pkg-name packages)))
      (seq-map (lambda (name)
                 (let ((qualified (concat name ":" native)))
                   (if (and (not (string-empty-p native))
                            (not (member name installed))
                            (member qualified installed))
                       qualified
                     name)))
               raw-names))))

(defun arch-mcp--worker-result (name operation args)
  "Run custom backend NAME's OPERATION with ARGS in a worker."
  (let ((backend (arch-mcp--resolve-backend name)))
    (pcase operation
      ('list
       (pcase-let ((`(,filter ,query ,limit) args))
         (let* ((list-fn (or (and (equal filter "all")
                                 (arch-backend-list-all-fn backend))
                            (arch-backend-list-fn backend)))
                (foreign-fn (arch-backend-foreign-fn backend))
                (upgradeable-fn (arch-backend-upgradeable-fn backend)))
           (unless list-fn
             (user-error "Backend %s has no inventory query" name))
           (arch-mcp--os-list-result
            backend filter query limit (funcall list-fn)
            (and foreign-fn (funcall foreign-fn))
            (and upgradeable-fn (funcall upgradeable-fn))))))
      ('info
       (let* ((package (car args))
              (info-fn (arch-backend-info-fn backend))
              (info (and info-fn (funcall info-fn package))))
         (unless info
           (user-error "No package information found for %s (%s)" package name))
         (list :package package :backend name
               :info (arch-mcp--normalize-info-plist info)))))))

(defun arch-mcp--worker-main (output feature name host operation args)
  "Initialize FEATURE and write NAME's query outcome to OUTPUT.
Bind `arch-host' to HOST while handling OPERATION with ARGS."
  (let* ((arch-host host)
         (outcome
          (condition-case err
              (progn
                (require feature)
                (list nil (arch-mcp--worker-result name operation args)))
            (error (list (error-message-string err) nil)))))
    (with-temp-file output
      (let ((print-length nil)
            (print-level nil))
        (prin1 outcome (current-buffer))))))

(defun arch-mcp--worker-complete (process output)
  "Read the query outcome at OUTPUT from worker PROCESS."
  (if (zerop (process-exit-status process))
      (with-temp-buffer
        (insert-file-contents output)
        (read (current-buffer)))
    (let ((buffer (process-buffer process)))
      (list (format "Backend worker exited with status %s: %s"
                    (process-exit-status process)
                    (with-current-buffer buffer (string-trim (buffer-string))))
            nil))))

(defun arch-mcp--query-worker (backend host operation args done)
  "Run BACKEND's OPERATION with ARGS on HOST in a fresh Emacs.
Call DONE with (ERR RESULT) when the worker finishes or times out."
  (let ((feature (arch-backend-worker-feature backend))
        (name (arch-backend-name backend)))
    (if (not (and feature (symbolp feature)))
        (arch-mcp--defer-done
         done (format "Backend %s requires a loadable :worker-feature" name) nil)
      (let* ((worker-load-path
              (seq-map (lambda (dir) (expand-file-name (or dir default-directory)))
                       load-path))
             (default-directory temporary-file-directory)
             (output nil)
             (buffer nil)
             (process nil)
             (timer nil)
             (finished nil)
             (finish
              (lambda (&optional outcome)
                (unless finished
                  (setq finished t)
                  (when (timerp timer) (cancel-timer timer))
                  (when (process-live-p process) (delete-process process))
                  (when output (ignore-errors (delete-file output)))
                  (when (buffer-live-p buffer) (kill-buffer buffer))
                  (when outcome (apply done outcome))))))
        (condition-case err
            (let ((print-length nil)
                  (print-level nil))
              (setq output (make-temp-file "arch-mcp-worker-"))
              (setq buffer (generate-new-buffer " *arch-mcp-worker*"))
              (setq process
                    (make-process
                     :name "arch-mcp-worker"
                     :buffer buffer
                     :noquery t
                     :connection-type 'pipe
                     :command
                     (list (expand-file-name invocation-name invocation-directory)
                           "-Q" "--batch" "--eval"
                           (prin1-to-string
                            `(progn
                               (setq load-path ',worker-load-path)
                               (require 'arch-mcp)
                               (arch-mcp--worker-main
                                ,output ',feature ,name ,host ',operation ',args))))
                     :sentinel
                     (lambda (worker _event)
                       (when (and (not finished)
                                  (memq (process-status worker) '(exit signal)))
                         (funcall finish
                                  (condition-case read-error
                                      (arch-mcp--worker-complete worker output)
                                    (error
                                     (list (error-message-string read-error) nil))))))))
              (setq timer
                    (run-at-time 60 nil finish
                                 (list (format "Backend %s query timed out" name) nil)))
              (mcpkit-on-cancel finish)
              process)
          (error
           (funcall finish)
           (arch-mcp--defer-done done (error-message-string err) nil)))))))

(defun arch-mcp--list-packages-async (backend host filter query limit done)
  "Query BACKEND on HOST asynchronously and deliver results to DONE."
  (let ((bname (arch-backend-name backend)))
    (pcase bname
      ((or "pacman" "yay")
       (let* ((all-p (equal filter "all"))
              (want-yay-upgrades (or (equal bname "yay")
                                     (and (null host) (executable-find "yay"))))
              (specs (delq nil
                           (list (cons 'pkgs (if all-p
                                                 '("pacman" "--sync" "--search" ".")
                                               '("pacman" "--query")))
                                 (when (and all-p (equal bname "yay"))
                                   (cons 'aur '("yay" "--sync" "--list" "--aur" "--quiet")))
                                 (cons 'foreign '("pacman" "--query" "--foreign"))
                                 (cons 'upgrades '("pacman" "--query" "--upgrades"))
                                 (when want-yay-upgrades
                                   (cons 'aur-upgrades
                                         '("yay" "--query" "--upgrades" "--aur")))))))
         (arch-mcp--run-async-map
          specs host
          (lambda (res)
            (apply done
                   (condition-case err
                       (let* ((pkgs-entry (cdr (assq 'pkgs res)))
			      (code (car pkgs-entry))
			      (pkgs-out (or (cdr pkgs-entry) ""))
			      (_ (unless (eql code 0)
				   (error "pacman inventory failed (exit %s)%s"
					  code
					  (if (string-blank-p pkgs-out)
					      ""
					    (concat ": " (string-trim pkgs-out))))))
			      (sync-pkgs (if all-p
					     (arch--parse-search-output pkgs-out)
					   (arch--parse-installed-output pkgs-out)))
			      (pkgs (if (and all-p (equal bname "yay"))
					(let* ((sync-names
						(map-into
						 (seq-map (lambda (p) (cons (arch-pkg-name p) t))
							  sync-pkgs)
						 '(hash-table :test equal)))
                                               (aur-out (or (cddr (assq 'aur res)) ""))
                                               (aur-names (seq-filter #'identity
								      (split-string aur-out "\n" t))))
					  (append
					   sync-pkgs
					   (thread-last aur-names
							(seq-remove (lambda (n) (map-elt sync-names n)))
							(seq-map (lambda (n)
								   (arch-pkg--make :name n
										   :version "<aur>"
										   :repo "aur"
										   :description ""
										   :installed-p nil))))))
				      sync-pkgs))
			      (foreign-ht (arch-mcp--name-set-from-output
					   (cddr (assq 'foreign res))))
			      (upgrade-out (concat (or (cddr (assq 'upgrades res)) "")
						   "\n"
						   (or (cddr (assq 'aur-upgrades res)) "")))
			      (upgrade-ht
                               (map-into
				(seq-map (lambda (e) (cons (plist-get e :name) t))
					 (arch--parse-upgrade-lines upgrade-out))
				'(hash-table :test equal))))
                         (list nil (arch-mcp--os-list-result backend filter query limit
                                                             pkgs foreign-ht upgrade-ht)))
                     (error (list (error-message-string err) nil))))))))
      ("apt"
       (let* ((all-p (equal filter "all"))
              (specs (delq nil
                           (list (cons 'installed
                                       '("dpkg-query" "--show"
                                         "--showformat=${db:Status-Status}\t${binary:Package}\t${Version}\t${binary:Summary}\t${Depends}, ${Pre-Depends}\n"))
                                 (when all-p
                                   (cons 'avail '("apt-cache" "dumpavail")))
                                 (cons 'upgrades '("apt-get" "--simulate" "dist-upgrade"))
                                 (cons 'arch '("dpkg" "--print-architecture"))))))
         (arch-mcp--run-async-map
          specs host
          (lambda (res)
            (apply done
                   (condition-case err
                       (let* ((inst-entry (cdr (assq 'installed res)))
			      (_ (unless (and (integerp (car inst-entry)) (zerop (car inst-entry)))
				   (error "Debian query failed: dpkg-query (exit %s)" (car inst-entry))))
			      (installed (arch-debian--parse-installed (cdr inst-entry)))
			      (pkgs (if all-p
					(let ((inst-ht (map-into
							(seq-map (lambda (p) (cons (arch-pkg-name p) p))
								 installed)
							'(hash-table :test equal)))
					      (avail-ht (make-hash-table :test #'equal))
					      (avail-out (or (cddr (assq 'avail res)) "")))
					  (seq-do
					   (lambda (md)
					     (when-let* ((name (plist-get md 'name)))
                                               (setf (map-elt avail-ht name)
						     (or (map-elt inst-ht name)
							 (arch-pkg--make
							  :name name :repo "apt"
							  :version (plist-get md 'version)
							  :description (plist-get md 'description))))))
					   (arch-debian--parse-control avail-out))
					  (map-do (lambda (name pkg) (setf (map-elt avail-ht name) pkg))
						  inst-ht)
					  (map-values avail-ht))
				      installed))
			      (raw-upgrades (arch-debian--parse-dist-upgrade
					     (or (cddr (assq 'upgrades res)) "")))
			      (norm-names (arch-mcp--apt-normalize-upgrade-names
					   installed
					   (mapcar (lambda (r) (plist-get r :name)) raw-upgrades)
					   (cddr (assq 'arch res))))
			      (upgrade-ht (map-into
					   (seq-map (lambda (name) (cons name t)) norm-names)
					   '(hash-table :test equal)))
			      (foreign-ht (make-hash-table :test #'equal)))
                         (list nil (arch-mcp--os-list-result backend filter query limit
                                                             pkgs foreign-ht upgrade-ht)))
                     (error (list (error-message-string err) nil))))))))
      (_ (arch-mcp--query-worker backend host 'list (list filter query limit) done)))))

(defun arch-mcp--package-info-async (backend host pkg-name done)
  "Fetch info for PKG-NAME from BACKEND on HOST asynchronously via DONE."
  (let* ((bname (arch-backend-name backend))
         (finish (lambda (info)
                  (if info
                      (funcall done nil
                               (list :package pkg-name
                                     :backend bname
                                     :info (arch-mcp--normalize-info-plist info)))
                    (funcall done
                             (format "No package information found for %s (%s)"
                                     pkg-name bname)
                             nil)))))
    (pcase bname
      ((or "pacman" "yay")
       (let ((arch-host host))
         (arch--run-async
          (list "pacman" "--query" "--info" pkg-name)
          (lambda (code out)
            (if (and (integerp code) (zerop code)
                     (not (string-empty-p (string-trim (or out "")))))
                (funcall finish (arch--parse-info-output out))
              (let ((arch-host host))
                (arch--run-async
                 (list "pacman" "--sync" "--info" pkg-name)
                 (lambda (code2 out2)
                   (if (and (integerp code2) (zerop code2)
                            (not (string-empty-p (string-trim (or out2 "")))))
                       (funcall finish (arch--parse-info-output out2))
                     (funcall finish nil))))))))))
      ("apt"
       (let ((arch-host host))
         (arch--run-async
          (list "apt-cache" "--no-all-versions" "show" "--" pkg-name)
          (lambda (code out)
            (if (and (integerp code) (zerop code)
                     (not (string-empty-p (string-trim (or out "")))))
                (funcall finish (car (arch-debian--parse-control out)))
              (funcall finish nil))))))
      (_ (arch-mcp--query-worker backend host 'info (list pkg-name) done)))))

(mcpkit-register-tool 'arch_elp_upgrade 'arch
  :async t
  :description "Upgrade installed Emacs packages asynchronously. Name them in packages, or set all to upgrade everything with a newer archive version; archives refresh asynchronously at most once and up-to-date packages are skipped. reinstall forces reinstallation. Always dispatches in the background and returns immediately."
  :input-schema '(:type "object"
                  :properties (:packages (:type "array" :items (:type "string")
                                          :description "Packages to upgrade")
                               :all (:type "boolean"
                                     :description "Upgrade every upgradable package (default when packages is omitted)")
                               :refresh (:type "boolean" :description "Refresh package archives first")
                               :reinstall (:type "boolean" :description "Reinstall named packages even if current")
                               :async (:type "boolean" :description "Deprecated; upgrades always run asynchronously")
                               :pool_size (:type "integer" :description "Worker pool size for async (default 4)"))
                  :required [])
  (let* ((packages (arch-mcp--list (plist-get args :packages)))
         (all (or (arch-mcp--true args :all) (null packages)))
         (refresh (arch-mcp--true args :refresh))
         (reinstall (arch-mcp--true args :reinstall))
         (pool-size (plist-get args :pool_size)))
    (arch-mcp--defer
     (lambda ()
       (arch-mcp--with-headless-prompts
         (arch-elp-ops-upgrade :packages packages
                                :all all
                                :refresh refresh
                                :reinstall reinstall
                                :async t
                                :pool-size pool-size)))
     done)))

(mcpkit-register-tool-alias "elpaish_upgrade" "arch__arch_elp_upgrade")

(mcpkit-register-tool 'arch_elp_install 'arch
  :async t
  :description "Install missing Emacs ELPA packages asynchronously via arch-elp-bootstrap. Pass packages to install specific names, or omit to install configured bootstrap packages. Always dispatches in the background without blocking."
  :input-schema '(:type "object"
                  :properties (:packages (:type "array" :items (:type "string")
                                          :description "Package names to install (defaults to configured catalog)")
                               :refresh (:type "boolean" :description "Refresh package-archive-contents first")
                               :async (:type "boolean" :description "Deprecated; installs always run asynchronously"))
                  :required [])
  (let* ((pkg-names (arch-mcp--list (plist-get args :packages)))
         (targets (or (mapcar #'intern pkg-names) arch-elp-packages-list))
         (refresh (arch-mcp--true args :refresh)))
    (unless targets
      (user-error "No packages provided and `arch-elp-packages-list' is empty"))
    (arch-mcp--defer
     (lambda ()
       (arch-mcp--with-headless-prompts
         (arch-elp-install-packages targets :refresh refresh :async t)
         (list :status "started"
               :packages (vconcat (mapcar #'symbol-name targets)))))
     done)))

(mcpkit-register-tool 'arch_elp_list 'arch
  :async t
  :description "List Emacs ELPA packages from the catalog with version, archive, status, dependency counts, and .elpaish-commit tracking metadata. Refreshes a cold archive cache asynchronously."
  :input-schema '(:type "object"
                  :properties (:filter (:type "string"
                                        :enum ["all" "installed" "upgradeable" "tracked" "zero-dependencies" "zero-dependents"]
                                        :description "Package filter (default all)")
                               :query (:type "string" :description "Case-insensitive substring filter on name or summary")
                               :limit (:type "integer" :description "Maximum results to return (default 100, max 500)"))
                  :required [])
  (let* ((filter (or (plist-get args :filter) "all"))
         (query (when-let* ((q (plist-get args :query)))
                  (unless (string-empty-p (string-trim q)) (downcase (string-trim q)))))
         (limit (min 500 (max 1 (or (plist-get args :limit) 100)))))
    (arch-mcp--ensure-elpa-initialized-async
     (lambda (init-err)
       (if init-err
           (funcall done init-err nil)
         (condition-case err
             (cl-letf (((symbol-function 'arch-elp--ensure-initialized) #'ignore))
               (let* ((need-graph (member filter '("zero-dependencies" "zero-dependents")))
                      (depgraph (when need-graph (arch-elp-depgraph t)))
                      (matches nil))
                 (dolist (name (arch-elp--all-names))
                   (let ((pkg (arch-elp--pkg-for-name name)))
                     (when (and (arch-mcp--elpa-filter-match-p filter pkg depgraph)
                                (or (null query)
                                    (string-match-p (regexp-quote query) (downcase (symbol-name name)))
                                    (string-match-p (regexp-quote query) (downcase (arch-elp-pkg-summary pkg)))))
                       (push pkg matches))))
                 (setq matches (nreverse matches))
                 (let ((total (length matches))
                       (slice (seq-take matches limit)))
                   (funcall done nil
                            (list :total total
                                  :returned (length slice)
                                  :packages (vconcat (mapcar (lambda (p)
                                                               (arch-mcp--elpa-pkg-plist p depgraph))
                                                             slice)))))))
           (error (funcall done (error-message-string err) nil))))))))

(mcpkit-register-tool 'arch_elp_package_info 'arch
  :async t
  :description "Inspect metadata, installed directory, dependencies, reverse dependencies, and .elpaish-commit tracking info for an ELPA package. Refreshes a cold archive cache asynchronously."
  :input-schema '(:type "object"
                  :properties (:package (:type "string" :description "ELPA package name"))
                  :required ["package"])
  (let ((pkg-str (plist-get args :package)))
    (unless (and (stringp pkg-str) (not (string-empty-p (string-trim pkg-str))))
      (user-error "Package name is required"))
    (arch-mcp--ensure-elpa-initialized-async
     (lambda (init-err)
       (if init-err
           (funcall done init-err nil)
         (condition-case err
             (cl-letf (((symbol-function 'arch-elp--ensure-initialized) #'ignore))
               (let* ((sym (intern (string-trim pkg-str)))
                      (installed (arch-elp--installed-desc sym))
                      (available (arch-elp--available-desc sym))
                      (pkg (arch-elp--pkg-for-name sym))
                      (graph (arch-elp-depgraph t))
                      (deps (when installed (arch-depgraph-dependencies graph sym)))
                      (dependents (when installed (arch-depgraph-dependents graph sym)))
                      (commit-info (arch-elp--read-installed-commit sym)))
                 (unless (or installed available (package-built-in-p sym))
                   (user-error "Unknown ELPA package: %s" pkg-str))
                 (funcall done nil
                          (list :package (symbol-name sym)
                                :version (arch-elp-pkg-version pkg)
                                :available_version (if available
                                                       (package-version-join (package-desc-version available))
                                                     "")
                                :archive (arch-elp-pkg-archive pkg)
                                :summary (arch-elp-pkg-summary pkg)
                                :installed (arch-mcp--bool-json installed)
                                :upgradeable (arch-mcp--bool-json (arch-elp-pkg-upgradeable-p pkg))
                                :built_in (arch-mcp--bool-json (arch-elp-pkg-built-in-p pkg))
                                :directory (if (and installed (fboundp 'package-desc-dir) (package-desc-dir installed))
                                               (package-desc-dir installed)
                                             "")
                                :commit (or (plist-get commit-info :commit) "")
                                :stream (if-let* ((st (plist-get commit-info :stream))) (format "%s" st) "")
                                :in_install_list (arch-mcp--bool-json (memq sym arch-elp-packages-list))
                                :in_upgrade_list (arch-mcp--bool-json (memq sym arch-elp-upgrade-packages-list))
                                :dependencies (vconcat (mapcar #'symbol-name deps))
                                :dependents (vconcat (mapcar #'symbol-name dependents))))))
           (error (funcall done (error-message-string err) nil))))))))

(mcpkit-register-tool 'arch_elp_clean_stale 'arch
  :async t
  :description "Find or remove older duplicate package version directories under package-user-dir asynchronously in a batch subprocess. dry_run defaults to true; set dry_run=false to delete stale duplicates."
  :input-schema '(:type "object"
                  :properties (:dry_run (:type "boolean"
                                         :description "When true (default), only report stale entries without deleting"))
                  :required [])
  (unless (and (boundp 'package-user-dir)
               (stringp package-user-dir)
               (file-directory-p package-user-dir))
    (user-error "Package directory %s does not exist" package-user-dir))
  (let* ((elpa-dir package-user-dir)
         (dry-run (if (plist-member args :dry_run)
                      (eq (plist-get args :dry_run) t)
                    t))
         (stdout-buf (generate-new-buffer " *arch-mcp-clean-stale*"))
         (stderr-buf (generate-new-buffer " *arch-mcp-clean-stale-err*")))
    (make-process
     :name "arch-mcp-clean-stale"
     :buffer stdout-buf
     :stderr stderr-buf
     :command (arch-mcp--clean-stale-command elpa-dir dry-run)
     :connection-type 'pipe
     :noquery t
     :sentinel
     (lambda (proc _event)
       (when (memq (process-status proc) '(exit signal))
         (let ((code (process-exit-status proc))
               (out (if (buffer-live-p stdout-buf)
                        (with-current-buffer stdout-buf (buffer-string))
                      ""))
               (err-out (if (buffer-live-p stderr-buf)
                            (with-current-buffer stderr-buf (string-trim (buffer-string)))
                          "")))
           (when (buffer-live-p stdout-buf) (kill-buffer stdout-buf))
           (when (buffer-live-p stderr-buf) (kill-buffer stderr-buf))
           (if (not (zerop code))
               (funcall done
                        (format "clean_stale subprocess failed (exit %s)%s"
                                code (if (string-empty-p err-out) "" (concat ": " err-out)))
                        nil)
             (condition-case parse-err
                 (let ((result (car (read-from-string out))))
                   (when (and (eq (plist-get result :dry_run) :json-false)
                              (> (or (plist-get result :deleted_count) 0) 0))
                     (arch-elp-schedule-quickstart-refresh))
                   (funcall done nil result))
               (error (funcall done (error-message-string parse-err) nil))))))))))

(mcpkit-register-tool 'arch_elp_refresh_quickstart 'arch
  :async t
  :description "Synchronize package load paths, reactivate loaded packages, and regenerate the optimized package-quickstart file asynchronously."
  :input-schema '(:type "object"
                  :properties (:force (:type "boolean"
                                       :description "Regenerate even when quickstart does not appear stale"))
                  :required [])
  (let* ((force (arch-mcp--true args :force))
         (finished nil)
         (finish (lambda (err refreshed)
                   (unless finished
                     (setq finished t)
                     (let ((res (unless err
                                  (list :status "ok"
                                        :refreshed (arch-mcp--bool-json refreshed)
                                        :quickstart_file (or (bound-and-true-p package-quickstart-file) "")))))
                       (arch-mcp--defer-done done err res))))))
    (if noninteractive
        (run-at-time 0 nil
                     (lambda ()
                       (condition-case err
                           (arch-mcp--with-headless-prompts
                             (arch-elp-refresh-package-quickstart-async force finish))
                         (error (funcall finish (error-message-string err) nil)))))
      (arch-mcp--with-headless-prompts
        (arch-elp-refresh-package-quickstart-async force finish)))))

(mcpkit-register-tool 'arch_list_packages 'arch
  :async t
  :description "Read-only asynchronous query of system packages using an arch.el backend (e.g. pacman, yay, apt)."
  :input-schema '(:type "object"
                  :properties (:filter (:type "string"
                                        :enum ["installed" "all" "foreign" "updates"]
                                        :description "Filter packages (default installed)")
                               :query (:type "string" :description "Case-insensitive substring filter")
                               :backend (:type "string" :description "Backend name (default arch-default-backend)")
                               :host (:type "string" :description "Optional TRAMP directory for remote inspection")
                               :limit (:type "integer" :description "Maximum entries to return (default 100, max 500)"))
                  :required [])
  (let* ((host (let ((h (plist-get args :host)))
                 (unless (or (null h) (string-empty-p h)) h)))
         (backend (arch-mcp--resolve-backend (plist-get args :backend)))
         (filter (or (plist-get args :filter) "installed"))
         (query (when-let* ((q (plist-get args :query)))
                  (unless (string-empty-p (string-trim q)) (downcase (string-trim q)))))
         (limit (min 500 (max 1 (or (plist-get args :limit) 100)))))
    (unless (member filter '("installed" "all" "foreign" "updates"))
      (user-error "Unknown filter %S" filter))
    (arch-mcp--list-packages-async backend host filter query limit done)))

(mcpkit-register-tool 'arch_package_info 'arch
  :async t
  :description "Fetch detailed system package information asynchronously via an arch.el backend."
  :input-schema '(:type "object"
                  :properties (:package (:type "string" :description "System package name")
                               :backend (:type "string" :description "Backend name (default arch-default-backend)")
                               :host (:type "string" :description "Optional TRAMP directory"))
                  :required ["package"])
  (let ((pkg-str (plist-get args :package)))
    (unless (and (stringp pkg-str) (not (string-empty-p (string-trim pkg-str))))
      (user-error "Package name is required"))
    (let* ((host (let ((h (plist-get args :host)))
                   (unless (or (null h) (string-empty-p h)) h)))
           (backend (arch-mcp--resolve-backend (plist-get args :backend))))
      (arch-mcp--package-info-async backend host (string-trim pkg-str) done))))

;;;###autoload
(defun arch-mcp-start (&optional port)
  "Start or merge the `arch' MCP service on PORT.
When PORT is nil and a shared `mcpkit' server is active, attach to it;
otherwise listen on PORT or `arch-mcp-port'."
  (interactive "P")
  (if (and (null port) (fboundp 'mcpkit-active-port) (mcpkit-active-port))
      (mcpkit-start-service 'arch :on-collision 'namespace)
    (mcpkit-start-service 'arch :port (or port arch-mcp-port)
                          :on-collision 'namespace)))

;;;###autoload
(defun arch-mcp-provider ()
  "Register and return the Arch MCP service name."
  (unless (mcpkit-get-service 'arch)
    (mcpkit-register-service arch-mcp-service))
  '(arch))

;;;###autoload (add-hook 'mcpkit-provider-functions #'arch-mcp-provider)

(provide 'arch-mcp)

;; Local Variables:
;; package-lint-main-file: "arch.el"
;; End:
;;; arch-mcp.el ends here
