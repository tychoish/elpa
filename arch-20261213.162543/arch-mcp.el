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
;; - `arch_elpa_upgrade': upgrade/reinstall ELPA packages (`elpaish_upgrade' alias).
;; - `arch_elpa_install': install configured or named ELPA packages.
;; - `arch_elpa_list': list/filter ELPA packages, versions, and tracking state.
;; - `arch_elpa_package_info': inspect metadata, dependencies, and commit tracking.
;; - `arch_elpa_clean_stale': find or remove stale duplicate package directories.
;; - `arch_elpa_refresh_quickstart': regenerate and optimize `package-quickstart'.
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
(require 'arch-elpa)
(require 'arch-elpa-bootstrap)

(declare-function arch-debian--register "arch-debian")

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
  "Serialize `arch-elpa-pkg' PKG into a JSON-ready plist.
DEPGRAPH is used when present to include dependency counts."
  (let* ((sym (arch-elpa-pkg-name pkg))
         (commit-info (arch-elpa--read-installed-commit sym))
         (deps (when depgraph (arch-depgraph-dependencies depgraph sym)))
         (dependents (when depgraph (arch-depgraph-dependents depgraph sym))))
    (list :name (symbol-name sym)
          :version (arch-elpa-pkg-version pkg)
          :archive (arch-elpa-pkg-archive pkg)
          :summary (arch-elpa-pkg-summary pkg)
          :installed (arch-mcp--bool-json (arch-elpa-pkg-installed-p pkg))
          :upgradeable (arch-mcp--bool-json (arch-elpa-pkg-upgradeable-p pkg))
          :built_in (arch-mcp--bool-json (arch-elpa-pkg-built-in-p pkg))
          :tracked (arch-mcp--bool-json commit-info)
          :commit (or (plist-get commit-info :commit) "")
          :stream (if-let* ((st (plist-get commit-info :stream)))
                      (format "%s" st)
                    "")
          :in_install_list (arch-mcp--bool-json (memq sym arch-elpa-packages-list))
          :in_upgrade_list (arch-mcp--bool-json (memq sym arch-elpa-upgrade-packages-list))
          :dependencies_count (length deps)
          :dependents_count (length dependents))))

(defun arch-mcp--elpa-filter-match-p (filter pkg depgraph)
  "Return non-nil if ELPA PKG matches FILTER using DEPGRAPH."
  (let ((sym (arch-elpa-pkg-name pkg)))
    (pcase (or filter "all")
      ("all" t)
      ("installed" (arch-elpa-pkg-installed-p pkg))
      ("upgradeable" (arch-elpa-pkg-upgradeable-p pkg))
      ("tracked" (not (null (arch-elpa--read-installed-commit sym))))
      ("zero-dependencies"
       (and (arch-elpa-pkg-installed-p pkg)
            depgraph
            (null (arch-depgraph-dependencies depgraph sym))))
      ("zero-dependents"
       (and (arch-elpa-pkg-installed-p pkg)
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

(mcpkit-register-tool 'arch_elpa_upgrade 'arch
  :description "Upgrade installed Emacs packages. Name them in packages, or set all to upgrade everything with a newer archive version; archives refresh at most once and up-to-date packages are skipped. reinstall forces reinstallation. async runs in a background runner and returns immediately."
  :input-schema '(:type "object"
                  :properties (:packages (:type "array" :items (:type "string")
                                          :description "Packages to upgrade")
                               :all (:type "boolean"
                                     :description "Upgrade every upgradable package (default when packages is omitted)")
                               :refresh (:type "boolean" :description "Refresh package archives first")
                               :reinstall (:type "boolean" :description "Reinstall named packages even if current")
                               :async (:type "boolean" :description "Run asynchronously and return immediately")
                               :pool_size (:type "integer" :description "Worker pool size for async (default 4)"))
                  :required [])
  (arch-mcp--with-headless-prompts
    (let ((packages (arch-mcp--list (plist-get args :packages))))
      (arch-elpa-ops-upgrade :packages packages
                             :all (or (arch-mcp--true args :all) (null packages))
                             :refresh (arch-mcp--true args :refresh)
                             :reinstall (arch-mcp--true args :reinstall)
                             :async (arch-mcp--true args :async)
                             :pool-size (plist-get args :pool_size)))))

(mcpkit-register-tool-alias "elpaish_upgrade" "arch__arch_elpa_upgrade")

(mcpkit-register-tool 'arch_elpa_install 'arch
  :description "Install missing Emacs ELPA packages via arch-elpa-bootstrap. Pass packages to install specific names, or omit to install configured bootstrap packages."
  :input-schema '(:type "object"
                  :properties (:packages (:type "array" :items (:type "string")
                                          :description "Package names to install (defaults to configured catalog)")
                               :refresh (:type "boolean" :description "Refresh package-archive-contents first")
                               :async (:type "boolean" :description "Run asynchronously without blocking"))
                  :required [])
  (arch-mcp--with-headless-prompts
    (let* ((pkg-names (arch-mcp--list (plist-get args :packages)))
           (targets (or (mapcar #'intern pkg-names) arch-elpa-packages-list))
           (refresh (arch-mcp--true args :refresh))
           (async (arch-mcp--true args :async)))
      (unless targets
        (user-error "No packages provided and `arch-elpa-packages-list' is empty"))
      (if async
          (progn
            (arch-elpa-install-packages targets :refresh refresh :async t)
            (list :status "started"
                  :packages (vconcat (mapcar #'symbol-name targets))))
        (let ((results (arch-elpa-install-packages targets :refresh refresh :sync t)))
          (list :status "ok"
                :packages (vconcat (mapcar (lambda (r)
                                             (list :package (symbol-name (plist-get r :package))
                                                   :status (substring (symbol-name (plist-get r :status)) 1)
                                                   :from (or (plist-get r :from) "")
                                                   :to (or (plist-get r :to) "")
                                                   :error (or (plist-get r :error) "")))
                                           results))))))))

(mcpkit-register-tool 'arch_elpa_list 'arch
  :description "List Emacs ELPA packages from the catalog with version, archive, status, dependency counts, and .elpaish-commit tracking metadata."
  :input-schema '(:type "object"
                  :properties (:filter (:type "string"
                                        :enum ["all" "installed" "upgradeable" "tracked" "zero-dependencies" "zero-dependents"]
                                        :description "Package filter (default all)")
                               :query (:type "string" :description "Case-insensitive substring filter on name or summary")
                               :limit (:type "integer" :description "Maximum results to return (default 100, max 500)"))
                  :required [])
  (arch-elpa--ensure-initialized)
  (let* ((filter (or (plist-get args :filter) "all"))
         (query (when-let* ((q (plist-get args :query)))
                  (unless (string-empty-p (string-trim q)) (downcase (string-trim q)))))
         (limit (min 500 (max 1 (or (plist-get args :limit) 100))))
         (need-graph (member filter '("zero-dependencies" "zero-dependents")))
         (depgraph (when need-graph (arch-elpa-depgraph t)))
         (matches nil))
    (dolist (name (arch-elpa--all-names))
      (let ((pkg (arch-elpa--pkg-for-name name)))
        (when (and (arch-mcp--elpa-filter-match-p filter pkg depgraph)
                   (or (null query)
                       (string-match-p (regexp-quote query) (downcase (symbol-name name)))
                       (string-match-p (regexp-quote query) (downcase (arch-elpa-pkg-summary pkg)))))
          (push pkg matches))))
    (setq matches (nreverse matches))
    (let ((total (length matches))
          (slice (seq-take matches limit)))
      (list :total total
            :returned (length slice)
            :packages (vconcat (mapcar (lambda (p) (arch-mcp--elpa-pkg-plist p depgraph)) slice))))))

(mcpkit-register-tool 'arch_elpa_package_info 'arch
  :description "Inspect metadata, installed directory, dependencies, reverse dependencies, and .elpaish-commit tracking info for an ELPA package."
  :input-schema '(:type "object"
                  :properties (:package (:type "string" :description "ELPA package name"))
                  :required ["package"])
  (let ((pkg-str (plist-get args :package)))
    (unless (and (stringp pkg-str) (not (string-empty-p (string-trim pkg-str))))
      (user-error "Package name is required"))
    (arch-elpa--ensure-initialized)
    (let* ((sym (intern (string-trim pkg-str)))
           (installed (arch-elpa--installed-desc sym))
           (available (arch-elpa--available-desc sym))
           (pkg (arch-elpa--pkg-for-name sym))
           (graph (arch-elpa-depgraph t))
           (deps (when installed (arch-depgraph-dependencies graph sym)))
           (dependents (when installed (arch-depgraph-dependents graph sym)))
           (commit-info (arch-elpa--read-installed-commit sym)))
      (unless (or installed available (package-built-in-p sym))
        (user-error "Unknown ELPA package: %s" pkg-str))
      (list :package (symbol-name sym)
            :version (arch-elpa-pkg-version pkg)
            :available_version (if available
                                   (package-version-join (package-desc-version available))
                                 "")
            :archive (arch-elpa-pkg-archive pkg)
            :summary (arch-elpa-pkg-summary pkg)
            :installed (arch-mcp--bool-json installed)
            :upgradeable (arch-mcp--bool-json (arch-elpa-pkg-upgradeable-p pkg))
            :built_in (arch-mcp--bool-json (arch-elpa-pkg-built-in-p pkg))
            :directory (if (and installed (fboundp 'package-desc-dir) (package-desc-dir installed))
                           (package-desc-dir installed)
                         "")
            :commit (or (plist-get commit-info :commit) "")
            :stream (if-let* ((st (plist-get commit-info :stream))) (format "%s" st) "")
            :in_install_list (arch-mcp--bool-json (memq sym arch-elpa-packages-list))
            :in_upgrade_list (arch-mcp--bool-json (memq sym arch-elpa-upgrade-packages-list))
            :dependencies (vconcat (mapcar #'symbol-name deps))
            :dependents (vconcat (mapcar #'symbol-name dependents))))))

(mcpkit-register-tool 'arch_elpa_clean_stale 'arch
  :description "Find or remove older duplicate package version directories under package-user-dir. dry_run defaults to true; set dry_run=false to delete stale duplicates."
  :input-schema '(:type "object"
                  :properties (:dry_run (:type "boolean"
                                         :description "When true (default), only report stale entries without deleting"))
                  :required [])
  (unless (and (boundp 'package-user-dir)
               (stringp package-user-dir)
               (file-directory-p package-user-dir))
    (user-error "Package directory %s does not exist" package-user-dir))
  (let* ((dry-run (if (plist-member args :dry_run)
                      (eq (plist-get args :dry_run) t)
                    t))
         (entries (arch-elpa--collect-stale-package-entries package-user-dir)))
    (if dry-run
        (list :dry_run t
              :stale_count (length entries)
              :stale_entries (vconcat (mapcar (lambda (item)
                                                (list :dir (plist-get item :dir)
                                                      :path (plist-get item :path)))
                                              entries)))
      (let ((deleted (arch-mcp--with-headless-prompts
                       (arch-elpa-clean-stale-packages t))))
        (list :dry_run :json-false
              :deleted_count deleted)))))

(mcpkit-register-tool 'arch_elpa_refresh_quickstart 'arch
  :description "Synchronize package load paths, reactivate loaded packages, and regenerate the optimized package-quickstart file."
  :input-schema '(:type "object"
                  :properties (:force (:type "boolean"
                                       :description "Regenerate even when quickstart does not appear stale"))
                  :required [])
  (arch-mcp--with-headless-prompts
    (let* ((force (arch-mcp--true args :force))
           (refreshed (arch-elpa-refresh-package-quickstart force)))
      (list :status "ok"
            :refreshed (arch-mcp--bool-json refreshed)
            :quickstart_file (or (bound-and-true-p package-quickstart-file) "")))))

(mcpkit-register-tool 'arch_list_packages 'arch
  :description "Read-only query of system packages using an arch.el backend (e.g. pacman, yay, apt)."
  :input-schema '(:type "object"
                  :properties (:filter (:type "string"
                                        :enum ["installed" "all" "foreign" "updates"]
                                        :description "Filter packages (default installed)")
                               :query (:type "string" :description "Case-insensitive substring filter")
                               :backend (:type "string" :description "Backend name (default arch-default-backend)")
                               :host (:type "string" :description "Optional TRAMP directory for remote inspection")
                               :limit (:type "integer" :description "Maximum entries to return (default 100, max 500)"))
                  :required [])
  (let* ((arch-host (let ((h (plist-get args :host)))
                      (unless (or (null h) (string-empty-p h)) h)))
         (backend (arch-mcp--resolve-backend (plist-get args :backend)))
         (filter (or (plist-get args :filter) "installed"))
         (query (when-let* ((q (plist-get args :query)))
                  (unless (string-empty-p (string-trim q)) (downcase (string-trim q)))))
         (limit (min 500 (max 1 (or (plist-get args :limit) 100))))
         (pkgs (if (and (equal filter "all") (arch-backend-list-all-fn backend))
                   (funcall (arch-backend-list-all-fn backend))
                 (funcall (arch-backend-list-fn backend))))
         (foreign-ht (when-let* ((fn (arch-backend-foreign-fn backend)))
                       (funcall fn)))
         (upgrade-ht (when (or (equal filter "updates")
                               (member filter '("installed" "all" "foreign")))
                       (when-let* ((fn (arch-backend-upgradeable-fn backend)))
                         (funcall fn))))
         (filtered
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

(mcpkit-register-tool 'arch_package_info 'arch
  :description "Fetch detailed system package information via an arch.el backend."
  :input-schema '(:type "object"
                  :properties (:package (:type "string" :description "System package name")
                               :backend (:type "string" :description "Backend name (default arch-default-backend)")
                               :host (:type "string" :description "Optional TRAMP directory"))
                  :required ["package"])
  (let ((pkg-str (plist-get args :package)))
    (unless (and (stringp pkg-str) (not (string-empty-p (string-trim pkg-str))))
      (user-error "Package name is required"))
    (let* ((arch-host (let ((h (plist-get args :host)))
                        (unless (or (null h) (string-empty-p h)) h)))
           (backend (arch-mcp--resolve-backend (plist-get args :backend)))
           (info-fn (arch-backend-info-fn backend))
           (info (and info-fn (funcall info-fn (string-trim pkg-str)))))
      (unless info
        (user-error "No package information found for %s (%s)"
                    pkg-str (arch-backend-name backend)))
      (list :package (string-trim pkg-str)
            :backend (arch-backend-name backend)
            :info (arch-mcp--normalize-info-plist info)))))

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
