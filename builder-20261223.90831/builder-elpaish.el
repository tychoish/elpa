;;; builder-elpaish.el --- MCP tools for ELPAish, hosted by builder -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, package, elpa, mcp

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Registers the `elpaish' MCP service over `elpaish-ops':
;;
;; - `elpaish_status': per-recipe commit delta against the last build.
;; - `elpaish_rebuild': rebuild archives (one, all, or only those behind).
;; - `elpaish_workflow_dispatch': dispatch the repository's GitHub workflow.
;; - `elpaish_recipe': format an `elpaish-register-package' form.
;;
;; Legacy calls to `elpaish_upgrade' are redirected via `mcpkit-tool-aliases'
;; to `arch__arch_elp_upgrade' (hosted by `arch-mcp').
;;
;; ELPAish is an optional dependency: nothing here loads it until a tool is
;; called, and the tools register only when `elpaish-ops' is installed.
;; `builder-mcp' requires this file, so it loads with the rest of the
;; builder service.  Building, linting and testing a package are `builder'
;; tools (`elisp_preflight', `builder_run_tests', `builder_package_build').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'mcpkit)

(defvar elpaish-ops-workflow)
(defvar elpaish-github-repo-slug)
(declare-function builder-emacs-conf--fast-batch-eval-async "builder-isolate-elisp")
(declare-function elpaish-ops-status "elpaish-ops")
(declare-function elpaish-ops-rebuild "elpaish-ops")
(declare-function elpaish-ops-workflow-run "elpaish-ops")
(declare-function elpaish-ops-recipe-snippet "elpaish-ops")
(declare-function elpaish-ops--magit-dash-workflow-p "elpaish-ops")
(declare-function magit-dash-gh-workflow-run "magit-dash-gh-actions")

(defun builder-elpaish--require-ops ()
  "Load `elpaish-ops', signalling a clear error when ELPAish is missing."
  (unless (require 'elpaish-ops nil t)
    (user-error "ELPAish (elpaish-ops) is not installed")))

(defun builder-elpaish--config-bindings ()
  "Return `let' bindings for serializable ELPAish configuration variables."
  (let (bindings)
    (seq-do (lambda (sym)
              (when (boundp sym)
                (push (list sym (list 'quote (symbol-value sym))) bindings)))
            '(elpaish-output-dir
              elpaish-work-dir
              elpaish-packages-files
              elpaish-recipe-local-search-dirs
              elpaish-sign-packages
              elpaish-gpg-key
              elpaish-gpg-passphrase
              elpaish-release-mode
              elpaish-run-preflight
              elpaish-generate-info-manuals
              elpaish-default-branch
              elpaish-github-repo-slug
              elpaish-streams
              elpaish-stream-definitions
              elpaish-bootstrap-packages
              elpaish-parallel-jobs
              elpaish-ops-github-owner
              elpaish-ops-workflow))
    (nreverse bindings)))

(defun builder-elpaish--run-batch-async (form done)
  "Evaluate FORM in an async batch subprocess and invoke DONE."
  (require 'builder-isolate-elisp)
  (let ((cancelled nil)
        (proc nil))
    (when (fboundp 'mcpkit-on-cancel)
      (mcpkit-on-cancel
       (lambda ()
         (setq cancelled t)
         (when (process-live-p proc)
           (kill-process proc)))))
    (unless cancelled
      (setq proc
            (builder-emacs-conf--fast-batch-eval-async
             form
             (lambda (result)
               (unless cancelled
                 (if (and (listp result)
                          (eq (plist-get result :mcp-error) t))
                     (funcall done (plist-get result :error) nil)
                   (funcall done nil result)))))))))

(defun builder-elpaish--gh-async (gh-args workflow repo ref done)
  "Run the gh CLI asynchronously with GH-ARGS and invoke DONE.
WORKFLOW, REPO, and REF populate the response plist."
  (if (not (executable-find "gh"))
      (funcall done nil
               (list :status "error"
                     :error "Neither magit-dash nor the gh CLI is available"))
    (let* ((buf (generate-new-buffer " *elpaish-gh*"))
           (finished nil)
           (proc nil)
           (timer nil)
           (finish
            (lambda (payload)
              (unless finished
                (setq finished t)
                (when timer
                  (cancel-timer timer)
                  (setq timer nil))
                (when (buffer-live-p buf)
                  (kill-buffer buf))
                (funcall done nil payload)))))
      (when (fboundp 'mcpkit-on-cancel)
        (mcpkit-on-cancel
         (lambda ()
           (unless finished
             (setq finished t)
             (when timer
               (cancel-timer timer)
               (setq timer nil))
             (when (process-live-p proc)
               (kill-process proc))
             (when (buffer-live-p buf)
               (kill-buffer buf))))))
      (condition-case err
          (progn
            (setq proc
                  (make-process
                   :name "elpaish-gh"
                   :buffer buf
                   :noquery t
                   :connection-type 'pipe
                   :command (cons "gh" gh-args)
                   :sentinel
                   (lambda (p _event)
                     (when (memq (process-status p) '(exit signal))
                       (let ((exit (process-exit-status p))
                             (output (if (buffer-live-p buf)
                                         (with-current-buffer buf
                                           (string-trim (buffer-string)))
                                       "")))
                         (funcall
                          finish
                          (if (zerop exit)
                              (list :status "ok" :method "gh-cli"
                                    :workflow workflow :repo repo :ref ref)
                            (list :status "error" :method "gh-cli"
                                  :exit_code exit :error output))))))))
            (setq timer
                  (run-with-timer
                   30 nil
                   (lambda ()
                     (when (process-live-p proc)
                       (kill-process proc))
                     (funcall finish
                              (list :status "error" :method "gh-cli"
                                    :error "gh workflow run timed out after 30 seconds"))))))
        (error
         (funcall finish
                  (list :status "error" :method "gh-cli"
                        :error (error-message-string err))))))))

(defun builder-elpaish--list (value)
  "Return JSON array VALUE (vector or list) as a list, or nil."
  (cond ((vectorp value) (append value nil))
        ((listp value) value)))

(defun builder-elpaish--true (args key)
  "Return non-nil when ARGS has boolean KEY set to JSON true."
  (eq (plist-get args key) t))

(defcustom builder-elpaish-port 8768
  "Default TCP port for the elpaish MCP service."
  :type 'integer
  :group 'builder)

(defvar builder-elpaish-service nil
  "The `elpaish' `mcpkit-service', or nil when ELPAish is not installed.")

(when (locate-library "elpaish-ops")
  (setq builder-elpaish-service
        (or (mcpkit-get-service 'elpaish)
            (mcpkit-define-service 'elpaish
              :port builder-elpaish-port
              :description "ELPAish status, rebuild and recipe tools")))

  (when (fboundp 'mcpkit-register-tool-alias)
    (mcpkit-register-tool-alias "elpaish_upgrade" "arch__arch_elp_upgrade"))

  (mcpkit-register-tool 'elpaish_status 'elpaish
    :description "Report, per registered ELPAish recipe, how many commits its git HEAD is ahead of the last build (delta, behind). Local only: never clones or fetches, so a recipe without a checkout is reported as uncloned. Use behind_only to list just the packages needing a rebuild."
    :input-schema '(:type "object"
                    :properties (:packages (:type "array" :items (:type "string")
                                            :description "Limit the report to these package names")
                                 :behind_only (:type "boolean"
                                               :description "Return only packages behind git HEAD"))
                    :required [])
    :async t
    (builder-elpaish--require-ops)
    (let ((pkgs (builder-elpaish--list (plist-get args :packages)))
          (behind-only (builder-elpaish--true args :behind_only))
          (bindings (builder-elpaish--config-bindings)))
      (builder-elpaish--run-batch-async
       `(condition-case err
            (let ,bindings
              (require 'elpaish-ops)
              (elpaish-ops-status :packages ',pkgs :behind-only ,behind-only))
          (error (list :mcp-error t :error (error-message-string err))))
       done)))

  (mcpkit-register-tool 'elpaish_rebuild 'elpaish
    :description "Rebuild ELPAish package archives locally (archive-contents, checksums, signatures). Rebuilds one package, only the packages behind git HEAD, or everything when neither package nor behind_only is given."
    :input-schema '(:type "object"
                    :properties (:package (:type "string" :description "Package to rebuild; omit or \"all\" for every package")
                                 :stream (:type "string"
                                          :description "Release stream (e.g. snapshot, stable, staging, eaf, or all; default snapshot)")
                                 :behind_only (:type "boolean"
                                               :description "Rebuild only packages that have commits ahead of the archive"))
                    :required [])
    :async t
    (builder-elpaish--require-ops)
    (let ((pkg (plist-get args :package))
          (stream (intern (or (plist-get args :stream) "snapshot")))
          (behind-only (builder-elpaish--true args :behind_only))
          (bindings (builder-elpaish--config-bindings)))
      (builder-elpaish--run-batch-async
       `(condition-case err
            (let ,bindings
              (require 'elpaish-ops)
              (elpaish-ops-rebuild :package ,pkg
                                   :stream ',stream
                                   :behind-only ,behind-only))
          (error (list :mcp-error t :error (error-message-string err))))
       done)))

  (mcpkit-register-tool 'elpaish_workflow_dispatch 'elpaish
    :description "Dispatch a GitHub Actions workflow of the ELPAish repository (default pages.yml on elpaish-github-repo-slug), via magit-dash or the gh CLI."
    :input-schema '(:type "object"
                    :properties (:workflow (:type "string" :description "Workflow filename or name (default pages.yml)")
                                 :repo (:type "string" :description "owner/repo slug (default the ELPAish repository)")
                                 :ref (:type "string" :description "Git ref (default main)"))
                    :required [])
    :async t
    (builder-elpaish--require-ops)
    (let ((workflow (or (plist-get args :workflow)
                        (and (boundp 'elpaish-ops-workflow) elpaish-ops-workflow)
                        "pages.yml"))
          (repo (or (plist-get args :repo)
                    (and (boundp 'elpaish-github-repo-slug) elpaish-github-repo-slug)))
          (ref (or (plist-get args :ref) "main")))
      (unless repo
        (user-error "Repository slug is required"))
      (if (and (fboundp 'elpaish-ops--magit-dash-workflow-p)
               (elpaish-ops--magit-dash-workflow-p))
          (progn
            (magit-dash-gh-workflow-run workflow repo ref nil nil)
            (funcall done nil
                     (list :status "ok" :method "magit-dash"
                           :workflow workflow :repo repo :ref ref)))
        (builder-elpaish--gh-async
         (list "workflow" "run" workflow "--ref" ref "-R" repo)
         workflow repo ref done))))

  (mcpkit-register-tool 'elpaish_recipe 'elpaish
    :description "Format the elpaish-register-package form that registers a package, for pasting into packages.el."
    :input-schema '(:type "object"
                    :properties (:package (:type "string" :description "Package name")
                                 :summary (:type "string" :description "One-line description")
                                 :requires (:type "array" :items (:type "string")
                                            :description "Package dependencies")
                                 :keywords (:type "array" :items (:type "string")
                                            :description "Package keywords")
                                 :url (:type "string" :description "Repository URL (default GitHub owner/package)")
                                 :owner (:type "string" :description "GitHub owner for the default URL"))
                    :required ["package"])
    (builder-elpaish--require-ops)
    (let ((pkg (plist-get args :package)))
      (unless (and (stringp pkg) (not (string-empty-p pkg)))
        (user-error "Package is required"))
      (list :snippet (elpaish-ops-recipe-snippet
                      pkg
                      :summary (plist-get args :summary)
                      :requires (mapcar #'intern (builder-elpaish--list (plist-get args :requires)))
                      :keywords (builder-elpaish--list (plist-get args :keywords))
                      :url (plist-get args :url)
                      :owner (plist-get args :owner))))))

;;;###autoload
(defun builder-elpaish-start (&optional port)
  "Start or merge the `elpaish' MCP service on PORT.
When PORT is nil and a shared server is already active, attach to it;
otherwise fall back to `builder-elpaish-port'."
  (interactive "P")
  (unless builder-elpaish-service
    (user-error "ELPAish (elpaish-ops) is not installed"))
  (if (and (null port) (fboundp 'mcpkit-active-port) (mcpkit-active-port))
      (mcpkit-start-service 'elpaish)
    (mcpkit-start-service 'elpaish :port (or port builder-elpaish-port))))

;;;###autoload
(defun builder-elpaish-provider ()
  "Return the ELPAish service name when that integration is available."
  (when builder-elpaish-service
    (unless (mcpkit-get-service 'elpaish)
      (mcpkit-register-service builder-elpaish-service))
    '(elpaish)))

;;;###autoload (add-hook 'mcpkit-provider-functions #'builder-elpaish-provider)

(provide 'builder-elpaish)
;;; builder-elpaish.el ends here
