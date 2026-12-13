;;; denote-workflow.el --- Denote workflow MCP service -*- lexical-binding: t; -*-

;;; Commentary:
;; Plan and tracker workflow tools for Denote notes.

;;; Code:

(require 'denote-mcp)

(declare-function mcpkit-set-service-enabled-predicate "mcpkit" (service predicate))

(defcustom denote-workflow-enabled t
  "Whether loading denote-workflow registers its MCP service."
  :type 'boolean
  :group 'denote-mcp)

(defcustom denote-mcp-executed-keyword "x"
  "Filetag applied to mark a plan note as executed/implemented."
  :type 'string
  :group 'denote-mcp)

(when denote-workflow-enabled
  (unless (mcpkit-get-service 'denote-workflow)
    (mcpkit-define-service 'denote-workflow
      :description "Denote plan and tracker workflows"))
  (when (fboundp 'mcpkit-set-service-enabled-predicate)
    (mcpkit-set-service-enabled-predicate
     (mcpkit-get-service 'denote-workflow) (lambda () denote-workflow-enabled))))

(defun denote-mcp--mark-executed (file)
  "Mark FILE executed: add the executed keyword, drop `done', set status."
  (let* ((kw denote-mcp-executed-keyword)
         (raw (denote-retrieve-filename-keywords-as-list file)))
    (if (and (member kw raw) (not (member "done" raw)))
        (list :path file :status "already_marked")
      (let* ((clean (seq-remove (lambda (k) (member k '("done" "x"))) raw))
             (new-kws (cons kw clean)))
        (denote-mcp-mutating
         (denote-mcp--with-visited file
           (goto-char (point-min))
           (when (re-search-forward "^#\\+filetags:.*" nil t)
             (replace-match (format "#+filetags:   :%s:" (mapconcat #'identity new-kws ":"))))
           (goto-char (point-min))
           (when (re-search-forward "^#\\+execution_status:[ \t]*.*$" nil t)
             (replace-match "#+execution_status: complete"))
           (when (derived-mode-p 'org-mode)
             (ignore-errors (org-element-cache-reset)))
           (save-buffer))
         (let ((new-path (denote-rename-file file 'keep-current new-kws 'keep-current 'keep-current 'keep-current)))
           (list :path new-path :status "marked" :keywords new-kws)))))))

(when denote-workflow-enabled
  (mcpkit-register-tool 'denote_mark_executed 'denote-workflow
  :description "Mark plan notes as executed: applies 'x' filetag, cleans 'done', and updates execution status. Pass files[] to mark several in one call."
  :input-schema '(:type "object"
                  :properties (:file_or_slug (:type "string" :description "File path or slug fragment")
                               :files (:type "array" :items (:type "string") :description "Batch: several files or slugs"))
                  :required [])
  (let ((run (lambda (target)
               (let ((file (denote-mcp--find-file target)))
                 (unless file (error "Note not found for: %s" target))
                 (denote-mcp--mark-executed file)))))
    (if (plist-get args :files)
        (list :results (vconcat (mapcar run (denote-mcp--list (plist-get args :files)))))
      (funcall run (plist-get args :file_or_slug))))))

(provide 'denote-workflow)

(when denote-workflow-enabled
  (require 'denote-workflow-notes))

;;;###autoload
(defun denote-workflow-provider ()
  "Return the workflow MCP service name when enabled and registered."
  (when (and denote-workflow-enabled (mcpkit-get-service 'denote-workflow))
    '(denote-workflow)))

;;;###autoload (add-hook 'mcpkit-provider-functions #'denote-workflow-provider)

;;; denote-workflow.el ends here
