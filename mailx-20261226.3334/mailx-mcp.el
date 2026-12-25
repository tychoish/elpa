;;; mailx-mcp.el --- Read-only mail inspection over MCP -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (mcpkit "0.1.0") (hitl "0.1.0"))
;; Keywords: mail, convenience
;; URL: https://github.com/tychoish/mailx

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Explicitly register a service for inspecting a chosen local mail database.
;; Rule additions and bulk actions are staged as hitl plans for human review.

;;; Code:

(require 'map)
(require 'seq)
(require 'subr-x)
(require 'mcpkit)
(require 'mailx-rules)
(require 'mailx-classify)
(require 'mailx-bulk)

(declare-function mailx-test-rule "mailx-rules" (root rule))
(declare-function mailx-test-rule-async "mailx-rules" (root rule callback))
(declare-function mailx--mu-find-async "mailx-classify" (root query limit callback))
(declare-function mailx-rules-load "mailx-rules" (root &optional refresh))
(declare-function mailx-rules-save "mailx-rules" (root rules))
(declare-function mailx-rules-export-all "mailx-rules" (root))
(declare-function make-mailx-rule "mailx-rules" (&rest plist))
(declare-function mailx--validate-rule "mailx-rules" (rule))
(declare-function hitl-plan-create "hitl-plan" (&rest plist))
(declare-function hitl-plan-id "hitl-plan" (plan))

(defgroup mailx-mcp nil "Mail inspection over MCP." :group 'mail)

(defcustom mailx-mcp-allowed-roots nil
  "Mail roots authorized for MCP inspection.  An empty list denies access."
  :type '(repeat directory) :group 'mailx-mcp)

(defcustom mailx-mcp-direct-rule-writes nil
  "When non-nil, the `add_rule' tool persists and exports rules immediately.
By default it stages a one-step hitl plan that a human must approve, because a
rule is also exported to delivery-time configuration."
  :type 'boolean :group 'mailx-mcp)

(defun mailx-mcp--root (root)
  "Validate ROOT against the configured canonical local root allowlist."
  (unless (and (stringp root) (not (string-empty-p root))
               (not (file-remote-p root))
               (file-directory-p root))
    (error "Root must contain a local .mu database"))
  (let* ((canonical (file-name-as-directory (file-truename root)))
         (database (expand-file-name ".mu" canonical)))
    (unless (and (seq-some (lambda (allowed)
                             (and (stringp allowed)
                                  (not (file-remote-p allowed))
                                  (file-directory-p allowed)
                                  (equal canonical
                                         (file-name-as-directory
                                          (file-truename allowed)))))
                           mailx-mcp-allowed-roots)
                 (file-directory-p database)
                 (not (file-symlink-p database)))
      (error "Mail root is not authorized or has no local .mu database"))
    canonical))

(defun mailx-mcp--format-message-summaries (messages)
  "Convert mu MESSAGES plists into MCP summary vector."
  (vconcat
   (seq-map (lambda (message)
              (list :subject (map-elt message :subject)
                    :from (format "%s" (map-elt message :from))
                    :message_id (map-elt message :message-id)
                    :maildir (map-elt message :maildir)))
            messages)))

(defun mailx-mcp--list-messages (root limit)
  "Return up to LIMIT unclassified header summaries in ROOT."
  (setq root (mailx-mcp--root root))
  (unless (and (stringp mailx-unclassified-query)
               (not (string-empty-p (string-trim mailx-unclassified-query))))
    (error "A nonempty unclassified query must be configured"))
  (unless (and (integerp limit) (<= 1 limit 100))
    (error "Limit must be between 1 and 100"))
  (mailx-mcp--format-message-summaries
   (mailx--mu-find root mailx-unclassified-query limit)))

(defun mailx-mcp--list-messages-async (root limit callback)
  "Fetch up to LIMIT unclassified summaries in ROOT asynchronously.
Calls CALLBACK with (ERR VECTOR)."
  (condition-case err
      (progn
        (setq root (mailx-mcp--root root))
        (unless (and (stringp mailx-unclassified-query)
                     (not (string-empty-p (string-trim mailx-unclassified-query))))
          (error "A nonempty unclassified query must be configured"))
        (unless (and (integerp limit) (<= 1 limit 100))
          (error "Limit must be between 1 and 100"))
        (mailx--mu-find-async
         root mailx-unclassified-query limit
         (lambda (mu-err messages)
           (if mu-err
               (funcall callback mu-err nil)
             (funcall callback nil (mailx-mcp--format-message-summaries messages))))))
    (error (funcall callback (error-message-string err) nil))))

(defun mailx-mcp--make-preview-rule (rule-data)
  "Construct a preview `mailx-rule' from RULE-DATA."
  (let* ((id (intern (format "%s" (or (map-elt rule-data :id) "preview-rule"))))
         (match (map-elt rule-data :match))
         (folder (map-elt rule-data :folder))
         (tier (when-let* ((t-val (map-elt rule-data :tier)))
                 (intern (format "%s" t-val))))
         (tags (map-elt rule-data :tags)))
    (make-mailx-rule :id id :match match :folder folder :tier tier :tags tags :source 'preview)))

(defun mailx-mcp--test-rule (root rule-data)
  "Test candidate RULE-DATA against ROOT's mail database."
  (setq root (mailx-mcp--root root))
  (mailx-test-rule root (mailx-mcp--make-preview-rule rule-data)))

(defun mailx-mcp--test-rule-async (root rule-data callback)
  "Test candidate RULE-DATA against ROOT asynchronously via CALLBACK."
  (condition-case err
      (progn
        (setq root (mailx-mcp--root root))
        (mailx-test-rule-async root (mailx-mcp--make-preview-rule rule-data) callback))
    (error (funcall callback (error-message-string err) nil))))

(defun mailx-mcp--add-rule (root rule-data)
  "Stage validated RULE-DATA for human review in ROOT's rule store.
When `mailx-mcp-direct-rule-writes' is non-nil, persist it and update the
export filters immediately instead."
  (setq root (mailx-mcp--root root))
  (let* ((id (intern (format "%s" (or (map-elt rule-data :id)
                                      (error "Rule must have an :id")))))
         (match (or (map-elt rule-data :match)
                    (error "Rule must have a :match condition")))
         (folder (map-elt rule-data :folder))
         (tier (when-let* ((t-val (map-elt rule-data :tier)))
                 (intern (format "%s" t-val))))
         (tags (map-elt rule-data :tags))
         (rule (make-mailx-rule :id id :match match :folder folder :tier tier :tags tags
                                :source 'mcp :created (format-time-string "%Y-%m-%d"))))
    (if mailx-mcp-direct-rule-writes
        (let ((result (mailx-rules-add root rule t)))
          (append
           (list :status "ok" :id (symbol-name id) :total_rules (plist-get result :total-rules))
           (when (plist-get result :export-error)
             (list :export_error (plist-get result :export-error)))
           (when (plist-get result :skipped)
             (list :skipped (vconcat (seq-map (lambda (pair)
                                              (format "%s: %s" (car pair) (cdr pair)))
                                            (plist-get result :skipped)))))))
      (let* ((plan (mailx-bulk-stage-rule root rule (format "mcp add rule %s" id)))
             (plan-id (hitl-plan-id plan)))
        (list :status "pending_review" :id (symbol-name id) :plan_id plan-id
              :message (format "Rule %s is NOT active: it is staged in plan %s and awaits human review and approval."
                               id plan-id))))))

(defun mailx-mcp--stage-triage-plan (root title items)
  "Create a `mailx' hitl-plan for ITEMS in ROOT."
  (setq root (mailx-mcp--root root))
  (unless (and (listp items) items)
    (error "Items must be a non-empty list of targets"))
  (let* ((targets (seq-map (lambda (item)
                             (list :root root
                                   :message-id (map-elt item :message_id)
                                   :context (map-elt item :context)
                                   :subject (map-elt item :subject)
                                   :path (map-elt item :path)))
                           items))
         (plan (mailx-bulk-stage-plan targets (or title "mcp-mailx-triage"))))
    (list :status "ok" :plan_id (hitl-plan-id plan))))

;;;###autoload
(defun mailx-mcp-register ()
  "Register the mailx MCP service and tools."
  (let ((service (or (mcpkit-get-service 'mailx)
                     (mcpkit-define-service 'mailx :description "Mail classification inspection and triage"))))
    (mcpkit-register-tool list_unclassified service
      :async t
      :description "Inspect unclassified messages in an authorized mail root."
      :input-schema '(:type "object"
                      :properties (:root (:type "string")
                                   :limit (:type "integer" :minimum 1 :maximum 100))
                      :required ["root"])
      (mailx-mcp--list-messages-async (map-elt args :root)
                                      (or (map-elt args :limit) 25)
                                      done))
    (mcpkit-register-tool test_rule service
      :async t
      :description "Dry-run a candidate mailx rule against historical mail in an authorized root."
      :input-schema '(:type "object"
                      :properties (:root (:type "string")
                                   :rule (:type "object"
                                          :properties (:match (:type "array"))
                                          :required ["match"]))
                      :required ["root" "rule"])
      (mailx-mcp--test-rule-async (map-elt args :root) (map-elt args :rule) done))
    (mcpkit-register-tool add_rule service
      :description "Propose a new classification rule for an authorized mail root.  The rule is staged in a hitl plan and takes effect only after a human approves it."
      :input-schema '(:type "object"
                      :properties (:root (:type "string")
                                   :rule (:type "object"
                                          :properties (:id (:type "string")
                                                       :match (:type "array")
                                                       :folder (:type "string")
                                                       :tier (:type "string")
                                                       :tags (:type "array" :items (:type "string")))
                                          :required ["id" "match"]))
                      :required ["root" "rule"])
      (mailx-mcp--add-rule (map-elt args :root) (map-elt args :rule)))
    (mcpkit-register-tool stage_triage_plan service
      :description "Stage a batch of mail messages into a reviewable hitl-plan."
      :input-schema '(:type "object"
                      :properties (:root (:type "string")
                                   :title (:type "string")
                                   :items (:type "array" :items (:type "object")))
                      :required ["root" "items"])
      (mailx-mcp--stage-triage-plan (map-elt args :root)
                                    (map-elt args :title)
                                    (map-elt args :items)))
    service))

(provide 'mailx-mcp)
;;; mailx-mcp.el ends here
