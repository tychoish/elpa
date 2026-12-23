;;; stax-mcp.el --- MCPkit service for stax -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Keywords: tools, convenience
;; URL: https://github.com/tychoish/stax.el

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Exposes stax stacks, entries, annotations, completions, reminders,
;; Org export, and HITL plan staging as a composable `mcpkit' service.
;; Requiring this file has no side effects; call `stax-mcp-register'
;; (or `stax-mcp-start') to register or start the service.

;;; Code:

(require 'map)
(require 'mcpkit)
(require 'seq)
(require 'stax-adapters)
(require 'stax-export)
(require 'stax-hitl)
(require 'stax-model)
(require 'stax-reminders)
(require 'stax-store)
(require 'subr-x)

(declare-function hitl-plan-id "hitl-plan" (plan))

(defun stax-mcp--entry-plist (entry)
  "Serialize ENTRY into a JSON-ready plist."
  (let ((target (stax-entry-target entry)))
    (list :id (stax-entry-id entry)
          :stack_id (stax-entry-stack-id entry)
          :label (stax-entry-label entry)
          :annotation (or (stax-entry-annotation entry) "")
          :status (symbol-name (stax-entry-status entry))
          :status_context (or (stax-entry-status-context entry) "")
          :buffer_name (or (plist-get target :buffer-name) "")
          :file (or (plist-get target :file) "")
          :last_attended (stax-entry-last-attended entry)
          :completed_at (stax-entry-completed-at entry)
          :actions_count (length (stax-entry-actions entry)))))

(defun stax-mcp--stack-plist (tree stack)
  "Serialize STACK in TREE into a JSON-ready plist."
  (let ((sid (stax-stack-id stack)))
    (list :id sid
          :title (stax-stack-title stack)
          :parent_id (or (stax-stack-parent-id stack) "")
          :entry_count (length (stax-stack-entries tree sid))
          :child_ids (vconcat (stax-stack-child-ids stack)))))

(defun stax-mcp--list-stacks ()
  "Return all stacks in the active stax tree."
  (let* ((tr (stax-ensure-loaded))
         (stacks (seq-map (lambda (s) (stax-mcp--stack-plist tr s))
                          (stax-tree-all-stacks tr))))
    (list :status "ok"
          :root_id (stax-tree-root-id tr)
          :count (length stacks)
          :stacks (vconcat stacks))))

(defun stax-mcp--list-entries (&optional stack-id include-done)
  "Return entries for STACK-ID (or all stacks when nil).
When INCLUDE-DONE is non-nil, includes entries marked `done'."
  (let* ((tr (stax-ensure-loaded))
         (entries (if (and stack-id (not (string-empty-p stack-id)))
                      (stax-stack-entries tr stack-id include-done)
                    (seq-filter (lambda (e)
                                  (or include-done
                                      (not (eq (stax-entry-status e) 'done))))
                                (stax-tree-all-entries tr))))
         (items (seq-map #'stax-mcp--entry-plist entries)))
    (list :status "ok"
          :count (length items)
          :entries (vconcat items))))

(defun stax-mcp--get-entry (entry-id)
  "Return structured details for ENTRY-ID."
  (let* ((tr (stax-ensure-loaded))
         (entry (stax-get-entry tr entry-id)))
    (if entry
        (append (list :found t) (stax-mcp--entry-plist entry))
      (list :found :json-false :id entry-id))))

(defun stax-mcp--add-entry (stack-id label &optional annotation file buffer-name)
  "Add a stax entry to STACK-ID with LABEL without opening buffers.
Optional ANNOTATION, FILE, and BUFFER-NAME populate entry metadata."
  (let* ((tr (stax-ensure-loaded))
         (sid (if (and stack-id (not (string-empty-p stack-id)))
                  stack-id
                (stax-tree-root-id tr)))
         (target (cond
                  ((and file (not (string-empty-p file)))
                   (list :file (expand-file-name file)
                         :buffer-name (file-name-nondirectory file)))
                  ((and buffer-name (not (string-empty-p buffer-name)))
                   (list :buffer-name buffer-name :ephemeral t))
                  (t nil)))
         (entry (stax-add-entry tr sid label
                                :annotation (or annotation "")
                                :target target)))
    (stax-commit-change)
    (append (list :status "ok") (stax-mcp--entry-plist entry))))

(defun stax-mcp--create-stack (parent-id title)
  "Create a permanently attached child stack under PARENT-ID with TITLE."
  (let* ((tr (stax-ensure-loaded))
         (pid (if (and parent-id (not (string-empty-p parent-id)))
                  parent-id
                (stax-tree-root-id tr)))
         (child (stax-create-child-stack tr pid title)))
    (stax-commit-change)
    (append (list :status "ok") (stax-mcp--stack-plist tr child))))

(defun stax-mcp--annotate (entry-id annotation)
  "Update ANNOTATION on ENTRY-ID."
  (let* ((tr (stax-ensure-loaded))
         (entry (stax-annotate-entry-in-tree tr entry-id annotation)))
    (stax-commit-change)
    (append (list :status "ok") (stax-mcp--entry-plist entry))))

(defun stax-mcp--set-status (entry-id status &optional context)
  "Set STATUS and optional CONTEXT on ENTRY-ID."
  (let* ((tr (stax-ensure-loaded))
         (entry (stax-set-entry-status tr entry-id (intern status) context)))
    (stax-commit-change)
    (append (list :status "ok") (stax-mcp--entry-plist entry))))

(defun stax-mcp--snooze (entry-id minutes)
  "Snooze reminders for ENTRY-ID by MINUTES."
  (let* ((tr (stax-ensure-loaded))
         (until (stax-snooze-entry tr entry-id (* minutes 60))))
    (stax-commit-change)
    (list :status "ok" :id entry-id :snoozed_until until)))

(defun stax-mcp--remove-entry (entry-id)
  "Remove ENTRY-ID from its stack (rejects stack IDs)."
  (let* ((tr (stax-ensure-loaded))
         (removed (stax-remove-entry tr entry-id)))
    (stax-commit-change)
    (list :status "ok" :removed_id (stax-entry-id removed))))

(defun stax-mcp--record-completion (entry-id source run-id status &optional context)
  "Record a completion event for ENTRY-ID from SOURCE and RUN-ID.
STATUS is `finished' or `failed', with optional CONTEXT."
  (let* ((tr (stax-ensure-loaded))
         (updated (stax-record-completion
                   tr entry-id (intern source) run-id (intern status)
                   nil context)))
    (if updated
        (progn
          (stax-commit-change)
          (append (list :status "ok" :recorded t) (stax-mcp--entry-plist updated)))
      (list :status "ok" :recorded :json-false :id entry-id))))

(defun stax-mcp--export-org (&optional stack-id include-sensitive)
  "Return Org export text for STACK-ID without invoking `org-capture'.
When INCLUDE-SENSITIVE is non-nil, retains host-local paths."
  (let* ((tr (stax-ensure-loaded))
         (sid (if (and stack-id (not (string-empty-p stack-id)))
                  stack-id
                (stax-tree-root-id tr)))
         (org-text (stax-format-org-tree tr sid 1 include-sensitive)))
    (list :status "ok" :stack_id sid :org org-text)))

(defun stax-mcp--export-hitl-plan (&optional stack-id include-children execution description)
  "Stage STACK-ID into a reviewable `hitl-plan'.
Optional INCLUDE-CHILDREN, EXECUTION, and DESCRIPTION configure the plan."
  (let* ((tr (stax-ensure-loaded))
         (sid (if (and stack-id (not (string-empty-p stack-id)))
                  stack-id
                (stax-tree-root-id tr)))
         (exec (if (and execution (not (string-empty-p execution)))
                   (intern execution)
                 'bulk))
         (plan (stax-export-hitl-plan
                tr sid
                :include-children include-children
                :execution exec
                :description description
                :origin 'mcp)))
    (list :status "ok" :plan_id (hitl-plan-id plan) :stack_id sid)))

;;;###autoload
(defun stax-mcp-register ()
  "Register the `stax' MCP service and tools in `mcpkit-registry'."
  (stax-hitl-ensure-domain)
  (let ((service (or (mcpkit-get-service 'stax)
                     (mcpkit-define-service 'stax
                       :port 8765
                       :description "Curated working contexts and reminders"))))
    (mcpkit-register-tool stax_list_stacks service
      :description "List all stacks in the stax tree."
      :input-schema '(:type "object" :properties () :required [])
      (ignore args)
      (stax-mcp--list-stacks))
    (mcpkit-register-tool stax_list_entries service
      :description "List entries in a stack or across the stax tree."
      :input-schema '(:type "object"
                      :properties (:stack_id (:type "string")
                                   :include_done (:type "boolean"))
                      :required [])
      (stax-mcp--list-entries (map-elt args :stack_id)
                              (map-elt args :include_done)))
    (mcpkit-register-tool stax_get_entry service
      :description "Inspect one stax entry by ID."
      :input-schema '(:type "object"
                      :properties (:id (:type "string"))
                      :required ["id"])
      (stax-mcp--get-entry (map-elt args :id)))
    (mcpkit-register-tool stax_add_entry service
      :description "Add a working context entry to a stack."
      :input-schema '(:type "object"
                      :properties (:stack_id (:type "string")
                                   :label (:type "string")
                                   :annotation (:type "string")
                                   :file (:type "string")
                                   :buffer_name (:type "string"))
                      :required ["label"])
      (stax-mcp--add-entry (map-elt args :stack_id)
                           (map-elt args :label)
                           (map-elt args :annotation)
                           (map-elt args :file)
                           (map-elt args :buffer_name)))
    (mcpkit-register-tool stax_create_stack service
      :description "Create a permanently attached child stack."
      :input-schema '(:type "object"
                      :properties (:parent_id (:type "string")
                                   :title (:type "string"))
                      :required ["title"])
      (stax-mcp--create-stack (map-elt args :parent_id)
                              (map-elt args :title)))
    (mcpkit-register-tool stax_annotate service
      :description "Update annotation text on a stax entry."
      :input-schema '(:type "object"
                      :properties (:id (:type "string")
                                   :annotation (:type "string"))
                      :required ["id" "annotation"])
      (stax-mcp--annotate (map-elt args :id)
                          (map-elt args :annotation)))
    (mcpkit-register-tool stax_set_status service
      :description "Update status on a stax entry."
      :input-schema '(:type "object"
                      :properties (:id (:type "string")
                                   :status (:type "string")
                                   :context (:type "string"))
                      :required ["id" "status"])
      (stax-mcp--set-status (map-elt args :id)
                            (map-elt args :status)
                            (map-elt args :context)))
    (mcpkit-register-tool stax_snooze service
      :description "Snooze reminders for a stax entry by minutes."
      :input-schema '(:type "object"
                      :properties (:id (:type "string")
                                   :minutes (:type "integer" :minimum 1))
                      :required ["id" "minutes"])
      (stax-mcp--snooze (map-elt args :id)
                        (map-elt args :minutes)))
    (mcpkit-register-tool stax_remove_entry service
      :description "Remove an entry ID from its stack (rejects stack IDs)."
      :input-schema '(:type "object"
                      :properties (:id (:type "string"))
                      :required ["id"])
      (stax-mcp--remove-entry (map-elt args :id)))
    (mcpkit-register-tool stax_record_completion service
      :description "Record a deduplicated completion event for a stax entry."
      :input-schema '(:type "object"
                      :properties (:id (:type "string")
                                   :source (:type "string")
                                   :run_id (:type "string")
                                   :status (:type "string")
                                   :context (:type "string"))
                      :required ["id" "source" "run_id" "status"])
      (stax-mcp--record-completion (map-elt args :id)
                                   (map-elt args :source)
                                   (map-elt args :run_id)
                                   (map-elt args :status)
                                   (map-elt args :context)))
    (mcpkit-register-tool stax_export_org service
      :description "Format a stack subtree as portable Org text."
      :input-schema '(:type "object"
                      :properties (:stack_id (:type "string")
                                   :include_sensitive (:type "boolean"))
                      :required [])
      (stax-mcp--export-org (map-elt args :stack_id)
                            (map-elt args :include_sensitive)))
    (mcpkit-register-tool stax_export_hitl_plan service
      :description "Stage a stack as a reviewable hitl-plan."
      :input-schema '(:type "object"
                      :properties (:stack_id (:type "string")
                                   :include_children (:type "boolean")
                                   :execution (:type "string")
                                   :description (:type "string"))
                      :required [])
      (stax-mcp--export-hitl-plan (map-elt args :stack_id)
                                  (map-elt args :include_children)
                                  (map-elt args :execution)
                                  (map-elt args :description)))
    service))

;;;###autoload
(defun stax-mcp-start ()
  "Register and start the `stax' MCP service on port 8765."
  (interactive)
  (stax-mcp-register)
  (mcpkit-start-service 'stax :on-collision 'namespace))

(provide 'stax-mcp)
;;; stax-mcp.el ends here
