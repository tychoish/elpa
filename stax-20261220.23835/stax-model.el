;;; stax-model.el --- Rooted stack tree model for stax -*- lexical-binding: t; -*-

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

;; Pure data model and structural invariant validation for stax.
;; A `stax-tree' holds a single rooted tree of `stax-stack' nodes and
;; ordered `stax-entry' items.  Child stacks are permanent structural
;; members of their parent: entry removal rejects stack IDs, and no
;; operation detaches or reparents an existing child stack.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(defconst stax-model-version 1
  "Current schema version for `stax-tree' data.")

(defconst stax-valid-entry-statuses
  '(active finished failed done unavailable)
  "Valid status symbols for a `stax-entry'.")

(cl-defstruct (stax-entry
               (:constructor stax-entry--create)
               (:copier stax-copy-entry))
  "A curated working context item belonging to one `stax-stack'."
  id
  stack-id
  label
  (annotation "")
  target
  created-at
  last-attended
  (status 'active)
  status-context
  completed-at
  completion-source
  completion-run-id
  reminder
  actions)

(cl-defstruct (stax-stack
               (:constructor stax-stack--create)
               (:copier stax-copy-stack))
  "A named stack node in the rooted `stax-tree'."
  id
  title
  parent-id
  entry-ids
  child-ids
  created-at
  collapsed)

(cl-defstruct (stax-tree
               (:constructor stax-tree--create)
               (:copier stax-copy-tree))
  "Rooted tree of stacks and entries."
  (version stax-model-version)
  (root-id "root")
  stacks
  entries
  (next-seq 1))

(defun stax--now-default ()
  "Return current epoch time in seconds as a float."
  (float-time))

(defvar stax-clock-function #'stax--now-default
  "Zero-argument function returning current time in epoch seconds.
Bind dynamically in tests for deterministic timestamps.")

(defun stax-now ()
  "Return current time in seconds using `stax-clock-function'."
  (funcall stax-clock-function))

(defun stax--next-id (tree prefix)
  "Generate a unique ID in TREE starting with PREFIX."
  (let ((stacks (stax-tree-stacks tree))
        (entries (stax-tree-entries tree))
        (seq (stax-tree-next-seq tree))
        (candidate nil))
    (while (null candidate)
      (let ((id (format "%s-%d" prefix seq)))
        (setq seq (1+ seq))
        (unless (or (map-elt stacks id)
                    (map-elt entries id))
          (setq candidate id))))
    (setf (stax-tree-next-seq tree) seq)
    candidate))

;;;###autoload
(defun stax-create-tree (&optional root-title now)
  "Create a fresh `stax-tree' with a root stack.
ROOT-TITLE defaults to \"Root\".  NOW overrides the creation timestamp."
  (let* ((ts (or now (stax-now)))
         (root-id "root")
         (root (stax-stack--create
                :id root-id
                :title (or (and (stringp root-title)
                                (not (string-empty-p root-title))
                                root-title)
                           "Root")
                :parent-id nil
                :entry-ids nil
                :child-ids nil
                :created-at ts))
         (stacks (make-hash-table :test #'equal))
         (entries (make-hash-table :test #'equal)))
    (setf (map-elt stacks root-id) root)
    (stax-tree--create
     :version stax-model-version
     :root-id root-id
     :stacks stacks
     :entries entries
     :next-seq 1)))

(defun stax-get-stack (tree stack-id)
  "Return the `stax-stack' for STACK-ID in TREE, or nil."
  (when (and (stax-tree-p tree) (stringp stack-id))
    (map-elt (stax-tree-stacks tree) stack-id)))

(defun stax-get-entry (tree entry-id)
  "Return the `stax-entry' for ENTRY-ID in TREE, or nil."
  (when (and (stax-tree-p tree) (stringp entry-id))
    (map-elt (stax-tree-entries tree) entry-id)))

(defun stax-require-stack (tree stack-id)
  "Return stack STACK-ID from TREE or signal a `user-error'."
  (unless (stax-tree-p tree)
    (error "Expected a stax-tree"))
  (or (stax-get-stack tree stack-id)
      (user-error "Unknown stack ID: %s" stack-id)))

(defun stax-require-entry (tree entry-id)
  "Return entry ENTRY-ID from TREE or signal a `user-error'."
  (unless (stax-tree-p tree)
    (error "Expected a stax-tree"))
  (when (stax-get-stack tree entry-id)
    (user-error "Cannot treat stack ID %s as an entry" entry-id))
  (or (stax-get-entry tree entry-id)
      (user-error "Unknown entry ID: %s" entry-id)))

(defun stax--validate-stack-node (tree stack)
  "Validate STACK structure and local parent/child/entry links in TREE."
  (let ((sid (stax-stack-id stack))
        (stacks (stax-tree-stacks tree))
        (entries (stax-tree-entries tree))
        (seen-children (make-hash-table :test #'equal))
        (seen-entries (make-hash-table :test #'equal)))
    (unless (and (stringp sid) (not (string-empty-p sid)))
      (error "Invalid stack ID: %S" sid))
    (unless (and (stringp (stax-stack-title stack))
                 (not (string-empty-p (stax-stack-title stack))))
      (error "Stack %s must have a non-empty string title" sid))
    (if (equal sid (stax-tree-root-id tree))
        (when (stax-stack-parent-id stack)
          (error "Root stack %s must not have a parent" sid))
      (let ((pid (stax-stack-parent-id stack)))
        (unless (and (stringp pid) (map-elt stacks pid))
          (error "Stack %s has missing parent %S" sid pid))
        (unless (member sid (stax-stack-child-ids (map-elt stacks pid)))
          (error "Stack %s missing from parent %s child-ids" sid pid))))
    (seq-do
     (lambda (cid)
       (when (map-elt seen-children cid)
         (error "Duplicate child ID %s in stack %s" cid sid))
       (setf (map-elt seen-children cid) t)
       (let ((child (map-elt stacks cid)))
         (unless child
           (error "Stack %s references missing child %S" sid cid))
         (unless (equal (stax-stack-parent-id child) sid)
           (error "Child %s parent %S disagrees with %s"
                  cid (stax-stack-parent-id child) sid))))
     (stax-stack-child-ids stack))
    (seq-do
     (lambda (eid)
       (when (map-elt seen-entries eid)
         (error "Duplicate entry ID %s in stack %s" eid sid))
       (setf (map-elt seen-entries eid) t)
       (let ((entry (map-elt entries eid)))
         (unless entry
           (error "Stack %s references missing entry %S" sid eid))
         (unless (equal (stax-entry-stack-id entry) sid)
           (error "Entry %s stack-id %S disagrees with %s"
                  eid (stax-entry-stack-id entry) sid))))
     (stax-stack-entry-ids stack))))

(defun stax--validate-reachability (tree)
  "Verify acyclicity and single-root reachability for all stacks in TREE."
  (let ((stacks (stax-tree-stacks tree))
        (visited (make-hash-table :test #'equal))
        (queue (list (stax-tree-root-id tree))))
    (while queue
      (let ((sid (pop queue)))
        (when (map-elt visited sid)
          (error "Cycle or duplicate parentage detected at stack %s" sid))
        (setf (map-elt visited sid) t)
        (let ((stack (map-elt stacks sid)))
          (seq-do (lambda (cid)
                    (push cid queue))
                  (stax-stack-child-ids stack)))))
    (map-do (lambda (sid _stack)
              (unless (map-elt visited sid)
                (error "Orphan stack %s unreachable from root" sid)))
            stacks)))

(defun stax--validate-entries (tree)
  "Verify every entry in TREE has a unique ID and agrees with its stack."
  (let ((stacks (stax-tree-stacks tree)))
    (map-do
     (lambda (eid entry)
       (unless (stax-entry-p entry)
         (error "Invalid entry record for %S" eid))
       (unless (and (stringp eid) (equal eid (stax-entry-id entry)))
         (error "Entry key %S disagrees with entry ID %S" eid (stax-entry-id entry)))
       (when (map-elt stacks eid)
         (error "ID collision between stack and entry: %s" eid))
       (let ((stack (map-elt stacks (stax-entry-stack-id entry))))
         (unless stack
           (error "Entry %s references missing stack %S"
                  eid (stax-entry-stack-id entry)))
         (unless (member eid (stax-stack-entry-ids stack))
           (error "Entry %s missing from stack %s entry-ids"
                  eid (stax-stack-id stack))))
       (unless (memq (stax-entry-status entry) stax-valid-entry-statuses)
         (error "Entry %s has invalid status %S"
                eid (stax-entry-status entry)))
       (unless (listp (stax-entry-actions entry))
         (error "Entry %s actions must be a list" eid)))
     (stax-tree-entries tree))))

(defun stax-validate-tree (tree)
  "Validate all structural invariants of TREE.
Signals an error if any invariant is violated; returns TREE when valid."
  (unless (stax-tree-p tree)
    (error "Expected a stax-tree, got %S" tree))
  (let ((stacks (stax-tree-stacks tree))
        (entries (stax-tree-entries tree))
        (root-id (stax-tree-root-id tree)))
    (unless (hash-table-p stacks)
      (error "Tree stacks must be a hash table"))
    (unless (hash-table-p entries)
      (error "Tree entries must be a hash table"))
    (unless (and (stringp root-id) (map-elt stacks root-id))
      (error "Tree missing root stack %S" root-id))
    (map-do (lambda (sid stack)
              (unless (stax-stack-p stack)
                (error "Invalid stack record for %S" sid))
              (unless (equal sid (stax-stack-id stack))
                (error "Stack key %S disagrees with stack ID %S"
                       sid (stax-stack-id stack)))
              (stax--validate-stack-node tree stack))
            stacks)
    (stax--validate-reachability tree)
    (stax--validate-entries tree))
  tree)

(cl-defun stax-create-child-stack (tree parent-id title &key id now)
  "Create a child stack under PARENT-ID in TREE with TITLE.
Optional ID specifies an explicit stack ID (must be unused).
Optional NOW overrides the timestamp.  Returns the new `stax-stack'."
  (unless (and (stringp title) (not (string-empty-p (string-trim title))))
    (user-error "Stack title must be a non-empty string"))
  (let* ((parent (stax-require-stack tree parent-id))
         (stacks (stax-tree-stacks tree))
         (entries (stax-tree-entries tree))
         (clean-title (string-trim title))
         (sid (or id (stax--next-id tree "stack"))))
    (when (or (not (stringp sid)) (string-empty-p sid))
      (user-error "Invalid stack ID: %S" sid))
    (when (or (map-elt stacks sid) (map-elt entries sid))
      (user-error "ID already exists in tree: %s" sid))
    (let ((child (stax-stack--create
                  :id sid
                  :title clean-title
                  :parent-id parent-id
                  :entry-ids nil
                  :child-ids nil
                  :created-at (or now (stax-now)))))
      (setf (map-elt stacks sid) child)
      (setf (stax-stack-child-ids parent)
            (append (stax-stack-child-ids parent) (list sid)))
      child)))

(cl-defun stax-add-entry
    (tree stack-id label &key id annotation target status now reminder actions)
  "Add a new entry to STACK-ID in TREE with LABEL.
Optional ID, ANNOTATION, TARGET, STATUS, NOW, REMINDER, and ACTIONS
populate the `stax-entry'.  Returns the created `stax-entry'."
  (unless (and (stringp label) (not (string-empty-p label)))
    (user-error "Entry label must be a non-empty string"))
  (let* ((stack (stax-require-stack tree stack-id))
         (stacks (stax-tree-stacks tree))
         (entries (stax-tree-entries tree))
         (ts (or now (stax-now)))
         (eid (or id (stax--next-id tree "entry")))
         (eff-status (or status 'active)))
    (when (or (not (stringp eid)) (string-empty-p eid))
      (user-error "Invalid entry ID: %S" eid))
    (when (or (map-elt stacks eid) (map-elt entries eid))
      (user-error "ID already exists in tree: %s" eid))
    (unless (memq eff-status stax-valid-entry-statuses)
      (user-error "Invalid entry status: %S" eff-status))
    (unless (listp actions)
      (user-error "Entry actions must be a list"))
    (let ((entry (stax-entry--create
                  :id eid
                  :stack-id stack-id
                  :label label
                  :annotation (or annotation "")
                  :target target
                  :created-at ts
                  :last-attended ts
                  :status eff-status
                  :reminder reminder
                  :actions actions)))
      (setf (map-elt entries eid) entry)
      (setf (stax-stack-entry-ids stack)
            (append (stax-stack-entry-ids stack) (list eid)))
      entry)))

(defun stax-remove-entry (tree entry-id)
  "Remove entry ENTRY-ID from its stack in TREE.
Strictly rejects stack IDs so child stacks cannot be detached.
Returns the removed `stax-entry'."
  (let* ((entry (stax-require-entry tree entry-id))
         (stack (stax-require-stack tree (stax-entry-stack-id entry))))
    (setf (stax-stack-entry-ids stack)
          (seq-remove (lambda (id) (equal id entry-id))
                      (stax-stack-entry-ids stack)))
    (map-delete (stax-tree-entries tree) entry-id)
    entry))

(defun stax-annotate-entry-in-tree (tree entry-id annotation)
  "Set ANNOTATION string on ENTRY-ID in TREE.
Returns the updated `stax-entry'."
  (let ((entry (stax-require-entry tree entry-id)))
    (unless (stringp annotation)
      (user-error "Annotation must be a string"))
    (setf (stax-entry-annotation entry) annotation)
    entry))

(defun stax-set-entry-status (tree entry-id status &optional context now)
  "Set STATUS on ENTRY-ID in TREE with optional CONTEXT and NOW.
Returns the updated `stax-entry'."
  (unless (memq status stax-valid-entry-statuses)
    (user-error "Invalid entry status: %S" status))
  (let ((entry (stax-require-entry tree entry-id)))
    (setf (stax-entry-status entry) status)
    (setf (stax-entry-status-context entry) context)
    (when (memq status '(finished failed done))
      (setf (stax-entry-completed-at entry) (or now (stax-now))))
    entry))

(defun stax-add-entry-action (tree entry-id op &rest args)
  "Attach action `(OP . ARGS)' to ENTRY-ID in TREE.
Returns the updated action list."
  (let* ((entry (stax-require-entry tree entry-id))
         (spec (if args
                   (cons op args)
                 (list op)))
         (updated (append (stax-entry-actions entry) (list spec))))
    (setf (stax-entry-actions entry) updated)
    updated))

(defun stax-set-entry-actions (tree entry-id actions)
  "Replace the action list on ENTRY-ID in TREE with ACTIONS."
  (unless (listp actions)
    (user-error "Actions must be a list"))
  (let ((entry (stax-require-entry tree entry-id)))
    (setf (stax-entry-actions entry) (copy-sequence actions))
    actions))

(defun stax-move-entry (tree entry-id direction)
  "Move ENTRY-ID in TREE one slot in DIRECTION (`up' or `down').
Returns the updated entry ID list of the owning stack."
  (unless (memq direction '(up down))
    (user-error "Direction must be `up' or `down', got %S" direction))
  (let* ((entry (stax-require-entry tree entry-id))
         (stack (stax-require-stack tree (stax-entry-stack-id entry)))
         (ids (copy-sequence (stax-stack-entry-ids stack)))
         (pos (seq-position ids entry-id #'equal)))
    (when pos
      (let ((target (if (eq direction 'up)
                        (1- pos)
                      (1+ pos))))
        (when (and (>= target 0) (< target (length ids)))
          (let ((tmp (nth target ids)))
            (setf (nth target ids) (nth pos ids))
            (setf (nth pos ids) tmp)
            (setf (stax-stack-entry-ids stack) ids)))))
    (stax-stack-entry-ids stack)))

(defun stax-stack-entries (tree stack-id &optional include-done)
  "Return ordered list of `stax-entry' items in STACK-ID of TREE.
Unless INCLUDE-DONE is non-nil, entries with status `done' are omitted."
  (let ((stack (stax-require-stack tree stack-id)))
    (thread-last (stax-stack-entry-ids stack)
                 (seq-map (lambda (eid) (stax-get-entry tree eid)))
                 (seq-filter (lambda (entry)
                               (and entry
                                    (or include-done
                                        (not (eq (stax-entry-status entry) 'done)))))))))

(defun stax-stack-children (tree stack-id)
  "Return ordered list of child `stax-stack' nodes under STACK-ID in TREE."
  (let ((stack (stax-require-stack tree stack-id)))
    (thread-last (stax-stack-child-ids stack)
                 (seq-map (lambda (cid) (stax-get-stack tree cid)))
                 (seq-filter #'identity))))

(defun stax-stack-path (tree stack-id)
  "Return list of `stax-stack' nodes from root to STACK-ID in TREE."
  (let ((cursor (stax-require-stack tree stack-id))
        (acc nil))
    (while cursor
      (push cursor acc)
      (setq cursor (when-let* ((pid (stax-stack-parent-id cursor)))
                     (stax-get-stack tree pid))))
    acc))

(defun stax-tree-all-stacks (tree)
  "Return all `stax-stack' nodes in TREE in depth-first pre-order."
  (let ((frontier (list (stax-tree-root-id tree)))
        (result nil))
    (while frontier
      (let ((sid (pop frontier)))
        (when-let* ((stack (stax-get-stack tree sid)))
          (push stack result)
          (setq frontier (append (stax-stack-child-ids stack) frontier)))))
    (nreverse result)))

(defun stax-tree-all-entries (tree)
  "Return all `stax-entry' structs in TREE in depth-first stack order."
  (thread-last (stax-tree-all-stacks tree)
               (seq-mapcat (lambda (stack)
                             (stax-stack-entries tree (stax-stack-id stack) t)))))

(defun stax-entry-matches-buffer-p (entry buffer)
  "Return non-nil when ENTRY targets BUFFER (buffer object or name)."
  (when-let* ((buf (if (bufferp buffer)
                       buffer
                     (get-buffer buffer)))
              (target (and (buffer-live-p buf)
                           (stax-entry-target entry))))
    (let* ((buf-name (buffer-name buf))
           (buf-file (buffer-file-name buf))
           (t-buf (plist-get target :buffer-name))
           (t-file (plist-get target :file)))
      (or (and t-file buf-file
               (equal (expand-file-name t-file)
                      (expand-file-name buf-file)))
          (and t-buf (equal t-buf buf-name))))))

(defun stax-find-entries-by-buffer (tree buffer)
  "Return all `stax-entry' records in TREE targeting BUFFER."
  (when buffer
    (seq-filter (lambda (entry)
                  (stax-entry-matches-buffer-p entry buffer))
                (stax-tree-all-entries tree))))

(defun stax-record-attention (tree buffer &optional now)
  "Update `last-attended' to NOW on all entries in TREE matching BUFFER.
Returns the list of updated `stax-entry' structs."
  (let ((ts (or now (stax-now)))
        (matches (stax-find-entries-by-buffer tree buffer)))
    (seq-do (lambda (entry)
              (setf (stax-entry-last-attended entry) ts))
            matches)
    matches))

(provide 'stax-model)
;;; stax-model.el ends here
