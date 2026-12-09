;;; stax-hitl.el --- HITL plan domain and action export for stax -*- lexical-binding: t; -*-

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

;; Registers the `stax' domain and queueable operations on `hitl-plan',
;; allowing curated stacks and attached entry `:actions' to be staged,
;; reviewed, persisted, interrupted, and executed as `hitl' plans.

;;; Code:

(require 'hitl-plan)
(require 'seq)
(require 'stax-model)
(require 'stax-store)
(require 'subr-x)

(declare-function sprite-state-path "sprite" (subpath))
(declare-function stax-effective-stack-id "stax-ui" (&optional tree))
(declare-function hitl-plan-review "hitl-plan-ui" (plan))

(defun stax-hitl-plan-directory ()
  "Return the directory used to persist `stax' HITL plans."
  (if (fboundp 'sprite-state-path)
      (sprite-state-path "stax/plans/")
    (locate-user-emacs-file "stax-plans/")))

(defun stax-hitl--resolve-target (target)
  "Resolve TARGET plist for `hitl-plan'.
Returns a marker when the entry buffer resolves, TARGET when the entry
is still in the tree (e.g. unavailable), or nil if removed."
  (let* ((eid (plist-get target :entry-id))
         (tr (stax-ensure-loaded))
         (entry (and eid (stax-get-entry tr eid))))
    (when entry
      (let ((res (stax-resolve-target (stax-entry-target entry))))
        (if (plist-get res :ok)
            (let* ((buf (plist-get res :buffer))
                   (pt (or (plist-get res :point)
                           (plist-get (stax-entry-target entry) :point))))
              (with-current-buffer buf
                (let ((pos (if (integerp pt)
                               (min (max (point-min) pt) (point-max))
                             (point))))
                  (set-marker (make-marker) pos buf))))
          target)))))

(defun stax-hitl--format-target (target)
  "Format TARGET as `(STACK-TITLE . LABEL)' for `hitl-plan' review UI."
  (cons (or (plist-get target :stack-title) "Root")
        (or (plist-get target :label)
            (plist-get target :entry-id)
            "stax-entry")))

(defun stax-hitl--visit-target (target)
  "Visit the stax entry identified by TARGET."
  (when-let* ((eid (plist-get target :entry-id)))
    (stax-restore-entry (stax-ensure-loaded) eid)))

(defun stax-hitl--op-key (op)
  "Return canonical `(NAME . ARGS)' key for `hitl-plan-op' OP."
  (cons (hitl-plan-op-name op)
        (hitl-plan-op-args op)))

(defun stax-hitl--after-steps-added (plan new-steps)
  "Mark steps in NEW-STEPS skipped when PLAN respects entry `:actions'."
  (when (plist-get (hitl-plan-metadata plan) :respect-entry-actions)
    (seq-do
     (lambda (step)
       (let* ((target (hitl-plan-step-target step))
              (actions (plist-get target :actions))
              (key (stax-hitl--op-key (hitl-plan-step-op step))))
         (when (and actions (not (member key actions)))
           (setf (hitl-plan-step-status step) 'skipped))))
     new-steps)))

(defun stax-hitl--current-target ()
  "Return the original target plist for `hitl-plan-current-step'."
  (hitl-plan-step-target hitl-plan-current-step))

(defun stax-hitl--apply-annotate (note)
  "Apply annotation NOTE to the current `hitl-plan' stax entry."
  (let* ((tr (stax-ensure-loaded))
         (eid (plist-get (stax-hitl--current-target) :entry-id)))
    (stax-annotate-entry-in-tree tr eid note)
    (stax-commit-change)))

(defun stax-hitl--apply-set-status (status-name)
  "Set status STATUS-NAME on the current `hitl-plan' stax entry."
  (let* ((tr (stax-ensure-loaded))
         (eid (plist-get (stax-hitl--current-target) :entry-id))
         (sym (if (symbolp status-name)
                  status-name
                (intern status-name))))
    (stax-set-entry-status tr eid sym)
    (stax-commit-change)))

(defun stax-hitl--apply-mark-done ()
  "Mark the current `hitl-plan' stax entry as `done'."
  (stax-hitl--apply-set-status 'done))

(defun stax-hitl--apply-remove ()
  "Remove the current `hitl-plan' stax entry from its stack."
  (let* ((tr (stax-ensure-loaded))
         (eid (plist-get (stax-hitl--current-target) :entry-id)))
    (stax-remove-entry tr eid)
    (stax-commit-change)))

(defun stax-hitl--apply-compile (command)
  "Run compilation COMMAND in the current target entry's directory."
  (let* ((raw-target (plist-get (stax-hitl--current-target) :target))
         (dir (or (plist-get raw-target :directory)
                  (when-let* ((f (plist-get raw-target :file)))
                    (file-name-directory f))
                  default-directory))
         (default-directory dir))
    (compile command)))

(defun stax-hitl--register-ops ()
  "Register `stax' operations on `hitl-plan'."
  (hitl-plan-register-op 'stax 'review
    :key ?r
    :label "review"
    :queueable t
    :apply #'ignore
    :describe (lambda () "review entry")
    :from-json (lambda (_args) nil))
  (hitl-plan-register-op 'stax 'annotate
    :key ?a
    :label "annotate"
    :queueable t
    :read-args (lambda () (list (read-string "Annotation: ")))
    :validate (lambda (note)
                (unless (stringp note)
                  "annotation must be a string"))
    :apply #'stax-hitl--apply-annotate
    :describe (lambda (note) (format "annotate: %s" note))
    :from-json (lambda (args) (list (or (map-elt args :note) "")))
    :schema '((:name "note" :type "string" :description "Entry annotation")))
  (hitl-plan-register-op 'stax 'set-status
    :key ?s
    :label "set-status"
    :queueable t
    :read-args (lambda ()
                 (list (completing-read "Status: "
                                        '("active" "finished" "failed" "done")
                                        nil t)))
    :validate (lambda (status)
                (let ((sym (if (symbolp status)
                               status
                             (intern status))))
                  (unless (memq sym stax-valid-entry-statuses)
                    (format "invalid status: %s" status))))
    :apply #'stax-hitl--apply-set-status
    :describe (lambda (status) (format "set status: %s" status))
    :from-json (lambda (args) (list (map-elt args :status)))
    :schema '((:name "status" :type "string" :description "New status")))
  (hitl-plan-register-op 'stax 'mark-done
    :key ?x
    :label "mark-done"
    :queueable t
    :apply #'stax-hitl--apply-mark-done
    :describe (lambda () "mark entry done")
    :from-json (lambda (_args) nil))
  (hitl-plan-register-op 'stax 'remove-entry
    :key ?d
    :label "remove-entry"
    :queueable nil
    :order-last t
    :apply #'stax-hitl--apply-remove
    :describe (lambda () "remove entry from stack")
    :from-json (lambda (_args) nil))
  (hitl-plan-register-op 'stax 'compile
    :key ?c
    :label "compile"
    :queueable t
    :read-args (lambda () (list (read-string "Compile command: ")))
    :validate (lambda (cmd)
                (when (or (not (stringp cmd)) (string-empty-p cmd))
                  "compile command cannot be empty"))
    :apply #'stax-hitl--apply-compile
    :describe (lambda (cmd) (format "compile: %s" cmd))
    :from-json (lambda (args) (list (map-elt args :command)))
    :schema '((:name "command" :type "string" :description "Shell command"))))

;;;###autoload
(defun stax-hitl-setup ()
  "Register the `stax' domain and operations on `hitl-plan'."
  (let ((domain (hitl-plan-register-domain 'stax
                  :label "Stax"
                  :resolve-target #'stax-hitl--resolve-target
                  :format-target #'stax-hitl--format-target
                  :visit-target #'stax-hitl--visit-target
                  :directory #'stax-hitl-plan-directory
                  :unresolved-status 'missing
                  :unresolved-message "Entry no longer exists in stax tree"
                  :after-steps-added #'stax-hitl--after-steps-added)))
    (stax-hitl--register-ops)
    domain))

;;;###autoload
(defun stax-hitl-ensure-domain ()
  "Register the `stax' HITL domain unless already registered."
  (unless (hitl-plan-get-domain 'stax)
    (stax-hitl-setup)))

(defun stax-hitl--collect-entries (tree stack-id include-children)
  "Collect `(STACK . ENTRY)' pairs for STACK-ID in TREE.
When INCLUDE-CHILDREN is non-nil, traverses child stacks depth-first."
  (if (not include-children)
      (let ((stack (stax-require-stack tree stack-id)))
        (seq-map (lambda (entry) (cons stack entry))
                 (stax-stack-entries tree stack-id)))
    (let ((frontier (list stack-id))
          (pairs nil))
      (while frontier
        (let* ((sid (pop frontier))
               (stack (stax-require-stack tree sid)))
          (seq-do (lambda (entry)
                    (push (cons stack entry) pairs))
                  (stax-stack-entries tree sid))
          (setq frontier (append (stax-stack-child-ids stack) frontier))))
      (nreverse pairs))))

;;;###autoload
(cl-defun stax-export-hitl-plan
    (tree &optional stack-id &key include-children ops execution description directory review)
  "Stage entries from STACK-ID in TREE as a resumable `hitl-plan'.
When INCLUDE-CHILDREN is non-nil, includes descendant stacks.
OPS defaults to distinct attached entry `:actions', or `((review))'.
EXECUTION is `bulk' or `steps'.  When REVIEW is non-nil, opens the
review buffer."
  (interactive
   (let ((tr (stax-ensure-loaded)))
     (list tr (stax-effective-stack-id tr)
           :include-children current-prefix-arg
           :review t)))
  (stax-hitl-ensure-domain)
  (let* ((tr (or tree (stax-ensure-loaded)))
         (sid (or stack-id (stax-tree-root-id tr)))
         (stack (stax-require-stack tr sid))
         (pairs (stax-hitl--collect-entries tr sid include-children)))
    (unless pairs
      (user-error "Stack %s has no active entries to export"
                  (stax-stack-title stack)))
    (let* ((targets
            (seq-map
             (lambda (pair)
               (let ((st (car pair))
                     (en (cdr pair)))
                 (list :entry-id (stax-entry-id en)
                       :stack-id (stax-stack-id st)
                       :stack-title (stax-stack-title st)
                       :label (stax-entry-label en)
                       :target (stax-entry-target en)
                       :actions (stax-entry-actions en))))
             pairs))
           (attached-ops
            (seq-uniq (seq-mapcat (lambda (pair)
                                    (stax-entry-actions (cdr pair)))
                                  pairs)))
           (use-attached (and (null ops) attached-ops))
           (plan-ops (or ops attached-ops '((review))))
           (plan (hitl-plan-create
                  :domain 'stax
                  :description (or description
                                   (format "stax: %s" (stax-stack-title stack)))
                  :targets targets
                  :ops plan-ops
                  :execution (or execution 'bulk)
                  :directory directory
                  :metadata (list :stack-id sid
                                  :respect-entry-actions (and use-attached t)))))
      (when (and review (fboundp 'hitl-plan-review))
        (hitl-plan-review plan))
      plan)))

(provide 'stax-hitl)
;;; stax-hitl.el ends here
