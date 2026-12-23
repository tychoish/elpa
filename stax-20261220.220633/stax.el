;;; stax.el --- Curated working contexts and reminders -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (annotated-completing-read "0.1") (alert "1.2") (compat "29.1") (transient "0.4.0") (hitl "0.1.0") (mcpkit "0.1.0"))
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

;; Stax is a deliberate focus queue for Emacs.  Park working contexts in
;; a rooted tree of stacks, attach short reminders, track selected-window
;; attention, receive opt-in cadence/inactivity/completion reminders, and
;; export stacks as editable Org capture drafts or resumable HITL plans.
;;
;; Loading `stax' has no global side effects.  Enable `stax-mode' to
;; start attention tracking, reminder polling, and completion adapters.

;;; Code:

(defgroup stax nil
  "Curated working contexts and reminders."
  :group 'convenience
  :prefix "stax-")

(require 'stax-global)
(require 'stax-model)
(require 'stax-store)
(require 'stax-reminders)
(require 'stax-adapters)
(require 'stax-export)
(require 'stax-ui)
(require 'stax-plan)

(autoload 'stax-mcp-register "stax-mcp" nil t)
(autoload 'stax-mcp-start "stax-mcp" nil t)

;;;###autoload
(defun stax-add-current (&optional annotation stack-id)
  "Add the current buffer and place to the active stack.
ANNOTATION is an optional reminder note; interactively prompts for one.
With `\\[universal-argument]', also prompts for STACK-ID (defaults to
`stax-effective-stack-id')."
  (interactive
   (let* ((tr (stax-ensure-loaded))
          (sid (if current-prefix-arg
                   (or (stax-ui-select-stack tr "Add to stack: ")
                       (stax-effective-stack-id tr))
                 (stax-effective-stack-id tr)))
          (note (read-string (format "Reminder for %s (optional): "
                                     (buffer-name (current-buffer))))))
     (list note sid)))
  (with-stax-mutation tr
    (let* ((sid (or stack-id (stax-effective-stack-id tr)))
           (buf (current-buffer))
           (entry (stax-add-entry
                   tr sid (buffer-name buf)
                   :annotation (or annotation "")
                   :target (stax-capture-target buf))))
      (when (called-interactively-p 'interactive)
        (message "stax: added %s to %s"
                 (stax-entry-label entry)
                 (stax-stack-title (stax-get-stack tr sid))))
      entry)))

;;;###autoload
(defun stax-pick ()
  "Pick an entry in the current stack (root by default) and visit it."
  (interactive)
  (let ((tr (stax-ensure-loaded)))
    (when-let* ((eid (stax-ui-pick-entry-id tr)))
      (stax-restore-entry tr eid))))

;;;###autoload
(defun stax-pick-anywhere ()
  "Pick an entry across all stacks and visit it."
  (interactive)
  (let ((tr (stax-ensure-loaded)))
    (when-let* ((eid (stax-ui-pick-anywhere tr)))
      (stax-restore-entry tr eid))))

;;;###autoload
(defun stax-dashboard ()
  "Display the compact stax focus dashboard."
  (interactive)
  (stax-ui-show-dashboard))

;;;###autoload
(defun stax-select-stack ()
  "Interactively choose the current active stax stack."
  (interactive)
  (stax-ui-select-stack))

;;;###autoload
(defun stax-create-stack (title &optional parent-id)
  "Create a new child stack with TITLE under PARENT-ID (or current stack)."
  (interactive
   (let* ((tr (stax-ensure-loaded))
          (pid (if current-prefix-arg
                   (or (stax-ui-select-stack tr "Parent stack: ")
                       (stax-effective-stack-id tr))
                 (stax-effective-stack-id tr)))
          (name (read-string "Child stack title: ")))
     (list name pid)))
  (with-stax-mutation tr
    (let* ((pid (or parent-id (stax-effective-stack-id tr)))
           (child (stax-create-child-stack tr pid title)))
      (stax-set-current-stack (stax-stack-id child) tr)
      child)))

;;;###autoload
(defun stax-annotate (&optional entry-id annotation)
  "Annotate ENTRY-ID (picked interactively when nil) with ANNOTATION."
  (interactive)
  (with-stax-mutation tr
    (when-let* ((eid (or entry-id
                         (stax-ui-pick-entry-id tr nil "Annotate entry: "))))
      (let* ((entry (stax-require-entry tr eid))
             (note (or annotation
                       (read-string (format "Annotation for %s: "
                                            (stax-entry-label entry))
                                    (stax-entry-annotation entry)))))
        (stax-annotate-entry-in-tree tr eid note)))))

;;;###autoload
(defun stax-remove (&optional entry-id)
  "Remove ENTRY-ID from its stack (picked interactively when nil)."
  (interactive)
  (with-stax-mutation tr
    (when-let* ((eid (or entry-id
                         (stax-ui-pick-entry-id tr nil "Remove entry: "))))
      (stax-remove-entry tr eid))))

;;;###autoload
(defun stax-configure-reminder (&optional entry-id)
  "Configure reminder policy for ENTRY-ID (picked interactively when nil)."
  (interactive)
  (let ((tr (stax-ensure-loaded)))
    (when-let* ((eid (or entry-id
                         (stax-ui-pick-entry-id tr nil "Reminder for entry: "))))
      (stax-ui-configure-entry-reminder tr eid))))

;;;###autoload
(defun stax-snooze (&optional entry-id minutes)
  "Snooze reminders on ENTRY-ID for MINUTES (prompted when nil)."
  (interactive)
  (let ((tr (stax-ensure-loaded)))
    (when-let* ((eid (or entry-id
                         (stax-ui-pick-entry-id tr nil "Snooze entry: "))))
      (stax-ui-snooze-entry tr eid minutes))))

;;;###autoload
(defun stax-enqueue-entry-asq (&optional entry-id)
  "Enqueue ENTRY-ID (picked interactively when nil) into `agent-shell-queue'."
  (interactive)
  (let ((tr (stax-ensure-loaded)))
    (when-let* ((eid (or entry-id
                         (stax-ui-pick-entry-id tr nil "Queue entry: "))))
      (stax-enqueue-asq tr eid))))

;;;###autoload
(defun stax-run-entry-workflow (&optional entry-id)
  "Dispatch an `agent-shell-workflow' for ENTRY-ID."
  (interactive)
  (let ((tr (stax-ensure-loaded)))
    (when-let* ((eid (or entry-id
                         (stax-ui-pick-entry-id tr nil "Workflow for entry: "))))
      (stax-dispatch-workflow tr eid))))

;;;###autoload
(defalias 'stax-export #'stax-export-capture)

;;;###autoload
(define-minor-mode stax-mode
  "Global minor mode enabling stax attention, reminders, and adapters."
  :global t
  :group 'stax
  (if stax-mode
      (progn
        (stax-ensure-loaded)
        (stax-enable-reminders)
        (stax-enable-adapters))
    (stax-disable-adapters)
    (stax-disable-reminders)
    (stax-ui--cancel-auto-hide)
    (stax-flush-save)))

(provide 'stax)
;;; stax.el ends here
