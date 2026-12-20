;;; stax-ui.el --- Compact dashboard and ACR picker for stax -*- lexical-binding: t; -*-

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

;; Interactive UI for stax: an `annotated-completing-read' picker that
;; returns stable entry IDs without flattening descendant stacks, and a
;; compact `special-mode' dashboard designed for narrow side windows
;; with graceful text-only icon fallbacks.

;;; Code:

(require 'annotated-completing-read)
(require 'compat)
(require 'map)
(require 'seq)
(require 'stax-adapters)
(require 'stax-export)
(require 'stax-hitl)
(require 'stax-model)
(require 'stax-reminders)
(require 'stax-store)
(require 'subr-x)
(require 'transient)

(declare-function nerd-icons-icon-for-mode "nerd-icons" (mode &rest args))
(declare-function stax-add-current "stax" (&optional annotation stack-id))
(declare-function stax-pick "stax" ())
(declare-function stax-pick-anywhere "stax" ())
(declare-function stax-dashboard "stax" ())
(declare-function stax-select-stack "stax" ())
(declare-function stax-create-stack "stax" (title &optional parent-id))
(declare-function stax-annotate "stax" (&optional entry-id annotation))
(declare-function stax-remove "stax" (&optional entry-id))
(declare-function stax-configure-reminder "stax" (&optional entry-id))
(declare-function stax-snooze "stax" (&optional entry-id minutes))
(declare-function stax-enqueue-entry-asq "stax" (&optional entry-id))
(declare-function stax-run-entry-workflow "stax" (&optional entry-id))
(declare-function stax-mode "stax" (&optional arg))
(declare-function stax-plan-signoff "stax-plan" (&optional plan-file force accept-defaults))
(declare-function stax-plan-revise "stax-plan" (&optional plan-file feedback-buf))
(declare-function stax-plan-start "stax-plan" (&optional plan-file profile))
(declare-function stax-plan-submit-review "stax-plan" (&optional review-file plan-id))
(declare-function stax-plan-dispatch "stax-plan" ())

(autoload 'stax-plan-signoff "stax-plan" nil t)
(autoload 'stax-plan-revise "stax-plan" nil t)
(autoload 'stax-plan-start "stax-plan" nil t)
(autoload 'stax-plan-submit-review "stax-plan" nil t)
(autoload 'stax-plan-dispatch "stax-plan" nil t)

(defconst stax-dashboard-buffer-name "*stax*"
  "Buffer name for the stax compact dashboard.")

(defcustom stax-use-unicode-icons t
  "When non-nil, render compact Unicode indicators in the dashboard.
Falls back to plain ASCII markers when nil or on non-UTF-8 terminals."
  :type 'boolean
  :group 'stax)

(defcustom stax-use-nerd-icons nil
  "When non-nil and `nerd-icons' is loaded, prepend mode icons."
  :type 'boolean
  :group 'stax)

(defcustom stax-dashboard-use-side-window t
  "When non-nil, display `*stax*' in a side window via `display-buffer'."
  :type 'boolean
  :group 'stax)

(defcustom stax-dashboard-side 'right
  "Side of the frame used when `stax-dashboard-use-side-window' is t."
  :type '(choice (const left) (const right) (const bottom) (const top))
  :group 'stax)

(defcustom stax-dashboard-window-width 44
  "Width in columns for the side-window stax dashboard."
  :type 'integer
  :group 'stax)

(defcustom stax-dashboard-show-done nil
  "When non-nil, display entries marked `done' in the dashboard."
  :type 'boolean
  :group 'stax)

(defcustom stax-dashboard-hide-mode-line t
  "When non-nil, hide the mode line in the `*stax*' dashboard buffer."
  :type 'boolean
  :group 'stax)

(defcustom stax-dashboard-no-other-window t
  "When non-nil, mark the `*stax*' side window with `no-other-window'.
This makes `other-window' skip the dashboard pane."
  :type 'boolean
  :group 'stax)

(defcustom stax-dashboard-auto-hide-delay 10
  "Seconds before an unselected `*stax*' dashboard window auto-hides.
When nil or non-positive, auto-hide is disabled."
  :type '(choice (const :tag "Disabled" nil) number)
  :group 'stax)

(defvar stax-ui--auto-hide-timer nil
  "One-shot timer used to auto-hide an unselected `*stax*' window.")

(defvar stax-current-stack-id nil
  "Explicitly selected stack ID for UI operations, or nil for root.")

(defface stax-stack-title-face
  '((t :inherit bold))
  "Face for stack titles in the stax dashboard."
  :group 'stax)

(defface stax-current-stack-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the active current stack header."
  :group 'stax)

(defface stax-finished-face
  '((t :inherit success))
  "Face for finished entry status badges."
  :group 'stax)

(defface stax-failed-face
  '((t :inherit error))
  "Face for failed or unavailable entry status badges."
  :group 'stax)

(defface stax-annotation-face
  '((t :inherit shadow))
  "Face for entry annotations and age metadata."
  :group 'stax)

(defun stax-effective-stack-id (&optional tree)
  "Return the active stack ID in TREE, falling back to root."
  (let ((tr (or tree (stax-ensure-loaded))))
    (if (and stax-current-stack-id
             (stax-get-stack tr stax-current-stack-id))
        stax-current-stack-id
      (stax-tree-root-id tr))))

(defun stax-set-current-stack (stack-id &optional tree)
  "Set `stax-current-stack-id' to STACK-ID after validating in TREE."
  (let ((tr (or tree (stax-ensure-loaded))))
    (stax-require-stack tr stack-id)
    (setq stax-current-stack-id stack-id)))

(defun stax--unicode-ok-p ()
  "Return non-nil when Unicode glyphs should be used in UI rendering."
  (and stax-use-unicode-icons
       (char-displayable-p ?▸)
       (char-displayable-p ?✓)))

(defun stax--status-badge (entry)
  "Return a propertized compact status badge for ENTRY."
  (let ((unicode (stax--unicode-ok-p)))
    (pcase (stax-entry-status entry)
      ('finished
       (propertize (if unicode
                       "✓ finished"
                     "[ok] finished")
                   'face 'stax-finished-face))
      ('failed
       (propertize (if unicode
                       "✗ failed"
                     "[err] failed")
                   'face 'stax-failed-face))
      ('unavailable
       (propertize (if unicode
                       "! missing"
                     "[!] missing")
                   'face 'stax-failed-face))
      ('done
       (propertize (if unicode
                       "· done"
                     "[done]")
                   'face 'stax-annotation-face))
      (_
       (let* ((now (stax-now))
              (attended (or (stax-entry-last-attended entry)
                            (stax-entry-created-at entry)
                            now))
              (age (- now attended)))
         (if (>= age 60)
             (propertize (format "%s idle" (stax-format-duration age))
                         'face 'stax-annotation-face)
           (propertize "active" 'face 'stax-annotation-face)))))))

(defun stax--entry-icon (entry)
  "Return optional icon prefix for ENTRY with text-only fallback."
  (let ((mode (plist-get (stax-entry-target entry) :major-mode)))
    (if (and stax-use-nerd-icons
             mode
             (featurep 'nerd-icons)
             (fboundp 'nerd-icons-icon-for-mode))
        (concat (or (ignore-errors (nerd-icons-icon-for-mode mode)) "") " ")
      "")))

(defun stax-ui--stack-path-label (tree stack)
  "Return breadcrumb title string for STACK in TREE."
  (mapconcat #'stax-stack-title
             (stax-stack-path tree (stax-stack-id stack))
             " / "))

(defun stax-ui-select-stack (&optional tree prompt)
  "Prompt for a stack in TREE using `annotated-completing-read'.
PROMPT overrides the minibuffer prompt.  Sets `stax-current-stack-id'
and refreshes the dashboard when open."
  (interactive)
  (let* ((tr (or tree (stax-ensure-loaded)))
         (triples
          (seq-map
           (lambda (s)
             (let* ((sid (stax-stack-id s))
                    (path (stax-ui--stack-path-label tr s))
                    (ecount (length (stax-stack-entries tr sid)))
                    (ccount (length (stax-stack-child-ids s)))
                    (ann (format "%d %s, %d %s"
                                 ecount (if (= ecount 1)
                                            "entry"
                                          "entries")
                                 ccount (if (= ccount 1)
                                            "child"
                                          "children"))))
               (cons path (cons ann sid))))
           (stax-tree-all-stacks tr)))
         (choice (annotated-completing-read
                  triples
                  :prompt (or prompt "Stack: ")
                  :require-match t
                  :category 'stax-stack
                  :or-nil t)))
    (when choice
      (stax-set-current-stack choice tr)
      (stax-dashboard-refresh-if-visible)
      choice)))

(defun stax-ui--entry-annotation (entry)
  "Return display annotation for ENTRY, adding question count when present."
  (let* ((note (or (stax-entry-annotation entry) ""))
         (qcount (plist-get (stax-entry-target entry) :question-count))
         (qtag (when (and (integerp qcount)
                          (> qcount 0)
                          (not (string-match-p (format "\\b%dq\\b" qcount) note)))
                 (format "%dq" qcount))))
    (cond
     ((and qtag (not (string-empty-p note)))
      (format "%s  %s" qtag note))
     (qtag
      qtag)
     (t
      note))))

(defun stax-ui--build-pick-candidates (tree stack-id &optional include-nav)
  "Build ACR triples `(DISPLAY ANNOTATION . TARGET)' for STACK-ID in TREE.
Disambiguates duplicate entry labels using entry IDs while keeping
the returned target as `(:entry ENTRY-ID)' or `(:stack STACK-ID)'.
When INCLUDE-NAV is non-nil, includes parent and child stack targets."
  (let* ((stack (stax-require-stack tree stack-id))
         (entries (stax-stack-entries tree stack-id))
         (counts (make-hash-table :test #'equal))
         (triples nil))
    (seq-do (lambda (e)
              (let ((lbl (stax-entry-label e)))
                (setf (map-elt counts lbl) (1+ (or (map-elt counts lbl) 0)))))
            entries)
    (setq triples
          (seq-map
           (lambda (e)
             (let* ((lbl (stax-entry-label e))
                    (eid (stax-entry-id e))
                    (display (if (> (or (map-elt counts lbl) 0) 1)
                                 (format "%s [%s]" lbl eid)
                               lbl))
                    (badge (substring-no-properties (stax--status-badge e)))
                    (note (stax-ui--entry-annotation e))
                    (ann (if (string-empty-p note)
                             badge
                           (format "%s  %s" badge note))))
               (cons display (cons ann (list :entry eid)))))
           entries))
    (when include-nav
      (when-let* ((pid (stax-stack-parent-id stack))
                  (parent (stax-get-stack tree pid)))
        (setq triples
              (append triples
                      (list (cons (format ".. [%s]" (stax-stack-title parent))
                                  (cons "parent stack" (list :stack pid)))))))
      (setq triples
            (append
             triples
             (seq-map
              (lambda (child)
                (let* ((cid (stax-stack-id child))
                       (cnt (length (stax-stack-entries tree cid)))
                       (prefix (if (stax--unicode-ok-p)
                                   "▸ "
                                 "> ")))
                  (cons (format "%s%s" prefix (stax-stack-title child))
                        (cons (format "child stack (%d)" cnt)
                              (list :stack cid)))))
              (stax-stack-children tree stack-id)))))
    triples))

(defun stax-ui-pick-entry-id (&optional tree stack-id prompt)
  "Pick an entry in STACK-ID of TREE and return its stable entry ID.
Allows navigating into child or parent stacks without flattening."
  (let* ((tr (or tree (stax-ensure-loaded)))
         (sid (or stack-id (stax-effective-stack-id tr)))
         (done nil)
         (selected-id nil))
    (while (not done)
      (let* ((stack (stax-require-stack tr sid))
             (triples (stax-ui--build-pick-candidates tr sid t)))
        (if (null triples)
            (progn
              (message "stax: stack %s is empty" (stax-stack-title stack))
              (setq done t))
          (let ((choice
                 (annotated-completing-read
                  triples
                  :prompt (or prompt
                              (format "stax [%s]: "
                                      (stax-ui--stack-path-label tr stack)))
                  :require-match t
                  :category 'stax-entry
                  :or-nil t)))
            (pcase choice
              (`(:stack ,next-sid)
               (setq sid next-sid)
               (stax-set-current-stack next-sid tr))
              (`(:entry ,eid)
               (setq selected-id eid)
               (setq done t))
              (_
               (setq done t)))))))
    selected-id))

(defun stax-ui-pick-anywhere (&optional tree prompt)
  "Pick an entry across all stacks in TREE, grouped by stack path.
PROMPT overrides the minibuffer prompt.  Returns the selected entry ID
or nil."
  (let* ((tr (or tree (stax-ensure-loaded)))
         (entries (seq-filter (lambda (e)
                                (not (eq (stax-entry-status e) 'done)))
                              (stax-tree-all-entries tr)))
         (counts (make-hash-table :test #'equal))
         (stack-labels (make-hash-table :test #'equal)))
    (seq-do (lambda (e)
              (let ((lbl (stax-entry-label e)))
                (setf (map-elt counts lbl)
                      (1+ (or (map-elt counts lbl) 0)))))
            entries)
    (if (null entries)
        (progn
          (message "stax: no active entries")
          nil)
      (let ((triples
             (seq-map
              (lambda (e)
                (let* ((lbl (stax-entry-label e))
                       (eid (stax-entry-id e))
                       (sid (stax-entry-stack-id e))
                       (spath (or (map-elt stack-labels sid)
                                  (setf (map-elt stack-labels sid)
                                        (stax-ui--stack-path-label
                                         tr (stax-require-stack tr sid)))))
                       (display (if (> (or (map-elt counts lbl) 0) 1)
                                    (format "%s [%s]" lbl eid)
                                  lbl))
                       (badge (substring-no-properties (stax--status-badge e)))
                       (note (stax-ui--entry-annotation e))
                       (ann (if (string-empty-p note)
                                badge
                              (format "%s  %s" badge note))))
                  (cons display (cons ann (cons eid spath)))))
              entries)))
        (annotated-completing-read
         (seq-map (lambda (item)
                    (cons (car item) (cons (cadr item) (caddr item))))
                  triples)
         :prompt (or prompt "Find entry: ")
         :require-match t
         :category 'stax-entry
         :group-name (lambda (cand)
                       (when-let* ((row (assoc cand triples)))
                         (cdddr row)))
         :or-nil t)))))

(defun stax-ui--render-stack (tree stack depth &optional current-id)
  "Render STACK in TREE at indentation DEPTH into the current buffer."
  (let* ((sid (stax-stack-id stack))
         (indent (make-string (* depth 2) ?\s))
         (unicode (stax--unicode-ok-p))
         (collapsed (stax-stack-collapsed stack))
         (entries (stax-stack-entries tree sid stax-dashboard-show-done))
         (children (stax-stack-children tree sid))
         (ecount (length entries))
         (ccount (length children))
         (marker (if collapsed
                     (if unicode
                         "▸ "
                       "> ")
                   (if unicode
                       "▾ "
                     "v ")))
         (is-current (equal sid current-id))
         (header-face (if is-current
                          'stax-current-stack-face
                        'stax-stack-title-face))
         (summary (format "[%d %s%s]"
                          ecount
                          (if (= ecount 1)
                              "entry"
                            "entries")
                          (if (> ccount 0)
                              (format ", %d %s"
                                      ccount
                                      (if (= ccount 1)
                                          "child"
                                        "children"))
                            "")))
         (start (point)))
    (insert indent
            (propertize (concat marker (stax-stack-title stack)) 'face header-face)
            (if is-current
                " *"
              "")
            "  "
            (propertize summary 'face 'stax-annotation-face)
            "\n")
    (put-text-property start (point) 'stax-kind 'stack)
    (put-text-property start (point) 'stax-id sid)
    (put-text-property start (point) 'stax-stack-id sid)
    (unless collapsed
      (let ((e-indent (make-string (* (1+ depth) 2) ?\s)))
        (seq-do
         (lambda (entry)
           (let ((e-start (point))
                 (note (stax-ui--entry-annotation entry))
                 (ctx (stax-entry-status-context entry)))
             (insert e-indent
                     (stax--entry-icon entry)
                     (stax-entry-label entry)
                     "  "
                     (stax--status-badge entry))
             (cond
              ((and (stringp note) (not (string-empty-p note)))
               (insert "  " (propertize note 'face 'stax-annotation-face)))
              ((and (eq (stax-entry-status entry) 'unavailable)
                    (stringp ctx)
                    (not (string-empty-p ctx)))
               (insert "  " (propertize ctx 'face 'stax-annotation-face))))
             (insert "\n")
             (put-text-property e-start (point) 'stax-kind 'entry)
             (put-text-property e-start (point) 'stax-id (stax-entry-id entry))
             (put-text-property e-start (point) 'stax-stack-id sid)))
         entries)
        (seq-do
         (lambda (child)
           (stax-ui--render-stack tree child (1+ depth) current-id))
         children)))))

(defun stax-ui--apply-mode-line ()
  "Apply `stax-dashboard-hide-mode-line' to the current dashboard buffer."
  (if stax-dashboard-hide-mode-line
      (setq-local mode-line-format nil)
    (when (and (local-variable-p 'mode-line-format)
               (null mode-line-format))
      (kill-local-variable 'mode-line-format)))
  (force-mode-line-update))

(defun stax-dashboard-refresh ()
  "Re-render the `*stax*' dashboard buffer from the active tree."
  (interactive)
  (let* ((tr (stax-ensure-loaded))
         (cur-sid (stax-effective-stack-id tr))
         (buf (get-buffer-create stax-dashboard-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'stax-dashboard-mode)
        (stax-dashboard-mode))
      (stax-ui--apply-mode-line)
      (let ((inhibit-read-only t)
            (line (line-number-at-pos)))
        (erase-buffer)
        (insert (propertize "stax" 'face 'stax-stack-title-face)
                "  "
                (propertize (format "current: %s"
                                    (stax-ui--stack-path-label
                                     tr (stax-get-stack tr cur-sid)))
                            'face 'stax-annotation-face)
                "\n"
                (propertize "RET visit  a note  d rm  b rebind  r remind  z snooze  ? menu"
                            'face 'stax-annotation-face)
                "\n\n")
        (stax-ui--render-stack
         tr (stax-get-stack tr (stax-tree-root-id tr)) 0 cur-sid)
        (goto-char (point-min))
        (forward-line (min (1- line) (count-lines (point-min) (point-max))))))
    buf))

(defun stax-dashboard-refresh-if-visible ()
  "Refresh `*stax*' if it currently exists."
  (when (get-buffer stax-dashboard-buffer-name)
    (stax-dashboard-refresh)))

(defun stax-dashboard--item-at-point ()
  "Return `(:kind KIND :id ID :stack-id SID)' at point, or nil."
  (when-let* ((kind (get-text-property (point) 'stax-kind))
              (id (get-text-property (point) 'stax-id))
              (sid (get-text-property (point) 'stax-stack-id)))
    (list :kind kind :id id :stack-id sid)))

(defun stax-dashboard--require-entry-id ()
  "Return the entry ID at point in `*stax*', or signal `user-error'."
  (let ((item (stax-dashboard--item-at-point)))
    (unless (eq (plist-get item :kind) 'entry)
      (user-error "Point is not on a stax entry"))
    (plist-get item :id)))

(defun stax-dashboard-activate ()
  "Visit the entry at point or select/toggle the stack at point."
  (interactive)
  (let ((tr (stax-ensure-loaded))
        (item (stax-dashboard--item-at-point)))
    (pcase (plist-get item :kind)
      ('entry
       (stax-restore-entry tr (plist-get item :id))
       (stax-dashboard-refresh-if-visible))
      ('stack
       (let ((sid (plist-get item :id)))
         (stax-set-current-stack sid tr)
         (stax-dashboard-refresh)))
      (_ (user-error "No stax entry or stack at point")))))

(defun stax-ui-configure-entry-reminder (tree entry-id)
  "Interactively configure reminder policy on ENTRY-ID in TREE."
  (let ((policy (annotated-completing-read
                 '(("inactivity" "Alert after N minutes without attention")
                   ("cadence" "Alert every N minutes")
                   ("completed" "Alert after completion persists")
                   ("disable" "Disable reminders on this entry"))
                 :prompt "Reminder policy: "
                 :require-match t
                 :or-nil t)))
    (pcase policy
      ("inactivity"
       (let ((mins (read-number "Inactivity threshold (minutes): " 60)))
         (stax-configure-entry-reminder tree entry-id :inactivity (* mins 60))))
      ("cadence"
       (let ((mins (read-number "Cadence interval (minutes): " 30)))
         (stax-configure-entry-reminder tree entry-id :cadence (* mins 60))))
      ("completed"
       (let ((mins (read-number "Completed-age threshold (minutes): " 10)))
         (stax-configure-entry-reminder tree entry-id :completed (* mins 60))))
      ("disable"
       (stax-disable-entry-reminder tree entry-id t)))
    (stax-commit-change)))

(defun stax-ui-snooze-entry (tree entry-id &optional minutes)
  "Snooze ENTRY-ID in TREE for MINUTES (prompted when nil)."
  (let ((mins (or minutes (read-number "Snooze for minutes: " 30))))
    (stax-snooze-entry tree entry-id (* mins 60))
    (stax-commit-change)
    (message "stax: snoozed for %d minutes" mins)))

(defun stax-dashboard-toggle-collapse ()
  "Toggle collapsed state of the stack at point."
  (interactive)
  (with-stax-mutation tr
    (let ((sid (plist-get (stax-dashboard--item-at-point) :stack-id)))
      (unless sid
        (user-error "No stack at point"))
      (let ((stack (stax-require-stack tr sid)))
        (setf (stax-stack-collapsed stack)
              (not (stax-stack-collapsed stack)))))))

(defun stax-dashboard-annotate ()
  "Edit annotation on the entry at point."
  (interactive)
  (with-stax-mutation tr
    (let* ((eid (stax-dashboard--require-entry-id))
           (entry (stax-require-entry tr eid))
           (note (read-string (format "Annotation for %s: "
                                      (stax-entry-label entry))
                              (stax-entry-annotation entry))))
      (stax-annotate-entry-in-tree tr eid note))))

(defun stax-dashboard-remove ()
  "Remove the entry at point.  Rejects stack headings."
  (interactive)
  (with-stax-mutation tr
    (let ((item (stax-dashboard--item-at-point)))
      (pcase (plist-get item :kind)
        ('stack
         (user-error "Child stacks cannot be removed with entry removal"))
        ('entry
         (stax-remove-entry tr (plist-get item :id)))
        (_ (user-error "No stax entry at point"))))))

(defun stax-dashboard-toggle-done ()
  "Toggle `done' / `active' status on the entry at point."
  (interactive)
  (with-stax-mutation tr
    (let* ((eid (stax-dashboard--require-entry-id))
           (entry (stax-require-entry tr eid))
           (next (if (eq (stax-entry-status entry) 'done)
                     'active
                   'done)))
      (stax-set-entry-status tr eid next))))

(defun stax-dashboard-toggle-show-done ()
  "Toggle visibility of `done' entries in the `*stax*' dashboard."
  (interactive)
  (setq stax-dashboard-show-done (not stax-dashboard-show-done))
  (stax-dashboard-refresh))

(defun stax-dashboard-rebind ()
  "Rebind the entry at point to another live buffer."
  (interactive)
  (with-stax-mutation tr
    (let* ((eid (stax-dashboard--require-entry-id))
           (buf-names (seq-map #'buffer-name
                               (seq-remove (lambda (b)
                                             (or (minibufferp b)
                                                 (equal (buffer-name b)
                                                        stax-dashboard-buffer-name)))
                                           (buffer-list))))
           (picked (completing-read "Rebind to buffer: " buf-names nil t)))
      (stax-rebind-entry tr eid (get-buffer picked)))))

(defun stax-dashboard-move-up ()
  "Move the entry at point up one slot in its stack."
  (interactive)
  (with-stax-mutation tr
    (stax-move-entry tr (stax-dashboard--require-entry-id) 'up)))

(defun stax-dashboard-move-down ()
  "Move the entry at point down one slot in its stack."
  (interactive)
  (with-stax-mutation tr
    (stax-move-entry tr (stax-dashboard--require-entry-id) 'down)))

(defun stax-dashboard-create-child ()
  "Create a child stack under the stack at point (or current stack)."
  (interactive)
  (with-stax-mutation tr
    (let* ((item (stax-dashboard--item-at-point))
           (parent-id (or (plist-get item :stack-id)
                          (stax-effective-stack-id tr)))
           (title (read-string "Child stack title: "))
           (child (stax-create-child-stack tr parent-id title)))
      (stax-set-current-stack (stax-stack-id child) tr))))

(defun stax-dashboard-up-stack ()
  "Move `stax-current-stack-id' to its parent stack."
  (interactive)
  (let* ((tr (stax-ensure-loaded))
         (cur (stax-require-stack tr (stax-effective-stack-id tr)))
         (pid (stax-stack-parent-id cur)))
    (if pid
        (progn
          (stax-set-current-stack pid tr)
          (stax-dashboard-refresh))
      (message "stax: already at root stack"))))

(defun stax-dashboard-snooze ()
  "Snooze reminders on the entry at point."
  (interactive)
  (stax-ui-snooze-entry (stax-ensure-loaded)
                        (stax-dashboard--require-entry-id)))

(defun stax-dashboard-configure-reminder ()
  "Configure reminder policy on the entry at point."
  (interactive)
  (stax-ui-configure-entry-reminder (stax-ensure-loaded)
                                    (stax-dashboard--require-entry-id)))

(defun stax-dashboard-export ()
  "Export the stack at point (or current stack) via Org capture."
  (interactive)
  (let* ((tr (stax-ensure-loaded))
         (item (stax-dashboard--item-at-point))
         (sid (or (plist-get item :stack-id)
                  (stax-effective-stack-id tr))))
    (stax-export-capture tr sid)))

(defun stax-dashboard-export-hitl ()
  "Export the stack at point (or current stack) as a `hitl-plan'."
  (interactive)
  (let* ((tr (stax-ensure-loaded))
         (item (stax-dashboard--item-at-point))
         (sid (or (plist-get item :stack-id)
                  (stax-effective-stack-id tr))))
    (stax-export-hitl-plan tr sid :review t)))

(defun stax-dashboard-enqueue-asq ()
  "Enqueue the entry at point into `agent-shell-queue'."
  (interactive)
  (stax-enqueue-asq (stax-ensure-loaded)
                    (stax-dashboard--require-entry-id)))

(defun stax-dashboard-run-workflow ()
  "Dispatch an `agent-shell-workflow' for the entry at point."
  (interactive)
  (stax-dispatch-workflow (stax-ensure-loaded)
                          (stax-dashboard--require-entry-id)))

;;;###autoload
(defun stax-dashboard-set-side (side)
  "Set `stax-dashboard-side' to SIDE and redisplay if `*stax*' is visible."
  (interactive
   (list (intern
          (completing-read
           "Dashboard side: " '("left" "right") nil t nil nil
           (when (memq stax-dashboard-side '(left right))
             (symbol-name stax-dashboard-side))))))
  (let ((target (if (stringp side) (intern side) side)))
    (unless (memq target '(left right top bottom))
      (user-error "Invalid dashboard side: %s" side))
    (setq stax-dashboard-side target)
    (when-let* ((win (get-buffer-window stax-dashboard-buffer-name t)))
      (when (window-live-p win)
        (let ((was-selected (eq win (selected-window)))
              (frame (window-frame win)))
          (when (window-parent win)
            (delete-window win))
          (let ((new-win (with-selected-frame frame
                           (stax-ui-show-dashboard))))
            (when (and was-selected (window-live-p new-win))
              (select-window new-win))))))
    (message "stax: dashboard side set to %s" target)
    target))

;;;###autoload
(defun stax-dashboard-toggle-side ()
  "Flip `stax-dashboard-side' between `left' and `right' and redisplay."
  (interactive)
  (stax-dashboard-set-side (if (eq stax-dashboard-side 'left) 'right 'left)))

;;;###autoload
(transient-define-prefix stax-dispatch ()
  "Dispatch menu for stax stacks, entries, reminders, and exports."
  [["Stacks & Navigation"
    ("a" "Add current buffer" stax-add-current)
    ("p" "Pick in stack" stax-pick)
    ("f" "Find across stacks" stax-pick-anywhere)
    ("d" "Open dashboard" stax-dashboard)
    ("l" "Toggle dashboard side" stax-dashboard-toggle-side)
    ("s" "Select stack" stax-select-stack)
    ("c" "Create child stack" stax-create-stack)]
   ["Entry Actions"
    ("n" "Annotate entry" stax-annotate)
    ("x" "Remove entry" stax-remove)
    ("r" "Configure reminder" stax-configure-reminder)
    ("z" "Snooze entry" stax-snooze)]
   ["Export & Integrations"
    ("e" "Export Org capture" stax-export-capture)
    ("h" "Export HITL plan" stax-export-hitl-plan)
    ("t" "Send to ASQ queue" stax-enqueue-entry-asq)
    ("w" "Run agent workflow" stax-run-entry-workflow)
    ("m" "Toggle stax-mode" stax-mode)]])

(defvar stax-dashboard-mode-map
  (let ((m (make-sparse-keymap)))
    (keymap-set m "RET" #'stax-dashboard-activate)
    (keymap-set m "o" #'stax-dashboard-activate)
    (keymap-set m "TAB" #'stax-dashboard-toggle-collapse)
    (keymap-set m "n" #'next-line)
    (keymap-set m "p" #'previous-line)
    (keymap-set m "a" #'stax-dashboard-annotate)
    (keymap-set m "b" #'stax-dashboard-rebind)
    (keymap-set m "d" #'stax-dashboard-remove)
    (keymap-set m "k" #'stax-dashboard-remove)
    (keymap-set m "x" #'stax-dashboard-toggle-done)
    (keymap-set m "v" #'stax-dashboard-toggle-show-done)
    (keymap-set m "c" #'stax-dashboard-create-child)
    (keymap-set m "s" #'stax-ui-select-stack)
    (keymap-set m "l" #'stax-dashboard-toggle-side)
    (keymap-set m "u" #'stax-dashboard-up-stack)
    (keymap-set m "^" #'stax-dashboard-up-stack)
    (keymap-set m "z" #'stax-dashboard-snooze)
    (keymap-set m "r" #'stax-dashboard-configure-reminder)
    (keymap-set m "e" #'stax-dashboard-export)
    (keymap-set m "h" #'stax-dashboard-export-hitl)
    (keymap-set m "j" #'stax-dashboard-enqueue-asq)
    (keymap-set m "w" #'stax-dashboard-run-workflow)
    (keymap-set m "f" #'stax-pick-anywhere)
    (keymap-set m "M-p" #'stax-dashboard-move-up)
    (keymap-set m "M-n" #'stax-dashboard-move-down)
    (keymap-set m "g" #'stax-dashboard-refresh)
    (keymap-set m "P" #'stax-plan-dispatch)
    (keymap-set m "S" #'stax-plan-signoff)
    (keymap-set m "R" #'stax-plan-revise)
    (keymap-set m "G" #'stax-plan-start)
    (keymap-set m "V" #'stax-plan-submit-review)
    (keymap-set m "?" #'stax-dispatch)
    m)
  "Keymap for `stax-dashboard-mode'.")

(define-derived-mode stax-dashboard-mode special-mode "Stax"
  "Major mode for the compact stax focus dashboard.
\\{stax-dashboard-mode-map}"
  (setq-local truncate-lines t)
  (stax-ui--apply-mode-line)
  (add-hook 'kill-buffer-hook #'stax-ui--cancel-auto-hide nil t))

(defun stax-ui--cancel-auto-hide ()
  "Cancel any pending `*stax*' dashboard auto-hide timer."
  (when (timerp stax-ui--auto-hide-timer)
    (cancel-timer stax-ui--auto-hide-timer))
  (setq stax-ui--auto-hide-timer nil))

(defun stax-ui--schedule-auto-hide ()
  "Schedule or reset the one-shot auto-hide timer for `*stax*'."
  (stax-ui--cancel-auto-hide)
  (when (and (numberp stax-dashboard-auto-hide-delay)
             (> stax-dashboard-auto-hide-delay 0))
    (setq stax-ui--auto-hide-timer
          (run-with-timer stax-dashboard-auto-hide-delay nil
                          #'stax-ui--auto-hide-now))))

(defun stax-ui--auto-hide-now ()
  "Hide the `*stax*' dashboard window unless it is currently selected."
  (stax-ui--cancel-auto-hide)
  (when-let* ((win (get-buffer-window stax-dashboard-buffer-name t)))
    (when (window-live-p win)
      (if (eq win (selected-window))
          (stax-ui--schedule-auto-hide)
        (when (window-parent win)
          (delete-window win))))))

(defun stax-ui-show-dashboard ()
  "Render and display the compact `*stax*' dashboard.
Applies `stax-dashboard-hide-mode-line', marks the window with
`no-other-window' when `stax-dashboard-no-other-window' is non-nil, and
schedules auto-hide when `stax-dashboard-auto-hide-delay' is positive."
  (let* ((buf (stax-dashboard-refresh))
         (action (when stax-dashboard-use-side-window
                   `((display-buffer-in-side-window)
                     (side . ,stax-dashboard-side)
                     (slot . 0)
                     (window-width . ,stax-dashboard-window-width)
                     ,@(when stax-dashboard-no-other-window
                         '((window-parameters . ((no-other-window . t))))))))
         (win (display-buffer buf action)))
    (when (window-live-p win)
      (set-window-parameter win 'no-other-window
                            (and stax-dashboard-no-other-window t)))
    (stax-ui--schedule-auto-hide)
    win))

(provide 'stax-ui)
;;; stax-ui.el ends here
