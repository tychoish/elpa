;;; dashux.el --- Shared dashboard filtering and views -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (annotated-completing-read "0.1"))
;; Keywords: convenience, tools
;; URL: https://github.com/tychoish/dashux.el

;;; Commentary:
;; Composable dashboard filters, independent clones, and persistent views.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'savehist)
(require 'annotated-completing-read)

(cl-defstruct (dashux-clause (:constructor dashux-clause-create))
  "An attribute, sign, and value describing a filter."
  attr sign value)

(cl-defstruct (dashux-attribute (:constructor dashux-attribute-create))
  "An enumerable or prompted dashboard attribute."
  name label cardinality values-fn match-fn (supports-minus t) prompt-fn format-fn
  item-values-fn)

(cl-defstruct (dashux-state (:constructor dashux-state-create))
  "Printable dashboard view state."
  name scope clauses extra)

(cl-defstruct (dashux-record (:constructor dashux-record-create))
  "A named state snapshot belonging to a backend ID."
  name mode state)

(cl-defstruct (dashux-backend (:constructor dashux-backend-create))
  "Protocol connecting dashboard data and rendering to dashux."
  id mode format-buffer-name items-fn attributes default-state-fn apply-fn
  capture-extra-fn restore-extra-fn clone-fn scope-prompt-fn scope-format-fn
  open-buffer-fn item-key-fn parent-key-fn item-at-point-fn)

(defface dashux-fold-indicator
  '((t :weight bold))
  "Face for hierarchy fold indicators in dashux dashboards."
  :group 'dashux)

(defvar dashux--backends (make-hash-table :test #'eq)
  "Registered backends keyed by major mode.")

(defgroup dashux nil
  "Shared dashboard interactions."
  :group 'convenience)

(defcustom dashux-max-tag-length 48
  "Maximum length of a dashboard buffer's view label."
  :type 'natnum
  :group 'dashux)

(defvar dashux-saved-views nil
  "Saved `dashux-record' snapshots, persisted by savehist.")

(defvar-local dashux--base nil
  "Base view restored by `dashux-reset-to-base'.")

(defvar-local dashux--current nil
  "Current dashboard state.")

(defvar-local dashux--name-target nil
  "Last requested buffer name before uniqueness suffixes.")

(defvar-local dashux--collapsed nil
  "List of collapsed parent item keys in this dashboard buffer.")

(defun dashux-register-backend (backend)
  "Register BACKEND for its major mode."
  (unless (and (dashux-backend-p backend)
               (symbolp (dashux-backend-id backend))
               (dashux-backend-mode backend))
    (user-error "Invalid dashboard backend: %S" backend))
  (setf (map-elt dashux--backends (dashux-backend-mode backend)) backend))

(defun dashux--find-backend (&optional mode)
  "Return the backend registered for MODE or an ancestor mode, or nil.
MODE defaults to `major-mode'."
  (let ((cur (or mode major-mode))
        (found nil))
    (while (and cur (not (setq found (map-elt dashux--backends cur))))
      (setq cur (get cur 'derived-mode-parent)))
    found))

(defun dashux-backend-for-mode (&optional mode)
  "Return the backend registered for MODE or an ancestor mode.
MODE defaults to `major-mode'."
  (or (dashux--find-backend mode)
      (user-error "No dashboard backend for %s" (or mode major-mode))))

(defun dashux--copy-value (value)
  "Copy printable VALUE, including mutable strings and vectors."
  (cond
   ((stringp value) (copy-sequence value))
   ((consp value) (cons (dashux--copy-value (car value))
                        (dashux--copy-value (cdr value))))
   ((hash-table-p value)
    (let ((snapshot (make-hash-table :test (hash-table-test value))))
      (map-do (lambda (key entry)
                (setf (map-elt snapshot (dashux--copy-value key))
                      (dashux--copy-value entry)))
              value)
      snapshot))
   ((recordp value)
    (let ((snapshot (copy-sequence value)))
      (dotimes (index (length value))
        (aset snapshot index (dashux--copy-value (aref value index))))
      snapshot))
   ((vectorp value) (apply #'vector (seq-map #'dashux--copy-value value)))
   (t value)))

(defun dashux-copy-cache (cache)
  "Return an independent copy of CACHE's nested hash tables and data."
  (dashux--copy-value cache))

(defun dashux-copy-state (state)
  "Return an independent printable copy of STATE."
  (unless (dashux-state-p state)
    (user-error "Invalid dashboard state: %S" state))
  (let ((snapshot (copy-dashux-state state)))
    (setf (dashux-state-name snapshot) (dashux--copy-value (dashux-state-name state))
          (dashux-state-scope snapshot) (dashux--copy-value (dashux-state-scope state))
          (dashux-state-clauses snapshot) (dashux--copy-value (dashux-state-clauses state))
          (dashux-state-extra snapshot) (dashux--copy-value (dashux-state-extra state)))
    snapshot))

(defun dashux--triple (clause)
  "Normalize CLAUSE to a printable attribute/sign/value triple."
  (let ((triple (if (dashux-clause-p clause)
                    (list (dashux-clause-attr clause)
                          (dashux-clause-sign clause)
                          (dashux-clause-value clause))
                  clause)))
    (unless (and (proper-list-p triple) (= (length triple) 3)
                 (symbolp (car triple)) (memq (cadr triple) '(+ -)))
      (user-error "Invalid dashboard clause: %S" clause))
    triple))

(defun dashux--attribute (backend name)
  "Find the attribute NAME in BACKEND or report a stale filter."
  (or (seq-find (lambda (attribute)
                  (eq name (dashux-attribute-name attribute)))
                (dashux-backend-attributes backend))
      (user-error "Unknown dashboard attribute: %s" name)))

(defun dashux--match-attr-clauses-p (attribute clauses item)
  "Return non-nil if ITEM satisfies ATTRIBUTE's CLAUSES."
  (let ((positive (seq-filter (lambda (clause) (eq (cadr clause) '+))
                              clauses))
        (match (dashux-attribute-match-fn attribute)))
    (and (not (seq-some
               (lambda (clause)
                 (and (eq (cadr clause) '-)
                      (funcall match item (nth 2 clause))))
               clauses))
         (or (null positive)
             (if (eq (dashux-attribute-cardinality attribute) 'multi)
                 (seq-every-p (lambda (clause)
                                (funcall match item (nth 2 clause)))
                              positive)
               (seq-some (lambda (clause)
                           (funcall match item (nth 2 clause)))
                         positive))))))

(defun dashux--filter-clauses (backend clauses items)
  "Filter ITEMS with BACKEND using normalized CLAUSES."
  (if (null clauses)
      (copy-sequence items)
    (let ((groups (make-hash-table :test #'eq)))
      (seq-do (lambda (clause)
                (pcase-let ((`(,attr ,_sign ,_value) (dashux--triple clause)))
                  (dashux--attribute backend attr)
                  (push (dashux--triple clause) (map-elt groups attr))))
              clauses)
      (let ((pairs (seq-map (lambda (entry)
                              (cons (dashux--attribute backend (car entry))
                                    (cdr entry)))
                            (map-pairs groups))))
        (seq-filter
         (lambda (item)
           (seq-every-p
            (lambda (entry)
              (dashux--match-attr-clauses-p (car entry) (cdr entry) item))
            pairs))
         items)))))

(defun dashux-filter-items (backend state items)
  "Filter ITEMS with BACKEND using the clauses of STATE.
Distinct attributes combine with AND.  Positive multi-valued clauses
combine with AND; positive single-valued clauses combine with OR.
Negative clauses always exclude matching items."
  (dashux--filter-clauses backend (dashux-state-clauses state) items))

(defun dashux-merge-clause (state clause)
  "Return a copy of STATE with CLAUSE merged, replacing its opposite sign."
  (let* ((triple (dashux--triple clause))
         (snapshot (dashux-copy-state state)))
    (setf (dashux-state-clauses snapshot)
          (append (seq-remove
                   (lambda (existing)
                     (and (eq (car existing) (car triple))
                          (equal (nth 2 existing) (nth 2 triple))))
                   (dashux-state-clauses snapshot))
                  (list (copy-tree triple t))))
    snapshot))

(defun dashux-remove-clause (state clause)
  "Return a copy of STATE with only the exact CLAUSE removed."
  (let ((snapshot (dashux-copy-state state))
        (triple (dashux--triple clause)))
    (setf (dashux-state-clauses snapshot)
          (seq-remove (lambda (existing) (equal existing triple))
                      (dashux-state-clauses snapshot)))
    snapshot))

(defun dashux--validate-non-empty (backend current-state next-state items)
  "Reject a transition from non-empty CURRENT-STATE to empty NEXT-STATE.
Use BACKEND to evaluate both states over ITEMS."
  (when (and (dashux-filter-items backend current-state items)
             (null (dashux-filter-items backend next-state items)))
    (user-error "Filter would hide every dashboard item")))

(defun dashux--format-clause (backend clause)
  "Format CLAUSE using BACKEND's optional value formatter."
  (pcase-let* ((`(,attr ,sign ,value) clause)
               (formatter (dashux-attribute-format-fn
                           (dashux--attribute backend attr))))
    (format "%s%s:%s" sign attr
            (if formatter
                (funcall formatter value)
              value))))

(defun dashux--item-value-counts (item-values-fn pool)
  "Count distinct values produced by ITEM-VALUES-FN across POOL."
  (let ((counts (make-hash-table :test #'equal)))
    (seq-do
     (lambda (item)
       (seq-do
        (lambda (value)
          (setf (map-elt counts value) (1+ (map-elt counts value 0))))
        (seq-uniq (seq-filter #'identity (funcall item-values-fn item)))))
     pool)
    counts))

(defun dashux--remove-candidates (backend state items current total)
  "Build removal ACR candidates for STATE using BACKEND over ITEMS.
CURRENT is the currently visible subset and TOTAL is the pool size."
  (let (table)
    (seq-do
     (lambda (clause)
       (let ((count (length (dashux-filter-items
                             backend (dashux-remove-clause state clause) items))))
         (when (or (null current) (> count 0))
           (push (list (concat "remove " (dashux--format-clause backend clause))
                       (format "remove → %d / %d" count total)
                       'remove "active" clause)
                 table))))
     (dashux-state-clauses state))
    (nreverse table)))

(defun dashux--candidate-table (backend state items)
  "Build live-count ACR candidates for BACKEND, STATE, and ITEMS.
Targets are (ACTION GROUP PAYLOAD) lists."
  (let* ((current (dashux-filter-items backend state items))
         (current-count (length current))
         (total (length items))
         (clauses (dashux-state-clauses state))
         (table (nreverse (dashux--remove-candidates
                           backend state items current total))))
    (seq-do
     (lambda (attribute)
       (let* ((name (dashux-attribute-name attribute))
              (label (dashux-attribute-label attribute))
              (cardinality (dashux-attribute-cardinality attribute))
              (match (dashux-attribute-match-fn attribute))
              (values-fn (dashux-attribute-values-fn attribute))
              (item-values-fn (dashux-attribute-item-values-fn attribute))
              (signs (if (dashux-attribute-supports-minus attribute)
                         '(+ -)
                       '(+)))
              (attr-clauses (seq-filter (lambda (c) (eq (car c) name)) clauses))
              (other-clauses (seq-remove (lambda (c) (eq (car c) name)) clauses))
              (has-single-pos (and (eq cardinality 'single)
                                   (seq-some (lambda (c) (eq (cadr c) '+))
                                             attr-clauses)))
              (base-items :uninitialized)
              (get-base (lambda ()
                          (when (eq base-items :uninitialized)
                            (setq base-items
                                  (if other-clauses
                                      (dashux--filter-clauses
                                       backend other-clauses items)
                                    items)))
                          base-items)))
         (when (dashux-attribute-prompt-fn attribute)
           (seq-do (lambda (sign)
                     (push (list (format "%s%s:…" sign name) "enter value"
                                 'prompt label (list name sign))
                           table))
                   signs))
         (when (or values-fn item-values-fn)
           (let* ((counts (when (and item-values-fn current)
                            (dashux--item-value-counts item-values-fn current)))
                  (entries
                   (cond
                    (values-fn (funcall values-fn items))
                    ((and current (not has-single-pos))
                     (seq-map #'list
                              (seq-uniq
                               (append (map-keys counts)
                                       (seq-map (lambda (c) (nth 2 c))
                                                attr-clauses)))))
                    (t
                     (seq-map #'list
                              (map-keys
                               (dashux--item-value-counts
                                item-values-fn
                                (if current
                                    (funcall get-base)
                                  items))))))))
             (seq-do
              (lambda (entry)
                (let* ((value (car entry))
                       (ann (cdr entry))
                       (opp-pos (member (list name '+ value) attr-clauses))
                       (opp-neg (member (list name '- value) attr-clauses))
                       (narrowing-for
                        (lambda (sign)
                          (not (or (if (eq sign '+) opp-neg opp-pos)
                                   (and (eq sign '+) has-single-pos)))))
                       (need-hits
                        (and current
                             (seq-some
                              (lambda (sign)
                                (and (not (member (list name sign value)
                                                  attr-clauses))
                                     (funcall narrowing-for sign)))
                              signs)))
                       (hits (when need-hits
                               (if counts
                                   (map-elt counts value 0)
                                 (seq-count
                                  (lambda (item) (funcall match item value))
                                  current)))))
                  (seq-do
                   (lambda (sign)
                     (let ((clause (list name sign value)))
                       (unless (member clause attr-clauses)
                         (let ((next-count
                                (if (funcall narrowing-for sign)
                                    (let ((count (if current
                                                     (if (eq sign '+)
                                                         hits
                                                       (- current-count hits))
                                                   0)))
                                      (unless (and current
                                                   (or (= count 0)
                                                       (= count current-count)))
                                        count))
                                  (let* ((next-attr-clauses
                                          (append
                                           (seq-remove
                                            (lambda (c)
                                              (equal (nth 2 c) value))
                                            attr-clauses)
                                           (list clause)))
                                         (next
                                          (seq-filter
                                           (lambda (item)
                                             (dashux--match-attr-clauses-p
                                              attribute next-attr-clauses item))
                                           (funcall get-base))))
                                    (unless (and current
                                                 (or (null next)
                                                     (equal current next)))
                                      (length next))))))
                           (when next-count
                             (push (list (dashux--format-clause backend clause)
                                         (string-join
                                          (delq nil
                                                (list (format "→ %d / %d"
                                                              next-count total)
                                                      ann))
                                          "  ")
                                         'add label clause)
                                   table))))))
                   signs)))
              entries)))))
     (dashux-backend-attributes backend))
    (nreverse table)))

(defun dashux--pick-filter (remove-only)
  "Pick and apply a filter action, limiting to removals when REMOVE-ONLY."
  (let* ((backend (dashux-backend-for-mode))
         (choices
          (if remove-only
              (when (dashux-state-clauses dashux--current)
                (let* ((items (funcall (dashux-backend-items-fn backend)))
                       (current (dashux-filter-items
                                 backend dashux--current items)))
                  (dashux--remove-candidates
                   backend dashux--current items current (length items))))
            (dashux--candidate-table
             backend dashux--current (funcall (dashux-backend-items-fn backend))))))
    (if (null choices)
        (message "No further narrowing filters available")
      (when-let* ((action (annotated-completing-read
                          choices :prompt "Filter: " :require-match t :or-nil t
                          :group-name (lambda (candidate)
                                        (nth 3 (assoc candidate choices))))))
        (pcase action
          (`(add ,_ ,clause) (dashux-add-clause clause))
          (`(remove ,_ ,clause)
           (dashux--commit-state (dashux-remove-clause (dashux--snapshot) clause)))
          (`(prompt ,_ (,name ,sign))
           (let* ((attribute (dashux--attribute backend name))
                  (value (funcall (dashux-attribute-prompt-fn attribute)
                                  (dashux-copy-state dashux--current))))
             (when value (dashux-add-clause (list name sign value))))))))))

;;;###autoload
(defun dashux-filter ()
  "Choose a composable filter using live item counts."
  (interactive)
  (dashux--pick-filter nil))

;;;###autoload
(defun dashux-remove-filter ()
  "Choose one active filter to remove."
  (interactive)
  (dashux--pick-filter t))

(defun dashux-add-clause (clause)
  "Apply CLAUSE to this dashboard without clearing unrelated clauses."
  (dashux--commit-state (dashux-merge-clause (dashux--snapshot) clause)))

(defun dashux--clause-delta (base current)
  "Return added and removed clauses between BASE and CURRENT.
Removed clauses are displayed with a leading tilde."
  (append (seq-remove (lambda (clause)
                        (member clause (dashux-state-clauses base)))
                      (dashux-state-clauses current))
          (seq-map (lambda (clause) (cons 'removed clause))
                   (seq-remove (lambda (clause)
                                 (member clause (dashux-state-clauses current)))
                               (dashux-state-clauses base)))))

(defun dashux--format-tag (backend base current)
  "Return the view label for BACKEND from BASE and CURRENT."
  (let* ((name (dashux-state-name base))
         (scope (when (dashux-backend-scope-format-fn backend)
                  (funcall (dashux-backend-scope-format-fn backend)
                           (dashux-state-scope current))))
         (clauses (if name
                      (dashux--clause-delta base current)
                    (dashux-state-clauses current)))
         (description (string-join
                       (seq-map (lambda (clause)
                                  (if (eq (car clause) 'removed)
                                      (concat "~" (dashux--format-clause
                                                    backend (cdr clause)))
                                    (dashux--format-clause backend clause)))
                                clauses)
                       " "))
         (label (if name
                    (concat name (when (and scope
                                           (not (equal (dashux-state-scope base)
                                                       (dashux-state-scope current))))
                                   (concat " " scope))
                            (unless (string-empty-p description)
                              (concat " [" description "]")))
                  (string-join (delq nil (list scope
                                              (unless (string-empty-p description)
                                                description)))
                               " "))))
    (unless (string-empty-p label)
      (truncate-string-to-width label dashux-max-tag-length nil nil "…"))))

(defun dashux--sync-buffer-name ()
  "Update this buffer's name only when its requested view label changes."
  (let* ((backend (dashux-backend-for-mode))
         (target (funcall (dashux-backend-format-buffer-name backend)
                          (dashux--format-tag backend dashux--base dashux--current))))
    (unless (and (equal target dashux--name-target)
                 (or (equal target (buffer-name))
                     (string-match-p
                      (concat "\\`" (regexp-quote target) "<[0-9]+>\\'")
                      (buffer-name))))
      (rename-buffer target t)
      (setq dashux--name-target target))))

(defun dashux--snapshot ()
  "Capture the current view including backend UI state."
  (let* ((backend (dashux-backend-for-mode))
         (state (dashux-copy-state dashux--current)))
    (when (dashux-backend-capture-extra-fn backend)
      (setf (dashux-state-extra state)
            (copy-tree (funcall (dashux-backend-capture-extra-fn backend)) t)))
    state))

(defun dashux--commit-state (state &optional new-base scope-change)
  "Apply STATE, optionally establishing NEW-BASE.
SCOPE-CHANGE skips the local non-empty check for a different item universe."
  (let* ((backend (dashux-backend-for-mode))
         (next (dashux-copy-state state))
         (previous (when dashux--current (dashux--snapshot)))
         (previous-base dashux--base))
    (unless (or scope-change (null previous))
      (dashux--validate-non-empty backend previous next
                                  (funcall (dashux-backend-items-fn backend))))
    (condition-case failure
        (progn
          (setq dashux--current next)
          (when new-base (setq dashux--base (dashux-copy-state next)))
          (when (dashux-backend-restore-extra-fn backend)
            (funcall (dashux-backend-restore-extra-fn backend)
                     (dashux-state-extra next)))
          (funcall (dashux-backend-apply-fn backend) next)
          (dashux--sync-buffer-name)
          next)
      (error
       (setq dashux--current previous)
       (setq dashux--base previous-base)
       (when previous
         (condition-case rollback-failure
             (progn
               (when (dashux-backend-restore-extra-fn backend)
                 (funcall (dashux-backend-restore-extra-fn backend)
                          (dashux-state-extra previous)))
               (funcall (dashux-backend-apply-fn backend) previous)
               (dashux--sync-buffer-name))
           (error (message "Dashboard rollback failed: %s"
                           (error-message-string rollback-failure)))))
       (signal (car failure) (cdr failure))))))

;;;###autoload
(defun dashux-reset-to-base (&optional clear)
  "Restore the base view; with prefix CLEAR, clear past the base."
  (interactive "P")
  (if clear
      (dashux-clear-all)
    (dashux--commit-state dashux--base nil
                          (not (equal (dashux-state-scope dashux--base)
                                      (dashux-state-scope dashux--current))))))

;;;###autoload
(defun dashux-clear-all ()
  "Restore mode defaults while preserving this buffer's mandatory scope."
  (interactive)
  (let* ((backend (dashux-backend-for-mode))
         (state (funcall (dashux-backend-default-state-fn backend))))
    (setf (dashux-state-scope state) (copy-tree (dashux-state-scope dashux--current) t))
    (setf (dashux-state-clauses state) nil)
    (dashux--commit-state state)))

;;;###autoload
(defun dashux-setup-savehist ()
  "Register saved views with savehist without enabling it globally."
  (add-to-list 'savehist-additional-variables 'dashux-saved-views))

(defun dashux--records ()
  "Return saved view records belonging to this dashboard backend."
  (let ((id (dashux-backend-id (dashux-backend-for-mode))))
    (seq-filter (lambda (record) (eq id (dashux-record-mode record)))
                dashux-saved-views)))

(defun dashux--read-record ()
  "Choose a saved view for this dashboard."
  (let ((records (dashux--records)))
    (unless records (user-error "No saved views for this dashboard"))
    (annotated-completing-read
     (seq-map (lambda (record)
                (cons (dashux-record-name record) (cons "saved view" record)))
              records)
     :prompt "View: " :require-match t :or-nil t)))

(defun dashux--printable-p (value)
  "Return non-nil when VALUE is safe persistent data without objects or code."
  (cond
   ((or (null value) (numberp value) (stringp value) (symbolp value)) t)
   ((consp value)
    (and (not (memq (car value) '(lambda closure)))
         (dashux--printable-p (car value)) (dashux--printable-p (cdr value))))
   ((dashux-state-p value)
    (seq-every-p #'dashux--printable-p
                 (list (dashux-state-name value) (dashux-state-scope value)
                       (dashux-state-clauses value) (dashux-state-extra value))))
   (t nil)))

;;;###autoload
(defun dashux-save (name)
  "Save the current view as NAME and establish it as this buffer's base."
  (interactive (list (read-string "Save view: " (dashux-state-name dashux--base))))
  (when (string-empty-p (string-trim name)) (user-error "View name is empty"))
  (let* ((state (dashux--snapshot))
         (id (dashux-backend-id (dashux-backend-for-mode))))
    (setf (dashux-state-name state) name)
    (unless (dashux--printable-p state) (user-error "View contains non-printable state"))
    (dashux--commit-state state t)
    (setq dashux-saved-views
          (cons (dashux-record-create :name name :mode id :state (dashux-copy-state state))
                (seq-remove (lambda (record)
                              (and (eq id (dashux-record-mode record))
                                   (equal name (dashux-record-name record))))
                            dashux-saved-views)))
    (dashux-setup-savehist)))

;;;###autoload
(defun dashux-jump (&optional record)
  "Load saved RECORD in this buffer, establishing a new base."
  (interactive)
  (when-let* ((view (or record (dashux--read-record))))
    (unless (eq (dashux-record-mode view)
                (dashux-backend-id (dashux-backend-for-mode)))
      (user-error "Saved view belongs to another dashboard"))
    (dashux--commit-state
     (dashux-record-state view) t
     (not (equal (dashux-state-scope (dashux-record-state view))
                 (dashux-state-scope dashux--current))))))

;;;###autoload
(defun dashux-open (&optional record)
  "Open saved RECORD in an independent new buffer."
  (interactive)
  (when-let* ((view (or record (dashux--read-record))))
    (let* ((backend (dashux-backend-for-mode))
           (state (dashux-copy-state (dashux-record-state view)))
           (target (funcall (dashux-backend-open-buffer-fn backend) state)))
      (with-current-buffer target (dashux--commit-state state t t))
      (pop-to-buffer target)
      target)))

;;;###autoload
(defun dashux-clone ()
  "Clone this dashboard with independent view state and backend caches."
  (interactive)
  (let* ((source (current-buffer))
         (backend (dashux-backend-for-mode))
         (state (dashux--snapshot))
         (target (funcall (dashux-backend-open-buffer-fn backend) state)))
    (when (eq source target) (error "Backend returned source buffer for clone"))
    (when (dashux-backend-clone-fn backend)
      (funcall (dashux-backend-clone-fn backend) source target state))
    (with-current-buffer target (dashux--commit-state state t t))
    (pop-to-buffer target)
    target))

;;;###autoload
(defun dashux-delete (&optional record)
  "Delete saved RECORD without changing open buffers."
  (interactive)
  (when-let* ((view (or record (dashux--read-record))))
    (setq dashux-saved-views (delq view dashux-saved-views))))

;;;###autoload
(defun dashux-rename (&optional record name)
  "Rename saved RECORD to NAME without changing its snapshot."
  (interactive)
  (when-let* ((view (or record (dashux--read-record))))
    (let ((next-name (or name (read-string "Rename view: " (dashux-record-name view)))))
      (when (or (string-empty-p (string-trim next-name))
                (seq-some (lambda (other)
                            (and (not (eq other view))
                                 (equal next-name (dashux-record-name other))))
                          (dashux--records)))
        (user-error "View name is empty or already exists"))
      (setf (dashux-record-name view) next-name
            (dashux-state-name (dashux-record-state view)) next-name))))

;;;###autoload
(defun dashux-switch-buffer ()
  "Switch between live buffers of this dashboard mode."
  (interactive)
  (let* ((mode major-mode)
         (target (annotated-completing-read
                  (thread-last (buffer-list)
                    (seq-filter (lambda (buffer)
                                  (eq mode (buffer-local-value 'major-mode buffer))))
                    (seq-map (lambda (buffer)
                               (cons (buffer-name buffer) (cons "dashboard" buffer)))))
                  :prompt "Dashboard: " :require-match t :or-nil t)))
    (when target (pop-to-buffer target))))

;;;###autoload
(defun dashux-scope ()
  "Choose a new scoped item universe using the backend's scope prompt."
  (interactive)
  (let* ((backend (dashux-backend-for-mode))
         (prompt (dashux-backend-scope-prompt-fn backend)))
    (unless prompt (user-error "This dashboard has no scope picker"))
    (when-let* ((scope (funcall prompt)))
      (let ((state (dashux--snapshot)))
        (setf (dashux-state-scope state) scope)
        (dashux--commit-state state nil t)))))

(defvar-keymap dashux-map
  :doc "Dashboard views under the v prefix."
  "/" #'dashux-filter
  "-" #'dashux-remove-filter
  "x" #'dashux-reset-to-base
  "0" #'dashux-clear-all
  "s" #'dashux-save
  "j" #'dashux-jump
  "o" #'dashux-open
  "c" #'dashux-clone
  "b" #'dashux-switch-buffer
  "d" #'dashux-delete
  "r" #'dashux-rename
  "w" #'dashux-scope)

;;;; Hierarchy folding

(defun dashux--item-key (backend item)
  "Return the stable hierarchy key for ITEM under BACKEND."
  (if-let* ((fn (dashux-backend-item-key-fn backend)))
      (funcall fn item)
    item))

(defun dashux--parent-key (backend item)
  "Return the parent hierarchy key for ITEM under BACKEND, or nil."
  (when-let* ((fn (dashux-backend-parent-key-fn backend)))
    (funcall fn item)))

(defun dashux-fold-children-map (backend items)
  "Return a hash table mapping parent keys to lists of child items in ITEMS."
  (let ((table (make-hash-table :test #'equal)))
    (when (dashux-backend-parent-key-fn backend)
      (seq-do (lambda (item)
                (when-let* ((pkey (dashux--parent-key backend item)))
                  (push item (map-elt table pkey))))
              items))
    table))

(defun dashux-fold-has-children-p (key children-map)
  "Return non-nil when KEY has at least one child in CHILDREN-MAP."
  (and key children-map (not (null (map-elt children-map key)))))

(defun dashux-fold-collapsed-p (key &optional collapsed)
  "Return non-nil when KEY is collapsed in COLLAPSED (or `dashux--collapsed')."
  (and key (not (null (member key (or collapsed dashux--collapsed))))))

(defun dashux-fold-indicator (key has-children-p &optional collapsed)
  "Return a propertized fold indicator string for KEY.
Shows bold `▸' when collapsed, bold `▾' when expanded with children,
or a single space for leaf items."
  (cond
   ((not has-children-p) " ")
   ((dashux-fold-collapsed-p key collapsed)
    (propertize "▸" 'face 'dashux-fold-indicator
                'help-echo "Collapsed (TAB to expand)"))
   (t
    (propertize "▾" 'face 'dashux-fold-indicator
                'help-echo "Expanded (TAB to collapse)"))))

(defun dashux-fold-depth (backend item items)
  "Return tree depth of ITEM within ITEMS under BACKEND (0 for root)."
  (if (not (dashux-backend-parent-key-fn backend))
      0
    (let ((by-key (make-hash-table :test #'equal))
          (depth 0)
          (seen nil)
          (cur (dashux--parent-key backend item)))
      (seq-do (lambda (it)
                (setf (map-elt by-key (dashux--item-key backend it)) it))
              items)
      (while (and cur (not (member cur seen)))
        (push cur seen)
        (if-let* ((parent (map-elt by-key cur)))
            (progn
              (cl-incf depth)
              (setq cur (dashux--parent-key backend parent)))
          (setq cur nil)))
      depth)))

(defun dashux--ancestor-collapsed-p (item by-key backend collapsed)
  "Return non-nil when any ancestor of ITEM is listed in COLLAPSED."
  (let ((seen nil)
        (cur (dashux--parent-key backend item))
        (hidden nil))
    (while (and cur (not hidden) (not (member cur seen)))
      (push cur seen)
      (if (member cur collapsed)
          (setq hidden t)
        (if-let* ((parent (map-elt by-key cur)))
            (setq cur (dashux--parent-key backend parent))
          (setq cur nil))))
    hidden))

(defun dashux-fold-filter-items (backend items &optional collapsed)
  "Filter ITEMS, hiding descendants whose ancestor key is in COLLAPSED.
COLLAPSED defaults to `dashux--collapsed'."
  (let ((keys (or collapsed dashux--collapsed)))
    (if (or (null keys) (not (dashux-backend-parent-key-fn backend)))
        (copy-sequence items)
      (let ((by-key (make-hash-table :test #'equal)))
        (seq-do (lambda (it)
                  (setf (map-elt by-key (dashux--item-key backend it)) it))
                items)
        (seq-remove (lambda (item)
                      (dashux--ancestor-collapsed-p item by-key backend keys))
                    items)))))

(defun dashux--fold-item-at-point (backend)
  "Return the hierarchy key of the item at point for BACKEND, or nil."
  (if-let* ((fn (dashux-backend-item-at-point-fn backend)))
      (funcall fn)
    (when (derived-mode-p 'tabulated-list-mode)
      (when-let* ((id (tabulated-list-get-id)))
        (dashux--item-key backend id)))))

(defun dashux--fold-apply (backend)
  "Re-render the current dashboard buffer using BACKEND after a fold change."
  (let ((state (or dashux--current
                   (funcall (dashux-backend-default-state-fn backend)))))
    (funcall (dashux-backend-apply-fn backend) state)))

;;;###autoload
(defun dashux-toggle-fold ()
  "Toggle folding of the hierarchy node at point."
  (interactive)
  (let* ((backend (dashux-backend-for-mode))
         (items (funcall (dashux-backend-items-fn backend)))
         (children (dashux-fold-children-map backend items))
         (key (dashux--fold-item-at-point backend)))
    (unless (dashux-backend-parent-key-fn backend)
      (user-error "This dashboard does not define a hierarchy"))
    (cond
     ((null key)
      (user-error "No item at point"))
     ((not (dashux-fold-has-children-p key children))
      (message "Item has no child entries"))
     ((member key dashux--collapsed)
      (setq dashux--collapsed (delete key (copy-sequence dashux--collapsed)))
      (dashux--fold-apply backend))
     (t
      (setq dashux--collapsed (cons key (copy-sequence dashux--collapsed)))
      (dashux--fold-apply backend)))))

;;;###autoload
(defun dashux-toggle-fold-all ()
  "Collapse all parent nodes if any are expanded, otherwise expand all."
  (interactive)
  (let* ((backend (dashux-backend-for-mode))
         (items (funcall (dashux-backend-items-fn backend)))
         (children (dashux-fold-children-map backend items))
         (parents (map-keys children)))
    (unless (dashux-backend-parent-key-fn backend)
      (user-error "This dashboard does not define a hierarchy"))
    (if (and parents (seq-every-p (lambda (p) (member p dashux--collapsed)) parents))
        (setq dashux--collapsed nil)
      (setq dashux--collapsed (copy-sequence parents)))
    (dashux--fold-apply backend)))

(defun dashux--fold-command (cmd)
  "Return CMD when the current dashboard backend defines a hierarchy."
  (when-let* ((backend (dashux--find-backend)))
    (when (dashux-backend-parent-key-fn backend)
      cmd)))

(defvar-keymap dashux-mode-map
  :doc "Dashboard filtering and view commands."
  "/" #'dashux-filter
  "-" #'dashux-reset-to-base
  "<tab>" '(menu-item "" dashux-toggle-fold :filter dashux--fold-command)
  "<backtab>" '(menu-item "" dashux-toggle-fold-all :filter dashux--fold-command))

(keymap-set dashux-mode-map "v" (cons "views" dashux-map))

;;;###autoload
(define-minor-mode dashux-mode
  "Provide consistent dashboard filters, saved views, and independent clones."
  :lighter nil
  :keymap dashux-mode-map
  (when dashux-mode
    (let ((backend (dashux-backend-for-mode)))
      (unless dashux--current
        (setq dashux--current
              (dashux-copy-state (funcall (dashux-backend-default-state-fn backend)))))
      (unless dashux--base (setq dashux--base (dashux-copy-state dashux--current)))
      (dashux-setup-savehist)
      (dashux--sync-buffer-name))))

(provide 'dashux)
;;; dashux.el ends here
