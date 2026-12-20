;;; orgx-bulk-ops.el --- Built-in operations for orgx-bulk -*- lexical-binding: t; -*-

;; Author: tychoish <tychoish@tychoish.com>
;; URL: https://github.com/tychoish/orgx
;; Keywords: org, convenience

;;; Commentary:
;; Built-in bulk operations registered with `orgx-bulk-register-op':
;; - `todo-state' (`t'): `org-todo' with `orgx-bulk-log-notes' and blocking policy
;; - `schedule' (`s'): `org-schedule'
;; - `deadline' (`d'): `org-deadline'
;; - `tag-add' (`+'): `org-toggle-tag' on
;; - `tag-remove' (`-'): `org-toggle-tag' off
;; - `archive' (`$'): `org-archive-subtree' (runs last per target)
;; - `archive-sibling' (`A'): `org-archive-to-archive-sibling' (runs last)
;; - `refile' (`r'): `org-refile' to a stored location (runs last)
;; - `priority' (`p'): `org-priority'
;; - `property-set' (`P'): `org-set-property' (custom oab key)
;; - `function' (`f'): named function called at the heading

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-refile)
(require 'org-archive)
(require 'hitl-plan)
(require 'orgx-bulk)

(defvar org-todo-keywords-1)
(defvar org-done-keywords)
(defvar org-inhibit-logging)
(defvar org-inhibit-blocking)
(defvar org-enforce-todo-dependencies)
(defvar org-blocker-hook)
(defvar org-log-reschedule)
(defvar org-log-redeadline)
(defvar org-log-refile)
(defvar org-refile-allow-creating-parent-nodes)
(defvar org-special-properties)
(defvar org-tag-re)
(defvar org-archive-location)
(declare-function org-archive--compute-location "org-archive")

(declare-function org-block-todo-from-children-or-siblings-or-parent "org")
(declare-function orgx-refile-agent--read-mode "orgx-refile-agent")
(declare-function orgx-refile-agent--read-target "orgx-refile-agent")
(declare-function orgx-refile-agent--read-action "orgx-refile-agent")
(declare-function orgx-refile-agent-apply-step "orgx-refile-agent")

;;; Validation helpers (agent-supplied arguments are untrusted)

(defun orgx-bulk-ops--validate-tag (tag)
  "Return a problem string if TAG is not one single valid Org tag, or nil.
The whole string must match `org-tag-re': no whitespace, colons or newlines,
which could otherwise inject text into the heading line or the buffer."
  (cond ((not (stringp tag)) "tag must be a string")
        ((string-empty-p tag) "empty tag")
        ((not (string-match-p (concat "\\`" org-tag-re "\\'") tag))
         (format "invalid tag %S" (truncate-string-to-width tag 40 nil nil "...")))))

(defconst orgx-bulk-ops--mcp-denied-properties
  '("ARCHIVE" "CATEGORY" "ID" "COLUMNS" "LOGGING" "STYLE")
  "Properties MCP-origin plans may not set, besides the special ones.
ARCHIVE redirects where subtrees are written, ID hijacks heading lookups
by duplicating a real one, CATEGORY and COLUMNS
change how entries display, and LOGGING and STYLE change behavior.  Names
starting with EXPORT_ or header-args, and `org-special-properties', are
denied as well.")

(defun orgx-bulk-ops--denied-property-p (name)
  "Return non-nil if MCP-origin plans may not set property NAME."
  (let ((up (upcase (replace-regexp-in-string "\\+\\'" "" name))))
    (or (member up orgx-bulk-ops--mcp-denied-properties)
        (member up (mapcar #'upcase org-special-properties))
        (string-prefix-p "EXPORT_" up)
        (string-prefix-p "HEADER-ARGS" up)
        (string-prefix-p "ARCHIVE" up))))

(defun orgx-bulk-ops--validate-property (prop val)
  "Return a problem string if PROP or VAL cannot be set safely, or nil.
A name must be one word without colons; a value must be one line.  For
MCP-origin plans, special and dangerous properties are refused too (see
`orgx-bulk-ops--mcp-denied-properties')."
  (cond ((not (stringp prop)) "property name must be a string")
        ((string-empty-p prop) "empty property name")
        ((string-match-p "[[:space:]:[:cntrl:]]" prop)
         "property name may not contain whitespace, colons or control characters")
        ((and val (not (stringp val)) (not (numberp val)))
         "property value must be a string")
        ((string-match-p "[[:cntrl:]]" (format "%s" (or val "")))
         "property value must be a single line without control characters")
        ((and (hitl-plan-restricted-p) (orgx-bulk-ops--denied-property-p prop))
         (format "property %s may not be set over MCP" (upcase prop)))))

(defun orgx-bulk-ops--refile-loc-file (loc)
  "Return the destination file named by refile location LOC."
  (cond ((and (consp loc) (plistp loc)) (plist-get loc :file))
        ((consp loc) (nth 1 loc))))

(defun orgx-bulk-ops--validate-refile (loc)
  "Return a problem string if refile location LOC is unacceptable, or nil.
For MCP-origin plans LOC must be a well-formed plist naming an allowed file."
  (when (hitl-plan-restricted-p)
    (condition-case err
        (progn
          (unless (and (consp loc) (plistp loc))
            (error "Refile location must be an object"))
          (unless (and (or (null (plist-get loc :heading)) (stringp (plist-get loc :heading)))
                       (or (null (plist-get loc :id)) (stringp (plist-get loc :id)))
                       (or (null (plist-get loc :pos)) (integerp (plist-get loc :pos))))
            (error "Invalid refile location"))
          (orgx-bulk--check-file (plist-get loc :file))
          nil)
      (error (error-message-string err)))))

(defun orgx-bulk-ops--check-archive-location ()
  "Signal an error if archiving the subtree at point is not allowed.
Only restricted (MCP-origin) plans are checked.  The ARCHIVE property in
effect (the same one `org-archive-subtree' consults) must name an allowed
file; without one the global `org-archive-location' is the user's own
setting and only has to be local."
  (when (hitl-plan-restricted-p)
    (unless (fboundp 'org-archive--compute-location)
      (error "Cannot verify the archive location"))
    (let* ((prop (org-entry-get nil "ARCHIVE" 'inherit))
           (file (car (org-archive--compute-location (or prop org-archive-location)))))
      (if prop
          (orgx-bulk--check-file file)
        (unless (orgx-bulk--local-name-p file)
          (error "Archive file must be local"))))))

(defun orgx-bulk-ops--json-get (obj &rest keys)
  "Extract the first non-nil value for KEYS (symbols or strings) from OBJ."
  (seq-some (lambda (k)
              (let ((sym (if (symbolp k) k (intern (string-trim-left k ":"))))
                    (kw (if (keywordp k) k (intern (concat ":" (format "%s" k)))))
                    (str (format "%s" k)))
                (or (and (plistp obj) (plist-get obj kw))
                    (and (plistp obj) (plist-get obj sym))
                    (and (listp obj) (alist-get sym obj))
                    (and (listp obj) (alist-get str obj nil nil #'equal))
                    (and (hash-table-p obj) (or (gethash str obj) (gethash sym obj))))))
            keys))

;;; 1. `todo-state' (`t')

(defconst orgx-bulk-done-pseudo-state "@done"
  "Pseudo `todo-state' argument meaning each heading's own sequence's done state.
So TODO becomes DONE and QUESTION becomes ANSWERED in a single plan.")

(defconst orgx-bulk-cancel-pseudo-state "@cancel"
  "Pseudo `todo-state' argument resolving via `orgx-bulk-cancel-states'.
So TODO becomes CANCELED and QUESTION becomes DISMISSED by default.")

(defcustom orgx-bulk-cancel-states
  '(("QUESTION" . "DISMISSED")
    (t . "CANCELED"))
  "Alist mapping a source state or sequence head to its cancel state.
Used by `orgx-bulk-cancel' and the `@cancel' pseudo-state.  A string key
matching the heading's current state wins first, then a key matching the
heading's sequence head (such as \"TODO\" or \"QUESTION\"), falling back
to the t entry (default \"CANCELED\")."
  :type '(alist :key-type (choice (const :tag "Default" t) string)
                :value-type string)
  :group 'orgx-bulk)

(defun orgx-bulk-ops--keyword-sets (&optional target)
  "Return plist (:all :done :sets) of TODO keywords for TARGET or default."
  (let ((buf (when-let* ((file (and (consp target) (plist-get target :file))))
               (get-file-buffer file))))
    (cond
     ((and buf (buffer-live-p buf)
           (with-current-buffer buf (derived-mode-p 'org-mode)))
      (with-current-buffer buf
        (list :all org-todo-keywords-1
              :done org-done-keywords
              :sets org-todo-sets)))
     ((and (derived-mode-p 'org-mode) org-todo-keywords-1)
      (list :all org-todo-keywords-1
            :done org-done-keywords
            :sets org-todo-sets))
     (t
      (let* ((raw (or (bound-and-true-p orgx-todo-keywords)
                      (default-value 'org-todo-keywords)))
             (all nil)
             (done nil)
             (sets nil))
        (dolist (seq raw)
          (let* ((items (org-remove-keyword-keys (cdr seq)))
                 (pipe (member "|" items))
                 (seq-done (if pipe (cdr pipe) (last items)))
                 (seq-all (remove "|" items)))
            (push seq-all sets)
            (setq all (append all seq-all)
                  done (append done seq-done))))
        (list :all (seq-uniq all)
              :done (seq-uniq done)
              :sets (nreverse sets)))))))

(defun orgx-bulk-ops--resolve-cancel-state (from-state)
  "Return the target cancel keyword for a heading currently in FROM-STATE."
  (let* ((head (and from-state (org-get-todo-sequence-head from-state)))
         (candidate (or (and from-state
                             (alist-get from-state orgx-bulk-cancel-states
                                        nil nil #'equal))
                        (and head
                             (alist-get head orgx-bulk-cancel-states
                                        nil nil #'equal))
                        (alist-get t orgx-bulk-cancel-states nil nil #'equal)
                        "CANCELED")))
    (cond
     ((or (null org-todo-keywords-1) (member candidate org-todo-keywords-1))
      candidate)
     ((member "CANCELED" org-todo-keywords-1) "CANCELED")
     ((car org-done-keywords))
     (t 'done))))

(defun orgx-bulk-ops--todo-state-alternatives (_plan step)
  "Return alternative `todo-state' ops for STEP based on its target state."
  (let* ((target (hitl-plan-step-target step))
         (from-state (plist-get target :todo-state))
         (current-op (hitl-plan-step-op step))
         (current-arg (car (hitl-plan-op-args current-op)))
         (info (orgx-bulk-ops--keyword-sets target))
         (all (plist-get info :all))
         (done (plist-get info :done))
         (sets (plist-get info :sets))
         (own-set (and from-state
                       (seq-find (lambda (s) (member from-state s)) sets)))
         (ordered (seq-uniq
                   (append
                    (seq-filter (lambda (k) (member k done)) own-set)
                    own-set
                    all)))
         (cands nil))
    (dolist (kw ordered)
      (unless (equal kw current-arg)
        (push (list :label (format "todo -> %s" kw)
                    :annotation (cond ((and own-set (member kw own-set)
                                            (member kw done))
                                       "same sequence, done")
                                      ((and own-set (member kw own-set))
                                       "same sequence")
                                      ((member kw done) "done")
                                      (t "open"))
                    :op (list 'todo-state kw))
              cands)))
    (dolist (pseudo (list (cons orgx-bulk-done-pseudo-state
                                "per-sequence done (TODO->DONE, QUESTION->ANSWERED)")
                          (cons orgx-bulk-cancel-pseudo-state
                                "per-sequence cancel per orgx-bulk-cancel-states")))
      (unless (equal (car pseudo) current-arg)
        (push (list :label (format "todo -> %s" (car pseudo))
                    :annotation (cdr pseudo)
                    :op (list 'todo-state (car pseudo)))
              cands)))
    (nreverse cands)))

(defun orgx-bulk-ops--validate-todo-state (state)
  "Return a problem string if STATE is not a valid TODO keyword, or nil."
  (cond
   ((or (null state) (string-empty-p state))
    "empty target state")
   ((or (equal state orgx-bulk-done-pseudo-state)
        (equal state orgx-bulk-cancel-pseudo-state))
    nil)
   ((and org-todo-keywords-1 (not (member state org-todo-keywords-1)))
    (format "unknown state %s" state))))

(defun orgx-bulk-ops--apply-todo-state (state)
  "Apply `todo-state' STATE to the heading at point honoring notes and blocking."
  (let* ((from-state (org-get-todo-state))
         ;; `hitl-plan-run-step' binds the current plan and step.
         (plan hitl-plan-current-plan)
         (log-mode (if plan (hitl-plan-log-notes plan) orgx-bulk-log-notes))
         (step hitl-plan-current-step)
         (note-text
          (pcase log-mode
            ('one (and plan (hitl-plan-note plan)))
            ('each (and step (hitl-plan-step-note step)))
            (_ nil)))
         (org-inhibit-blocking orgx-bulk-inhibit-blocking)
         (org-inhibit-logging t)
         (org-blocker-hook
          (if (and (not orgx-bulk-inhibit-blocking)
                   org-enforce-todo-dependencies
                   (fboundp 'org-block-todo-from-children-or-siblings-or-parent)
                   (not (memq #'org-block-todo-from-children-or-siblings-or-parent
                              org-blocker-hook)))
              (cons #'org-block-todo-from-children-or-siblings-or-parent
                    org-blocker-hook)
            org-blocker-hook)))
    ;; A blocked `org-todo' quietly leaves the buffer untouched.  An unchanged
    ;; state alone is not failure: repeating tasks revert to TODO but edit the
    ;; heading.
    (let* ((tick (buffer-chars-modified-tick))
           (done-p (equal state orgx-bulk-done-pseudo-state))
           (cancel-p (equal state orgx-bulk-cancel-pseudo-state))
           (target (if cancel-p
                       (orgx-bulk-ops--resolve-cancel-state from-state)
                     state)))
      (org-todo (if (or done-p (eq target 'done)) 'done target))
      (unless (or (if (or done-p (eq target 'done))
                      (member (org-get-todo-state) org-done-keywords)
                    (equal (org-get-todo-state) target))
                  (/= tick (buffer-chars-modified-tick)))
        (error "TODO state change to %s blocked" target))
      (when (or done-p cancel-p)
        (setq state (org-get-todo-state))))
    (when (and (memq log-mode '(one each))
               note-text
               (not (string-empty-p note-text)))
      (orgx-bulk-inject-log-note note-text state from-state))))

(orgx-bulk-register-op 'todo-state
  :key ?t
  :label "todo"
  :builtin-oab t
  :queueable t
  :read-args (lambda ()
               (let ((info (orgx-bulk-ops--keyword-sets)))
                 (list (completing-read
                        "Todo state: "
                        (seq-uniq (append (list orgx-bulk-done-pseudo-state
                                                orgx-bulk-cancel-pseudo-state)
                                          (plist-get info :all)
                                          (plist-get info :done)))
                        nil nil))))
  :validate #'orgx-bulk-ops--validate-todo-state
  :apply #'orgx-bulk-ops--apply-todo-state
  :alternatives #'orgx-bulk-ops--todo-state-alternatives
  :describe (lambda (state) (format "todo -> %s" state))
  :from-json (lambda (args)
               (list (orgx-bulk-ops--json-get args 'state 'to_state 'todo)))
  :schema '((:name "state" :type "string" :description "Target Org TODO keyword")))

;;; 2. `schedule' (`s')

(orgx-bulk-register-op 'schedule
  :key ?s
  :label "schedule"
  :builtin-oab t
  :queueable t
  :read-args (lambda ()
               (list (org-read-date nil nil nil "(Re)Schedule to")))
  :apply (lambda (time)
           (let ((org-log-reschedule (and org-log-reschedule 'time)))
             (if (or (null time) (equal time "") (eq time 'remove))
                 (org-schedule '(4))
               (org-schedule nil time))))
  :describe (lambda (time)
              (if (or (null time) (equal time "") (eq time 'remove))
                  "schedule clear"
                (format "schedule %s" time)))
  :from-json (lambda (args)
               (list (orgx-bulk-ops--json-get args 'time 'date 'schedule)))
  :schema '((:name "time" :type "string" :description "Date/time string or empty to clear")))

;;; 3. `deadline' (`d')

(orgx-bulk-register-op 'deadline
  :key ?d
  :label "deadline"
  :builtin-oab t
  :queueable t
  :read-args (lambda ()
               (list (org-read-date nil nil nil "(Re)Set Deadline to")))
  :apply (lambda (time)
           (let ((org-log-redeadline (and org-log-redeadline 'time)))
             (if (or (null time) (equal time "") (eq time 'remove))
                 (org-deadline '(4))
               (org-deadline nil time))))
  :describe (lambda (time)
              (if (or (null time) (equal time "") (eq time 'remove))
                  "deadline clear"
                (format "deadline %s" time)))
  :from-json (lambda (args)
               (list (orgx-bulk-ops--json-get args 'time 'date 'deadline)))
  :schema '((:name "time" :type "string" :description "Date/time string or empty to clear")))

;;; 4. `tag-add' (`+')

(orgx-bulk-register-op 'tag-add
  :key ?+
  :label "+tag"
  :builtin-oab t
  :queueable t
  :read-args (lambda ()
               (list (string-trim (read-string "Tag to add: "))))
  :validate #'orgx-bulk-ops--validate-tag
  :apply (lambda (tag)
           (org-toggle-tag tag 'on))
  :describe (lambda (tag) (format "+%s" tag))
  :from-json (lambda (args)
               (list (orgx-bulk-ops--json-get args 'tag)))
  :schema '((:name "tag" :type "string" :description "Tag to add to heading")))

;;; 5. `tag-remove' (`-')

(orgx-bulk-register-op 'tag-remove
  :key ?-
  :label "-tag"
  :builtin-oab t
  :queueable t
  :read-args (lambda ()
               (list (string-trim (read-string "Tag to remove: "))))
  :validate #'orgx-bulk-ops--validate-tag
  :apply (lambda (tag)
           (org-toggle-tag tag 'off))
  :describe (lambda (tag) (format "-%s" tag))
  :from-json (lambda (args)
               (list (orgx-bulk-ops--json-get args 'tag)))
  :schema '((:name "tag" :type "string" :description "Tag to remove from heading")))

;;; 6. `archive' (`$')

(orgx-bulk-register-op 'archive
  :key ?$
  :label "archive"
  :builtin-oab t
  :queueable t
  :order-last t
  :read-args nil
  :apply (lambda (&rest _)
           (orgx-bulk-ops--check-archive-location)
           (org-archive-subtree))
  :describe (lambda (&rest _) "archive")
  :from-json (lambda (_args) nil)
  :schema nil)

;;; 7. `archive-sibling' (`A')

(orgx-bulk-register-op 'archive-sibling
  :key ?A
  :label "arch->sib"
  :builtin-oab t
  :queueable t
  :order-last t
  :read-args nil
  :apply (lambda (&rest _)
           (org-archive-to-archive-sibling))
  :describe (lambda (&rest _) "archive-sibling")
  :from-json (lambda (_args) nil)
  :schema nil)

;;; 8. `refile' (`r')

(defun orgx-bulk-ops--read-refile-args ()
  "Interactively read a refile location and return a serializable arg list."
  (let* ((rfloc (org-refile-get-location
                 "Refile to" nil org-refile-allow-creating-parent-nodes))
         (heading (nth 0 rfloc))
         (file (nth 1 rfloc))
         (pos (nth 3 rfloc)))
    (list (list :file file
                :heading heading
                :pos (if (markerp pos) (marker-position pos) pos)))))

(defun orgx-bulk-ops--apply-refile (loc)
  "Refile the heading at point to serializable location LOC."
  (let* ((file (cond
                ((plistp loc) (plist-get loc :file))
                ((consp loc) (nth 1 loc))))
         (heading (cond
                   ((plistp loc) (plist-get loc :heading))
                   ((consp loc) (nth 0 loc))))
         (hint-pos (cond
                    ((plistp loc) (plist-get loc :pos))
                    ((consp loc) (let ((p (nth 3 loc)))
                                   (if (markerp p) (marker-position p) p)))))
         (id (and (plistp loc) (plist-get loc :id)))
         (path (and (plistp loc) (plist-get loc :outline-path))))
    (when-let* ((problem (orgx-bulk-ops--validate-refile loc)))
      (error "%s" problem))
    (unless (and file (file-exists-p file))
      (error "Refile target file does not exist: %S" file))
    (let* ((resolved (orgx-bulk--resolve-target
                      (list :file file :id id :outline-path path
                            :heading heading :pos hint-pos)))
           ;; Without a position or a distinct heading the target is the file.
           (file-level (and (null hint-pos)
                            (member heading (list nil (file-name-nondirectory file)))))
           (dst-pos (cond
                     (resolved (marker-position resolved))
                     (file-level nil)
                     (t (error "Refile target heading not found: %s" heading))))
           (rfloc (list (or heading (file-name-nondirectory file))
                        (expand-file-name file)
                        nil
                        dst-pos))
           (org-log-refile (if org-log-refile 'time nil)))
      (orgx-bulk--with-safe-visiting
        (org-refile nil nil rfloc))
      ;; The source file is saved after execution; make sure the destination
      ;; is too, so the heading is never only in an unsaved buffer.
      (when hitl-plan-save-buffers
        (with-current-buffer (orgx-bulk--visit file)
          (when (buffer-modified-p)
            (let ((inhibit-message t))
              (save-buffer))))))))

(orgx-bulk-register-op 'refile
  :key ?r
  :label "refile"
  :builtin-oab t
  :queueable t
  :order-last t
  :read-args #'orgx-bulk-ops--read-refile-args
  :validate #'orgx-bulk-ops--validate-refile
  :apply #'orgx-bulk-ops--apply-refile
  :describe (lambda (loc)
              (let ((file (if (plistp loc) (plist-get loc :file) (nth 1 loc)))
                    (hd (if (plistp loc) (plist-get loc :heading) (nth 0 loc))))
                (format "refile -> %s:%s"
                        (if file (file-name-nondirectory file) "?")
                        (or hd ""))))
  :from-json (lambda (args)
               (list (list :file (orgx-bulk-ops--json-get args 'file)
                           :heading (orgx-bulk-ops--json-get args 'heading)
                           :id (orgx-bulk-ops--json-get args 'id)
                           :pos (orgx-bulk-ops--json-get args 'pos))))
  :schema '((:name "file" :type "string" :description "Destination Org file")
            (:name "heading" :type "string" :description "Destination heading name")))

;;; 9. `priority' (`p')

(defun orgx-bulk-ops--normalize-priority (prio)
  "Normalize PRIO into a character or `remove'."
  (cond
   ((or (null prio) (eq prio 'remove) (equal prio ?\s)
        (and (stringp prio)
             (or (string-empty-p (string-trim prio))
                 (string-equal-ignore-case (string-trim prio) "remove"))))
    'remove)
   ((characterp prio) (upcase prio))
   ((stringp prio) (upcase (string-to-char (string-trim prio))))
   ((symbolp prio) (upcase (string-to-char (symbol-name prio))))
   (t (error "Invalid priority: %S" prio))))

(orgx-bulk-register-op 'priority
  :key ?p
  :label "priority"
  :builtin-oab t
  :queueable t
  :read-args (lambda ()
               (let ((ch (read-char-exclusive "Priority [A-Z, SPC to remove]: ")))
                 (list (if (eql ch ?\s) "remove" (char-to-string (upcase ch))))))
  :apply (lambda (prio)
           (let ((norm (orgx-bulk-ops--normalize-priority prio)))
             (org-priority norm)))
  :describe (lambda (prio)
              (let ((norm (orgx-bulk-ops--normalize-priority prio)))
                (if (eq norm 'remove)
                    "priority clear"
                  (format "priority [#%c]" norm))))
  :from-json (lambda (args)
               (list (orgx-bulk-ops--json-get args 'priority 'value)))
  :schema '((:name "priority" :type "string" :description "Priority letter (e.g. A, B, C) or 'remove'")))

;;; 10. `property-set' (`P')

(orgx-bulk-register-op 'property-set
  :key ?P
  :label "property"
  :queueable t
  :read-args (lambda ()
               (let* ((prop (org-read-property-name))
                      (val (org-read-property-value prop)))
                 (list prop val)))
  :validate #'orgx-bulk-ops--validate-property
  :apply (lambda (prop val)
           (when-let* ((problem (orgx-bulk-ops--validate-property prop val)))
             (error "%s" problem))
           (org-set-property prop (format "%s" (or val ""))))
  :describe (lambda (prop val)
              (format "%s=%s" prop (or val "")))
  :from-json (lambda (args)
               (list (orgx-bulk-ops--json-get args 'property 'name)
                     (orgx-bulk-ops--json-get args 'value)))
  :schema '((:name "property" :type "string" :description "Org property name")
            (:name "value" :type "string" :description "Org property value")))

;;; 11. `function' (`f')

(orgx-bulk-register-op 'function
  :key ?f
  :label "function"
  :builtin-oab t
  :queueable nil
  :read-args (lambda ()
               (list (intern (completing-read "Function: " obarray #'fboundp t))))
  :validate (lambda (fn &rest _)
              (let ((sym (if (stringp fn) (intern fn) fn)))
                (unless (or (functionp sym) (and (symbolp sym) (fboundp sym)))
                  (format "undefined function %S" fn))))
  :apply (lambda (fn &optional fn-args)
           (let ((callable (if (stringp fn) (intern fn) fn)))
             (unless (or (functionp callable) (and (symbolp callable) (fboundp callable)))
               (error "Undefined function: %S" fn))
             (if fn-args
                 (apply callable fn-args)
               (funcall callable))))
  :describe (lambda (fn &rest _)
              (format "fn %s" fn))
  :from-json (lambda (args)
               (let ((fn (orgx-bulk-ops--json-get args 'function 'fn 'name)))
                 (list (if (stringp fn) (intern fn) fn))))
  :schema '((:name "function" :type "string" :description "Interactive or 0-arg Elisp function name")))

;;; 12. `agent' (`a')

(defun orgx-bulk-ops--read-agent-args ()
  "Interactively read arguments for the `agent' bulk operation."
  (require 'orgx-refile-agent)
  (let* ((mode (orgx-refile-agent--read-mode))
         (target (when (memq mode '(combine enqueue))
                   (when-let* ((buf (cdr (orgx-refile-agent--read-target))))
                     (buffer-name buf))))
         (action (orgx-refile-agent--read-action)))
    (list mode target action)))

(defun orgx-bulk-ops--validate-agent (mode &optional target action)
  "Return a problem string if agent batch arguments are invalid, or nil."
  (let ((m (if (stringp mode) (intern mode) mode))
        (act (if (stringp action) (intern action) action)))
    (cond
     ((not (memq m '(combine enqueue new-shell)))
      (format "invalid agent mode %S" mode))
     ((and target (not (stringp target)) (not (bufferp target)))
      "agent target must be a buffer name string or nil")
     ((and act (not (memq act '(keep mark remove ask))))
      (format "invalid original-heading action %S" action))
     ((and (hitl-plan-restricted-p) (eq m 'new-shell))
      "new-shell batch mode is not allowed over MCP"))))

(defun orgx-bulk-ops--apply-agent (mode &optional target action)
  "Apply the `agent' bulk op with MODE, TARGET, and ACTION at point."
  (require 'orgx-refile-agent)
  (let ((m (if (stringp mode) (intern mode) mode))
        (act (when action (if (stringp action) (intern action) action))))
    (orgx-refile-agent-apply-step m target act)))

(defun orgx-bulk-ops--describe-agent (mode &optional target action)
  "Return a human-readable description for an `agent' bulk op."
  (let ((m (if (stringp mode) (intern mode) mode)))
    (concat (format "agent (%s)" m)
            (when (memq m '(combine enqueue))
              (format " -> %s" (or target "(unassigned queue)")))
            (when action
              (format " [%s]" action)))))

(defun orgx-bulk-ops--agent-from-json (args)
  "Parse JSON ARGS for the `agent' bulk op."
  (let* ((raw-mode (or (orgx-bulk-ops--json-get args 'mode) "enqueue"))
         (mode (if (stringp raw-mode) (intern raw-mode) raw-mode))
         (target (orgx-bulk-ops--json-get args 'target 'buffer))
         (raw-act (orgx-bulk-ops--json-get args 'action))
         (act (when raw-act
                (if (stringp raw-act) (intern raw-act) raw-act))))
    (list mode target act)))

(orgx-bulk-register-op 'agent
  :key ?a
  :label "agent"
  :queueable t
  :order-last t
  :read-args #'orgx-bulk-ops--read-agent-args
  :validate #'orgx-bulk-ops--validate-agent
  :apply #'orgx-bulk-ops--apply-agent
  :describe #'orgx-bulk-ops--describe-agent
  :from-json #'orgx-bulk-ops--agent-from-json
  :schema '((:name "mode" :type "string"
             :description "Batch mode: combine, enqueue, or new-shell")
            (:name "target" :type "string"
             :description "Target agent-shell buffer name, or empty for unassigned")
            (:name "action" :type "string"
             :description "Original heading action: keep, mark, or remove")))

(provide 'orgx-bulk-ops)
;;; orgx-bulk-ops.el ends here
