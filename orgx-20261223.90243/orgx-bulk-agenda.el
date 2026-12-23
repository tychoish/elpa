;;; orgx-bulk-agenda.el --- Agenda-buffer batches and B driver for orgx-bulk -*- lexical-binding: t; -*-

;; Author: tychoish <tychoish@tychoish.com>
;; URL: https://github.com/tychoish/orgx
;; Keywords: org, agenda, convenience

;;; Commentary:
;; Agenda-buffer batch construction and the `B' (`orgx-agenda-bulk-action')
;; driver for `orgx-bulk'.
;;
;; Every batch is an `org-agenda-mode' buffer plus a buffer-local marker list
;; (`orgx-bulk-batch-markers').  Non-agenda scopes (file lists, current buffer,
;; `org-agenda-files', `orgx-denote-files') are converted into sticky agenda
;; buffers via `org-tags-view' so one execution path handles all scopes.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-agenda)
(require 'orgx-bulk)

(declare-function orgx-denote-files "orgx-denote")
(declare-function orgx-denote-halted-plan-files "orgx-denote")
(declare-function orgx-denote-warm-buffers-and-run "orgx-denote")
(declare-function orgx-bulk-review "orgx-bulk-buffer")
(declare-function orgx-bulk--agenda-buffer-p "orgx-bulk")

(defvar org-agenda-sticky)
(defvar org-agenda-files)
(defvar org-agenda-window-setup)
(defvar org-agenda-bulk-marked-entries)
(defvar org-agenda-bulk-custom-functions)

(defvar-local orgx-bulk-batch-markers nil
  "Buffer-local list of `org-hd-marker' markers in this agenda batch.")

(defvar-local orgx-bulk-batch-plan-id nil
  "Buffer-local plan ID currently associated with this agenda buffer.")

(defvar-local orgx-bulk-batch-locked nil
  "When non-nil, changing marks in this agenda buffer is forbidden.")

(defvar orgx-bulk--internal-marking nil
  "Non-nil when `orgx-bulk' itself is manipulating agenda marks.")

(defun orgx-bulk-batch-lock (buffer &optional reason)
  "Lock agenda marks in BUFFER for REASON (a plan ID) until unlocked.
Also the `org-agenda' domain's `hitl-plan' :lock-batch, called as
\(BUFFER PLAN-ID)."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq-local orgx-bulk-batch-locked (or reason t)))))

(defun orgx-bulk-batch-unlock (buffer)
  "Unlock agenda marks in BUFFER.
Also the `org-agenda' domain's `hitl-plan' :unlock-batch, called as (BUFFER)."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq-local orgx-bulk-batch-locked nil))))

(defun orgx-bulk-agenda--check-mark-lock (&rest _)
  "Signal `user-error' if marks are locked in the current agenda buffer."
  (when (and (derived-mode-p 'org-agenda-mode)
             orgx-bulk-batch-locked
             (not orgx-bulk--internal-marking))
    (user-error "Agenda marks are locked while bulk operation %s is pending"
                orgx-bulk-batch-locked)))

(dolist (fn '(org-agenda-bulk-mark
              org-agenda-bulk-mark-all
              org-agenda-bulk-mark-regexp
              org-agenda-bulk-unmark
              org-agenda-bulk-unmark-all
              org-agenda-bulk-toggle
              org-agenda-bulk-toggle-all))
  (advice-add fn :before #'orgx-bulk-agenda--check-mark-lock))

;;; Agenda Line Marker Helpers

(defun orgx-bulk-agenda--line-markers (&optional buffer)
  "Return all `org-hd-marker' markers present on lines in BUFFER."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (goto-char (point-min))
      (let (markers)
        (while (not (eobp))
          (when-let* ((m (or (org-get-at-bol 'org-hd-marker)
                             (org-get-at-bol 'org-marker))))
            (push m markers))
          (forward-line 1))
        (nreverse markers)))))

(defun orgx-bulk-agenda--find-line-for-marker (target-marker &optional buffer)
  "Find line position in BUFFER whose `org-hd-marker' equals TARGET-MARKER.
Returns `(POS . LINE-MARKER)' where LINE-MARKER is the exact (`eq') marker
property stored on that agenda line, or nil if not found."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (goto-char (point-min))
      (let (found)
        (while (and (not found) (not (eobp)))
          (when-let* ((m (or (org-get-at-bol 'org-hd-marker)
                             (org-get-at-bol 'org-marker))))
            (when (and (eq (marker-buffer m) (marker-buffer target-marker))
                       (= (marker-position m) (marker-position target-marker)))
              (setq found (cons (line-beginning-position) m))))
          (forward-line 1))
        found))))

(defun orgx-bulk-agenda--append-line-for-marker (marker &optional buffer)
  "Append a synthetic agenda line for MARKER in BUFFER and return MARKER."
  (with-current-buffer (or buffer (current-buffer))
    (let ((inhibit-read-only t))
      (unless (derived-mode-p 'org-agenda-mode)
        (org-agenda-mode))
      (save-excursion
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (let ((start (point))
              (heading (if (and (markerp marker) (marker-buffer marker))
                           (org-with-point-at marker (org-get-heading t t t t))
                         "entry"))
              (todo (and (markerp marker) (marker-buffer marker)
                         (org-with-point-at marker (org-get-todo-state)))))
          (insert (format "  bulk:        %s\n" heading))
          (add-text-properties start (1- (point))
                               (list 'org-hd-marker marker
                                     'org-marker marker
                                     'todo-state todo)))))
    marker))

;;; Scope and Batch Builders

(defun orgx-bulk-agenda--scope-type (scope)
  "Return the type of SCOPE as a symbol.
The type may be a symbol or, as it arrives over MCP, a string such as
\"agenda\", \"files\", \"agenda-files\" (or \"agenda_files\"), \"denote-files\"
\(or \"denote\") and \"buffer\"; it defaults to `files'.  An unknown type is
an error for MCP-origin plans and `files' otherwise."
  (let* ((raw (plist-get scope :type))
         (name (cond ((null raw) "files")
                     ((symbolp raw) (symbol-name raw))
                     ((stringp raw) raw)
                     (t (format "%s" raw)))))
    (pcase (replace-regexp-in-string "_" "-" name)
      ("agenda" 'agenda)
      ("buffer" 'buffer)
      ("agenda-files" 'agenda-files)
      ((or "denote-files" "denote") 'denote-files)
      ((or "halted-denote-files" "halted-denote") 'halted-denote-files)
      ("files" 'files)
      (_ (if (hitl-plan-restricted-p)
             (error "Unknown scope type: %s" (truncate-string-to-width name 40 nil nil "..."))
           'files)))))

(defun orgx-bulk-agenda--scope-files (scope)
  "Resolve the list of Org files for SCOPE plist.
For MCP-origin plans, files named in SCOPE (types `files' and `buffer') must
each be allowed (`orgx-bulk-file-allowed-p') or the whole scope is rejected
with one uniform error; `agenda-files' and `denote-files' scopes ignore any
file list the caller gave."
  (let* ((type (orgx-bulk-agenda--scope-type scope))
         (files (plist-get scope :files))
         (file (plist-get scope :file))
         (named (pcase type
                  ('agenda nil)
                  ('buffer (and file (list file)))
                  ('files files)
                  (_ (or files (and file (list file)))))))
    (cond
     ((eq type 'agenda) nil)
     ((eq type 'agenda-files)
      (seq-filter (lambda (f) (and (stringp f) (file-exists-p f)))
                  (mapcar #'expand-file-name (org-agenda-files))))
     ((eq type 'denote-files)
      (seq-filter (lambda (f) (and (stringp f) (file-exists-p f)))
                  (mapcar #'expand-file-name
                          (and (fboundp 'orgx-denote-files) (orgx-denote-files)))))
     ((eq type 'halted-denote-files)
      (seq-filter (lambda (f) (and (stringp f) (file-exists-p f)))
                  (mapcar #'expand-file-name
                          (and (fboundp 'orgx-denote-halted-plan-files)
                               (orgx-denote-halted-plan-files)))))
     ((hitl-plan-restricted-p)
      (unless (proper-list-p named) (error "Scope files must be a list"))
      (mapcar #'orgx-bulk--check-file named))
     (t (seq-filter (lambda (f) (and (stringp f) (file-exists-p f)))
                    (mapcar #'expand-file-name named))))))

(defun orgx-bulk-agenda--heading-matches-filter-p (marker scope)
  "Return non-nil if MARKER satisfies `:from-states' and `:only-open' in SCOPE."
  (when (and (markerp marker) (marker-buffer marker))
    (org-with-point-at marker
      (let ((state (org-get-todo-state))
            (from-states (plist-get scope :from-states))
            (only-open (plist-get scope :only-open)))
        (and (or (null from-states)
                 (member state from-states))
             (or (null only-open)
                 (and state (not (member state org-done-keywords)))))))))

(defun orgx-bulk-agenda--hide-buffer (buffer label)
  "Rename agenda BUFFER to a hidden, unique name for LABEL and bury it.
The leading space keeps it out of buffer lists, and the unique name keeps
it from being reused as a sticky agenda; all such buffers match
`orgx-bulk-agenda-buffer-regexp' for cleanup."
  (with-current-buffer buffer
    (rename-buffer (format " *Org Agenda(orgx-bulk:%s)*" label) t))
  (bury-buffer buffer)
  buffer)

(defconst orgx-bulk-agenda-buffer-regexp "\\` \\*Org Agenda(orgx-bulk"
  "Regexp matching the hidden agenda buffers orgx-bulk creates.")

(defun orgx-bulk-agenda--visit-snapshots (files snapshots)
  "In the batch worker, visit FILES with their captured SNAPSHOTS."
  (when snapshots
    (let ((create-lockfiles nil))
      (seq-do
       (lambda (file)
         (when-let* ((snapshot (assoc (file-truename file) snapshots)))
           (with-current-buffer (orgx-bulk--visit file)
             (let ((inhibit-read-only t))
               (erase-buffer)
               (insert (cdr snapshot)))
             (org-set-regexps-and-options)
             (set-buffer-modified-p nil))))
       files))))

(cl-defun orgx-bulk-batch-for-scope (scope &optional (resolved-files nil resolved-p))
  "Build or reuse an agenda-buffer batch for SCOPE.
When supplied, RESOLVED-FILES is the precomputed file list for a Denote scope.
Returns `(AGENDA-BUFFER . TARGETS)' and sets buffer-local
`orgx-bulk-batch-markers' in AGENDA-BUFFER.  Preserves global
`org-agenda-bulk-marked-entries' so other sticky agendas are unaffected."
  (let ((type (orgx-bulk-agenda--scope-type scope))
        (saved-global-marks org-agenda-bulk-marked-entries)
        (orgx-bulk--internal-marking t))
    (when (hitl-plan-restricted-p)
      (dolist (key '(:match))
        (let ((v (plist-get scope key)))
          (unless (or (null v) (stringp v)) (error "Scope `%s' must be a string" key))))
      (let ((v (plist-get scope :from-states)))
        (unless (and (proper-list-p v) (cl-every #'stringp v))
          (error "Scope `from-states' must be a list of strings"))))
    (unwind-protect
        (if (eq type 'agenda)
            (let* ((buf-name (plist-get scope :buffer-name))
                   (buf (if (hitl-plan-restricted-p)
                            ;; An agent may only name an existing agenda buffer;
                            ;; never fall back to whatever buffer is current.
                            (let ((b (and (stringp buf-name) (get-buffer buf-name))))
                              (if (and b (orgx-bulk--agenda-buffer-p b))
                                  b
                                (error "Agenda buffer not found")))
                          (or (and buf-name (get-buffer buf-name))
                              (and (derived-mode-p 'org-agenda-mode) (current-buffer))
                              (error "Agenda buffer not found for scope: %S" scope)))))
              (with-current-buffer buf
                (let* ((line-markers (orgx-bulk-agenda--line-markers buf))
                       (marked (or (seq-filter (lambda (m) (memq m line-markers))
                                               org-agenda-bulk-marked-entries)
                                   orgx-bulk-batch-markers
                                   line-markers))
                       (filtered (seq-filter
                                  (lambda (m)
                                    (orgx-bulk-agenda--heading-matches-filter-p m scope))
                                  marked))
                       (targets (delq nil
                                      (mapcar (lambda (m)
                                                (org-with-point-at m
                                                  (orgx-bulk--target-at-point)))
                                              filtered))))
                  (setq-local orgx-bulk-batch-markers filtered)
                  (cons buf targets))))
          (let* ((files (if (and resolved-p (eq type 'denote-files))
                            resolved-files
                          (orgx-bulk-agenda--scope-files scope)))
                 (match (or (plist-get scope :match) "LEVEL>=1"))
                 (match-str (if (string-empty-p match) "LEVEL>=1" match))
                 (agenda-buf nil)
                 (batch-markers nil)
                 (targets nil))
            (if (null files)
                (let ((empty-buf (generate-new-buffer " *Org Agenda(orgx-bulk:empty)*")))
                  (with-current-buffer empty-buf
                    (unless (derived-mode-p 'org-agenda-mode)
                      (org-agenda-mode))
                    (setq-local orgx-bulk-batch-markers nil))
                  (bury-buffer empty-buf)
                  (cons empty-buf nil))
              (orgx-bulk--without-display
                (let ((org-agenda-files files)
                      (org-agenda-sticky t)
                      (org-agenda-bulk-marked-entries nil))
                  ;; A sticky agenda buffer for this match is reused as-is, so a
                  ;; stale (even empty) one would hide the current files' entries.
                  (when-let* ((stale (get-buffer (format "*Org Agenda(m:%s)*" match-str))))
                    (kill-buffer stale))
                  (orgx-bulk--with-safe-visiting
                    (org-tags-view nil match-str))
                  (setq agenda-buf (current-buffer))
                  (goto-char (point-min))
                  (while (not (eobp))
                    (let ((m (or (org-get-at-bol 'org-hd-marker)
                                 (org-get-at-bol 'org-marker))))
                      (if (and m (orgx-bulk-agenda--heading-matches-filter-p m scope))
                          (progn
                            (push m batch-markers)
                            (push (org-with-point-at m (orgx-bulk--target-at-point))
                                  targets)
                            ;; `org-agenda-bulk-mark' moves forward 1 line.
                            (org-agenda-bulk-mark))
                        (forward-line 1))))
                  (setq batch-markers (nreverse batch-markers)
                        targets (nreverse (delq nil targets)))
                  (setq-local orgx-bulk-batch-markers batch-markers)))
              (orgx-bulk-agenda--hide-buffer
               agenda-buf
               (format "%s%s" type
                       (if (cdr files)
                           (format " %d files" (length files))
                         (concat " " (file-name-base (car files))))))
              (cons agenda-buf targets))))
      (setq org-agenda-bulk-marked-entries saved-global-marks))))

;;;###autoload
(cl-defun orgx-bulk-agenda-prepare-scope-async (scope on-done &key (chunk-size 5))
  "Warm cold files in SCOPE in yielding batches, then call ON-DONE with SCOPE.
CHUNK-SIZE is the number of files warmed per batch.
When SCOPE has no cold files, calls ON-DONE immediately."
  (let* ((files (orgx-bulk-agenda--scope-files scope))
         (cold (and (consp files)
                    (seq-filter (lambda (f) (and (stringp f) (not (get-file-buffer f)))) files))))
    (if (and cold (fboundp 'orgx-denote-warm-buffers-and-run))
        (orgx-denote-warm-buffers-and-run
         cold
         (lambda () (funcall on-done scope))
         :label (format "bulk-scope:%s" (orgx-bulk-agenda--scope-type scope))
         :chunk-size chunk-size)
      (funcall on-done scope))))

(defun orgx-bulk-batch-ensure-agenda (plan resolved-markers)
  "Ensure an agenda buffer for PLAN contains lines for RESOLVED-MARKERS.
Returns `(AGENDA-BUFFER . BATCH-MARKERS)' where each element of BATCH-MARKERS
is the exact (`eq') `org-hd-marker' property on a line in AGENDA-BUFFER."
  (let* ((scope (hitl-plan-scope plan))
         (buf-name (or (plist-get scope :buffer-name)
                       (format " *Org Agenda(orgx-bulk:%s)*" (hitl-plan-id plan))))
         (buf (get-buffer buf-name)))
    ;; Never repurpose an arbitrary buffer for an untrusted plan.
    (when (and buf (hitl-plan-restricted-p) (not (orgx-bulk--agenda-buffer-p buf)))
      (setq buf nil
            buf-name (format " *Org Agenda(orgx-bulk:%s)*" (hitl-plan-id plan))
            buf (get-buffer buf-name)))
    (unless (buffer-live-p buf)
      (let ((files (or (orgx-bulk-agenda--scope-files scope)
                       (seq-uniq
                        (delq nil
                              (mapcar (lambda (m)
                                        (and (markerp m) (marker-buffer m)
                                             (buffer-file-name (marker-buffer m))))
                                      resolved-markers))))))
        (if files
            (orgx-bulk--without-display
              (let ((org-agenda-files files)
                    (org-agenda-sticky t)
                    (match (or (plist-get scope :match) "LEVEL>=1")))
                (when-let* ((stale (get-buffer (format "*Org Agenda(m:%s)*"
                                                       (if (string-empty-p match) "LEVEL>=1" match)))))
                  (kill-buffer stale))
                (orgx-bulk--with-safe-visiting
                  (org-tags-view nil (if (string-empty-p match) "LEVEL>=1" match)))
                (setq buf (current-buffer))
                (rename-buffer buf-name t)))
          (setq buf (get-buffer-create buf-name))
          (with-current-buffer buf
            (unless (derived-mode-p 'org-agenda-mode)
              (org-agenda-mode)))))
      (bury-buffer buf))
    (with-current-buffer buf
      (let (batch-markers)
        (dolist (rm resolved-markers)
          (if-let* ((found (orgx-bulk-agenda--find-line-for-marker rm buf)))
              (push (cdr found) batch-markers)
            (push (orgx-bulk-agenda--append-line-for-marker rm buf) batch-markers)))
        (setq batch-markers (nreverse batch-markers))
        (setq-local orgx-bulk-batch-markers batch-markers)
        (setq-local orgx-bulk-batch-plan-id (hitl-plan-id plan))
        (cons buf batch-markers)))))

(defun orgx-bulk-batch-rebuild-batch (plan)
  "Rebuild PLAN's agenda batch for `hitl-plan'; the :rebuild-batch function.
Returns (AGENDA-BUFFER . ALIST) where ALIST maps each pending step whose
target still resolves to the exact (`eq') `org-hd-marker' on its agenda
line.  Steps that no longer resolve are left out for `hitl-plan' to fail."
  (let ((orgx-bulk--internal-marking t)
        steps markers)
    (dolist (step (hitl-plan-steps plan))
      (when (eq (hitl-plan-step-status step) 'pending)
        (when-let* ((m (orgx-bulk--resolve-target (hitl-plan-step-target step))))
          (push step steps)
          (push m markers))))
    (setq steps (nreverse steps)
          markers (nreverse markers))
    (pcase-let ((`(,buf . ,batch-markers)
                 (orgx-bulk-batch-ensure-agenda plan markers)))
      (cons buf (cl-mapcar #'cons steps batch-markers)))))

(defun orgx-bulk-batch-rebuild (plan)
  "Rebuild the agenda buffer and marks for a resumed PLAN.
Opens or recreates PLAN's agenda batch via the domain's :rebuild-batch (see
`hitl-plan-rebuild-batch', which also marks steps whose targets no longer
resolve with the domain's `missing' status) and re-marks the surviving
steps.  Returns the agenda buffer."
  (let ((orgx-bulk--internal-marking t)
        buf batch-markers rebuilt-marks)
    (dolist (op (hitl-plan-ops plan))
      (let ((batch (hitl-plan-rebuild-batch plan op)))
        (setq buf (or buf (car batch)))
        (dolist (cell (cdr batch))
          (cl-pushnew (cdr cell) batch-markers))))
    (setq batch-markers (nreverse batch-markers))
    (unless buf
      (setq buf (car (orgx-bulk-batch-ensure-agenda plan nil))))
    (with-current-buffer buf
      ;; Mark with an isolated list, then add the result to the global marks
      ;; so the resumed batch stays marked without disturbing other agendas.
      (let ((org-agenda-bulk-marked-entries nil))
        (org-agenda-bulk-unmark-all)
        (dolist (bm batch-markers)
          (when-let* ((pos (text-property-any (point-min) (point-max) 'org-hd-marker bm)))
            (goto-char pos)
            (org-agenda-bulk-mark)))
        (setq rebuilt-marks org-agenda-bulk-marked-entries))
      (setq-local orgx-bulk-batch-markers batch-markers))
    (setq org-agenda-bulk-marked-entries
          (append rebuilt-marks org-agenda-bulk-marked-entries))
    (hitl-plan-save plan)
    buf))

;;; Interactive Scope Reader (used by `orgx-bulk-todo-state')

(defun orgx-bulk-batch-read-scope (&optional no-match from-states)
  "Interactively read a bulk scope and return `(SCOPE TARGETS DESCRIPTION)'.
Unless NO-MATCH, also ask for an Org tags/properties match; with it (and
no FROM-STATES) the scope takes every open heading.  When FROM-STATES is
non-nil, restrict targets to headings in those TODO states."
  (if (derived-mode-p 'org-agenda-mode)
      (let* ((scope (append (list :type 'agenda :buffer-name (buffer-name))
                            (when from-states (list :from-states from-states))))
             (pair (orgx-bulk-batch-for-scope scope)))
        (list (plist-put scope :buffer-name (buffer-name (car pair)))
              (cdr pair)
              (format "agenda %s" (buffer-name (car pair)))))
    (let* ((choice (completing-read
                    "Scope: "
                    (append (when (and (derived-mode-p 'org-mode) (buffer-file-name))
                              '("current buffer"))
                            '("agenda files")
                            (when (fboundp 'orgx-denote-files)
                              '("denote files"))
                            (when (fboundp 'orgx-denote-halted-plan-files)
                              '("halted/abandoned denote plans")))
                    nil t))
           (match (if no-match
                      ""
                    (string-trim
                     (read-string
                      "Tags/property match, e.g. +tag or TODO=\"QUESTION\" (empty: all): "))))
           (match-or-nil (unless (string-empty-p match) match))
           (only-open (and (null match-or-nil) (null from-states)))
           (scope
            (pcase choice
              ("current buffer"
               (list :type 'buffer
                     :file (buffer-file-name)
                     :files (list (buffer-file-name))
                     :match match-or-nil
                     :from-states from-states
                     :only-open only-open))
              ("agenda files"
               (list :type 'agenda-files
                     :files (org-agenda-files)
                     :match match-or-nil
                     :from-states from-states
                     :only-open only-open))
              ("denote files"
               (list :type 'denote-files
                     :files (orgx-denote-files)
                     :match match-or-nil
                     :from-states from-states
                     :only-open only-open))
              ("halted/abandoned denote plans"
               (list :type 'halted-denote-files
                     :files (orgx-denote-halted-plan-files)
                     :match match-or-nil
                     :from-states from-states
                     :only-open only-open))))
           (pair (orgx-bulk-batch-for-scope scope))
           (buf (car pair))
           (targets (cdr pair)))
      (list (plist-put scope :buffer-name (buffer-name buf))
            targets
            choice))))

;;; Agenda `B' Driver (`orgx-agenda-bulk-action')

(defun orgx-bulk-agenda--prefix-log-notes (arg)
  "Return `orgx-bulk-log-notes' override for prefix ARG."
  (if (numberp arg)
      (cond
       ((<= arg 0) 'ignore)
       ((= arg 1) 'one)
       (t 'each))
    orgx-bulk-log-notes))

(defun orgx-bulk-agenda--prompt-key ()
  "Prompt for a registered bulk operation key and return the character."
  (let* ((ops (sort (copy-sequence (hitl-plan-registered-ops 'org-agenda))
                    (lambda (a b)
                      (< (or (hitl-plan-op-spec-key a) 0)
                         (or (hitl-plan-op-spec-key b) 0)))))
         (keys-desc
          (mapconcat (lambda (spec)
                       (if-let* ((k (hitl-plan-op-spec-key spec)))
                           (format "[%c]%s" k (hitl-plan-op-spec-label spec))
                         ""))
                     ops " ")))
    (message "orgx-bulk: %s" keys-desc)
    (read-char-exclusive)))

;;;###autoload
(defun orgx-agenda-bulk-action (&optional arg)
  "Plan or execute a bulk operation on marked entries in the current agenda.
By default, builds and saves a `hitl-plan' and opens its plan buffer.
With `\\[universal-argument]' (ARG = `(4)'), executes the plan immediately.
With a numeric prefix ARG, sets `orgx-bulk-log-notes' for the plan (`0' =
`ignore', `1' = `one', `2+' = `each')."
  (interactive "P")
  (require 'orgx-bulk-ops)
  (require 'orgx-bulk-buffer)
  (unless (derived-mode-p 'org-agenda-mode)
    (user-error "Must be called from an Org agenda buffer"))
  (when orgx-bulk-batch-locked
    (user-error "Agenda marks are locked while bulk operation %s is pending"
                orgx-bulk-batch-locked))
  (let* ((line-markers (orgx-bulk-agenda--line-markers (current-buffer)))
         (marked (seq-filter (lambda (m) (memq m line-markers))
                             org-agenda-bulk-marked-entries)))
    (unless marked
      (let ((orgx-bulk--internal-marking t))
        (save-excursion
          (org-agenda-bulk-mark)))
      (setq marked (seq-filter (lambda (m) (memq m line-markers))
                               org-agenda-bulk-marked-entries)))
    (unless marked
      (user-error "No agenda entries marked for bulk operation"))
    (setq-local orgx-bulk-batch-markers marked)
    (let* ((key (orgx-bulk-agenda--prompt-key))
           (spec (or (orgx-bulk-op-for-key key)
                     (user-error "Unknown bulk operation key: %c" key)))
           (op-args (when-let* ((reader (hitl-plan-op-spec-read-args spec)))
                      (funcall reader)))
           (log-notes (orgx-bulk-agenda--prefix-log-notes arg))
           (note (when (and (eq (hitl-plan-op-spec-name spec) 'todo-state)
                            (eq log-notes 'one))
                   (read-string "Log note for plan: ")))
           (targets (delq nil
                          (mapcar (lambda (m)
                                    (org-with-point-at m
                                      (orgx-bulk--target-at-point)))
                                  marked)))
           (scope (list :type 'agenda :buffer-name (buffer-name)))
           (op (orgx-bulk-op--create :name (hitl-plan-op-spec-name spec)
                                     :args op-args))
           (plan (orgx-bulk-create-plan
                  :scope scope
                  :targets targets
                  :ops (list op)
                  :description (format "%s in %s"
                                       (hitl-plan-describe-op 'org-agenda op)
                                       (buffer-name))
                  :log-notes log-notes
                  :note note)))
      (setq-local orgx-bulk-batch-plan-id (hitl-plan-id plan))
      (if (equal arg '(4))
          (orgx-bulk-execute plan)
        (orgx-bulk-review plan t)))))

(provide 'orgx-bulk-agenda)
;;; orgx-bulk-agenda.el ends here
