;;; orgx-plan-dispatch.el --- Dispatch Org headings and Denote plans for planning -*- lexical-binding: t; -*-

;; Author: tychoish <tychoish@tychoish.com>
;; URL: https://github.com/tychoish/orgx
;; Keywords: org, denote, convenience

;;; Commentary:
;; Factory intake and dispatch for planning tasks:
;; - Build agent planning prompts from Org headings
;; - Dispatch headings to `agent-shell-queue' with `:ID:' and `:DISPATCHED:'
;;   tracking while refusing duplicate `:PLAN:' dispatches
;; - Collect dispatchable Org headings and proposed Denote plans
;; - View dispatchable items in `org-agenda' and batch-sweep headings

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-id)
(require 'org-agenda)
(require 'orgx-capture)
(require 'orgx-denote)

(declare-function agent-shell-queue-add "agent-shell-queue-core")
(declare-function agent-shell-queue-add-directory "agent-shell-queue-core")
(declare-function agent-shell-queue-add-unassigned "agent-shell-queue-core")
(declare-function agent-shell-queue-item-p "agent-shell-queue-core")
(declare-function agent-shell-queue-item-id "agent-shell-queue-core")
(declare-function denote-directories "denote")
(declare-function org-agenda--insert-overriding-header "org-agenda")
(declare-function org-agenda-prepare "org-agenda")
(declare-function org-agenda-finalize "org-agenda")
(declare-function org-agenda-fit-window-to-buffer "org-agenda")
(declare-function org-get-agenda-file-buffer "org-agenda")

(defvar org-directory)
(defvar org-agenda-files)
(defvar org-agenda-multi)
(defvar org-agenda-redo-command)

(defgroup orgx-plan-dispatch nil
  "Dispatch Org headings and Denote plans for planning."
  :group 'orgx
  :prefix "orgx-plan-dispatch-")

(defcustom orgx-plan-dispatch-tag "plan"
  "Org tag marking headings ready to dispatch for planning."
  :type 'string
  :group 'orgx-plan-dispatch)

(defcustom orgx-plan-dispatch-files nil
  "List of Org files to scan for dispatchable headings.
When nil, falls back to `orgx-capture-default-agent-file' and
`org-agenda-files'."
  :type '(repeat file)
  :group 'orgx-plan-dispatch)

(defcustom orgx-plan-dispatch-statuses '("proposed")
  "Denote `#+execution_status:' values marking a plan as dispatchable."
  :type '(repeat string)
  :group 'orgx-plan-dispatch)

(defcustom orgx-plan-dispatch-default-buffer nil
  "Optional default `agent-shell' buffer or buffer name for dispatch."
  :type '(choice (const :tag "None (use directory or unassigned queue)" nil)
                 string
                 buffer)
  :group 'orgx-plan-dispatch)

(defun orgx-plan-dispatch--plan-link ()
  "Return trimmed `:PLAN:' property of heading at point, or nil if blank."
  (when-let* ((plan (org-entry-get nil "PLAN"))
              (trimmed (string-trim plan)))
    (unless (string-empty-p trimmed)
      trimmed)))

(defun orgx-plan-dispatch--heading-stream ()
  "Return optional stream name from `:STREAM:' property or `stream_' tag."
  (or (when-let* ((prop (org-entry-get nil "STREAM" t))
                  (trimmed (string-trim prop)))
        (unless (string-empty-p trimmed)
          trimmed))
      (when-let* ((tag (seq-find (lambda (tg) (string-prefix-p "stream_" tg))
                                 (org-get-tags))))
        (substring tag (length "stream_")))))

(defun orgx-plan-dispatch--in-org-file (file fn &optional max-bytes)
  "Call FN in an `org-mode' buffer visiting FILE, reading up to MAX-BYTES."
  (when (and (stringp file) (file-readable-p file))
    (if-let* ((buf (get-file-buffer file))
              ((with-current-buffer buf (derived-mode-p 'org-mode))))
        (with-current-buffer buf
          (org-with-wide-buffer
           (funcall fn)))
      (with-temp-buffer
        (insert-file-contents file nil 0 max-bytes)
        (delay-mode-hooks (org-mode))
        (funcall fn)))))

(defun orgx-plan-dispatch--insert-agenda-item (file pos label help)
  "Insert agenda line LABEL for FILE at POS with HELP echo."
  (when-let* ((buf (org-get-agenda-file-buffer file))
              (marker (with-current-buffer buf
                        (save-excursion
                          (goto-char (or pos (point-min)))
                          (point-marker)))))
    (add-text-properties
     0 (length label)
     (list 'org-marker marker
           'org-hd-marker marker
           'org-category file
           'type "tags"
           'mouse-face 'highlight
           'help-echo help)
     label))
  (insert label))

(defun orgx-plan-dispatch--build-prompt (title body &optional heading-id file stream)
  "Return a planning prompt for TITLE and BODY.
Optional HEADING-ID identifies the source heading for `:PLAN:' link
back-write.  Optional FILE gives the source file path, and STREAM gives
the `stax' routing stream."
  (let* ((clean-title (string-trim (or title "")))
         (clean-body (string-trim (or body "")))
         (meta (delq nil
                     (list
                      (format "Title: %s" clean-title)
                      (when (and (stringp heading-id)
                                 (not (string-empty-p heading-id)))
                        (format "Source heading ID: %s" heading-id))
                      (when (and (stringp file) (not (string-empty-p file)))
                        (format "Source file: %s" file))
                      (when (and (stringp stream) (not (string-empty-p stream)))
                        (format "Stream (stax): %s" stream)))))
         (instructions
          (delq nil
                (list
                 "Instructions:"
                 "- Use the `planning` skill to author a Denote implementation plan."
                 (if (and (stringp heading-id) (not (string-empty-p heading-id)))
                     (format "- Write the created `:PLAN:` link back to source heading `%s`."
                             heading-id)
                   "- Write the created `:PLAN:` link back to the source Org heading.")
                 (when (and (stringp stream) (not (string-empty-p stream)))
                   (format "- Route execution through stax stream `%s`." stream))))))
    (string-join
     (delq nil
           (list
            "Author an implementation plan using the `planning` skill."
            (string-join meta "\n")
            (unless (string-empty-p clean-body)
              (concat "Details:\n" clean-body))
            (string-join instructions "\n")))
     "\n\n")))

;;;###autoload
(defun orgx-plan-dispatch-heading (&optional buf)
  "Dispatch the Org heading at point to `agent-shell-queue' for planning.
Optional BUF overrides `orgx-plan-dispatch-default-buffer' as the
target `agent-shell' buffer or buffer name.  Refuses duplicate dispatch
when `:PLAN:' is already set, ensures `:ID:' is created, enqueues a
planning prompt, and records `:DISPATCHED:' and `:ASQ_ID:' on the
heading.  Returns the queued item."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Must be in an `org-mode' buffer to dispatch a heading"))
  (save-excursion
    (condition-case nil
        (org-back-to-heading t)
      (error
       (user-error "Point is not within an Org heading")))
    (when-let* ((existing (orgx-plan-dispatch--plan-link)))
      (user-error "Heading already has :PLAN: %s" existing))
    (let* ((file (buffer-file-name (buffer-base-buffer)))
           (dir (or (when file (file-name-directory file))
                    default-directory))
           (candidate (or buf orgx-plan-dispatch-default-buffer))
           (target-buf (when candidate
                         (let ((resolved (if (bufferp candidate)
                                             candidate
                                           (get-buffer candidate))))
                           (and (buffer-live-p resolved) resolved))))
           (dispatch-fn
            (cond
             (target-buf
              (unless (fboundp 'agent-shell-queue-add)
                (user-error "Agent-shell-queue is not available"))
              (lambda (prompt)
                (agent-shell-queue-add prompt target-buf)))
             ((and dir (fboundp 'agent-shell-queue-add-directory))
              (lambda (prompt)
                (agent-shell-queue-add-directory prompt dir)))
             ((fboundp 'agent-shell-queue-add-unassigned)
              #'agent-shell-queue-add-unassigned)
             (t
              (user-error "Agent-shell-queue is not available"))))
           (title (substring-no-properties (org-get-heading t t t t)))
           (stream (orgx-plan-dispatch--heading-stream))
           (body (let ((end (save-excursion (org-end-of-subtree t t)))
                       (beg (save-excursion (org-end-of-meta-data t) (point))))
                   (string-trim
                    (buffer-substring-no-properties (min beg end) end))))
           (heading-id (if file
                           (org-id-get-create)
                         (or (org-entry-get nil "ID")
                             (let ((new-id (org-id-new)))
                               (org-entry-put nil "ID" new-id)
                               new-id))))
           (prompt (orgx-plan-dispatch--build-prompt
                    title body heading-id file stream))
           (item (funcall dispatch-fn prompt))
           (item-id (cond
                     ((stringp item) item)
                     ((and (fboundp 'agent-shell-queue-item-p)
                           (agent-shell-queue-item-p item)
                           (fboundp 'agent-shell-queue-item-id))
                      (agent-shell-queue-item-id item))
                     ((and (listp item) (plist-get item :id)))
                     (t nil))))
      (org-entry-put nil "DISPATCHED"
                     (format-time-string "[%Y-%m-%d %a %H:%M]"))
      (when (and (stringp item-id) (not (string-empty-p item-id)))
        (org-entry-put nil "ASQ_ID" item-id))
      item)))

;;;###autoload
(defun orgx-plan-dispatch-collect ()
  "Collect dispatchable Org headings and Denote plans.
Scans `orgx-plan-dispatch-files' (falling back to
`orgx-capture-default-agent-file' and `org-agenda-files') for headings
with `orgx-plan-dispatch-tag' that lack `:PLAN:' and are not DONE or
CANCELED.  Also scans `orgx-denote-files' for Denote plan files whose
`#+execution_status:' is in `orgx-plan-dispatch-statuses'."
  (let* ((dir (and (boundp 'org-directory) (stringp org-directory) org-directory))
         (raw-files (or orgx-plan-dispatch-files
                        (append
                         (when (and (boundp 'orgx-capture-default-agent-file)
                                    (stringp orgx-capture-default-agent-file)
                                    (not (string-empty-p orgx-capture-default-agent-file)))
                           (list orgx-capture-default-agent-file))
                         (org-agenda-files))))
         (org-files (thread-last
                      raw-files
                      (seq-filter #'stringp)
                      (seq-map (lambda (f) (expand-file-name f dir)))
                      (seq-filter #'file-exists-p)
                      seq-uniq))
         (tag (and (stringp orgx-plan-dispatch-tag)
                   (not (string-empty-p orgx-plan-dispatch-tag))
                   orgx-plan-dispatch-tag))
         (statuses (seq-map (lambda (s) (downcase (string-trim s)))
                            orgx-plan-dispatch-statuses))
         (heading-items
          (when tag
            (seq-mapcat
             (lambda (file)
               (orgx-plan-dispatch--in-org-file
                file
                (lambda ()
                  (let (items)
                    (goto-char (point-min))
                    (let ((continue (or (org-at-heading-p)
                                        (outline-next-heading))))
                      (while continue
                        (let ((state (org-get-todo-state)))
                          (when (and (member tag (org-get-tags nil t))
                                     (not (orgx-plan-dispatch--plan-link))
                                     (not (org-entry-is-done-p))
                                     (not (member state '("DONE" "CANCELED" "CANCELLED"))))
                            (push (list :type 'heading
                                        :file file
                                        :pos (point)
                                        :title (substring-no-properties
                                                (org-get-heading t t t t))
                                        :id (org-entry-get nil "ID")
                                        :todo state
                                        :stream (orgx-plan-dispatch--heading-stream))
                                  items)))
                        (setq continue (outline-next-heading))))
                    (nreverse items)))))
             org-files)))
         (denote-files (condition-case nil
                           (orgx-denote-files)
                         (file-missing nil)))
         (denote-items
          (when statuses
            (thread-last
              (or denote-files nil)
              (seq-filter #'orgx-denote-plan-file-p)
              (seq-keep
               (lambda (file)
                 (orgx-plan-dispatch--in-org-file
                  file
                  (lambda ()
                    (let* ((kws (org-collect-keywords '("EXECUTION_STATUS" "TITLE")))
                           (raw-status (car (alist-get "EXECUTION_STATUS" kws
                                                       nil nil #'string-equal)))
                           (status (and raw-status (downcase (string-trim raw-status))))
                           (title (or (car (alist-get "TITLE" kws nil nil #'string-equal))
                                      (file-name-base file))))
                      (when (and status (member status statuses))
                        (list :type 'denote-plan
                              :file file
                              :title title
                              :id (orgx-denote--file-id file)
                              :status status))))
                  2048)))))))
    (append heading-items denote-items)))

;;;###autoload
(defun orgx-plan-dispatch-agenda ()
  "Open an `org-agenda' view of dispatchable headings and Denote plans."
  (interactive)
  (let* ((items (orgx-plan-dispatch-collect))
         (headings (seq-filter (lambda (it) (eq (plist-get it :type) 'heading))
                               items))
         (plans (seq-filter (lambda (it) (eq (plist-get it :type) 'denote-plan))
                            items)))
    (org-agenda-prepare "Dispatchable Plans")
    (let ((inhibit-read-only t))
      (org-agenda--insert-overriding-header "Dispatchable Plans\n")
      (insert (propertize "\nOrg Headings\n" 'face 'org-agenda-structure))
      (if (null headings)
          (insert "  (none)\n")
        (seq-do
         (lambda (item)
           (let ((file (plist-get item :file))
                 (title (plist-get item :title))
                 (todo (plist-get item :todo))
                 (stream (plist-get item :stream)))
             (orgx-plan-dispatch--insert-agenda-item
              file
              (plist-get item :pos)
              (concat "  "
                      (file-name-nondirectory file)
                      ": "
                      (when todo (concat todo " "))
                      title
                      (when stream (format " [%s]" stream))
                      "\n")
              (format "%s — %s" file title))))
         headings))
      (insert (propertize "\nDenote Plans\n" 'face 'org-agenda-structure))
      (if (null plans)
          (insert "  (none)\n")
        (seq-do
         (lambda (item)
           (let ((file (plist-get item :file))
                 (title (plist-get item :title))
                 (status (plist-get item :status)))
             (orgx-plan-dispatch--insert-agenda-item
              file
              nil
              (concat "  "
                      (if status
                          (format "[%s] " status)
                        "")
                      title
                      "  (" (file-name-nondirectory file) ")\n")
              (format "%s — %s (%s)" file title status))))
         plans))
      (setq org-agenda-redo-command '(orgx-plan-dispatch-agenda))
      (add-text-properties (point-min) (point-max)
                           `(org-redo-cmd ,org-agenda-redo-command)))
    (unless org-agenda-multi
      (goto-char (point-min))
      (org-agenda-fit-window-to-buffer)
      (org-agenda-finalize))))

;;;###autoload
(defun orgx-plan-dispatch-sweep (&optional buf)
  "Dispatch all collected unlinked Org headings to `agent-shell-queue'.
Optional BUF overrides `orgx-plan-dispatch-default-buffer' as the
target `agent-shell' buffer or buffer name.  Skips headings that already
have a `:PLAN:' link, ensures `:ID:' via `orgx-plan-dispatch-heading',
and returns the list of dispatched heading IDs."
  (interactive)
  (let* ((items (seq-filter (lambda (it) (eq (plist-get it :type) 'heading))
                            (orgx-plan-dispatch-collect)))
         (by-file (seq-group-by (lambda (it) (plist-get it :file)) items))
         (dispatched-ids nil))
    (seq-do
     (lambda (group)
       (let* ((file (car group))
              (entries (cdr group))
              (already-open (get-file-buffer file))
              (buf-target (find-file-noselect file))
              (markers nil))
         (with-current-buffer buf-target
           (unless (derived-mode-p 'org-mode)
             (org-mode))
           (unwind-protect
               (org-with-wide-buffer
                (setq markers
                      (seq-map (lambda (entry)
                                 (goto-char (plist-get entry :pos))
                                 (point-marker))
                               entries))
                (seq-do
                 (lambda (m)
                   (goto-char m)
                   (when (and (org-at-heading-p)
                              (not (orgx-plan-dispatch--plan-link)))
                     (orgx-plan-dispatch-heading buf)
                     (when-let* ((id (org-entry-get nil "ID")))
                       (push id dispatched-ids))))
                 markers)
                (when (and (not already-open) (buffer-modified-p))
                  (save-buffer)))
             (seq-do (lambda (m) (set-marker m nil)) markers)))))
     by-file)
    (let ((result (nreverse dispatched-ids)))
      (when (called-interactively-p 'any)
        (message "Dispatched %d heading(s) for planning" (length result)))
      result)))

(provide 'orgx-plan-dispatch)
;;; orgx-plan-dispatch.el ends here
