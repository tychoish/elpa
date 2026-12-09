;;; stax-store.el --- Target restoration and atomic persistence for stax -*- lexical-binding: t; -*-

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

;; Target capture, lazy restoration, and versioned data-only persistence
;; for stax.  Persists pure s-expressions via atomic temp-file
;; replacement, validates schemas on read, and preserves unrecoverable
;; entries with clear diagnostic reasons instead of discarding them.

;;; Code:

(require 'bookmark)
(require 'map)
(require 'seq)
(require 'stax-model)
(require 'subr-x)

(declare-function sprite-state-path "sprite" (subpath))
(declare-function org-id-get "org-id" (&optional pom create prefix))
(declare-function org-id-find "org-id" (id &optional markerp))
(declare-function org-get-heading "org" (&optional no-tags no-todo no-priority no-comment))
(declare-function mu4e-message-at-point "mu4e-message" (&optional noerror))
(declare-function mu4e-context-current "mu4e-context" (&optional frame))
(declare-function mu4e-context-name "mu4e-context" (context))
(declare-function mailx-ensure-context "mailx-org" (name))
(declare-function mu4e-view-message-with-message-id "mu4e-view" (msgid))
(declare-function stax-dashboard-refresh-if-visible "stax-ui" ())

(defconst stax-store-version 1
  "Current on-disk persistence format version.")

(defcustom stax-state-file nil
  "Explicit path for the stax state file.
When nil, `stax-default-state-file' selects an instance-local path."
  :type '(choice (const :tag "Automatic" nil) file)
  :group 'stax)

(defcustom stax-auto-persist t
  "When non-nil, stax loads saved state on startup and saves changes."
  :type 'boolean
  :group 'stax)

(defcustom stax-save-idle-delay 1.5
  "Idle seconds to debounce persistence writes."
  :type 'number
  :group 'stax)

(defcustom stax-display-buffer-action nil
  "Optional `display-buffer' action used when visiting an entry.
When nil, standard `pop-to-buffer' rules apply."
  :type '(choice (const :tag "Default display-buffer rules" nil) sexp)
  :group 'stax)

(defvar stax--tree nil
  "Active in-memory `stax-tree' instance.")

(defvar stax--loaded nil
  "Non-nil once initial state loading has been attempted.")

(defvar stax--dirty nil
  "Non-nil when `stax--tree' has unsaved modifications.")

(defvar stax--last-write-error nil
  "Error message from the most recent failed persistence write, or nil.")

(defvar stax--save-timer nil
  "Idle timer for debounced state writes.")

(defun stax-default-state-file ()
  "Return the default state file path for this Emacs instance."
  (cond
   ((and stax-state-file (stringp stax-state-file))
    (expand-file-name stax-state-file))
   ((fboundp 'sprite-state-path)
    (sprite-state-path "stax/state.eld"))
   (t
    (locate-user-emacs-file "stax-state.eld"))))

(defun stax--data-only-p (value)
  "Return non-nil when VALUE contains only serializable data atoms."
  (cond
   ((or (null value)
        (eq value t)
        (symbolp value)
        (numberp value)
        (stringp value))
    t)
   ((consp value)
    (and (stax--data-only-p (car value))
         (stax--data-only-p (cdr value))))
   (t nil)))

(defun stax--sanitize-bookmark-record (record)
  "Sanitize bookmark RECORD alist so it contains only readable data."
  (when (and (consp record) (stringp (car record)))
    (let ((attrs (thread-last (cdr record)
                              (seq-filter #'consp)
                              (seq-filter (lambda (pair)
                                            (and (symbolp (car pair))
                                                 (stax--data-only-p (cdr pair))))))))
      (cons (car record) attrs))))

(defun stax--ephemeral-buffer-p (buffer)
  "Return non-nil when BUFFER is session-local and non-reconstructible."
  (with-current-buffer buffer
    (and (null (buffer-file-name buffer))
         (or (get-buffer-process buffer)
             (derived-mode-p 'compilation-mode
                             'comint-mode
                             'eshell-mode
                             'term-mode
                             'vterm-mode
                             'special-mode)
             (string-prefix-p "*" (buffer-name buffer))))))

(defun stax--capture-mailx-fields ()
  "Capture mailx context and message ID when in a mu4e buffer."
  (when (and (derived-mode-p 'mu4e-view-mode 'mu4e-headers-mode)
             (fboundp 'mu4e-message-at-point)
             (fboundp 'mu4e-context-current))
    (when-let* ((msg (ignore-errors (mu4e-message-at-point t)))
                (ctx (ignore-errors (mu4e-context-current)))
                (ctx-name (and (fboundp 'mu4e-context-name)
                               (mu4e-context-name ctx)))
                (msgid (plist-get msg :message-id)))
      (list :mailx-context ctx-name
            :mailx-msgid msgid
            :mailx-subject (plist-get msg :subject)))))

(defun stax-capture-target (&optional buffer)
  "Capture a target descriptor plist from BUFFER (defaults to current)."
  (let ((buf (or buffer (current-buffer))))
    (unless (buffer-live-p buf)
      (user-error "Target buffer is not live"))
    (with-current-buffer buf
      (let* ((file (buffer-file-name buf))
             (mailx (stax--capture-mailx-fields))
             (org-id (when (and (derived-mode-p 'org-mode)
                                (fboundp 'org-id-get))
                       (ignore-errors (org-id-get))))
             (org-heading (when (and (derived-mode-p 'org-mode)
                                     (fboundp 'org-get-heading))
                            (ignore-errors (org-get-heading t t t t))))
             (raw-bookmark (unless (or mailx (get-buffer-process buf))
                             (ignore-errors (bookmark-make-record))))
             (bookmark (stax--sanitize-bookmark-record raw-bookmark))
             (agent-dir (when (and (derived-mode-p 'agent-shell-mode)
                                   default-directory)
                          (expand-file-name default-directory)))
             (ephemeral (and (null file)
                             (null mailx)
                             (or (stax--ephemeral-buffer-p buf)
                                 (null bookmark)))))
        (append
         (list :buffer-name (buffer-name buf)
               :file (when file (expand-file-name file))
               :directory (when default-directory
                            (expand-file-name default-directory))
               :point (point)
               :line (line-number-at-pos)
               :major-mode major-mode
               :bookmark bookmark
               :ephemeral ephemeral)
         (when org-id (list :org-id org-id))
         (when org-heading (list :org-heading org-heading))
         (when agent-dir (list :agent-shell-dir agent-dir))
         mailx)))))

(defun stax-update-target-from-buffer (entry &optional buffer)
  "Refresh ENTRY target location from live BUFFER.
Updates point, buffer name, file, and bookmark when available."
  (let* ((buf (or buffer (current-buffer)))
         (old-target (stax-entry-target entry)))
    (when (and (buffer-live-p buf)
               (stax-entry-matches-buffer-p entry buf))
      (let ((new-target (stax-capture-target buf)))
        (unless (plist-get new-target :bookmark)
          (setq new-target
                (plist-put new-target :bookmark
                           (plist-get old-target :bookmark))))
        (setf (stax-entry-target entry) new-target)
        (when (eq (stax-entry-status entry) 'unavailable)
          (setf (stax-entry-status entry) 'active)
          (setf (stax-entry-status-context entry) nil))
        new-target))))

(defun stax-live-buffer-for-target (target)
  "Find an already-live buffer matching TARGET, or nil."
  (let ((buf-name (plist-get target :buffer-name))
        (file (plist-get target :file)))
    (cond
     ((and file (find-buffer-visiting file)))
     ((and buf-name (get-buffer buf-name))
      (let ((buf (get-buffer buf-name)))
        (if file
            (when (equal (expand-file-name file)
                         (when-let* ((bf (buffer-file-name buf)))
                           (expand-file-name bf)))
              buf)
          buf)))
     (t nil))))

(defun stax--restore-via-mailx (target)
  "Restore a mailx/mu4e buffer from TARGET, returning buffer or nil."
  (when-let* ((ctx (and (fboundp 'mailx-ensure-context)
                        (fboundp 'mu4e-view-message-with-message-id)
                        (plist-get target :mailx-context)))
              (msgid (plist-get target :mailx-msgid)))
    (condition-case err
        (save-window-excursion
          (mailx-ensure-context ctx)
          (mu4e-view-message-with-message-id msgid)
          (list :buffer (current-buffer)))
      (error
       (list :reason (format "Mailx restore failed: %s"
                             (error-message-string err)))))))

(defun stax--restore-via-org-id (target)
  "Restore an Org buffer and point via `:org-id' in TARGET, or nil."
  (when-let* ((id (and (fboundp 'org-id-find)
                       (plist-get target :org-id)))
              (marker (ignore-errors (org-id-find id 'marker))))
    (when (marker-buffer marker)
      (list :buffer (marker-buffer marker)
            :point (marker-position marker)))))

(defun stax--restore-via-bookmark (record)
  "Restore buffer from sanitized bookmark RECORD without prompting.
Returns a plist `(:buffer BUF)' or `(:reason STRING)'."
  (let ((filename (bookmark-get-filename record))
        (handler (bookmark-get-handler record)))
    (cond
     ((and filename (not (file-exists-p filename)))
      (list :reason (format "Missing file: %s" filename)))
     ((and handler (not (eq handler #'bookmark-default-handler)))
      (condition-case err
          (let ((buf (save-window-excursion
                       (bookmark-handle-bookmark record)
                       (current-buffer))))
            (if (buffer-live-p buf)
                (list :buffer buf)
              (list :reason "Bookmark handler returned no live buffer")))
        (error
         (list :reason (format "Bookmark restore failed: %s"
                               (error-message-string err))))))
     (filename
      (list :buffer (find-file-noselect filename)))
     (t
      (list :reason "Bookmark record lacks file or handler")))))

(defun stax-resolve-target (target)
  "Lazily resolve TARGET plist to a live buffer without displaying it.
Returns `(:ok t :buffer BUF :restored-p BOOL)' or
`(:ok nil :reason STRING)'."
  (if-let* ((live (stax-live-buffer-for-target target)))
      (list :ok t :buffer live :restored-p nil)
    (let ((file (plist-get target :file))
          (bookmark (plist-get target :bookmark))
          (buf-name (plist-get target :buffer-name)))
      (cond
       ((when-let* ((org-res (stax--restore-via-org-id target)))
          (append (list :ok t :restored-p t) org-res)))
       ((when-let* ((mail-res (stax--restore-via-mailx target)))
          (if-let* ((mbuf (plist-get mail-res :buffer)))
              (list :ok t :buffer mbuf :restored-p t)
            (list :ok nil :reason (or (plist-get mail-res :reason)
                                      "Mail message unavailable")))))
       (file
        (if (file-exists-p file)
            (list :ok t :buffer (find-file-noselect file) :restored-p t)
          (list :ok nil :reason (format "Missing file: %s" file))))
       (bookmark
        (let ((res (stax--restore-via-bookmark bookmark)))
          (if-let* ((buf (plist-get res :buffer)))
              (list :ok t :buffer buf :restored-p t)
            (list :ok nil :reason (or (plist-get res :reason)
                                      "Bookmark unavailable")))))
       (t
        (list :ok nil
              :reason (format "Buffer %s is not live and cannot be recreated"
                              (or buf-name "<unnamed>"))))))))

(defun stax-rebind-entry (tree entry-id &optional buffer)
  "Rebind ENTRY-ID in TREE to BUFFER (defaults to current) and mark active."
  (let* ((entry (stax-require-entry tree entry-id))
         (buf (or buffer (current-buffer)))
         (target (stax-capture-target buf)))
    (setf (stax-entry-target entry) target)
    (setf (stax-entry-label entry) (buffer-name buf))
    (setf (stax-entry-status entry) 'active)
    (setf (stax-entry-status-context entry) nil)
    (stax-record-attention tree buf)
    entry))

(defun stax-restore-entry (tree entry-id &optional display-fn)
  "Restore and visit ENTRY-ID in TREE.
Marks the entry `unavailable' with diagnostic context if restoration
fails.  DISPLAY-FN defaults to `pop-to-buffer' honoring
`stax-display-buffer-action'.  Returns the target buffer or nil."
  (let* ((entry (stax-require-entry tree entry-id))
         (target (stax-entry-target entry))
         (res (stax-resolve-target target)))
    (if (not (plist-get res :ok))
        (let ((reason (plist-get res :reason)))
          (setf (stax-entry-status entry) 'unavailable)
          (setf (stax-entry-status-context entry) reason)
          (stax-request-save)
          (message "stax: cannot restore %s (%s)"
                   (stax-entry-label entry) reason)
          nil)
      (let ((buf (plist-get res :buffer))
            (pt (or (plist-get res :point) (plist-get target :point))))
        (when (eq (stax-entry-status entry) 'unavailable)
          (setf (stax-entry-status entry) 'active)
          (setf (stax-entry-status-context entry) nil))
        (with-current-buffer buf
          (when (integerp pt)
            (goto-char (min (max (point-min) pt) (point-max)))))
        (stax-record-attention tree buf)
        (if display-fn
            (funcall display-fn buf)
          (pop-to-buffer buf stax-display-buffer-action))
        (when (integerp pt)
          (when-let* ((win (get-buffer-window buf t)))
            (set-window-point win (min (max (with-current-buffer buf (point-min)) pt)
                                       (with-current-buffer buf (point-max))))))
        (stax-request-save)
        buf))))

(defun stax--serialize-stack (stack)
  "Convert STACK struct into a data-only plist."
  (list :id (stax-stack-id stack)
        :title (stax-stack-title stack)
        :parent-id (stax-stack-parent-id stack)
        :entry-ids (copy-sequence (stax-stack-entry-ids stack))
        :child-ids (copy-sequence (stax-stack-child-ids stack))
        :created-at (stax-stack-created-at stack)
        :collapsed (and (stax-stack-collapsed stack) t)))

(defun stax--serialize-entry (entry)
  "Convert ENTRY struct into a data-only plist."
  (let ((target (stax-entry-target entry))
        (reminder (stax-entry-reminder entry))
        (actions (stax-entry-actions entry)))
    (unless (and (stax--data-only-p target)
                 (stax--data-only-p reminder)
                 (stax--data-only-p actions))
      (error "Refusing to serialize non-data values in entry %s"
             (stax-entry-id entry)))
    (list :id (stax-entry-id entry)
          :stack-id (stax-entry-stack-id entry)
          :label (stax-entry-label entry)
          :annotation (or (stax-entry-annotation entry) "")
          :target (copy-tree target)
          :created-at (stax-entry-created-at entry)
          :last-attended (stax-entry-last-attended entry)
          :status (stax-entry-status entry)
          :status-context (stax-entry-status-context entry)
          :completed-at (stax-entry-completed-at entry)
          :completion-source (stax-entry-completion-source entry)
          :completion-run-id (stax-entry-completion-run-id entry)
          :reminder (copy-tree reminder)
          :actions (copy-tree actions))))

(defun stax-serialize-tree (tree &optional now)
  "Serialize validated TREE into a versioned data-only plist.
Optional NOW overrides the saved-at timestamp."
  (stax-validate-tree tree)
  (let* ((stacks (seq-map #'stax--serialize-stack (stax-tree-all-stacks tree)))
         (entries (seq-map #'stax--serialize-entry (stax-tree-all-entries tree)))
         (payload (list :stax-store-version stax-store-version
                        :model-version (stax-tree-version tree)
                        :saved-at (or now (stax-now))
                        :tree (list :root-id (stax-tree-root-id tree)
                                    :next-seq (stax-tree-next-seq tree)
                                    :stacks stacks
                                    :entries entries))))
    (unless (stax--data-only-p payload)
      (error "Refusing to serialize non-data values in stax tree"))
    payload))

(defun stax--deserialize-stack (plist)
  "Reconstruct a `stax-stack' struct from PLIST."
  (unless (and (listp plist) (plist-get plist :id))
    (error "Malformed stack record: %S" plist))
  (stax-stack--create
   :id (plist-get plist :id)
   :title (plist-get plist :title)
   :parent-id (plist-get plist :parent-id)
   :entry-ids (copy-sequence (plist-get plist :entry-ids))
   :child-ids (copy-sequence (plist-get plist :child-ids))
   :created-at (plist-get plist :created-at)
   :collapsed (plist-get plist :collapsed)))

(defun stax--deserialize-entry (plist)
  "Reconstruct a `stax-entry' struct from PLIST."
  (unless (and (listp plist) (plist-get plist :id))
    (error "Malformed entry record: %S" plist))
  (stax-entry--create
   :id (plist-get plist :id)
   :stack-id (plist-get plist :stack-id)
   :label (plist-get plist :label)
   :annotation (or (plist-get plist :annotation) "")
   :target (plist-get plist :target)
   :created-at (plist-get plist :created-at)
   :last-attended (plist-get plist :last-attended)
   :status (or (plist-get plist :status) 'active)
   :status-context (plist-get plist :status-context)
   :completed-at (plist-get plist :completed-at)
   :completion-source (plist-get plist :completion-source)
   :completion-run-id (plist-get plist :completion-run-id)
   :reminder (plist-get plist :reminder)
   :actions (plist-get plist :actions)))

(defun stax-deserialize-tree (payload)
  "Deserialize PAYLOAD plist into a validated `stax-tree'.
Rejects malformed payloads or unsupported store/model versions."
  (unless (and (listp payload)
               (integerp (plist-get payload :stax-store-version)))
    (error "Malformed stax store payload"))
  (let ((store-ver (plist-get payload :stax-store-version))
        (model-ver (plist-get payload :model-version))
        (raw-tree (plist-get payload :tree)))
    (when (> store-ver stax-store-version)
      (error "Unsupported stax store version %d (max supported: %d)"
             store-ver stax-store-version))
    (when (< store-ver 1)
      (error "Invalid stax store version %d" store-ver))
    (when (and model-ver (> model-ver stax-model-version))
      (error "Unsupported stax model version %d (max supported: %d)"
             model-ver stax-model-version))
    (unless (listp raw-tree)
      (error "Missing :tree payload in stax store"))
    (let* ((stacks-ht (make-hash-table :test #'equal))
           (entries-ht (make-hash-table :test #'equal))
           (stacks-list (plist-get raw-tree :stacks))
           (entries-list (plist-get raw-tree :entries)))
      (seq-do (lambda (s-plist)
                (let ((stack (stax--deserialize-stack s-plist)))
                  (when (map-elt stacks-ht (stax-stack-id stack))
                    (error "Duplicate stack ID in store: %s" (stax-stack-id stack)))
                  (setf (map-elt stacks-ht (stax-stack-id stack)) stack)))
              stacks-list)
      (seq-do (lambda (e-plist)
                (let ((entry (stax--deserialize-entry e-plist)))
                  (when (map-elt entries-ht (stax-entry-id entry))
                    (error "Duplicate entry ID in store: %s" (stax-entry-id entry)))
                  (setf (map-elt entries-ht (stax-entry-id entry)) entry)))
              entries-list)
      (let ((tree (stax-tree--create
                   :version (or model-ver stax-model-version)
                   :root-id (or (plist-get raw-tree :root-id) "root")
                   :stacks stacks-ht
                   :entries entries-ht
                   :next-seq (or (plist-get raw-tree :next-seq) 1))))
        (stax-validate-tree tree)))))

(defun stax-save-tree (tree &optional file)
  "Atomically write TREE as data-only s-expressions to FILE.
Retains any existing FILE untouched when serialization or writing fails."
  (let* ((target (expand-file-name (or file (stax-default-state-file))))
         (dir (file-name-directory target))
         (payload (stax-serialize-tree tree))
         (tmp nil))
    (make-directory dir t)
    (unwind-protect
        (progn
          (setq tmp (make-temp-file (expand-file-name ".stax-state-" dir)))
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file tmp
              (insert ";; -*- mode: lisp-data; coding: utf-8 -*-\n")
              (let ((print-length nil)
                    (print-level nil))
                (prin1 payload (current-buffer)))
              (insert "\n")))
          (rename-file tmp target t)
          (setq tmp nil)
          target)
      (when (and tmp (file-exists-p tmp))
        (ignore-errors (delete-file tmp))))))

(defun stax-load-tree (&optional file)
  "Load and validate a `stax-tree' from FILE without evaluating forms.
Signals an error on malformed files or unsupported store versions."
  (let ((target (expand-file-name (or file (stax-default-state-file)))))
    (unless (file-exists-p target)
      (user-error "Stax state file does not exist: %s" target))
    (let ((payload
           (with-temp-buffer
             (insert-file-contents target)
             (goto-char (point-min))
             (read (current-buffer)))))
      (stax-deserialize-tree payload))))

(defun stax-ensure-loaded (&optional file)
  "Return the active `stax-tree', loading from FILE on first access.
If no state file exists yet, creates a fresh tree in memory.
If the existing state file is corrupt or unsupported, signals an error
without overwriting it."
  (or stax--tree
      (let ((target (expand-file-name (or file (stax-default-state-file)))))
        (setq stax--loaded t)
        (if (and stax-auto-persist (file-exists-p target))
            (setq stax--tree (stax-load-tree target))
          (setq stax--tree (stax-create-tree))))))

(defun stax-flush-save (&optional file)
  "Persist `stax--tree' to FILE when dirty.
On failure, retains dirty state and records `stax--last-write-error'."
  (when stax--save-timer
    (cancel-timer stax--save-timer)
    (setq stax--save-timer nil))
  (when (and stax--tree stax--dirty)
    (condition-case err
        (progn
          (stax-save-tree stax--tree file)
          (setq stax--dirty nil)
          (setq stax--last-write-error nil)
          t)
      (error
       (let ((msg (error-message-string err)))
         (setq stax--last-write-error msg)
         (message "stax: failed to persist state: %s" msg)
         nil)))))

(defun stax-request-save ()
  "Mark the active stax tree dirty and schedule an idle save."
  (setq stax--dirty t)
  (when stax-auto-persist
    (when stax--save-timer
      (cancel-timer stax--save-timer))
    (setq stax--save-timer
          (run-with-idle-timer stax-save-idle-delay nil #'stax-flush-save))))

(defun stax-cancel-save-timer ()
  "Cancel any pending idle persistence write timer."
  (when stax--save-timer
    (cancel-timer stax--save-timer)
    (setq stax--save-timer nil)))

(defun stax-reset-state (&optional tree)
  "Reset in-memory stax state to TREE (or nil) without disk writes."
  (stax-cancel-save-timer)
  (setq stax--tree tree)
  (setq stax--loaded (not (null tree)))
  (setq stax--dirty nil)
  (setq stax--last-write-error nil)
  tree)

(defun stax-commit-change ()
  "Schedule persistence and refresh the dashboard if currently open."
  (stax-request-save)
  (when (fboundp 'stax-dashboard-refresh-if-visible)
    (stax-dashboard-refresh-if-visible)))

(defmacro with-stax-mutation (tree-var &rest body)
  "Bind TREE-VAR to the active tree, run BODY, then persist and refresh."
  (declare (indent 1) (debug (symbolp body)))
  `(let ((,tree-var (stax-ensure-loaded)))
     (prog1 (progn ,@body)
       (stax-commit-change))))

(provide 'stax-store)
;;; stax-store.el ends here
