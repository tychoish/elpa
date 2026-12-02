;;; orgx-custom-id.el --- Assign slugged CUSTOM_ID properties to Org headings -*- lexical-binding: t; -*-

;; Author: tychoish <tychoish@tychoish.com>
;; URL: https://github.com/tychoish/orgx
;; Keywords: org, convenience

;;; Commentary:
;; Assigns deterministic, collision-free CUSTOM_ID properties to Org headings
;; that lack one, derived by slugging heading titles.  Existing CUSTOM_ID
;; values and links are never modified.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'org)
(require 'orgx)
(require 'subr-x)

(defcustom orgx-custom-id-prefix nil
  "Optional prefix prepended to generated CUSTOM_ID slugs.
When nil, generated IDs have no prefix; plans may bind this to \"task-\"."
  :type '(choice (const :tag "None" nil)
                 string)
  :group 'orgx)

(defconst orgx-custom-id--slug-max-length 48
  "Maximum length in characters of the base slug from a heading title.")

(defun orgx-custom-id--slug (title &optional prefix)
  "Build a base CUSTOM_ID string from heading TITLE and optional PREFIX.
Lowercases TITLE, collapses runs of non-alphanumeric characters to single
hyphens, trims leading/trailing hyphens, and truncates to 48 characters."
  (let* ((raw (downcase (or title "")))
         (collapsed (replace-regexp-in-string "[^a-z0-9]+" "-" raw))
         (trimmed (replace-regexp-in-string "\\`-+\\|-+\\'" "" collapsed))
         (truncated (if (> (length trimmed) orgx-custom-id--slug-max-length)
                        (replace-regexp-in-string
                         "-+\\'" ""
                         (substring trimmed 0 orgx-custom-id--slug-max-length))
                      trimmed))
         (base (if (string-empty-p truncated) "heading" truncated)))
    (if (and (stringp prefix) (not (string-empty-p prefix)))
        (concat prefix base)
      base)))

(defun orgx-custom-id--collect-existing ()
  "Return a hash table of all existing CUSTOM_ID and ID values in the buffer."
  (let ((seen (make-hash-table :test #'equal)))
    (org-with-wide-buffer
     (org-map-entries
      (lambda ()
        (dolist (prop '("CUSTOM_ID" "ID"))
          (when-let* ((val (org-string-nw-p (org-entry-get (point) prop))))
            (setf (map-elt seen val) t))))))
    seen))

(defun orgx-custom-id--unique-id (base seen)
  "Return a unique ID derived from BASE not present in SEEN, and record it."
  (let ((candidate base)
        (n 2))
    (while (map-elt seen candidate)
      (setq candidate (format "%s-%d" base n)
            n (1+ n)))
    (setf (map-elt seen candidate) t)
    candidate))

(defun orgx-custom-id--scope-bounds (scope)
  "Return (BEG . END) buffer bounds for SCOPE (`file', `region', or `subtree')."
  (let ((sym (cond ((null scope) 'file)
                   ((symbolp scope) scope)
                   ((stringp scope) (intern (downcase scope)))
                   (t (user-error "Invalid scope: %S" scope)))))
    (pcase sym
      ('file (cons (point-min) (point-max)))
      ('region
       (unless (use-region-p)
         (user-error "No active region for CUSTOM_ID fill"))
       (cons (region-beginning) (region-end)))
      ('subtree
       (save-excursion
         (org-back-to-heading t)
         (cons (point) (save-excursion (org-end-of-subtree t t)))))
      (_ (user-error "Unknown scope: %S" scope)))))

(defun orgx-custom-id--level-matches-p (level current)
  "Return non-nil if CURRENT heading level satisfies LEVEL filter."
  (cond ((null level) t)
        ((integerp level) (= current level))
        ((listp level) (memq current level))
        (t (user-error "Invalid level filter: %S" level))))

;;;###autoload
(cl-defun orgx-fill-custom-ids
    (&key scope level only-todo (prefix orgx-custom-id-prefix prefix-p) dry-run)
  "Assign slugged CUSTOM_ID properties to headings lacking one.
SCOPE is `file' (default), `region', or `subtree'.  LEVEL restricts to a
heading level (integer or list of integers).  ONLY-TODO restricts to
headings with a TODO keyword.  PREFIX overrides `orgx-custom-id-prefix'.
When DRY-RUN is non-nil, return (HEADING . ID) pairs without editing."
  (interactive (list :scope (if (use-region-p) 'region 'file)))
  (unless (derived-mode-p 'org-mode)
    (user-error "Buffer must be in org-mode"))
  (let* ((pfx (if prefix-p prefix orgx-custom-id-prefix))
         (seen (orgx-custom-id--collect-existing))
         (bounds (orgx-custom-id--scope-bounds scope))
         (beg (car bounds))
         (end (cdr bounds))
         (plan nil))
    (save-excursion
      (save-restriction
        (widen)
        (narrow-to-region beg end)
        (goto-char (point-min))
        (org-map-entries
         (lambda ()
           (let ((existing (org-string-nw-p (org-entry-get (point) "CUSTOM_ID")))
                 (todo (org-get-todo-state))
                 (lvl (org-current-level)))
             (when (and (not existing)
                        (orgx-custom-id--level-matches-p level lvl)
                        (or (not only-todo) todo))
               (let* ((title (org-get-heading t t t t))
                      (base (orgx-custom-id--slug title pfx))
                      (id (orgx-custom-id--unique-id base seen)))
                 (push (list (point-marker) title id) plan))))))))
    (setq plan (nreverse plan))
    (unwind-protect
        (unless dry-run
          (atomic-change-group
            (save-excursion
              (org-with-wide-buffer
               (dolist (item plan)
                 (goto-char (nth 0 item))
                 (org-entry-put (point) "CUSTOM_ID" (nth 2 item)))))))
      (dolist (item plan)
        (set-marker (nth 0 item) nil)))
    (mapcar (lambda (item) (cons (nth 1 item) (nth 2 item))) plan)))

(cl-defun orgx-fill-custom-ids-in-file
    (file &key (scope "file") only-todo prefix dry-run)
  "Populate missing CUSTOM_IDs in FILE under SCOPE, returning a summary plist.
ONLY-TODO, PREFIX, and DRY-RUN match `orgx-fill-custom-ids'.  Refuses
modified visiting buffers and saves unless DRY-RUN is non-nil."
  (unless (equal scope "file")
    (user-error "Unsupported scope for orgx-fill-custom-ids-in-file: %s" scope))
  (when (and prefix (not (stringp prefix)))
    (user-error "Prefix must be a string"))
  (let ((res (orgx--rewrite-file
              file (lambda () (delay-mode-hooks (org-mode)))
              (lambda ()
                (orgx-fill-custom-ids
                 :scope 'file :only-todo only-todo
                 :prefix prefix :dry-run dry-run))
              dry-run)))
    (list :file (plist-get res :file)
          :changed (and (not dry-run) (plist-get res :changed))
          :dry_run (and dry-run t)
          :assigned (plist-get res :result))))

(provide 'orgx-custom-id)
;;; orgx-custom-id.el ends here
