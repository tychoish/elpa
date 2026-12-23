;;; stax-export.el --- Org capture export for stax -*- lexical-binding: t; -*-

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

;; One-way export of a stax subtree into an editable Org capture draft.
;; Preserves stack hierarchy, annotations, and portable links while
;; marking session-local processes, ephemeral buffers, and unavailable
;; destinations without mutating the source tree.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-capture)
(require 'seq)
(require 'stax-model)
(require 'stax-store)
(require 'subr-x)
(require 'url-util)

(defcustom stax-export-target-spec nil
  "Optional `org-capture' target specification for `stax-export-capture'.
When nil, captures to `org-default-notes-file'."
  :type 'sexp
  :group 'stax)

(defcustom stax-export-redact-ephemeral-paths t
  "When non-nil, omit ephemeral directory and command details on export."
  :type 'boolean
  :group 'stax)

(defvar stax--pending-export-draft nil
  "Temporary Org draft string consumed by the capture template.")

(defun stax-export--escape-heading (text)
  "Escape TEXT so it is safe on an Org headline or list item."
  (let ((flat (replace-regexp-in-string "[\r\n]+" " " (or text ""))))
    (string-trim flat)))

(defun stax-export--escape-body (text)
  "Escape multiline TEXT so leading stars do not become Org headings."
  (let ((trimmed (string-trim (or text ""))))
    (replace-regexp-in-string "^\\(\\*+\\) " ",\\1 " trimmed)))

(defun stax-export--escape-link-desc (text)
  "Escape brackets in TEXT for use inside an Org link description."
  (thread-last (or text "")
               (replace-regexp-in-string "\\[" "{")
               (replace-regexp-in-string "\\]" "}")
               (stax-export--escape-heading)))

(defun stax-export--abbreviate-portable-path (path)
  "Convert PATH to a portable tilde path when inside the home directory."
  (when (and (stringp path) (not (string-empty-p path)))
    (abbreviate-file-name (expand-file-name path))))

(defun stax-export--host-specific-path-p (path)
  "Return non-nil when PATH looks host- or session-specific."
  (when (stringp path)
    (let ((expanded (expand-file-name path)))
      (or (string-prefix-p "/tmp/" expanded)
          (string-prefix-p "/var/" expanded)
          (string-prefix-p "/proc/" expanded)
          (string-prefix-p "/dev/" expanded)))))

(defun stax-export--entry-link (entry &optional include-sensitive)
  "Return a portable Org link or plain escaped label for ENTRY.
Marks session-local, ephemeral, or unavailable destinations clearly.
When INCLUDE-SENSITIVE is non-nil, retains host-local paths."
  (let* ((target (stax-entry-target entry))
         (status (stax-entry-status entry))
         (label (stax-export--escape-link-desc (stax-entry-label entry)))
         (file (plist-get target :file))
         (org-id (plist-get target :org-id))
         (org-heading (plist-get target :org-heading))
         (mailx-ctx (plist-get target :mailx-context))
         (mailx-msgid (plist-get target :mailx-msgid))
         (bookmark (plist-get target :bookmark))
         (ephemeral (plist-get target :ephemeral))
         (line (plist-get target :line)))
    (cond
     ((eq status 'unavailable)
      (format "%s [unavailable: %s]"
              label
              (stax-export--escape-heading
               (or (stax-entry-status-context entry) "target missing"))))
     (ephemeral
      (if (and include-sensitive (plist-get target :directory))
          (format "%s [session-local: %s]"
                  label
                  (stax-export--abbreviate-portable-path
                   (plist-get target :directory)))
        (format "%s [session-local]" label)))
     ((and mailx-ctx mailx-msgid)
      (format "[[mailx:%s:msgid:%s][%s]]"
              (url-hexify-string mailx-ctx)
              (url-hexify-string mailx-msgid)
              label))
     (org-id
      (format "[[id:%s][%s]]" (org-link-escape org-id) label))
     ((and file
           (or include-sensitive
               (not (and stax-export-redact-ephemeral-paths
                         (stax-export--host-specific-path-p file)))))
      (let* ((portable (stax-export--abbreviate-portable-path file))
             (loc (cond
                   ((and org-heading (not (string-empty-p org-heading)))
                    (format "%s::*%s" portable org-heading))
                   ((integerp line)
                    (format "%s::%d" portable line))
                   (t portable))))
        (format "[[%s][%s]]"
                (org-link-escape (concat "file:" loc))
                label)))
     (file
      (format "%s [host-local path omitted]" label))
     (bookmark
      (let ((bm-file (bookmark-get-filename bookmark)))
        (if (and bm-file
                 (or include-sensitive
                     (not (stax-export--host-specific-path-p bm-file))))
            (format "[[%s][%s]]"
                    (org-link-escape
                     (concat "file:" (stax-export--abbreviate-portable-path bm-file)))
                    label)
          (format "%s [bookmark: %s]"
                  label
                  (stax-export--escape-link-desc (car bookmark))))))
     (t
      (format "%s [non-portable buffer]" label)))))

(defun stax-export--format-entry (entry &optional include-sensitive)
  "Format ENTRY as an Org list bullet with status, link, and annotation.
INCLUDE-SENSITIVE retains host-local paths."
  (let* ((status (stax-entry-status entry))
         (badge (pcase status
                  ('finished "[finished] ")
                  ('failed "[failed] ")
                  ('done "[done] ")
                  ('unavailable "[unavailable] ")
                  (_ "")))
         (link (stax-export--entry-link entry include-sensitive))
         (note (stax-export--escape-body (stax-entry-annotation entry)))
         (line (format "- %s%s" badge link)))
    (if (string-empty-p note)
        line
      (format "%s — %s" line (replace-regexp-in-string "\n+" "\n  " note)))))

(defun stax-export--format-stack (tree stack level include-sensitive)
  "Format STACK in TREE recursively starting at heading LEVEL."
  (let* ((stars (make-string (max 1 level) ?*))
         (title (stax-export--escape-heading (stax-stack-title stack)))
         (entries (stax-stack-entries tree (stax-stack-id stack) t))
         (children (stax-stack-children tree (stax-stack-id stack)))
         (header (list (format "%s %s" stars title)
                       ":PROPERTIES:"
                       (format ":STAX_STACK_ID: %s" (stax-stack-id stack))
                       ":END:"))
         (entry-lines
          (if (and (null entries) (null children))
              (list "- (empty stack)")
            (seq-map (lambda (entry)
                       (stax-export--format-entry entry include-sensitive))
                     entries)))
         (child-blocks
          (seq-map (lambda (child)
                     (stax-export--format-stack
                      tree child (1+ level) include-sensitive))
                   children)))
    (string-join (append header entry-lines child-blocks) "\n")))

(defun stax-format-org-tree (tree &optional stack-id level include-sensitive)
  "Return Org text representing STACK-ID (default root) in TREE.
Heading levels begin at LEVEL (default 1).  Does not modify TREE.
When INCLUDE-SENSITIVE is non-nil, retains host-local paths."
  (let* ((sid (or stack-id (stax-tree-root-id tree)))
         (stack (stax-require-stack tree sid)))
    (concat (stax-export--format-stack
             tree stack (or level 1) include-sensitive)
            "\n")))

(defun stax--consume-export-draft ()
  "Return and clear `stax--pending-export-draft' for `org-capture'."
  (prog1 (or stax--pending-export-draft "")
    (setq stax--pending-export-draft nil)))

(declare-function stax-effective-stack-id "stax-ui" (&optional tree))

;;;###autoload
(cl-defun stax-export-capture (&optional tree stack-id &key target include-sensitive)
  "Open an editable `org-capture' draft for STACK-ID in TREE.
TREE defaults to the active stax tree.  TARGET overrides
`stax-export-target-spec'.  INCLUDE-SENSITIVE retains host-local
paths.  Returns the formatted Org draft string."
  (interactive
   (let ((tr (stax-ensure-loaded)))
     (list tr (stax-effective-stack-id tr))))
  (let* ((tr (or tree (stax-ensure-loaded)))
         (draft (stax-format-org-tree tr stack-id 1 include-sensitive))
         (capture-target (or target
                             stax-export-target-spec
                             (list 'file org-default-notes-file)))
         (stax--pending-export-draft draft)
         (org-capture-templates
          `(("s" "Stax Export" entry
             ,capture-target
             "%(stax--consume-export-draft)"
             :empty-lines 1))))
    (org-capture nil "s")
    draft))

(provide 'stax-export)
;;; stax-export.el ends here
