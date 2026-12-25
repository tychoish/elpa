;;; orgx.el --- Personal org-mode extensions and navigation -*- lexical-binding: t; -*-

;; Author: tychoish <tychoish@tychoish.com>
;; URL: https://github.com/tychoish/orgx
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (org "9.6") (annotated-completing-read "0.1") (mcpkit "0.1.0") (hitl "0.1.0") (sprite "0.1.0"))
;; Keywords: org, convenience

;;; Commentary:
;; Core Org mode extensions:
;; - Date formatting and timestamp utilities
;; - Agenda file management, reload, and scoping commands
;; - Custom speed commands and headline navigation
;; - Archive management and completed task refiling
;; - Minor mode (`orgx-mode') with unified keymap under `C-c o'
;; - Global keymap (`orgx-global-map')
;;
;; Bulk plans are `hitl-plan' plans (the `hitl' package).  `agent-shell-queue'
;; is an optional dependency, used only by `orgx-bulk-asq'.

;;; Code:

(eval-when-compile
  (require 'org-macs)
  (require 'org-element))

(require 'subr-x)
(require 'cl-lib)
(require 'seq)
(require 'map)
(require 'outline)
(require 'org)
(require 'org-element)
(require 'org-fold)
(require 'org-capture)
(require 'annotated-completing-read)
(require 'org-refile)
(require 'orgx-refile-agent)
(require 'orgx-refile-denote)
(require 'org-agenda)
(require 'org-archive)
(require 'ob)
(require 'org-src)
(require 'ol)

(declare-function org-cycle-force-archived "org-cycle")
(declare-function org-in-regexp "org")
(declare-function org-element--property "org-element-ast")
(declare-function org-element-type "org-element-ast")
(declare-function org-element-create "org-element-ast")
(declare-function org-element-put-property "org-element-ast")
(declare-function org-table--shrink-columns "org-table")
(declare-function org-table-shrink "org-table")
(declare-function org-table-expand "org-table")
(declare-function org-table-map-tables "org-table")
(declare-function org-table-to-lisp "org-table")
(declare-function whitespace-cleanup "whitespace")
(declare-function org-babel-execute:go "ob-go")
(declare-function org-babel-execute:emacs-lisp "ob-emacs-lisp")
(declare-function org-babel-execute:js "ob-js")
(declare-function org-annotate-file "org-annotate-file")
(declare-function org-id-store-link "org-id")
(declare-function consult-org-heading "consult")
(declare-function orgx-denote-setup-agenda-commands "orgx-denote")
(declare-function orgx-denote-file-suppressed-p "orgx-denote")

(declare-function orgx-capture "orgx-capture")
(declare-function orgx-capture-reset-templates "orgx-capture")
(declare-function orgx-capture-add-project-file-templates "orgx-capture")
(declare-function orgx-capture-setup-standard-templates "orgx-capture")
(declare-function orgx-capture-shell "orgx-capture-shell")
(declare-function orgx-capture-shell-new "orgx-capture-shell")
(declare-function orgx-capture-shell-toggle "orgx-capture-shell")
(declare-function orgx-capture-shell-transient "orgx-capture-shell")
(declare-function orgx-capture-shell-execute-command "orgx-capture-shell")
(declare-function denote-convert-subtree "denote-convert")
(declare-function orgx-denote-agenda-todos "orgx-denote")
(declare-function orgx-denote-agenda-questions "orgx-denote")
(declare-function orgx-denote-agenda-composite "orgx-denote")
(declare-function orgx-denote-agenda-completed-plans "orgx-denote")
(declare-function orgx-denote-agenda-todo-files "orgx-denote")
(declare-function orgx-bulk-todo-state "orgx-bulk")
(declare-function orgx-bulk-done "orgx-bulk")
(declare-function orgx-bulk-cancel "orgx-bulk")
(declare-function orgx-agenda-bulk-action "orgx-bulk-agenda")
(declare-function orgx-bulk-resume "orgx-bulk-buffer")

(defvar orgx-agenda-minor-mode)
(defvar org-state)
(defvar org-last-state)

(defgroup orgx nil
  "Org-mode personal extensions."
  :group 'org)

(defcustom orgx-project-tags
  '("PROJECT" "EPIC" "GROUP" "project" "task" "epic" "group" "plan" "scope"
    "tracker")
  "Tags that identify projects for skip functions.
Matching against a heading's tags is case-insensitive, so casing here
is cosmetic; both conventions are listed since real notes use either."
  :type '(repeat string)
  :group 'orgx)

(defcustom orgx-agenda-drilldown-tags '("EPIC" "GROUP")
  "Local heading tags that open a focused subtree agenda on `RET'.
Tag comparison is case-insensitive."
  :type '(repeat string)
  :group 'orgx)

;;; Date formatting

(defconst orgx-date-spec-datetime "<%Y-%02m-%02d %02H:%02M:%02S %Z>")
(defconst orgx-date-spec-date "<%Y-%02m-%02d>")

(cl-defun orgx-date-now (&key short)
  "Format current time into an Org active timestamp.
When SHORT is non-nil, format as date-only."
  (interactive)
  (format-time-string (if short
                          orgx-date-spec-date
                        orgx-date-spec-datetime)
                      (current-time)))

;;;###autoload
(defun orgx-insert-date (&optional arg)
  "Insert an Org date stamp at point.
Without prefix ARG, insert an active date stamp `<YYYY-MM-DD Day>'.
With single prefix ARG (\\[universal-argument]), insert an active date-time
stamp including the current time `<YYYY-MM-DD Day HH:MM>'.
With double prefix ARG (\\[universal-argument] \\[universal-argument]),
insert an inactive date-time stamp `[YYYY-MM-DD Day HH:MM]'."
  (interactive "P")
  (let* ((with-time (not (null arg)))
         (inactive (equal arg '(16))))
    (org-insert-time-stamp (current-time) with-time inactive)))

;;; TOC priority preservation (for toc-org)

(defvar orgx--toc-priorities nil)

(defun orgx--toc-collect-priorities ()
  "Collect priority markers from all headings in the current buffer."
  (let (alist)
    (save-excursion
      (goto-char (point-min))
      (org-map-entries
       (lambda ()
         (when-let* ((priority (nth 3 (org-heading-components)))
                     (title (org-get-heading t t t t)))
           (push (cons title priority) alist)))))
    (nreverse alist)))

(defun orgx--toc-bind-priorities (fn &rest args)
  "Around advice for `toc-org-insert-toc': collect buffer priorities.
FN is the advised function, called with ARGS."
  (let ((orgx--toc-priorities (orgx--toc-collect-priorities)))
    (apply fn args)))

(defun orgx--toc-hrefify-priority (fn str &optional hash)
  "Around advice for `toc-org-hrefify-gh': prepend heading priority.
FN is the advised function, called with STR and HASH."
  (if-let* ((cell (assoc str orgx--toc-priorities)))
      (progn
        (setq orgx--toc-priorities (delq cell orgx--toc-priorities))
        (funcall fn (format "[#%c] %s" (cdr cell) str) hash))
    (funcall fn str hash)))


(declare-function revbufs "revbufs")

(defun orgx--background-revbufs ()
  "Run `revbufs' without disturbing current window layout."
  (when (fboundp 'revbufs)
    (save-window-excursion (revbufs))))

(defun orgx--use-speed-commands ()
  "Speed command predicate: cursor at beginning of outline heading."
  (and (looking-at org-outline-regexp) (looking-back "^\\**" nil)))

;;; Agenda file management

(define-obsolete-variable-alias 'local-notes-directory 'orgx-local-notes-directory "0.2.0")

(defvar orgx-local-notes-directory nil
  "Directory where notes (org, roam, deft, etc.) are stored.")

(define-obsolete-variable-alias 'user-org-directories 'orgx-user-org-directories "0.2.0")

(defvar orgx-user-org-directories nil
  "Additional directories that may contain org files.")

(defvar org-annotate-file-storage-file)

;;;###autoload
(defun orgx-set-notes-directory (&optional path)
  "Set the notes directory to PATH and update Org paths.
If PATH is nil, use `orgx-local-notes-directory'.
Updates `orgx-local-notes-directory' and the associated Org paths."
  (interactive
   (list (read-directory-name "Notes directory: " (or orgx-local-notes-directory "~/notes"))))
  (when path
    (setq orgx-local-notes-directory (expand-file-name path)))

  (unless orgx-local-notes-directory
    (error "Must define `orgx-local-notes-directory'"))

  (setq org-directory (file-name-concat orgx-local-notes-directory "org"))
  (setq org-annotate-file-storage-file (file-name-concat org-directory "records.org"))
  (setq org-default-notes-file (file-name-concat org-directory "records.org"))
  (setq org-archive-location (file-name-concat org-directory "archive/%s::datetree/"))
  orgx-local-notes-directory)

;;;###autoload
(defun orgx-add-notes-to-agenda ()
  "Add configured Org directories to variable `org-agenda-files'."
  (if (stringp org-agenda-files)
      (display-warning 'orgx "Cannot add directories: org-agenda-files names a file" :warning)
    (seq-do (lambda (directory)
              (when (and (stringp directory)
                         (not (string-empty-p (string-trim directory))))
                (let ((path (directory-file-name
                             (expand-file-name (string-trim directory)))))
                  (unless (seq-some (lambda (entry)
                                      (and (stringp entry)
                                           (equal path (directory-file-name
                                                        (expand-file-name entry)))))
                                    org-agenda-files)
                    (add-to-list 'org-agenda-files path t)))))
            (flatten-tree (list (bound-and-true-p org-directory)
                                user-org-directories)))))


;;;###autoload
(defun orgx-agenda-files-open ()
  "Open all files listed in variable `org-agenda-files'."
  (interactive)
  (when (boundp 'org-agenda-files)
    (seq-do (lambda (f)
              (when (file-exists-p f)
                (when-let* ((buf (find-file-noselect f)))
                  (with-current-buffer buf
                    (unless (derived-mode-p 'org-mode)
                      (org-mode))))))
            (org-agenda-files))))

;;;###autoload
(defun orgx-agenda-files-reload ()
  "Revert all buffers visiting variable `org-agenda-files' to match disk."
  (interactive)
  (when (boundp 'org-agenda-files)
    (seq-do (lambda (f)
              (when-let* ((buf (get-file-buffer f)))
                (with-current-buffer buf
                  (revert-buffer :ignore-auto :noconfirm))))
            (org-agenda-files))))

;;;###autoload
(defun orgx-agenda-redo-all ()
  "Rebuild all agenda views across every live `org-agenda-mode' buffer."
  (interactive)
  (org-agenda-redo-all t))

(defun orgx--ensure-agenda-file-buffer-mode (buf)
  "Ensure buffer BUF returned by `org-get-agenda-file-buffer' is in `org-mode'."
  (when (and (buffer-live-p buf)
             (when-let* ((file (buffer-file-name buf)))
               (string-match-p "\\.org\\'" file))
             (with-current-buffer buf (not (derived-mode-p 'org-mode))))
    (let ((enable-local-variables (if (and (fboundp 'hitl-plan-restricted-p)
                                           (hitl-plan-restricted-p))
                                      nil
                                    enable-local-variables))
          (enable-dir-local-variables (if (and (fboundp 'hitl-plan-restricted-p)
                                               (hitl-plan-restricted-p))
                                          nil
                                        enable-dir-local-variables)))
      (with-current-buffer buf
        (org-mode))))
  buf)

(defun orgx--ad-org-agenda-redo (orig-fun &rest args)
  "Advice to background-revert buffers before re-running agenda view.
ORIG-FUN is the advised function, called with ARGS."
  (orgx-refresh-todo-faces)
  (orgx--background-revbufs)
  (apply orig-fun args))

(defun orgx-agenda-link-at-point ()
  "Return the org link string at point in an agenda buffer, if any.
Checks for bracketed links, plain links, or `htmlize-link' text properties."
  (when (derived-mode-p 'org-agenda-mode)
    (cond
     ((org-in-regexp org-link-bracket-re)
      (match-string-no-properties 0))
     ((org-in-regexp org-link-any-re)
      (match-string-no-properties 0))
     ((let ((uri (plist-get (get-text-property (point) 'htmlize-link) :uri)))
        (and uri (org-link-unescape uri)))))))

(defun orgx-agenda-entry-link ()
  "Return the target org link for the current agenda entry, if any.
If point is on a link, returns that link.  Otherwise, if the heading text
of the current entry contains a link, returns the first link found."
  (when (derived-mode-p 'org-agenda-mode)
    (or (orgx-agenda-link-at-point)
        (let* ((txt (get-text-property (point) 'txt))
               (line (buffer-substring-no-properties (line-beginning-position)
                                                     (line-end-position))))
          (cond
           ((and txt (string-match org-link-bracket-re txt))
            (match-string-no-properties 0 txt))
           ((and txt (string-match org-link-any-re txt))
            (match-string-no-properties 0 txt))
           ((string-match org-link-bracket-re line)
            (match-string-no-properties 0 line))
           ((string-match org-link-any-re line)
            (match-string-no-properties 0 line)))))))

(defun orgx--same-window-display-action (buffer alist)
  "Display BUFFER in the selected window unless it is a link-selection popup.
ALIST is passed to `display-buffer-same-window'."
  (unless (equal (buffer-name buffer) "*Select Link*")
    (display-buffer-same-window buffer alist)))

(defun orgx--call-in-current-window (fn &rest args)
  "Call FN with ARGS so Org links and buffers open in the current window."
  (let ((org-link-frame-setup
         (cons '(file . find-file)
               (seq-remove (lambda (entry) (eq (car entry) 'file))
                           org-link-frame-setup)))
        (display-buffer-overriding-action
         '((orgx--same-window-display-action) (inhibit-same-window . nil))))
    (apply fn args)))

(defun orgx--ad-org-agenda-open-link (orig-fun &rest args)
  "Follow links from an agenda buffer in the current window.
ORIG-FUN is `org-agenda-open-link', called with ARGS."
  (apply #'orgx--call-in-current-window orig-fun args))

(defvar orgx--agenda-subtree-root nil
  "Dynamic `(BUFFER . POS)' of the active subtree agenda root.")

(defun orgx--agenda-entry-drilldown-marker ()
  "Return the heading marker when the current agenda entry should drill down.
An entry drills down when its heading carries a local tag matching
`orgx-agenda-drilldown-tags'."
  (when-let* ((marker (or (org-get-at-bol 'org-hd-marker)
                          (org-get-at-bol 'org-marker)))
              (buf (marker-buffer marker))
              ((buffer-live-p buf)))
    (with-current-buffer buf
      (org-with-wide-buffer
       (goto-char marker)
       (when (ignore-errors (org-back-to-heading t) t)
         (when (seq-intersection orgx-agenda-drilldown-tags
                                 (org-get-tags nil t)
                                 #'string-equal-ignore-case)
           marker))))))

(defun orgx--ad-org-agenda-switch-to (orig-fun &rest args)
  "Drill down on drilldown tags or follow link in current agenda entry.
When called without a prefix argument on an entry tagged with
`orgx-agenda-drilldown-tags', open a subtree agenda with
`orgx-agenda-for-subtree'.  Otherwise follow the entry's link if present,
or call ORIG-FUN with ARGS (including when called with a prefix
argument such as \\[universal-argument])."
  (interactive "P")
  (cond
   ((or (not (derived-mode-p 'org-agenda-mode)) current-prefix-arg)
    (apply #'orgx--call-in-current-window orig-fun args))
   ((when-let* ((marker (orgx--agenda-entry-drilldown-marker)))
      (orgx-agenda-for-subtree marker)
      t))
   ((orgx-agenda-entry-link)
    (orgx--call-in-current-window
     #'org-link-open-from-string (orgx-agenda-entry-link)))
   (t
    (apply #'orgx--call-in-current-window orig-fun args))))

(defun orgx--ad-org-agenda-goto-mouse (orig-fun event)
  "Follow link at mouse click when present in an agenda buffer.
Otherwise call ORIG-FUN with EVENT.  Targets open in the current window."
  (interactive "e")
  (mouse-set-point event)
  (if (and (derived-mode-p 'org-agenda-mode)
           (orgx-agenda-entry-link))
      (orgx--call-in-current-window
       #'org-link-open-from-string (orgx-agenda-entry-link))
    (orgx--call-in-current-window orig-fun event)))


;;; Task status and archiving

;;;###autoload
(defun orgx-mark-done-and-archive ()
  "Mark current heading DONE and execute `org-archive-default-command'."
  (interactive)
  (org-todo "DONE")
  (call-interactively org-archive-default-command))

(defun orgx-set-weekday-of-timestamp ()
  "Add day of the week to an active timestamp at point."
  (interactive)
  (when-let* ((element (org-element-context))
              ((eq (org-element-type element) 'timestamp))
              ((eq (org-element-property :type element) 'active))
              ((not (org-element-property :hour-start element)))
              ((not (org-element-property :repeater-type element)))
              ((not (org-element-property :warning-type element)))
              (begin (org-element-property :begin element))
              (end (org-element-property :end element))
              ((= begin (line-beginning-position)))
              ((= end (line-end-position))))
    (save-excursion
      (goto-char begin)
      (org-timestamp-change 0 'day))))

(defun orgx-skip-child-of-project-tag ()
  "Skip children of headings tagged with any element of `orgx-project-tags'.
Tag comparison is case-insensitive.  When `orgx--agenda-subtree-root' is
bound to `(BUFFER . POS)' for a focused subtree agenda, skip the root
heading line itself and stop ancestor checks at POS so direct children
remain visible while nested project subtrees stay hidden."
  (let ((root-pos (and orgx--agenda-subtree-root
                       (eq (current-buffer) (car orgx--agenda-subtree-root))
                       (cdr orgx--agenda-subtree-root))))
    (if (and root-pos (= (point) root-pos))
        (line-end-position)
      (save-restriction
        (widen)
        (let (skip)
          (while (and (not skip)
                      (org-up-heading-safe)
                      (or (not root-pos) (> (point) root-pos)))
            (when (seq-intersection orgx-project-tags (org-get-tags nil t)
                                    #'string-equal-ignore-case)
              (setq skip (save-excursion (org-end-of-subtree t) (point)))))
          skip)))))

(defun orgx-done-state-match ()
  "Return an `org-map-entries' match string for all completed todo states."
  (let ((done-states (or (and (boundp 'org-done-keywords) org-done-keywords)
                         '("DONE"))))
    (concat "/" (string-join done-states "|"))))

(defun orgx-archive-completed-tasks (archive-fn label)
  "Archive completed tasks using ARCHIVE-FN, logging progress with LABEL."
  (let ((count 0)
        (matcher (orgx-done-state-match)))
    (org-map-entries
     (lambda ()
       (setq org-map-continue-from (point))
       (funcall archive-fn)
       (setq count (1+ count)))
     matcher
     nil)
    (message "Archived %d tasks to %s." count label)))

;;;###autoload
(defun orgx-archive-done-tasks-to-archive-sibling ()
  "Archive completed direct children, or siblings when on a task.
If point is on a task (a heading with a TODO state), archive completed
siblings at the same level even if the task has subtasks.  If point is
on a container heading (without a TODO state) that has children, archive
its completed direct children.  Only headings at the selected level are
processed; descendants move with their parent."
  (interactive)
  (let (targets parent)
    (save-excursion
      (save-restriction
        (cond
         ((org-before-first-heading-p))
         (t
          (org-back-to-heading t)
          (if (and (not (org-get-todo-state))
                   (save-excursion (org-goto-first-child)))
              (progn
                (setq parent (point))
                (org-narrow-to-subtree))
            (when (org-up-heading-safe)
              (setq parent (point))
              (org-narrow-to-subtree)))))
        (org-map-entries
         (lambda ()
           (when (and (equal parent (save-excursion
                                      (when (org-up-heading-safe) (point))))
                      (not (member org-archive-tag (org-get-tags nil t))))
             (push (copy-marker (point)) targets)))
         (orgx-done-state-match) nil)))
    (seq-do (lambda (marker)
              (save-excursion
                (goto-char marker)
                (let ((transient-mark-mode nil))
                  (org-archive-to-archive-sibling)))
              (set-marker marker nil))
            targets)
    (message "Archived %d tasks to archive sibling." (length targets))))

;;;###autoload
(defun orgx-archive-done-tasks-to-archive-file ()
  "Archive all DONE tasks in the current buffer to its default archive file."
  (interactive)
  (orgx-archive-completed-tasks #'org-archive-subtree "archive file"))

;;; Skip functions

(defun orgx-skip-unless-untagged ()
  "Skip headings that have tags (including inherited tags)."
  (when (org-get-tags)
    (or (outline-next-heading) (point-max))))

(defun orgx-skip-unless-open-question ()
  "Skip headings in agenda views that are not open human questions."
  (if (if (fboundp 'orgx-denote-file-suppressed-p)
          (orgx-denote-file-suppressed-p (buffer-file-name))
        (and (fboundp 'orgx-denote-file-completed-p)
             (bound-and-true-p orgx-denote-agenda-suppress-completed)
             (orgx-denote-file-completed-p (buffer-file-name))))
      (point-max)
    (let* ((hl (org-get-heading t t t t))
           (todo (org-get-todo-state))
           (local-tags (org-get-tags nil t))
           (done-kws (or (bound-and-true-p org-done-keywords)
                         '("ANSWERED" "DONE")))
           (is-closed (or (and todo (member todo done-kws))
                          (and hl (string-prefix-p "ANSWERED " hl))))
           (is-metadata (member hl '("Context" "Response" "LOGBOOK" "PROPERTIES")))
           (is-sub-under-question (and (not (member "question" local-tags))
                                       (save-excursion
                                         (and (org-up-heading-safe)
                                              (member "question" (org-get-tags nil t)))))))
      (if (or is-closed is-metadata is-sub-under-question)
          (save-excursion (org-end-of-subtree t) (point))
        nil))))

;;; Agenda view scoping

;;;###autoload
(defun orgx-agenda-untagged-in-file (file &optional tag todo-only inherited)
  "Show untagged tasks in FILE.
When optional TAG is supplied, search for that tag instead.
TODO-ONLY and INHERITED are passed to the agenda matcher."
  (interactive "fFile: ")
  (let ((org-agenda-files (list file)))
    (if tag
        (org-tags-view todo-only (format "%s%s" (if inherited "" "+") tag))
      (let ((org-agenda-skip-function #'orgx-skip-unless-untagged))
        (org-tags-view t "+TODO=\"TODO\"|+TODO=\"INPROGRESS\"")))))

;;;###autoload
(defun orgx-agenda-for-file (file)
  "Show full todo agenda restricted to FILE."
  (interactive "fFile: ")
  (let ((org-agenda-files (list file)))
    (org-todo-list)))

(defun orgx--agenda-subtree-redo (buffer pos buf-name)
  "Rebuild subtree agenda in BUF-NAME rooted at POS in BUFFER."
  (when (buffer-live-p buffer)
    (let ((org-agenda-buffer-tmp-name buf-name))
      (orgx-agenda-for-subtree (with-current-buffer buffer
                                 (copy-marker pos))))))

;;;###autoload
(defun orgx-agenda-for-subtree (&optional marker)
  "Show todo agenda restricted to the heading subtree at MARKER.
When MARKER is nil, use the heading under point in `org-agenda-mode' or
`org-mode'.  Direct children of the subtree are shown even when the root
heading carries a project tag such as EPIC or GROUP."
  (interactive)
  (let ((target (or marker
                    (and (derived-mode-p 'org-agenda-mode)
                         (or (org-get-at-bol 'org-hd-marker)
                             (org-get-at-bol 'org-marker)))
                    (and (derived-mode-p 'org-mode)
                         (point-marker)))))
    (unless (and target (marker-buffer target) (buffer-live-p (marker-buffer target)))
      (user-error "Not on an Org heading or agenda item"))
    (let ((buf (marker-buffer target))
          file root-pos root-end clean-title short-title)
      (with-current-buffer buf
        (org-with-wide-buffer
         (goto-char target)
         (org-back-to-heading t)
         (setq file (or (buffer-file-name (buffer-base-buffer))
                        (user-error "Subtree buffer has no backing file"))
               root-pos (point)
               root-end (save-excursion (org-end-of-subtree t t))
               clean-title (string-trim
                            (org-link-display-format
                             (org-get-heading t t t t)))
               short-title (truncate-string-to-width clean-title 48 nil nil "..."))))
      (let* ((buf-name (or org-agenda-buffer-tmp-name
                           (format "*Org Agenda: %s*" short-title)))
             (org-agenda-buffer-tmp-name buf-name)
             (org-agenda-files (list file))
             (org-agenda-restrict buf)
             (org-agenda-restrict-begin root-pos)
             (org-agenda-restrict-end root-end)
             (org-agenda-overriding-header (format "%s\n" clean-title))
             (org-agenda-window-setup 'current-window)
             (org-agenda-skip-function-global #'orgx-skip-child-of-project-tag)
             (orgx--agenda-subtree-root (cons buf root-pos)))
        (orgx--call-in-current-window #'org-todo-list)
        (when-let* ((agenda-buf (get-buffer buf-name)))
          (with-current-buffer agenda-buf
            (let ((inhibit-read-only t))
              (add-text-properties
               (point-min) (point-max)
               `(org-redo-cmd
                 (orgx--agenda-subtree-redo ,buf ,root-pos ,buf-name))))))))))

;;; Human question workflow

;;;###autoload
(defun orgx-insert-question (question &optional context as-child)
  "Insert a QUESTION with CONTEXT, optionally AS-CHILD of the current entry.
Return a marker at the new question."
  (interactive "sQuestion: \nsContext (leave blank to skip): ")
  (if as-child
      (let ((org-insert-heading-respect-content t)) (org-insert-subheading nil))
    (org-insert-heading-respect-content))
  (if (member "QUESTION" org-todo-keywords-1)
      (progn
        (org-edit-headline question)
        (org-todo "QUESTION"))
    (org-edit-headline (concat "QUESTION " question)))
  (org-toggle-tag "question" 'on)
  (org-id-get-create)
  (let ((marker (point-marker)))
    (unless (or (null context) (string-empty-p context))
      (save-excursion
        (let ((org-insert-heading-respect-content t))
          (org-insert-subheading nil))
        (org-edit-headline "Context")
        (org-end-of-meta-data t)
        (unless (bolp) (insert "\n"))
        (insert context)
        (unless (bolp) (insert "\n"))))
    marker))

;;; Agenda view dispatcher

(defconst orgx-agenda-builtin-views
  '(("a" "Agenda (week/day)")
    ("t" "All TODOs")
    ("m" "Match tags / props / todo")
    ("s" "Search keywords"))
  "Standard built-in views for `orgx-agenda-view'.")

(defun orgx--agenda-view-candidate (entry width)
  "Format label for ENTRY with key left-padded to WIDTH."
  (concat (string-pad (car entry) width) ": " (cadr entry)))

(defun orgx--agenda-view-settings (entry)
  "Return SETTINGS alist for a custom-command ENTRY."
  (when (>= (length entry) 3)
    (if (listp (nth 2 entry))
        (when (>= (length entry) 4) (nth 3 entry))
      (when (>= (length entry) 5) (nth 4 entry)))))

(defun orgx--agenda-view-annotation (entry)
  "Return annotation description for ENTRY."
  (if (< (length entry) 3)
      "built-in"
    (let* ((type (nth 2 entry))
           (match (when (>= (length entry) 4) (nth 3 entry)))
           (match-label
            (cond
             ((and (symbolp match) (functionp match)) (symbol-name match))
             ((and (stringp match) (not (string-empty-p match))) match)))
           (settings (orgx--agenda-view-settings entry))
           (header (cadr (assq 'org-agenda-overriding-header settings)))
           (files-p (assq 'org-agenda-files settings)))
      (string-join
       (seq-filter #'identity
                   (list (unless (listp type) (symbol-name type))
                         match-label
                         (when files-p "custom files")
                         (when (and header (not (equal header (cadr entry))))
                           header)))
       "  "))))

(defun orgx--agenda-view-group (entry)
  "Group label for ENTRY."
  (cond
   ((< (length entry) 3) "Built-in")
   ((assq 'org-agenda-files (orgx--agenda-view-settings entry)) "File-scoped")
   (t (format "Global: %s" (capitalize (format "%s" (nth 2 entry)))))))

;;;###autoload
(defun orgx-agenda-view ()
  "Select an `org-agenda' view via annotated completing read.
Includes both the standard built-in views and any entries in
`org-agenda-custom-commands'.  Each candidate is labeled with its
dispatch key (e.g. \"da: Denote Agenda ALL\") and annotated with its
command type, match string or filter function, overriding header, and
file scope.  Candidates are grouped by file scope via
`orgx--agenda-view-group'."
  (interactive)
  (orgx--setup-agenda-once)
  (let* ((customs (seq-filter (lambda (e) (and (proper-list-p e) (stringp (cadr e))))
                              (or (and (boundp 'org-agenda-custom-commands) org-agenda-custom-commands) nil)))
         (all (append orgx-agenda-builtin-views customs))
         (key-width (apply #'max (seq-map (lambda (e) (length (car e))) all)))
         (acr-table (seq-map (lambda (e)
                                (cons (orgx--agenda-view-candidate e key-width)
                                      (cons (orgx--agenda-view-annotation e) e)))
                              all))
         (entry (annotated-completing-read
                 acr-table
                 :prompt "Agenda view: "
                 :require-match t
                 :category 'org-agenda-view
                 :group-name (lambda (candidate)
                               (when-let* ((e (cddr (assoc candidate acr-table))))
                                 (orgx--agenda-view-group e))))))
    (org-agenda nil (car entry))))

;;; Heading search and navigation

;;;###autoload
(defun orgx-agenda-switch-buffer ()
  "Switch to an Org or Org Agenda buffer via `annotated-completing-read'.
Lists every buffer in `org-mode' or `org-agenda-mode', annotated with
whether it is currently visible in a window and its major mode."
  (interactive)
  (let ((buffers (seq-filter (lambda (buf)
                               (with-current-buffer buf
                                 (derived-mode-p 'org-mode 'org-agenda-mode)))
                             (buffer-list))))
    (unless buffers
      (user-error "No active Org or Agenda buffers"))
    (switch-to-buffer
     (annotated-completing-read
      (seq-map (lambda (buf)
                 (cons (buffer-name buf)
                       (format "%s, %s"
                               (if (get-buffer-window buf) "visible" "not visible")
                               (with-current-buffer buf (symbol-name major-mode)))))
               buffers)
      :prompt "Switch to Org buffer: "
      :category 'buffer
      :require-match t))))

;;;###autoload
(defun orgx-find-heading ()
  "Jump to any org heading via `org-refile-get-targets'.
Candidates come from `annotated-completing-read'.  Scope and depth
follow `org-refile-targets', annotated with the target's file and
buffer position."
  (interactive)
  (let* ((targets (org-refile-get-targets))
         (choice (annotated-completing-read
                  (seq-map (lambda (target)
                             (cons (car target)
                                   (format "%s:%d" (nth 1 target) (nth 3 target))))
                           targets)
                  :prompt "Heading: "
                  :require-match t)))
    (when-let* ((target (seq-find (lambda (tgt) (equal (car tgt) choice)) targets)))
      (find-file (nth 1 target))
      (goto-char (nth 3 target))
      (org-fold-show-context 'agenda))))

;;; Link handling

(defun orgx-link-github-line-support (orig-fn path in-emacs)
  "Support GitHub-style line fragments (#L123 or #L123-L145) in file links.
ORIG-FN is the advised function, called with PATH and IN-EMACS."
  (if (string-match "\\`\\(.*?\\)#L\\([0-9]+\\)\\(?:-L[0-9]+\\)?\\(?:\\(::.*\\)\\)?\\'" path)
      (let* ((real-path (match-string 1 path))
             (line (string-to-number (match-string 2 path)))
             (extra-opt (match-string 3 path))
             (new-path (if extra-opt (concat real-path extra-opt)
                         (format "%s::%d" real-path line))))
        (funcall orig-fn new-path in-emacs))
    (funcall orig-fn path in-emacs)))

(defun orgx-open-custom-id-slug-fallback (path)
  "Open custom ID link fallback for PATH."
  (when (string-prefix-p "#" path)
    (let ((custom-id (substring path 1)))
      (org-link-search (concat "#" custom-id))
      (org-fold-show-context)
      t)))


;;; Auxiliary packages and export tools

(defvar orgx--auxiliary-packages
  '(org-contrib toc-org ox-gist ox-hugo ox-rst ox-leanpub ob-mermaid)
  "Supporting org packages used with orgx.")

(autoload 'org-annotate-file "org-annotate-file" nil t)
(autoload 'org-gist-export-to-gist "ox-gist" nil t)
(autoload 'toc-org-insert-toc "toc-org" nil t)
(autoload 'org-leanpub-book-export-markdown "ox-leanpub" nil t)

(defvar org-rst-headline-underline-characters)

(defun orgx-gist-export-private ()
  "Export current Org buffer or region to a private Gist."
  (interactive)
  (org-gist-export-to-gist nil 'open))

(defun orgx-gist-export-public ()
  "Export current Org buffer or region to a public Gist."
  (interactive)
  (org-gist-export-to-gist 'public))

(define-obsolete-function-alias 'org-gist-export-private-gist #'orgx-gist-export-private "0.2.0")
(define-obsolete-function-alias 'org-gist-export-public-gist #'orgx-gist-export-public "0.2.0")

(require 'orgx-global)

(defcustom orgx-mode-managed-settings
  '((fill-column . 72)
    (org-return-follows-link . t)
    (org-use-speed-commands . orgx--use-speed-commands)
    (org-startup-folded . content)
    (org-startup-indented . nil)
    (org-log-into-drawer . t)
    (org-reverse-note-order . t)
    (org-fontify-done-headline . t)
    (org-provide-todo-statistics . t)
    (org-blank-before-new-entry . ((heading . nil) (plain-list-item . nil)))
    (org-enforce-todo-dependencies . t)
    (org-enforce-todo-checkbox-dependencies . t)
    (org-fast-tag-selection-include-todo . t)
    (org-use-fast-todo-selection . auto)
    (org-use-fast-tag-selection . auto)
    (org-tags-column . -70)
    (org-tags-exclude-from-inheritance . ("project"))
    (org-track-ordered-property-with-tag . t)
    (org-footnote-auto-label . nil)
    (org-footnote-define-inline . nil)
    (org-footnote-section . nil))
  "Alist of (SYMBOL . VALUE) buffer-local settings managed by `orgx-mode'."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'orgx)

(defvar-local orgx-mode--saved-settings nil
  "Alist of (SYMBOL . (LOCAL-P . VALUE)) saved before `orgx-mode' was enabled.")

(defun orgx-mode--apply-settings ()
  "Save previous buffer-local values and apply `orgx-mode-managed-settings'."
  (setq-local orgx-mode--saved-settings nil)
  (dolist (pair orgx-mode-managed-settings)
    (let ((sym (car pair))
          (val (cdr pair)))
      (push (cons sym (if (local-variable-p sym)
                          (cons t (buffer-local-value sym (current-buffer)))
                        (cons nil nil)))
            orgx-mode--saved-settings)
      (set (make-local-variable sym) val))))

(defun orgx-mode--revert-settings ()
  "Restore buffer-local variables to their state prior to `orgx-mode'."
  (dolist (entry orgx-mode--saved-settings)
    (let ((sym (car entry))
          (status (cdr entry)))
      (if (car status)
          (set (make-local-variable sym) (cdr status))
        (kill-local-variable sym))))
  (setq-local orgx-mode--saved-settings nil))

(defcustom orgx-use-visual-line t
  "When non-nil, `orgx-mode' enables `visual-line-mode' in its buffer."
  :type 'boolean
  :group 'orgx)

(defvar-local orgx--visual-line-enabled nil
  "Non-nil if `orgx-mode' turned on `visual-line-mode' in this buffer.")

(defun orgx--enable-visual-line ()
  "Enable `visual-line-mode' per `orgx-use-visual-line'."
  (when (and orgx-use-visual-line (not visual-line-mode))
    (visual-line-mode 1)
    (setq orgx--visual-line-enabled t)))

(defun orgx--disable-visual-line ()
  "Disable `visual-line-mode' if `orgx-mode' enabled it."
  (when orgx--visual-line-enabled
    (visual-line-mode -1)
    (setq orgx--visual-line-enabled nil)))

;;; Table shrinking

(defcustom orgx-shrink-tables t
  "When non-nil, `orgx-mode' shrinks wide columns of Org tables on enable.
Shrinking only changes how tables are displayed, never the buffer text."
  :type 'boolean
  :group 'orgx)

(defcustom orgx-table-shrink-width 40
  "Display width of shrunk Org table columns in `orgx-mode' buffers.
Columns whose content is wider than this are shrunk to it.  Columns with
an explicit width cookie keep the cookie's width."
  :type 'integer
  :group 'orgx)

(defvar-local orgx--tables-shrunk nil
  "Non-nil if `orgx-mode' shrank tables in this buffer.")

(defun orgx--ad-table-shrink-field (args)
  "Filter ARGS of `org-table--shrink-field' to apply `orgx-table-shrink-width'.
Org shrinks columns without a width cookie to a single character, including
when it re-shrinks after `org-table-align'; in `orgx-mode' they use the
configured width instead."
  (if (and (bound-and-true-p orgx-mode)
           (eql (car args) 0)
           (integerp orgx-table-shrink-width)
           (> orgx-table-shrink-width 0))
      (cons orgx-table-shrink-width (cdr args))
    args))

(defun orgx--table-wide-columns (width)
  "Return the numbers of columns of the table at point wider than WIDTH.
Columns with a width cookie are excluded."
  (let ((rows (seq-filter #'listp (org-table-to-lisp)))
        (maxima nil)
        (cookies nil))
    (dolist (row rows)
      (cl-loop for cell in row
               for i from 1
               do (let ((text (string-trim cell)))
                    (if (string-match-p "\\`<[lrc]?[0-9]+>\\'" text)
                        (cl-pushnew i cookies)
                      (setf (alist-get i maxima 0) (max (alist-get i maxima 0)
                                                        (string-width text)))))))
    (sort (cl-loop for (i . w) in maxima
                   when (and (> w width) (not (memq i cookies)))
                   collect i)
          #'<)))

(defun orgx--shrink-table-at-point ()
  "Shrink the wide columns of the Org table at point (display only)."
  (let ((begin (org-table-begin))
        (end (org-table-end)))
    (org-table-shrink begin end)
    (when-let* ((cols (orgx--table-wide-columns orgx-table-shrink-width)))
      (org-table--shrink-columns cols begin end))))

;;;###autoload
(defun orgx-table-shrink-wide-columns ()
  "Shrink wide columns of all Org tables in the buffer.
Only the display changes.  Widths are `orgx-table-shrink-width'."
  (interactive)
  (when (and (derived-mode-p 'org-mode)
             (fboundp 'org-table--shrink-columns))
    (let ((inhibit-message t))
      ;; Older Org takes only (F &optional QUIET).
      (if (let ((max (cdr (func-arity #'org-table-map-tables))))
            (or (eq max 'many) (>= max 3)))
          (org-table-map-tables #'orgx--shrink-table-at-point t 'org)
        (org-table-map-tables #'orgx--shrink-table-at-point t)))
    (setq orgx--tables-shrunk t)))

(defun orgx--enable-table-shrink ()
  "Shrink tables per `orgx-shrink-tables'."
  (when (and orgx-shrink-tables (derived-mode-p 'org-mode))
    (orgx-table-shrink-wide-columns)))

(defun orgx--disable-table-shrink ()
  "Expand tables shrunk by `orgx-mode'."
  (when orgx--tables-shrunk
    (org-table-expand (point-min) (point-max))
    (setq orgx--tables-shrunk nil)))

(defun orgx--set-up-buffer ()
  "Configure buffer settings for `orgx-mode'."
  (orgx-mode--apply-settings)
  (orgx--enable-visual-line)
  (orgx--enable-table-shrink)
  (add-hook 'org-ctrl-c-ctrl-c-hook #'orgx-set-weekday-of-timestamp nil t)
  (add-hook 'org-shiftup-final-hook #'windmove-up nil t)
  (add-hook 'org-shiftleft-final-hook #'windmove-left nil t)
  (add-hook 'org-shiftdown-final-hook #'windmove-down nil t)
  (add-hook 'org-shiftright-final-hook #'windmove-right nil t)
  (add-hook 'before-save-hook #'whitespace-cleanup nil t))

(defun orgx--tear-down-buffer ()
  "Tear down buffer settings for `orgx-mode'."
  (orgx-mode--revert-settings)
  (orgx--disable-visual-line)
  (orgx--disable-table-shrink)
  (remove-hook 'org-ctrl-c-ctrl-c-hook #'orgx-set-weekday-of-timestamp t)
  (remove-hook 'org-shiftup-final-hook #'windmove-up t)
  (remove-hook 'org-shiftleft-final-hook #'windmove-left t)
  (remove-hook 'org-shiftdown-final-hook #'windmove-down t)
  (remove-hook 'org-shiftright-final-hook #'windmove-right t)
  (remove-hook 'before-save-hook #'whitespace-cleanup t))

;;;###autoload
(defalias 'orgx-minor-mode #'orgx-mode)

(defvar orgx--setup-done nil
  "Non-nil if `orgx-setup' has already run.")

(defcustom orgx-setup-hook nil
  "Hook run after `orgx-setup' completes."
  :type 'hook
  :group 'orgx)

(define-minor-mode orgx-mode
  "Personal `org-mode' keybindings and buffer setup.
Activates `orgx-command-map' under \\`C-c o'."
  :lighter " ox"
  :keymap orgx-mode-map
  (if orgx-mode
      (progn
        (unless orgx--setup-done
          (orgx-setup))
        (orgx-refresh-todo-faces)
        (orgx--set-up-buffer))
    (orgx--tear-down-buffer)))

;;;###autoload
(defun orgx-mode-turn-on ()
  "Enable `orgx-mode' in the current buffer."
  (orgx-mode 1))

;;; orgx-agenda-minor-mode

(defvar-keymap orgx-agenda-minor-mode-map
  :doc "Keymap for `orgx-agenda-minor-mode'.")

(keymap-set orgx-agenda-minor-mode-map "C-l" #'org-agenda-open-link)
(keymap-set orgx-agenda-minor-mode-map "M-c" #'org-agenda-goto-calendar)
(keymap-set orgx-agenda-minor-mode-map "/" #'orgx-agenda-for-file)
(keymap-set orgx-agenda-minor-mode-map "C-e" #'denote-convert-subtree)
(keymap-set orgx-agenda-minor-mode-map "C-b" #'orgx-agenda-switch-buffer)
(keymap-set orgx-agenda-minor-mode-map "M-a" #'orgx-agenda-view)
(keymap-set orgx-agenda-minor-mode-map "r" #'org-agenda-refile)
(keymap-set orgx-agenda-minor-mode-map "B" #'orgx-agenda-bulk-action)

;;;###autoload
(define-minor-mode orgx-agenda-minor-mode
  "Personal `org-agenda' keybindings and setup."
  :lighter " oxa"
  :keymap orgx-agenda-minor-mode-map
  (when orgx-agenda-minor-mode
    (orgx-refresh-todo-faces)
    (orgx--background-revbufs)))

;;;###autoload
(defun orgx-agenda-minor-mode-turn-on ()
  "Enable `orgx-agenda-minor-mode' in the current buffer."
  (orgx-agenda-minor-mode 1))

(defcustom orgx-color-function nil
  "Optional function called with a color symbol to resolve theme colors.
When nil or returning nil, `orgx-color' falls back to
`modus-themes-get-color-value' and then its FALLBACK argument."
  :type '(choice (const :tag "Default" nil) function)
  :group 'orgx)

(defun orgx-color (name &optional fallback)
  "Resolve theme color for NAME, falling back to FALLBACK."
  (or (when (functionp orgx-color-function)
        (funcall orgx-color-function name))
      (when (fboundp 'modus-themes-get-color-value)
        (funcall 'modus-themes-get-color-value name))
      fallback))

(defvar orgx-todo-keywords
  '((sequence "TODO(t)" "INPROGRESS(n!)" "BLOCKED(b!)" "HOLD(h!)" "|"
              "DONE(d!)" "INCOMPLETE(i@)" "SKIPPED(s!)" "MOVED(o@)" "DELEGATED(e@)" "CANCELED(x!)")
    (sequence "QUESTION(q)" "CONSIDER(c)" "MUST(m)" "|"
              "ANSWERED(a@)" "ACKNOWLEDGED(k!)" "INCOMPLETE(i@)" "SKIPPED(s!)" "MOVED(o@)" "DELEGATED(e@)" "REJECTED(r!)" "DISMISSED(p!)" "CANCELED(x!)"))
  "Default todo keywords for orgx GTD workflow.
MOVED ends a heading whose work now lives elsewhere, such as a ticket.
DELEGATED ends one that someone else now owns.  Both prompt for a note,
which Org logs with a timestamp, so say where it went.")

;;;###autoload
(defun orgx-validate-todo-keywords (&optional keywords)
  "Validate that explicit fast-selection keys identify distinct keywords.
KEYWORDS defaults to `orgx-todo-keywords' and uses `org-todo-keywords'
syntax.  Logging markers are not selection keys.  Keywords without
explicit keys are allowed; automatically assigned keys are not checked.
Keywords may recur across sequences, including with the same explicit key.
A logging marker Org cannot parse, such as \"a@!\", is an error: Org
drops the keyword's logging without warning.
Return t on success, or signal `user-error' describing the problem."
  (interactive)
  (let (names keys)
    (save-match-data
      (seq-do
       (lambda (sequence)
         (seq-do
          (lambda (keyword)
            (unless (equal keyword "|")
              (unless (and (stringp keyword)
                           (string-match
                            (concat "\\`\\([^()]+\\)"
                                    "\\(?:(\\([^!@/()]\\)?[!@]?\\(?:/[!@]\\)?)\\)?\\'")
                            keyword))
                (user-error "Invalid TODO keyword or logging marker: %S" keyword))
              (let ((name (match-string 1 keyword))
                    (key (match-string 2 keyword)))
                (when-let* ((previous (and key (assoc key keys))))
                  (unless (equal (cdr previous) name)
                    (user-error "Duplicate TODO key %s: %s and %s"
                                key (cdr previous) name)))
                (cl-pushnew name names :test #'equal)
                (when key (cl-pushnew (cons key name) keys :test #'equal)))))
          (cdr sequence)))
       (or keywords orgx-todo-keywords)))
    (when (called-interactively-p 'interactive)
      (message "TODO keywords valid: %d names, %d explicit keys"
               (length names) (length keys)))
    t))

(defun orgx--default-todo-faces ()
  "Generate default keyword faces for orgx workflow."
  (let ((red (orgx-color 'red "red"))
        (dim (orgx-color 'fg-dim "dim gray"))
        (cyan (orgx-color 'cyan "cyan"))
        (yellow (orgx-color 'yellow "yellow"))
        (yellow-warmer (orgx-color 'yellow-warmer "gold"))
        (blue (orgx-color 'blue "blue"))
        (rust (orgx-color 'rust "dark orange")))
    `(("TODO" . (:foreground ,red :weight bold))
      ("INPROGRESS" . (:foreground ,blue :weight bold))
      ("BLOCKED" . (:foreground ,rust :weight bold))
      ("HOLD" . (:foreground ,dim))
      ("DONE" . (:foreground ,dim))
      ("INCOMPLETE" . (:foreground ,dim))
      ("SKIPPED" . (:foreground ,dim))
      ("MOVED" . (:foreground ,dim))
      ("DELEGATED" . (:foreground ,dim))
      ("CANCELED" . (:foreground ,dim))
      ("QUESTION" . (:foreground ,cyan :weight bold))
      ("CONSIDER" . (:foreground ,yellow :weight bold))
      ("MUST" . (:foreground ,yellow-warmer :weight bold))
      ("ANSWERED" . (:foreground ,dim))
      ("ACKNOWLEDGED" . (:foreground ,dim))
      ("REJECTED" . (:foreground ,dim))
      ("DISMISSED" . (:foreground ,dim)))))

;;;###autoload
(defun orgx-refresh-todo-faces ()
  "Refresh `org-todo-keyword-faces' from active theme palette."
  (interactive)
  (setq org-todo-keyword-faces (orgx--default-todo-faces)))

(defvar orgx-tag-alist
  '((:startgroup . nil)
    ("inbox" . ?i)
    ("active" . ?s)
    ("backlog" . ?b)
    ("canceled" . ?c)
    (:endgroup . nil)
    (:startgroup . nil)
    ("@agent" . ?a)
    ("@personal" . ?p)
    ("@work" . ?w)
    (:endgroup . nil)
    (:startgroup . nil)
    ("question" . ?q)
    (:endgroup . nil))
  "Default tag alist for orgx GTD workflow.")

(defvar orgx-agenda-default-commands
  `(("b" "Backlog" tags "+backlog|+inbox-ITEM=\"Inbox\"|TODO=BLOCKED"
     ((org-agenda-skip-function-global nil)))
    ("u" "Untagged TODOs (local)" todo ""
     ((org-agenda-skip-function #'orgx-skip-unless-untagged)
      (org-agenda-overriding-header "TODOs with no local tags")))
    ("h" "Untagged headings (local)" tags "LEVEL>=1-TODO={.+}"
     ((org-agenda-skip-function #'orgx-skip-unless-untagged)
      (org-agenda-overriding-header "Headings with no local tags")))
    ("i" . "including inherited")
    ("iu" "Untagged TODOs (incl. inherited)" todo ""
     ((org-agenda-skip-function #'orgx-skip-unless-untagged)
      (org-agenda-overriding-header "TODOs with no local or inherited tags")
      (orgx-agenda-include-inherited-tags t)))
    ("ih" "Untagged headings (incl. inherited)" tags "LEVEL>=1-TODO={.+}"
     ((org-agenda-skip-function #'orgx-skip-unless-untagged)
      (org-agenda-overriding-header "Headings with no local or inherited tags")
      (orgx-agenda-include-inherited-tags t))))
  "Default agenda custom commands for orgx.")

(defvar orgx-default-modules
  '(org-capture
    org-datetree
    org-annotate-file
    org-depend
    org-habit)
  "Default Org modules loaded by orgx.")

(defun orgx-babel-setup ()
  "Configure supported Org Babel languages."
  ;; Aliases use the canonical backends and have no corresponding ob-* files.
  (org-babel-do-load-languages
   'org-babel-load-languages
   (seq-uniq
    (thread-last
      org-babel-load-languages
      (seq-remove (lambda (language)
                    (memq (car language) '(golang elisp sh javascript))))
      (append '((python . t)
                (emacs-lisp . t)
                (shell . t)
                (dot . t)
                (js . t)
                (go . t)
                (rust . t))))
    (lambda (left right) (eq (car left) (car right)))))
  (unless (fboundp 'org-babel-execute:golang)
    (defalias 'org-babel-execute:golang #'org-babel-execute:go))
  (unless (fboundp 'org-babel-execute:elisp)
    (defalias 'org-babel-execute:elisp #'org-babel-execute:emacs-lisp))
  (unless (fboundp 'org-babel-execute:javascript)
    (defalias 'org-babel-execute:javascript #'org-babel-execute:js))
  (add-to-list 'org-src-lang-modes '("golang" . go))
  (add-to-list 'org-src-lang-modes '("python" . python))
  (add-to-list 'org-src-lang-modes '("elisp" . emacs-lisp))
  (add-to-list 'org-src-lang-modes '("shell" . sh))
  (add-to-list 'org-src-lang-modes '("javascript" . js))
  (add-to-list 'org-src-lang-modes '("rust" . rust))
  (require 'orgx-diff))

(defcustom orgx-global-managed-settings
  `((org-rst-headline-underline-characters . ,(list ?= ?- ?~ ?' ?^ ?`))
    (popper-reference-buffers . (orgx-capture-shell-mode))
    (org-modules . ,orgx-default-modules)
    (org-todo-keywords . ,orgx-todo-keywords)
    (org-tag-alist . ,orgx-tag-alist)
    (org-agenda-custom-commands . ,orgx-agenda-default-commands)
    (org-replace-disputed-keys . t)
    (org-outline-path-complete-in-steps . nil)
    (org-refile-allow-creating-parent-nodes . confirm)
    (org-refile-use-outline-path . file)
    (org-archive-default-command . org-archive-to-archive-sibling)
    (org-blank-before-new-entry . ((heading . nil) (plain-list-item . nil)))
    (org-refile-targets . ((org-agenda-files :maxlevel . 4)))
    (org-agenda-sticky . t)
    (org-agenda-window-setup . current-window)
    (org-agenda-include-diary . nil)
    (org-agenda-block-separator . nil)
    (org-agenda-columns-add-appointments-to-effort-sum . t)
    (org-agenda-compact-blocks . t)
    (org-agenda-default-appointment-duration . 60)
    (org-agenda-inhibit-startup . nil)
    (org-agenda-mouse-1-follows-link . t)
    (org-agenda-use-time-grid . t)
    (org-agenda-skip-deadline-if-done . nil)
    (org-agenda-skip-scheduled-if-deadline-is-shown . nil)
    (org-agenda-skip-scheduled-if-done . t)
    (org-agenda-skip-unavailable-files . t)
    (org-agenda-skip-timestamp-if-done . t)
    (org-agenda-todo-ignore-deadlines . t)
    (org-agenda-todo-ignore-scheduled . t)
    (org-agenda-start-on-weekday . nil)
    (org-agenda-skip-function-global . orgx-skip-child-of-project-tag))
  "Alist of (SYMBOL . VALUE) settings managed globally by `orgx-global-mode'."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'orgx)

(defvar orgx-global--saved-settings nil
  "Alist of (SYMBOL . (BOUNDP . VALUE)) saved before enabling.")

(defcustom orgx-global-merge-settings
  '(popper-reference-buffers)
  "Variables whose managed values merge into the existing list.

Each symbol here is also listed in `orgx-global-managed-settings', but
instead of replacing the current value, enabling `orgx-global-mode'
adds each managed item to it with `add-to-list'.  Use this for shared
hooks-style variables (like =popper-reference-buffers=) that other
packages also extend."
  :type '(repeat symbol)
  :group 'orgx)

(defun orgx-global--apply-settings ()
  "Save previous values and apply `orgx-global-managed-settings'."
  (setq orgx-global--saved-settings nil)
  (dolist (pair orgx-global-managed-settings)
    (let ((sym (car pair))
          (val (cdr pair)))
      (push (cons sym (if (boundp sym) (cons t (symbol-value sym)) (cons nil nil)))
            orgx-global--saved-settings)
      (if (memq sym orgx-global-merge-settings)
          (when (and (boundp sym) (consp (symbol-value sym)))
            (dolist (item (if (consp val) val (list val)))
              (add-to-list sym item)))
        (set sym val))))
  (push (cons 'org-todo-keyword-faces
              (if (boundp 'org-todo-keyword-faces)
                  (cons t (symbol-value 'org-todo-keyword-faces))
                (cons nil nil)))
        orgx-global--saved-settings)
  (orgx-refresh-todo-faces))

(defun orgx-global--revert-settings ()
  "Restore variables to their state prior to `orgx-global-mode'."
  (dolist (entry orgx-global--saved-settings)
    (let ((sym (car entry))
          (status (cdr entry)))
      (if (car status)
          (set sym (cdr status))
        (makunbound sym))))
  (setq orgx-global--saved-settings nil))

(defun orgx--setup-capture-once (&rest _)
  "Restore capture templates without initializing the rest of Orgx."
  (orgx-capture-register-templates))

(defun orgx--setup-agenda-once (&rest _)
  "Restore Denote commands before each agenda dispatch."
  (require 'orgx-denote)
  (orgx-denote-setup-agenda-commands))

(defun orgx--enable-advice ()
  "Enable orgx advice and link hooks."
  (advice-add 'org-capture :before #'orgx--setup-capture-once)
  (advice-add 'orgx-capture :before #'orgx--setup-capture-once)
  (advice-add 'orgx-capture-shell :before #'orgx--setup-capture-once)
  (advice-add 'orgx-capture-shell-new :before #'orgx--setup-capture-once)
  (advice-add 'orgx-capture-shell-toggle :before #'orgx--setup-capture-once)
  (advice-add 'org-agenda :before #'orgx--setup-agenda-once)
  (advice-add 'orgx-agenda-view :before #'orgx--setup-agenda-once)
  (add-hook 'modus-themes-after-load-theme-hook #'orgx-refresh-todo-faces)
  (add-hook 'org-capture-mode-hook #'orgx--setup-capture-once)
  (add-hook 'org-agenda-mode-hook #'orgx--setup-agenda-once)
  (advice-add 'toc-org-insert-toc :around #'orgx--toc-bind-priorities)
  (advice-add 'toc-org-hrefify-gh :around #'orgx--toc-hrefify-priority)
  (advice-add 'org-agenda-redo :around #'orgx--ad-org-agenda-redo)
  (advice-add 'org-agenda-open-link :around #'orgx--ad-org-agenda-open-link)
  (advice-add 'org-agenda-switch-to :around #'orgx--ad-org-agenda-switch-to)
  (advice-add 'org-agenda-goto-mouse :around #'orgx--ad-org-agenda-goto-mouse)
  (advice-add 'org-link-open-as-file :around #'orgx-link-github-line-support)
  (advice-add 'org-table--shrink-field :filter-args #'orgx--ad-table-shrink-field)
  (advice-add 'org-get-agenda-file-buffer :filter-return #'orgx--ensure-agenda-file-buffer-mode)
  (add-hook 'org-open-link-functions #'orgx-open-custom-id-slug-fallback)
  (orgx-refile-agent-enable)
  (orgx-refile-denote-enable))

(defun orgx--disable-advice ()
  "Disable orgx advice and link hooks."
  (advice-remove 'org-capture #'orgx--setup-capture-once)
  (advice-remove 'orgx-capture #'orgx--setup-capture-once)
  (advice-remove 'orgx-capture-shell #'orgx--setup-capture-once)
  (advice-remove 'orgx-capture-shell-new #'orgx--setup-capture-once)
  (advice-remove 'orgx-capture-shell-toggle #'orgx--setup-capture-once)
  (advice-remove 'org-agenda #'orgx--setup-agenda-once)
  (advice-remove 'orgx-agenda-view #'orgx--setup-agenda-once)
  (remove-hook 'modus-themes-after-load-theme-hook #'orgx-refresh-todo-faces)
  (remove-hook 'org-capture-mode-hook #'orgx--setup-capture-once)
  (remove-hook 'org-agenda-mode-hook #'orgx--setup-agenda-once)
  (advice-remove 'toc-org-insert-toc #'orgx--toc-bind-priorities)
  (advice-remove 'toc-org-hrefify-gh #'orgx--toc-hrefify-priority)
  (advice-remove 'org-agenda-redo #'orgx--ad-org-agenda-redo)
  (advice-remove 'org-agenda-open-link #'orgx--ad-org-agenda-open-link)
  (advice-remove 'org-agenda-switch-to #'orgx--ad-org-agenda-switch-to)
  (advice-remove 'org-agenda-goto-mouse #'orgx--ad-org-agenda-goto-mouse)
  (advice-remove 'org-link-open-as-file #'orgx-link-github-line-support)
  (advice-remove 'org-table--shrink-field #'orgx--ad-table-shrink-field)
  (advice-remove 'org-get-agenda-file-buffer #'orgx--ensure-agenda-file-buffer-mode)
  (remove-hook 'org-open-link-functions #'orgx-open-custom-id-slug-fallback)
  (orgx-refile-agent-disable)
  (orgx-refile-denote-disable))

(defun orgx--setup-modules-once (&rest _)
  "Load configured Org modules on the first Org buffer or agenda."
  (org-load-modules-maybe t)
  (remove-hook 'org-mode-hook #'orgx--setup-modules-once)
  (advice-remove 'org-agenda #'orgx--setup-modules-once))

(defun orgx--setup-babel-once (&rest _)
  "Configure Babel before an Org buffer or Babel execution first needs it."
  (orgx-babel-setup)
  (remove-hook 'org-mode-hook #'orgx--setup-babel-once)
  (advice-remove 'org-babel-execute-src-block #'orgx--setup-babel-once))

;;;###autoload
(defun orgx-setup ()
  "Centrally initialize and wire orgx features, templates, and agenda integration."
  (interactive)
  (orgx-global--apply-settings)
  (orgx-add-notes-to-agenda)
  (orgx--enable-advice)
  (add-hook 'org-mode-hook #'orgx--setup-modules-once)
  (advice-add 'org-agenda :before #'orgx--setup-modules-once)
  (add-hook 'org-mode-hook #'orgx--setup-babel-once)
  (advice-add 'org-babel-execute-src-block :before #'orgx--setup-babel-once)
  (add-hook 'org-mode-hook #'orgx-mode-turn-on)
  (add-hook 'org-capture-mode-hook #'orgx-mode-turn-on)
  (add-hook 'org-agenda-mode-hook #'orgx-agenda-minor-mode-turn-on)
  (setq orgx--setup-done t)
  (run-hooks 'orgx-setup-hook))

;;; Generic entry utilities

(define-error 'orgx-entry-error "Org entry operation failed")

(defun orgx-entry-find-by-property (property value)
  "Return a marker at the unique heading whose PROPERTY equals VALUE, or nil.
PROPERTY is compared as a string against the entry's own (non-inherited)
value, so CUSTOM_ID and any other property work alike.  The search covers
the whole buffer, preserving point.  Signal on duplicate matches."
  (org-with-wide-buffer
   (let ((matches (org-element-map (org-element-parse-buffer) 'headline
                    (lambda (heading)
                      (let ((position (org-element-property :begin heading)))
                        (when (equal (org-entry-get position property) value)
                          position))))))
     (when (cdr matches)
       (signal 'orgx-entry-error
               (list (format "Duplicate headings with %s = %s" property value)
                     "duplicate-target")))
     (when (car matches) (copy-marker (car matches))))))

(defun orgx--entry-visit (file &optional writing)
  "Visit FILE without accepting conflicts; WRITING rejects unsaved buffers."
  (when-let* ((buffer (find-buffer-visiting file)))
    (unless (verify-visited-file-modtime buffer)
      (signal 'orgx-entry-error (list "File changed on disk" "conflict")))
    (when (and writing (buffer-modified-p buffer))
      (signal 'orgx-entry-error (list "Buffer has unsaved changes" "conflict"))))
  (when (and writing (stringp (file-locked-p file)))
    (signal 'orgx-entry-error (list "File is locked by another editor" "conflict")))
  (find-file-noselect file))

(defun orgx--entry-target (property value)
  "Find unique PROPERTY equal to VALUE, signalling a structured missing error."
  (or (orgx-entry-find-by-property property value)
      (signal 'orgx-entry-error
              (list (format "No heading with %s = %s" property value)
                    "missing-target"))))

(defmacro orgx--with-entry (pos &rest body)
  "Run BODY with point on the heading of the entry at POS (default point).
Point is restored afterwards.  The buffer is widened for the duration."
  (declare (indent 1))
  `(save-excursion
     (org-with-wide-buffer
      (when ,pos (goto-char ,pos))
      (org-back-to-heading t)
      ,@body)))

;; Org special properties computed by Org rather than drawer entries.
(defconst orgx--non-drawer-properties
  '("TODO" "ITEM" "ALLTAGS" "TAGS" "PRIORITY" "CLOSED" "SCHEDULED" "DEADLINE"
    "TIMESTAMP" "TIMESTAMP_IA" "FILE" "BLOCKED" "CLOCKSUM" "CLOCKSUM_T"
    "CATEGORY_ALL")
  "Property names `orgx-entry-set-property' refuses to write.")

(defun orgx-entry-set-property (property value &optional pos)
  "Set PROPERTY to VALUE on the entry at POS (default point).
Signal a `user-error' when VALUE contains a newline or carriage return,
when PROPERTY is not a plain name, or when PROPERTY is an Org special
property that is not stored in the PROPERTIES drawer."
  (unless (and (stringp property)
               (string-match-p "\\`[A-Za-z0-9_-]+\\'" property))
    (user-error "Invalid property name: %S" property))
  (when (member (upcase property) orgx--non-drawer-properties)
    (user-error "Not a drawer property: %s" property))
  (unless (and (stringp value) (not (string-match-p "[\n\r]" value)))
    (user-error "Property value must be a single-line string"))
  (orgx--with-entry pos
    (org-entry-put (point) property value)))

(defun orgx-entry-set-todo (state &optional pos log-note)
  "Set the TODO keyword of the entry at POS (default point) to STATE.
STATE must be in `org-todo-keywords-1', or the empty string to clear the
keyword.  LOG-NOTE supplies text for transitions requiring a note.
Org's normal logging and CLOSED behavior applies without opening an editor."
  (unless (and (stringp state)
               (or (string-empty-p state) (member state org-todo-keywords-1)))
    (error "Unknown TODO state: %s" state))
  (orgx--with-entry pos
    (let ((before (org-get-todo-state))
          (repeat-function (symbol-function 'org-auto-repeat-maybe))
          repeated logged)
      (cl-letf (((symbol-function 'org-add-log-setup)
                 (lambda (&optional purpose next previous how _extra)
                   (when (and (eq how 'note)
                              (not (org-string-nw-p log-note)))
                     (user-error "Transition requires log_note"))
                   (orgx--entry-store-note (or log-note "") (point)
                                          purpose next previous)
                   (setq logged t)))
                ((symbol-function 'org-auto-repeat-maybe)
                 (lambda (done-word)
                   (let ((repeat (org-get-repeat)))
                     (funcall repeat-function done-word)
                     (when (and repeat (member done-word org-done-keywords)
                                (not (zerop (string-to-number (substring repeat 1)))))
                       (setq repeated t))))))
        (atomic-change-group
          (unless (equal before (unless (string-empty-p state) state))
            (org-todo (if (string-empty-p state) 'none state)))))
      (list :requested_state (unless (string-empty-p state) state)
            :repeated (if repeated t :json-false)
            :logged (if logged t :json-false)
            :blocked (if (and (not repeated)
                              (not (equal (org-get-todo-state)
                                          (unless (string-empty-p state) state))))
                         t :json-false)))))

(defun orgx--entry-body-end ()
  "Return the position where the body of the entry at point ends.
That is just before the next heading of any level, or the end of the buffer.
Point must be on a heading; point is preserved."
  (save-excursion
    (end-of-line)
    (if (outline-next-heading) (point) (point-max))))

(defun orgx--entry-find-child (title)
  "Return the position of a direct child heading of the entry at point named TITLE."
  (save-excursion
    (org-back-to-heading t)
    (let (found)
      (when (org-goto-first-child)
        (cl-loop do (when (equal (org-get-heading t t t t) title)
                      (when found
                        (signal 'orgx-entry-error
                                (list (format "Duplicate child headings named %s" title)
                                      "duplicate-target")))
                      (setq found (line-beginning-position)))
                 while (org-get-next-sibling)))
      found)))

(defun orgx--entry-ensure-child (title)
  "Return the position of the child heading TITLE of the entry at point.
Create it, one level deeper, at the end of the subtree when missing."
  (or (orgx--entry-find-child title)
      (save-excursion
        (org-back-to-heading t)
        (org-insert-heading-respect-content t)
        (org-demote)
        (org-edit-headline title)
        (line-beginning-position))))

(defun orgx--entry-append-text (text &optional pos blank-line)
  "Insert TEXT at the end of the direct body of entry at POS.
Places TEXT after existing drawers and body text, before trailing blank
lines and child headings.  When BLANK-LINE is non-nil, ensure a blank
line precedes TEXT."
  (orgx--with-entry pos
    (let* ((body-end (orgx--entry-body-end))
           (ast (save-restriction
                  (narrow-to-region (point) body-end)
                  (org-element-parse-buffer)))
           (headline (org-element-map ast 'headline #'identity nil t))
           (section (org-element-map ast 'section #'identity nil t))
           (last-el (car (last (org-element-contents section))))
           (blanks (or (if last-el
                           (org-element-property :post-blank last-el)
                         (org-element-property :post-blank headline))
                       0)))
      (goto-char (or (and last-el (org-element-property :end last-el))
                     body-end))
      (when (> blanks 0)
        (forward-line (- blanks)))
      (unless (bolp) (insert "\n"))
      (when blank-line
        (if (and (not last-el) (> blanks 0))
            (forward-line 1)
          (insert "\n")))
      (insert text))))

(defun orgx-entry-append-note (note &optional pos target-section)
  "Append NOTE as \"- [TIMESTAMP] NOTE\" to the body of the entry at POS.
The note goes after the entry's drawers (PROPERTIES, LOGBOOK) and before
its first child.  With TARGET-SECTION, the note goes in the child heading
of that title instead, which is created when missing."
  (unless (and (stringp note) (not (string-empty-p (string-trim note))))
    (error "Note is empty"))
  (let* ((clean (string-trim-right
                 (string-replace "\r" "\n" (string-replace "\r\n" "\n" note))))
         (timestamp (org-element-put-property
                     (org-timestamp-from-time (current-time) t t)
                     :post-blank 1))
         (item (org-element-create
                'item '(:bullet "- " :pre-blank 0)
                (org-element-create 'paragraph nil timestamp clean)))
         (list-el (org-element-create 'plain-list '(:type unordered) item))
         (formatted (substring-no-properties
                     (org-element-interpret-data list-el))))
    (orgx--with-entry pos
      (when target-section
        (goto-char (orgx--entry-ensure-child target-section)))
      (orgx--entry-append-text formatted))))

(defun orgx--rewrite-file (file mode-fn fn &optional dry-run)
  "Run FN in a temp buffer loaded with FILE after calling MODE-FN.
Refuses modified visiting buffers.  Writes FILE and reverts any clean
visiting buffer when buffer text changed and DRY-RUN is nil.  Returns
`(:file PATH :changed BOOL :result VAL)'."
  (let* ((path (expand-file-name file))
         (visiting (find-buffer-visiting path)))
    (unless (file-exists-p path)
      (user-error "File not found: %s" path))
    (when (and visiting (buffer-modified-p visiting))
      (user-error "Buffer visiting %s has unsaved changes" path))
    (with-temp-buffer
      (insert-file-contents path)
      (let ((enable-local-variables nil)
            (enable-dir-local-variables nil)
            (buffer-file-name path))
        (funcall mode-fn))
      (let* ((before (buffer-hash))
             (result (funcall fn))
             (changed (not (equal before (buffer-hash)))))
        (when (and changed (not dry-run))
          (write-region (point-min) (point-max) path)
          (when visiting
            (with-current-buffer visiting
              (revert-buffer t t t))))
        (list :file path :changed changed :result result)))))

(defun orgx-entry-log-note (note &optional pos)
  "Record NOTE in the entry at POS using Org's native LOGBOOK facility.
Preserve the entry's TODO state and body, and do not open a note editor."
  (unless (and (stringp note) (not (string-empty-p (string-trim note))))
    (user-error "Note is empty"))
  (orgx--entry-store-note note pos 'note nil nil))

(defun orgx--entry-store-note (note pos purpose state previous)
  "Store NOTE at POS with native PURPOSE, STATE and PREVIOUS state metadata."
  (unless (stringp note) (user-error "Log note must be a string"))
  (when (seq-some (lambda (line) (equal (upcase (string-trim line)) ":END:"))
                 (string-lines note))
    (user-error "Log note cannot contain a standalone :END: line"))
  (orgx--with-entry pos
    (let ((org-log-into-drawer "LOGBOOK")
          (org-log-note-purpose purpose)
          (org-log-note-effective-time (current-time))
          (org-log-note-state state)
          (org-log-note-previous-state previous)
          (org-log-note-marker (point-marker))
          (org-log-note-return-to (point-marker))
          (org-log-note-window-configuration (current-window-configuration))
          (org-log-post-message nil)
          (org-note-abort nil))
      (unwind-protect
          (with-temp-buffer
            (insert note)
            (cl-letf (((symbol-function 'org-log-into-drawer)
                       (lambda () "LOGBOOK")))
              (org-store-log-note)))
        (set-marker org-log-note-marker nil)
        (set-marker org-log-note-return-to nil)))))

(defun orgx-entry-refresh-statistics (&optional pos)
  "Refresh statistics in the subtree at POS and its ancestors only."
  (orgx--with-entry pos
    ;; Org < 9.7 `org-update-checkbox-count' widens the buffer even when
    ;; narrowed, so refresh heading by heading within explicit bounds.
    (org-map-region
     (lambda ()
       (org-update-checkbox-count)
       (org-update-parent-todo-statistics))
     (org-entry-beginning-position)
     (save-excursion (org-end-of-subtree t t)))
    (org-update-checkbox-count)
    (org-update-parent-todo-statistics)))

(defun orgx-entry-update-in-file (file match-property match-value fn)
  "Visit FILE, call FN at the heading whose MATCH-PROPERTY is MATCH-VALUE, save.
FN is called with the heading's position.  Prompts are suppressed and the
buffer is saved through its hooks.  Missing, duplicate, unsaved and stale
targets fail before edits.  Callback errors roll back buffer changes.
Return file, heading, identity, before/after state and change outcomes."
  (let* ((file (expand-file-name file))
         (buf (orgx--entry-visit file t)))
    (with-current-buffer buf
      (unless (derived-mode-p 'org-mode) (org-mode))
      (org-with-wide-buffer
       (let* ((marker (orgx--entry-target match-property match-value))
              (before-text (buffer-string))
              (before-state (orgx--with-entry marker (org-get-todo-state)))
              outcome save-failure)
         (unwind-protect
             (progn
               (atomic-change-group
                 (setq outcome (funcall fn marker))
                 (orgx-entry-refresh-statistics marker))
               (condition-case failure
                   (when (buffer-modified-p) (save-buffer))
                 ((error quit)
                  (setq save-failure (if (eq (car failure) 'quit)
                                         "Save requires interactive input"
                                       (error-message-string failure)))))
               (when (and (consp outcome) (plist-member outcome :requested_state))
                 (setq outcome
                       (plist-put outcome :blocked
                                  (if (and (not (eq t (plist-get outcome :repeated)))
                                           (not (equal (plist-get outcome :requested_state)
                                                       (orgx--with-entry marker
                                                         (org-get-todo-state)))))
                                      t :json-false))))
               (when (and (consp outcome) (plist-member outcome :after_body))
                 (setq outcome (plist-put outcome :after_body
                                          (plist-get (orgx-entry-get marker) :body))
                       outcome (plist-put outcome :after_heading
                                          (orgx--with-entry marker
                                            (org-get-heading t t t t)))))
               (when (and (consp outcome) (plist-member outcome :response))
                 (let ((actual (orgx--with-entry marker
                                 (if-let* ((child (orgx--entry-find-child "Response")))
                                     (plist-get (orgx-entry-get child) :body) ""))))
                   (when (or (not (equal actual (plist-get outcome :response)))
                             (eq t (plist-get outcome :blocked)))
                     (setq outcome (plist-put outcome :partial_failure t)))
                   (setq outcome (plist-put outcome :response actual))))
               (append
                (list :file file
                      :heading (orgx--with-entry marker (org-get-heading t t t t))
                      :identity (list :property match-property :value match-value)
                      :before_state before-state
                      :after_state (orgx--with-entry marker (org-get-todo-state))
                      :changed (if (equal before-text (buffer-string)) :json-false t))
                (when (and (consp outcome) (keywordp (car outcome))) outcome)
                (when save-failure
                  (list :error save-failure :code "save-failed" :partial_failure t
                        :saved (if (buffer-modified-p) :json-false t)))))
           (set-marker marker nil)))))))

(defun orgx-entry-get (&optional pos)
  "Return a plist describing the entry at POS (default point).
The plist contains:
  :heading    Heading title without TODO, tags, or priority
  :todo       TODO keyword (string or nil)
  :properties Alist of drawer properties ((NAME . VALUE) ...)
  :body       Entry body text between drawers and first child heading
  :children   List of `orgx-entry-get' plists for direct child headings."
  (orgx--with-entry pos
    (let* ((heading (org-get-heading t t t t))
           (todo (org-get-todo-state))
           (body-end (orgx--entry-body-end))
           (props (save-restriction
                    (narrow-to-region (point) body-end)
                    (org-element-map (org-element-parse-buffer) 'node-property
                      (lambda (np)
                        (cons (org-element-property :key np)
                              (org-element-property :value np))))))
           (body (save-excursion
                   (org-end-of-meta-data t)
                   (let ((b-start (min (point) body-end)))
                     (string-trim (buffer-substring-no-properties b-start body-end)))))
           (children nil))
      (save-excursion
        (when (org-goto-first-child)
          (cl-loop do (push (orgx-entry-get (point)) children)
                   while (org-get-next-sibling))))
      (list :heading heading
            :todo todo
            :properties props
            :body body
            :children (nreverse children)))))

(defun orgx-entry-read-in-file (file match-property match-value)
  "Visit FILE and return `orgx-entry-get' for the heading matching MATCH-PROPERTY.
MATCH-VALUE is the property value to match.
Signal an error if no heading matches.  Prompts are suppressed."
  (let* ((file (expand-file-name file))
         (buf (orgx--entry-visit file)))
    (with-current-buffer buf
      (unless (derived-mode-p 'org-mode) (org-mode))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (let* ((marker (orgx--entry-target match-property match-value)))
          (unwind-protect
              (orgx-entry-get marker)
            (set-marker marker nil)))))))

(defun orgx--entry-body-region ()
  "Return the editable body's bounds, excluding metadata and children."
  (let ((end (orgx--entry-body-end)))
    (save-excursion
      (org-end-of-meta-data t)
      (cons (min (point) end) end))))

(defun orgx--entry-body-drawers (text)
  "Validate entry body TEXT and return its verbatim drawers for preservation."
  (with-temp-buffer
    (insert "* Entry\n" text)
    (delay-mode-hooks (org-mode))
    (let ((tree (org-element-parse-buffer)))
      (unless (= 1 (length (org-element-map tree 'headline #'identity)))
        (user-error "Body cannot introduce headings"))
      (org-element-map tree '(property-drawer keyword)
        (lambda (element)
          (when (or (eq (org-element-type element) 'property-drawer)
                    (member (org-element-property :key element)
                            '("TODO" "SEQ_TODO" "TYP_TODO")))
            (user-error "Body cannot change entry metadata or TODO declarations"))))
      (org-element-map tree 'drawer
        (lambda (drawer)
          (buffer-substring-no-properties (org-element-property :begin drawer)
                                          (org-element-property :end drawer)))))))

(defun orgx-entry-edit (expected-body body expected-heading heading &optional pos)
  "Edit the direct BODY and HEADING at POS with expected-content checks.
Nil BODY or HEADING skips that edit.  EXPECTED-BODY and EXPECTED-HEADING
must match their respective current values.  Preserve drawers and children."
  (orgx--with-entry pos
    (let* ((bounds (orgx--entry-body-region))
           (before-body (string-trim (buffer-substring-no-properties
                                     (car bounds) (cdr bounds))))
           (before-heading (org-get-heading t t t t)))
      (when (and body (not (equal expected-body before-body)))
        (signal 'orgx-entry-error (list "Expected body does not match" "conflict")))
      (when (and heading (not (equal expected-heading before-heading)))
        (signal 'orgx-entry-error (list "Expected heading does not match" "conflict")))
      (when heading
        (unless (and (org-string-nw-p heading)
                     (not (string-match-p "[\n\r]" heading)))
          (user-error "Heading must be a nonempty single line")))
      (atomic-change-group
        (when body
          (unless (stringp body) (user-error "Body must be a string"))
          (unless (equal (orgx--entry-body-drawers before-body)
                         (orgx--entry-body-drawers (string-trim body)))
            (user-error "Body edit must preserve existing drawers"))
          (unless (equal before-body (string-trim body))
            (delete-region (car bounds) (cdr bounds))
            (save-excursion
              (goto-char (car bounds))
              (unless (string-empty-p (string-trim body))
                (insert (string-trim body) "\n")))))
        (when heading
          (let ((before (org-heading-components)))
            (org-edit-headline heading)
            (let ((after (org-heading-components)))
              (unless (and (equal (seq-take before 4) (seq-take after 4))
                           (equal (nth 5 before) (nth 5 after)))
                (user-error "Title edit cannot change TODO state, priority or tags"))))))
      (list :before_body before-body :after_body (or (and body (string-trim body)) before-body)
            :before_heading before-heading :after_heading (org-get-heading t t t t)))))

(defun orgx-entry-edit-in-file (file property value expected-body body
                                   expected-heading heading &optional preview)
  "Edit FILE's unique PROPERTY matching VALUE, or return a pure PREVIEW.
EXPECTED-BODY, BODY, EXPECTED-HEADING and HEADING follow `orgx-entry-edit'."
  (unless (or body heading) (user-error "Supply a body or heading edit"))
  (if (not preview)
      (orgx-entry-update-in-file
       file property value
       (lambda (position)
         (orgx-entry-edit expected-body body expected-heading heading position)))
    (let* ((source (orgx--entry-visit file))
           (text (with-current-buffer source (org-with-wide-buffer (buffer-string))))
           (keywords (with-current-buffer source
                       (list (append '(sequence)
                                     (seq-difference org-todo-keywords-1 org-done-keywords)
                                     '("|") org-done-keywords)))))
      (with-temp-buffer
        (insert text)
        (let ((org-todo-keywords keywords))
          (delay-mode-hooks (org-mode)))
        (let ((marker (orgx--entry-target property value)))
          (unwind-protect
              (let ((result (orgx-entry-edit expected-body body expected-heading heading marker)))
                (append (list :file (expand-file-name file) :preview t
                              :changed (if (equal text (buffer-string)) :json-false t))
                        result))
            (set-marker marker nil)))))))

(defun orgx-entry-create-question (question-id question context &optional pos)
  "Create QUESTION with CONTEXT under POS, using QUESTION-ID as CUSTOM_ID.
An identical retry reuses the same direct child; conflicting retries fail."
  (unless (and (org-string-nw-p question-id) (not (string-match-p "[\n\r]" question-id))
               (org-string-nw-p question) (not (string-match-p "[\n\r]" question)))
    (user-error "Question ID and title must be nonempty single lines"))
  (unless (member "QUESTION" org-todo-keywords-1)
    (user-error "QUESTION is not a configured TODO keyword"))
  (when context (orgx--entry-body-drawers context))
  (orgx--with-entry pos
    (let ((parent (point))
          (existing (orgx-entry-find-by-property "CUSTOM_ID" question-id)))
      (unwind-protect
          (if existing
              (progn
                (goto-char existing)
                (unless (and (equal question (org-get-heading t t t t))
                             (equal (save-excursion (org-up-heading-safe) (point)) parent)
                             (equal (string-trim (or context ""))
                                    (if-let* ((child (orgx--entry-find-child "Context")))
                                        (plist-get (orgx-entry-get child) :body) "")))
                  (signal 'orgx-entry-error
                          (list "Question identity already has different content" "conflict")))
                (list :question_id question-id :created :json-false))
            (let ((marker (orgx-insert-question question context t)))
              (unwind-protect
                  (progn
                    (org-entry-put marker "CUSTOM_ID" question-id)
                    (list :question_id question-id :created t))
                (set-marker marker nil))))
        (when existing (set-marker existing nil))))))

(defun orgx-entry-resolve-question (response log-note expected-response &optional pos)
  "Resolve the question at POS with RESPONSE and a short LOG-NOTE.
EXPECTED-RESPONSE must match the current Response child body.  Identical
answered retries preserve history without adding duplicate log entries."
  (unless (and (org-string-nw-p response) (org-string-nw-p log-note))
    (user-error "A substantive response and resolution log note are required"))
  (orgx--entry-body-drawers response)
  (orgx--with-entry pos
    (unless (and (member "question" (org-get-tags))
                 (member (org-get-todo-state) '("QUESTION" "ANSWERED")))
      (user-error "Target must be a QUESTION or ANSWERED entry tagged question"))
    (let* ((child (orgx--entry-find-child "Response"))
           (current (if child (plist-get (orgx-entry-get child) :body) "")))
      (if (and (equal (org-get-todo-state) "ANSWERED")
               (equal current (string-trim response)))
          (list :requested_state "ANSWERED" :blocked :json-false :response current)
        (unless (equal expected-response current)
          (signal 'orgx-entry-error (list "Expected response does not match" "conflict")))
        (atomic-change-group
          (setq child (or child (orgx--entry-ensure-child "Response")))
          (orgx-entry-edit current response nil nil child)
          (let ((result (orgx-entry-set-todo "ANSWERED" nil log-note)))
            (unless (eq t (plist-get result :logged))
              (orgx-entry-log-note
               (if (eq t (plist-get result :blocked))
                   (concat "Resolution blocked: " log-note) log-note)))
            (append result (list :response (string-trim response)
                                 :partial_failure (plist-get result :blocked)))))))))

(provide 'orgx)
;;; orgx.el ends here
