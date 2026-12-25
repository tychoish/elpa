;;; magit-dash-pr-status-org.el --- Sync open PR status to an Org file -*- lexical-binding: t -*-

;; Author: tycho garen
;; Maintainer: tychoish
;; Version: 0.1
;; Keywords: vc, tools, magit, github, org
;; URL: https://github.com/tychoish/dot-emacs

;; This file is not part of GNU Emacs

;;; Commentary:

;; Synchronizes pull request status collected by `magit-dash-pr-status'
;; into an Org file (summary table, task headings, STEP and LAST_SEEN
;; properties, and activity action items).
;;
;; Provides:
;;   M-x magit-dash-pr-status-sync (runs asynchronously by default)
;;   M-x magit-dash-pr-status-start-timer
;;   M-x magit-dash-pr-status-stop-timer

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'org)
(require 'org-table)
(require 'subr-x)
(require 'logx)
(require 'magit-dash-pr)
(require 'magit-dash-pr-status)
(require 'orgx nil t)

(defvar org-directory)
(defvar dashux-mode)
(defvar dashux--current)
(declare-function dashux-state-clauses "dashux")
(declare-function magit-dash-pr--read-scope "magit-dash-pr")
(declare-function magit-dash-pr--view-state "magit-dash-pr")

(defgroup magit-dash-pr-status-org nil
  "Org synchronizer for open PR status."
  :group 'magit-dash-pr-status
  :prefix "magit-dash-pr-status-")

(defcustom magit-dash-pr-status-file
  (expand-file-name "ghprs.org"
                    (if (boundp 'org-directory) org-directory "~/org"))
  "Org file kept in sync with the open PR list by `magit-dash-pr-status-sync'."
  :type 'file
  :group 'magit-dash-pr-status-org)

(defcustom magit-dash-pr-status-repo-files nil
  "Alist of (SLUG . FILE) routing a repository's PRs to its own Org file.
Repositories not listed use `magit-dash-pr-status-file'.  Every file must
also be allowed by orgx (`org-agenda-files', `denote-directory' or
`orgx-bulk-mcp-allowed-files') for the agent to annotate it.  Tasks
already written to another file are left there when a repository is
added to this list."
  :type '(alist :key-type (string :tag "owner/name") :value-type file)
  :group 'magit-dash-pr-status-org)

(defcustom magit-dash-pr-status-timer-interval 3600
  "Seconds between automatic `magit-dash-pr-status-sync' runs."
  :type 'natnum
  :group 'magit-dash-pr-status-org)

(defcustom magit-dash-pr-status-ci-preflight
  '(("casaphq/go-monorepo" :dir "~/src/go-monorepo"))
  "Repositories whose failing CI is downloaded for fix-ci action items.
An alist of (SLUG . PLIST) where `:dir' is the local checkout where
CI logs and triage artifacts are saved.
Repositories not listed get a fix-ci action without downloaded logs."
  :type '(alist :key-type string :value-type plist)
  :group 'magit-dash-pr-status-org)

(defcustom magit-dash-pr-status-preflight-function nil
  "Optional function called as (FUNC CTX CALLBACK) to fetch CI logs for preflights."
  :type '(choice (const :tag "None" nil) function)
  :group 'magit-dash-pr-status-org)

(defcustom magit-dash-pr-status-failure-warn-threshold 3
  "Consecutive collection failures after which a warning replaces a message."
  :type 'natnum
  :group 'magit-dash-pr-status-org)

(defvar magit-dash-pr-status-org--fingerprint nil
  "Fingerprint of the PR set last synced to the Org file (in memory only).")

(defvar magit-dash-pr-status-org--file-fingerprints (make-hash-table :test #'equal)
  "Map expanded file name to the fingerprint of the PRs last synced to it.")

(defvar magit-dash-pr-status-org--last-count 0
  "Number of PRs in the last committed sync (in memory only).")

(defvar magit-dash-pr-status-org--failures 0
  "Consecutive PR collection failures in `magit-dash-pr-status-sync'.")

(defvar magit-dash-pr-status-org--timer nil
  "Timer driving periodic PR status sync, or nil when stopped.")

(defvar magit-dash-pr-status-org--syncing nil
  "Non-nil while an asynchronous sync is in progress.")

(defvar magit-dash-pr-status-org--preflight-requests nil
  "Preflight requests (REPO NUMBER FINGERPRINT) collected during a sync.")

(defvar magit-dash-pr-status-org--preflight-procs (make-hash-table :test #'equal)
  "Map \"repo#number\" to t while a preflight of that PR is running.")

(defvar magit-dash-pr-status-org--current-file nil
  "Expanded file path currently being synced by `--edit-file'.")

;;;; String & Org Sanitization Helpers

;;;###autoload
(defun magit-dash-pr-status-file-for (slug)
  "Return the Org file tracking the PRs of repository SLUG.
SLUG is an owner/name string; nil and unlisted repositories use
`magit-dash-pr-status-file'.  Relative entries in
`magit-dash-pr-status-repo-files' resolve against the directory of
`magit-dash-pr-status-file'."
  (if-let* ((entry (cdr (assoc slug magit-dash-pr-status-repo-files))))
      (expand-file-name
       entry
       (file-name-directory (expand-file-name magit-dash-pr-status-file)))
    magit-dash-pr-status-file))

(defun magit-dash-pr-status-org--active-file ()
  "Return the expanded file path for the current buffer, or nil."
  (when-let* ((f (or magit-dash-pr-status-org--current-file
                     (buffer-file-name (buffer-base-buffer)))))
    (expand-file-name f)))

(defun magit-dash-pr-status-org--file-routed-repos (&optional file)
  "Return repo slugs routed exclusively to FILE."
  (when-let* ((target (or (and file (expand-file-name file))
                          (magit-dash-pr-status-org--active-file))))
    (let ((global (expand-file-name magit-dash-pr-status-file)))
      (unless (equal target global)
        (delq nil
              (mapcar (lambda (entry)
                        (when (equal (expand-file-name
                                      (magit-dash-pr-status-file-for (car entry)))
                                     target)
                          (car entry)))
                      magit-dash-pr-status-repo-files))))))

(defun magit-dash-pr-status-org--pr-label (repo number &optional file)
  "Format the link label for REPO and NUMBER in FILE.
Collapses REPO when FILE is a dedicated per-repo file, and collapses the
owner prefix when every repo routed to FILE shares one owner."
  (let* ((routed (magit-dash-pr-status-org--file-routed-repos file))
         (owners (when routed
                   (delete-dups
                    (delq nil
                          (mapcar (lambda (s)
                                    (when (string-match "\\`\\([^/]+\\)/" s)
                                      (match-string 1 s)))
                                  routed))))))
    (cond
     ((string-empty-p repo) (format "#%s" number))
     ((and (= (length routed) 1) (equal (car routed) repo))
      (format "#%s" number))
     ((and (= (length owners) 1) (member repo routed)
           (string-match "\\`[^/]+/\\(.+\\)\\'" repo))
      (format "%s#%s" (match-string 1 repo) number))
     (t (format "%s#%s" repo number)))))

(defun magit-dash-pr-status-org--pr-field (pr key)
  "Return tracking KEY of PR."
  (plist-get (plist-get pr :tracking) key))

(defun magit-dash-pr-status-org--pr-step (pr)
  "Return the STEP string (the bucket name) for PR."
  (magit-dash-pr-status-org--line (or (plist-get pr :bucket) "unknown")))

(defun magit-dash-pr-status-org--line (value)
  "Return VALUE as a single-line string safe to embed in Org.
Control characters (including newlines) collapse to single spaces."
  (string-trim
   (replace-regexp-in-string "[[:cntrl:]]+" " "
                             (format "%s" (if (null value) "" value)))))

(defconst magit-dash-pr-status-org--bucket-tags
  '("fix_ci" "threads" "reviews" "blocked" "ready" "unknown")
  "Org tags managed by `magit-dash-pr-status-org' for PR buckets.")

(defun magit-dash-pr-status-org--bucket-tag (pr)
  "Return the sanitized Org tag string for PR's bucket."
  (replace-regexp-in-string
   "[^[:alnum:]_@#%]+" "_"
   (magit-dash-pr-status-org--pr-step pr)))

(defun magit-dash-pr-status-org--pr-overview (pr)
  "Return a high-level status overview string for PR, or nil."
  (let* ((failing (length (magit-dash-pr-status-org--failing-alist pr)))
         (threads (or (plist-get pr :threads-open) 0))
         (changes (or (plist-get pr :changes-requested) 0))
         (missing (- (or (plist-get pr :required) 1)
                     (or (plist-get pr :approvals) 0)))
         (merge-state (plist-get pr :merge-state))
         parts)
    (when (> failing 0)
      (push (format "fix %s" (magit-dash-pr-status-org--plural failing "task"))
            parts))
    (when (> threads 0)
      (push (magit-dash-pr-status-org--plural threads "open comment") parts))
    (if parts
        (mapconcat #'identity (nreverse parts) "; ")
      (cond
       ((equal merge-state "DIRTY") "merge conflicts")
       ((> changes 0) "changes requested")
       ((> missing 0)
        (format "needs %s" (magit-dash-pr-status-org--plural missing "review")))
       ((equal merge-state "BEHIND") "behind base")
       ((plist-get pr :draft) "draft")
       ((eq (plist-get pr :bucket) 'ready) "ready to merge")))))

(defun magit-dash-pr-status-org--pr-heading-text (pr &optional prefix-len file)
  "Return the sanitized task heading text for PR (no stars, keyword, or tags).
Includes `[/]' statistics cookie, `[[URL][LABEL]]' (collapsed per FILE via
`magit-dash-pr-status-org--pr-label'), TITLE (switching to BRANCH when
the visible heading line would exceed 80 columns), and a parenthetical
high-level overview.  PREFIX-LEN is the width of stars and TODO keyword."
  (let* ((repo (magit-dash-pr-status-org--line (plist-get pr :repo)))
         (num (magit-dash-pr-status-org--line (plist-get pr :number)))
         (label (magit-dash-pr-status-org--pr-label repo num file))
         (url (magit-dash-pr-status-org--line (plist-get pr :url)))
         (link (if (string-empty-p url)
                   label
                 (magit-dash-pr-status-org--org-link url label)))
         (title (magit-dash-pr-status-org--line (plist-get pr :title)))
         (branch (magit-dash-pr-status-org--line (plist-get pr :branch)))
         (overview (magit-dash-pr-status-org--pr-overview pr))
         (overview-suffix (if (and overview (not (string-empty-p overview)))
                              (format " (%s)" overview)
                            ""))
         (has-failing (not (null (magit-dash-pr-status-org--failing-alist pr))))
         (tag-len (+ 3 (length (magit-dash-pr-status-org--bucket-tag pr))
                     (if has-failing 5 0)))
         ;; Account for "[0/0] " (6 chars) before the link.
         (visible-title-len (+ (or prefix-len 8)
                               6
                               (length label)
                               (if (string-empty-p title) 0 (1+ (length title)))
                               (length overview-suffix)
                               tag-len))
         (summary (cond
                   ((string-empty-p title) branch)
                   ((and (not (string-empty-p branch))
                         (> visible-title-len 80))
                    branch)
                   (t title)))
         ;; A trailing :word: would be parsed as heading tags.
         (clean (string-trim-right
                 (replace-regexp-in-string
                  "[ \t]+:[[:alnum:]_@#%:]+:\\'" "" summary))))
    (concat "[/] "
            (if (string-empty-p clean)
                link
              (format "%s %s" link clean))
            overview-suffix)))

(defun magit-dash-pr-status-org--body-line (value)
  "Return VALUE as a safe Org list item line, or nil if empty.
The line has no trailing newline."
  (let ((l (magit-dash-pr-status-org--line value)))
    (unless (string-empty-p l) (concat "- " l))))

(defun magit-dash-pr-status-org--cell (value)
  "Return VALUE formatted as a single-line Org table cell string."
  (replace-regexp-in-string "|" "/" (magit-dash-pr-status-org--line value)))

(defun magit-dash-pr-status-org--find-heading (title)
  "Return position of the level-1 heading titled TITLE, or nil.
Tolerates a TODO keyword, priority cookie and tags, and ignores
text inside example/src/export/comment blocks."
  (org-with-wide-buffer
   (goto-char (point-min))
   (let ((re (concat "^\\* +\\(?:[A-Z]+ +\\)?\\(?:\\[#[A-Z0-9]+\\] +\\)?"
                     (regexp-quote title)
                     "\\(?:[ \t]+:[[:alnum:]_@#%:]+:\\)?[ \t]*$"))
         found)
     (while (and (not found) (re-search-forward re nil t))
       (unless (org-in-block-p '("example" "src" "export" "comment"
                                 "verse" "quote" "center"))
         (setq found (line-beginning-position))))
     found)))

(defun magit-dash-pr-status-org--find-group-heading ()
  "Return position of the level-1 PR group container heading, or nil."
  (or (org-with-wide-buffer
       (goto-char (point-min))
       (let (found)
         (while (and (not found) (re-search-forward "^\\* " nil t))
           (when (equal (org-entry-get nil "ROLE") "pr-group")
             (setq found (line-beginning-position))))
         found))
      (magit-dash-pr-status-org--find-heading "Tasks")))

(defun magit-dash-pr-status-org--ensure-skeleton ()
  "Ensure the Org buffer has title, category, filetags, Summary and Group."
  (org-with-wide-buffer
   (when (zerop (buffer-size))
     (let* ((file (magit-dash-pr-status-org--active-file))
            (cat (if file (file-name-base file) "ghprs")))
       (insert (format "#+title: Open PR status\n#+category: %s\n#+filetags: :agent:prs:\n\n"
                       cat))))
   (unless (magit-dash-pr-status-org--find-heading "Summary")
     (goto-char (point-max))
     (unless (or (bobp) (bolp)) (insert "\n"))
     (insert "* Summary\n"))
   (let ((group (magit-dash-pr-status-org--find-group-heading)))
     (unless group
       (goto-char (point-max))
       (unless (or (bobp) (bolp)) (insert "\n"))
       (setq group (point))
       (insert (format "* %s[/] Open PRs :GROUP:\n"
                       (if-let* ((kw (magit-dash-pr-status-org--open-keyword)))
                           (concat kw " ")
                         ""))))
     (org-with-point-at group
       (unless (equal (org-entry-get nil "ROLE") "pr-group")
         (magit-dash-pr-status-org--set-prop "ROLE" "pr-group" group))
       (let ((tags (org-get-tags nil t)))
         (unless (member "GROUP" tags)
           (org-set-tags (append tags (list "GROUP")))))))))

(defun magit-dash-pr-status-org--pr-key (repo pr)
  "Return normalized deduplication key (REPO-LOWER . PR-STR) for REPO and PR."
  (when (and repo pr)
    (let ((r (downcase (string-trim (format "%s" repo))))
          (n (string-trim (format "%s" pr))))
      (when (and (not (string-empty-p r)) (not (string-empty-p n)))
        (cons r n)))))

(defun magit-dash-pr-status-org--key-from-url (url)
  "Extract normalized (REPO-LOWER . PR-STR) from GitHub PR URL, or nil."
  (when (and (stringp url)
             (string-match "\\`https?://[^/]+/\\([^/]+/[^/]+\\)/pull/\\([0-9]+\\)\\(?:/?\\|#.*\\|\\?.*\\)\\'" url))
    (magit-dash-pr-status-org--pr-key (match-string 1 url) (match-string 2 url))))

(defun magit-dash-pr-status-org--task-entries ()
  "Return an alist ((REPO . PR) . MARKER) of PR task entries.
Matches entries with REPO and PR properties, or non-child entries with a
GitHub PR URL property.  Excludes archived subtrees."
  (let (res)
    (org-with-wide-buffer
     (org-map-entries
      (lambda ()
        (let* ((repo (org-entry-get nil "REPO"))
               (pr (org-entry-get nil "PR"))
               (is-child (or (org-entry-get nil "ACTION")
                             (org-entry-get nil "CHECK")))
               (key (or (magit-dash-pr-status-org--pr-key repo pr)
                        (and (not is-child)
                             (magit-dash-pr-status-org--key-from-url
                              (org-entry-get nil "URL"))))))
          (when key
            (push (cons (cons (or repo (car key)) (or pr (cdr key)))
                        (copy-marker (point) t))
                  res))))
      t nil 'archive))
    (nreverse res)))

(defun magit-dash-pr-status-org--merge-duplicate (source target entries)
  "Move the subtree at SOURCE into the archived history under TARGET.
ENTRIES contains the task markers that may be invalidated by the move."
  (let* ((start (marker-position source))
         (end (org-with-point-at source (org-end-of-subtree t t) (point)))
         (subtree (buffer-substring-no-properties start end))
         (moved (seq-filter (lambda (entry)
                              (let ((pos (marker-position (cdr entry))))
                                (and pos (<= start pos) (< pos end))))
                            entries)))
    (atomic-change-group
      (delete-region start end)
      (org-with-point-at target
        (let* ((level (org-current-level))
               (history (cdr (assoc "duplicate-pr-history"
                                    (magit-dash-pr-status-org--direct-children-with-prop
                                     target "ROLE")))))
          (if history
              (progn
                (goto-char history)
                (set-marker history nil))
            (org-end-of-subtree t t)
            (unless (bolp) (insert "\n"))
            (insert (make-string (1+ level) ?*) " Duplicate PR task history\n")
            (forward-line -1)
            (org-set-tags (list org-archive-tag))
            (org-entry-put nil "ROLE" "duplicate-pr-history"))
          (org-end-of-subtree t t)
          (unless (bolp) (insert "\n"))
          (org-paste-subtree (+ level 2) subtree t))))
    (dolist (entry moved)
      (set-marker (cdr entry) nil))))

(defun magit-dash-pr-status-org--outer-duplicate-p (entry group)
  "Return non-nil if ENTRY is not inside another task from GROUP."
  (org-with-point-at (cdr entry)
    (let ((ancestor nil))
      (while (and (not ancestor) (org-up-heading-safe))
        (setq ancestor
              (seq-some (lambda (other)
                          (eql (marker-position (cdr other)) (point)))
                        group)))
      (not ancestor))))

(defun magit-dash-pr-status-org--dedupe-entries (entries)
  "Group ENTRIES by normalized key, merging duplicates into task history.
Returns an alist ((NORM-KEY . CANONICAL-ENTRY) ...), preferring an open
heading among the outermost tasks with the same key."
  (let ((groups (make-hash-table :test #'equal))
        (order nil)
        (merged 0)
        (result nil))
    (dolist (entry entries)
      (let ((norm (magit-dash-pr-status-org--pr-key (caar entry) (cdar entry))))
        (when norm
          (unless (map-elt groups norm)
            (push norm order))
          (push entry (map-elt groups norm)))))
    (dolist (norm (nreverse order))
      (let* ((group (seq-filter (lambda (entry) (marker-buffer (cdr entry)))
                                (nreverse (map-elt groups norm))))
             (outer (seq-filter (lambda (entry)
                                  (magit-dash-pr-status-org--outer-duplicate-p entry group))
                                group))
             (canonical (or (seq-find (lambda (entry)
                                        (magit-dash-pr-status-org--task-open-p (cdr entry)))
                                      outer)
                            (car outer))))
        (when canonical
          (dolist (entry group)
            (when (and (not (eq entry canonical)) (marker-buffer (cdr entry)))
              (magit-dash-pr-status-org--merge-duplicate (cdr entry) (cdr canonical) entries)
              (cl-incf merged)))
          (push (cons norm canonical) result))))
    (when (> merged 0)
      (logx-info :cat 'magit-dash.pr
                 :msg (format "magit-dash: merged %d duplicate PR task heading(s) into history" merged)
                 :count merged))
    (seq-filter (lambda (pair) (marker-buffer (cddr pair))) (nreverse result))))

(defun magit-dash-pr-status-org--set-prop (prop value pos)
  "Set PROP to single-line VALUE on the entry at POS."
  (let ((value (magit-dash-pr-status-org--line value)))
    (if (fboundp 'orgx-entry-set-property)
        (orgx-entry-set-property prop value pos)
      (org-with-point-at pos (org-entry-put nil prop value)))))

(defun magit-dash-pr-status-org--read-summary-rows (start end)
  "Return existing Summary table data rows between START and END."
  (save-excursion
    (goto-char start)
    (when (re-search-forward "^|" end t)
      (goto-char (line-beginning-position))
      (let ((table (org-table-to-lisp)))
        (seq-filter #'listp (cdr (memq 'hline table)))))))

(defun magit-dash-pr-status-org--pr-summary-row (pr)
  "Format PR plist into a list of Summary table cell strings."
  (mapcar
   #'magit-dash-pr-status-org--cell
   (list (plist-get pr :number)
         (plist-get pr :repo)
         (plist-get pr :branch)
         (or (plist-get pr :approvals) 0)
         (length (magit-dash-pr-status-org--pr-field pr :failing-checks))
         (or (plist-get pr :threads-open) 0)
         (plist-get pr :bucket))))

(defun magit-dash-pr-status-org--write-summary (prs &optional partial-p closed-keys)
  "Replace the body of the Summary section with a refresh line and table of PRS.
When PARTIAL-P is non-nil, existing rows whose (REPO . PR) is neither in
PRS nor in CLOSED-KEYS are preserved alongside PRS."
  (org-with-wide-buffer
   (goto-char (magit-dash-pr-status-org--find-heading "Summary"))
   (forward-line 1)
   (unless (bolp) (insert "\n"))
   (let* ((start (point))
          (end (save-excursion
                 (cond ((looking-at org-outline-regexp-bol) (point))
                       ((outline-next-heading) (point))
                       (t (point-max)))))
          (existing (when partial-p
                      (magit-dash-pr-status-org--read-summary-rows start end)))
          (pr-keys (mapcar (lambda (pr)
                             (cons (magit-dash-pr-status-org--line (plist-get pr :repo))
                                   (magit-dash-pr-status-org--line (plist-get pr :number))))
                           prs))
          (kept (seq-filter
                 (lambda (row)
                   (let ((key (cons (magit-dash-pr-status-org--line (nth 1 row))
                                    (magit-dash-pr-status-org--line (nth 0 row)))))
                     (and (not (member key pr-keys))
                          (not (member key closed-keys)))))
                 existing))
          (rows (append kept (mapcar #'magit-dash-pr-status-org--pr-summary-row prs))))
     (delete-region start end)
     (insert (format "Last refreshed: %s\n\n" (format-time-string "[%F %a %R]")))
     (let ((table-start (point)))
       (insert "| PR | Repo | Branch | Approvals | CI failing | Unresolved | Bucket |\n|-\n")
       (dolist (row rows)
         (insert (format "| %s |\n"
                         (mapconcat #'magit-dash-pr-status-org--cell row " | "))))
       (save-excursion (goto-char table-start) (org-table-align)))
     (insert "\n"))))

(defun magit-dash-pr-status-org--open-keyword ()
  "Return the keyword for an open task, or nil when none is defined."
  (if (member "TODO" org-not-done-keywords)
      "TODO"
    (car org-not-done-keywords)))

(defun magit-dash-pr-status-org--set-todo (marker state)
  "Set the TODO state of the entry at MARKER to STATE (\"\" clears it)."
  (let ((org-log-done nil)
        (org-todo-log-states nil)
        (org-enforce-todo-dependencies nil)
        (org-enforce-todo-checkbox-dependencies nil)
        (org-after-todo-state-change-hook nil)
        (org-blocker-hook nil))
    (cl-letf (((symbol-function 'org-add-log-setup) #'ignore)
              ((symbol-function 'org-add-log-note) #'ignore))
      (org-with-point-at marker
        (org-back-to-heading t)
        (org-todo (if (string-empty-p state) 'none state))))))

(defun magit-dash-pr-status-org--failing-alist (pr)
  "Return ((NAME . URL-or-nil) ...) of the failing checks of PR, sorted by name."
  (let ((full (plist-get pr :failing))
        (names (magit-dash-pr-status-org--pr-field pr :failing-checks)))
    (sort (if full
              (mapcar (lambda (f) (if (consp f) (cons (car f) (cdr f)) (cons f nil)))
                      full)
            (mapcar (lambda (n) (cons n nil)) names))
          (lambda (a b) (string< (car a) (car b))))))

(defun magit-dash-pr-status-org--plural (n word)
  "Return \"N WORD\" with WORD pluralised with an s unless N is 1."
  (format "%d %s%s" n word (if (= n 1) "" "s")))

(defun magit-dash-pr-status-org--pr-actions (pr)
  "Return the outstanding checklist actions of PR as a list of (KIND TEXT)."
  (let* ((failing (magit-dash-pr-status-org--failing-alist pr))
         (koalaty (seq-filter (lambda (f) (string-match-p "koalaty" (car f))) failing))
         (tests (seq-remove (lambda (f) (member f koalaty)) failing))
         (threads (or (plist-get pr :threads-open) 0))
         (changes (or (plist-get pr :changes-requested) 0))
         (missing (- (or (plist-get pr :required) 1) (or (plist-get pr :approvals) 0)))
         (base (or (plist-get pr :base) "base"))
         (merge-state (plist-get pr :merge-state))
         acts)
    (when tests
      (push (list 'fix-ci
                  (format "fix %s"
                          (magit-dash-pr-status-org--plural
                           (length tests) "failing CI check")))
            acts))
    (when koalaty
      (push '(koalaty "raise koalaty rating") acts))
    (when (equal merge-state "DIRTY")
      (push (list 'conflicts (format "fix merge conflicts with %s" base)) acts))
    (when (equal merge-state "BEHIND")
      (push (list 'behind (format "update branch from %s" base)) acts))
    (when (> threads 0)
      (push (list 'threads (format "respond to %s"
                                   (magit-dash-pr-status-org--plural
                                    threads "open review thread")))
            acts))
    (when (> changes 0)
      (push (list 'changes (format "address changes requested by %s"
                                   (magit-dash-pr-status-org--plural
                                    changes "reviewer")))
            acts))
    (when (> missing 0)
      (push (list 'reviews (format "find %s" (magit-dash-pr-status-org--plural
                                              missing "more review")))
            acts))
    (when (plist-get pr :draft)
      (push '(draft "mark ready for review") acts))
    (when (eq (plist-get pr :bucket) 'ready)
      (push '(merge "merge") acts))
    (nreverse acts)))

(defconst magit-dash-pr-status-org--action-checkbox-patterns
  '((fix-ci . "\\`fix [0-9]+ failing CI checks?\\'\\|\\`fix failing tests:")
    (koalaty . "\\`raise koalaty rating\\'")
    (conflicts . "\\`fix merge conflicts with ")
    (behind . "\\`update branch from ")
    (threads . "\\`respond to [0-9]+ open review threads?\\'")
    (changes . "\\`address changes requested by ")
    (reviews . "\\`find [0-9]+ more reviews?\\'")
    (draft . "\\`mark ready for review\\'")
    (merge . "\\`merge\\'"))
  "Alist mapping checklist action KIND symbols to text regexps.")

(defun magit-dash-pr-status-org--checkbox-kind (text)
  "Return the managed action KIND symbol matching checkbox TEXT, or nil."
  (car (seq-find (lambda (entry) (string-match-p (cdr entry) text))
                 magit-dash-pr-status-org--action-checkbox-patterns)))

(defun magit-dash-pr-status-org--task-open-p (marker)
  "Return non-nil when the task at MARKER is open (not in a done state)."
  (let ((state (org-with-point-at marker (org-get-todo-state))))
    (if state
        (member state org-not-done-keywords)
      (null org-not-done-keywords))))

(defun magit-dash-pr-status-org--normalize-cookies (text)
  "Normalize `[N/M]' statistics cookies in TEXT to `[/]' for comparison."
  (replace-regexp-in-string "\\[[0-9]+/[0-9]+\\]" "[/]" text t t))

(defun magit-dash-pr-status-org--set-heading-text (marker text)
  "Replace the heading text of the entry at MARKER with TEXT."
  (org-with-point-at marker
    (org-back-to-heading t)
    (when (looking-at org-complex-heading-regexp)
      (unless (equal (magit-dash-pr-status-org--normalize-cookies (match-string 4))
                     (magit-dash-pr-status-org--normalize-cookies text))
        (replace-match text t t nil 4)))))

(defun magit-dash-pr-status-org--direct-children-with-prop (marker prop)
  "Return ((VAL . CHILD-MARKER) ...) for direct children of MARKER with PROP."
  (org-with-point-at marker
    (org-back-to-heading t)
    (let ((level (org-current-level))
          (end (save-excursion (org-end-of-subtree t t) (point)))
          res)
      (save-excursion
        (while (and (outline-next-heading) (< (point) end))
          (when-let* (((= (org-current-level) (1+ level)))
                      (val (org-entry-get nil prop)))
            (push (cons val (copy-marker (point) t)) res))))
      (nreverse res))))

(defun magit-dash-pr-status-org--action-children (marker)
  "Return ((KIND . MARKER) ...) of legacy ACTION items under MARKER."
  (magit-dash-pr-status-org--direct-children-with-prop marker "ACTION"))

(defun magit-dash-pr-status-org--check-children (marker)
  "Return ((NAME . MARKER) ...) of failing-check subtasks under MARKER."
  (magit-dash-pr-status-org--direct-children-with-prop marker "CHECK"))

(defun magit-dash-pr-status-org--append-child-task (marker text prop val)
  "Insert an open child task with TEXT and PROP set to VAL under MARKER."
  (org-with-point-at marker
    (org-back-to-heading t)
    (let ((stars (make-string (1+ (org-current-level)) ?*))
          (kw (magit-dash-pr-status-org--open-keyword))
          start)
      (org-end-of-subtree t t)
      (unless (bolp) (insert "\n"))
      (setq start (point))
      (insert (format "%s %s%s\n:PROPERTIES:\n:%s: %s\n:END:\n"
                      stars (if kw (concat kw " ") "") text prop
                      (magit-dash-pr-status-org--line val)))
      (copy-marker start t))))

(defun magit-dash-pr-status-org--set-body-line (marker prefix text)
  "Set the body line \"- PREFIX: TEXT\" of the entry at MARKER."
  (org-with-point-at marker
    (org-back-to-heading t)
    (let* ((end (save-excursion (outline-next-heading) (point)))
           (re (format "^- %s:.*\n" (regexp-quote prefix)))
           (line (and text (format "- %s: %s\n" prefix text))))
      (if (save-excursion (re-search-forward re end t))
          (replace-match (or line "") t t)
        (when line
          (org-end-of-meta-data nil)
          (insert line))))))

(defun magit-dash-pr-status-org--ci-fingerprint (failing)
  "Return a fingerprint of the failing-check alist FAILING."
  (md5 (mapconcat (lambda (f) (format "%s %s" (car f) (or (cdr f) ""))) failing "\n")))

(defun magit-dash-pr-status-org--ci-run-id (failing)
  "Return the GitHub Actions run id found in the URLs of FAILING, or nil."
  (seq-some (lambda (f)
              (and (cdr f) (string-match "/runs/\\([0-9]+\\)" (cdr f))
                   (match-string 1 (cdr f))))
            failing))

(defun magit-dash-pr-status-org--preflight-config (pr)
  "Return the preflight plist configured for the repository of PR, or nil."
  (cdr (assoc (plist-get pr :repo) magit-dash-pr-status-ci-preflight)))

(defun magit-dash-pr-status-org--org-link (target label)
  "Return an Org link to TARGET described by LABEL, or LABEL without TARGET."
  (if target
      (format "[[%s][%s]]" target (replace-regexp-in-string "[][]" "" label))
    label))

(defun magit-dash-pr-status-org--sync-ci-action (marker pr failing)
  "Refresh CI fingerprint, run id, staleness, and preflight on PR entry MARKER."
  (let* ((fp (magit-dash-pr-status-org--ci-fingerprint failing))
         (old (org-with-point-at marker (org-entry-get nil "CI_FINGERPRINT")))
         (fetched (org-with-point-at marker (org-entry-get nil "LOGS_FETCHED")))
         (logged (org-with-point-at marker (org-entry-get nil "LOGS_FINGERPRINT")))
         (run-id (magit-dash-pr-status-org--ci-run-id failing))
         (number (plist-get pr :number)))
    (magit-dash-pr-status-org--set-prop "CI_FINGERPRINT" fp marker)
    (when run-id (magit-dash-pr-status-org--set-prop "RUN_ID" run-id marker))
    (let ((stale (and fetched (not (equal logged fp)))))
      (when (and fetched old (not (equal old fp)) (not stale))
        (setq stale t))
      (if stale
          (magit-dash-pr-status-org--set-prop "STALE" "t" marker)
        (org-with-point-at marker (org-entry-delete nil "STALE")))
      (when (and (or stale (not fetched)) run-id
                 (magit-dash-pr-status-org--preflight-config pr))
        (push (list (plist-get pr :repo) number fp run-id (plist-get pr :branch))
              magit-dash-pr-status-org--preflight-requests)))))

(defun magit-dash-pr-status-org--sync-checklists (marker actions)
  "Reconcile managed checklist ACTIONS (`- [ ]' / `- [X]') in MARKER's body."
  (org-with-point-at marker
    (org-back-to-heading t)
    (let ((body-start (save-excursion (org-end-of-meta-data nil) (point)))
          (body-end (copy-marker (save-excursion
                                   (or (outline-next-heading) (point-max)))
                                 t))
          (present nil))
      (unwind-protect
          (progn
            (save-excursion
              (goto-char body-start)
              (while (re-search-forward "^- \\[\\([ X-]\\)\\] \\(.+\\)$" body-end t)
                (let* ((state (match-string 1))
                       (text (match-string 2))
                       (kind (magit-dash-pr-status-org--checkbox-kind text)))
                  (when kind
                    (push kind present)
                    (if-let* ((act (assq kind actions)))
                        (replace-match
                         (format "- [ ] %s"
                                 (magit-dash-pr-status-org--line (cadr act)))
                         t t)
                      (unless (equal state "X")
                        (replace-match "X" t t nil 1)))))))
            (save-excursion
              (goto-char body-end)
              (dolist (act actions)
                (unless (memq (car act) present)
                  (unless (bolp) (insert "\n"))
                  (insert (format "- [ ] %s\n"
                                  (magit-dash-pr-status-org--line (cadr act))))))))
        (set-marker body-end nil)))))

(defun magit-dash-pr-status-org--sync-check-subtasks (marker failing)
  "Reconcile individual failing CI check subtasks under MARKER.
Returns non-nil when FAILING has at least one entry."
  (let ((existing (magit-dash-pr-status-org--check-children marker))
        (seen nil))
    (unwind-protect
        (progn
          (dolist (f failing)
            (let* ((name (magit-dash-pr-status-org--line (car f)))
                   (text (magit-dash-pr-status-org--org-link (cdr f) name))
                   (hit (assoc name existing)))
              (push name seen)
              (if hit
                  (let ((m (cdr hit)))
                    (magit-dash-pr-status-org--set-heading-text m text)
                    (unless (magit-dash-pr-status-org--task-open-p m)
                      (magit-dash-pr-status-org--set-todo
                       m (or (magit-dash-pr-status-org--open-keyword) ""))
                      (org-with-point-at m (org-entry-delete nil "CLOSED"))))
                (set-marker
                 (magit-dash-pr-status-org--append-child-task marker text "CHECK" name)
                 nil))))
          (dolist (e existing)
            (when (and (not (member (car e) seen))
                       (magit-dash-pr-status-org--task-open-p (cdr e)))
              (magit-dash-pr-status-org--close-task (cdr e))))
          (not (null failing)))
      (dolist (e existing) (set-marker (cdr e) nil)))))

(defun magit-dash-pr-status-org--sync-actions (marker pr)
  "Reconcile checklists, CI metadata, and check subtasks of PR at MARKER."
  (let ((actions (magit-dash-pr-status-org--pr-actions pr))
        (failing (magit-dash-pr-status-org--failing-alist pr)))
    (magit-dash-pr-status-org--set-prop "COOKIE_DATA" "checkbox" marker)
    (magit-dash-pr-status-org--sync-checklists marker actions)
    ;; Close any legacy `:ACTION:' child headings from prior versions.
    (dolist (c (magit-dash-pr-status-org--action-children marker))
      (when (magit-dash-pr-status-org--task-open-p (cdr c))
        (magit-dash-pr-status-org--close-task (cdr c)))
      (set-marker (cdr c) nil))
    (if failing
        (magit-dash-pr-status-org--sync-ci-action marker pr failing)
      (org-with-point-at marker (org-entry-delete nil "STALE")))
    (magit-dash-pr-status-org--sync-check-subtasks marker failing)))

(defun magit-dash-pr-status-org--sync-bucket-tag (marker pr &optional has-epic)
  "Ensure MARKER carries PR's bucket tag (and `:EPIC:' iff HAS-EPIC)."
  (let ((tag (magit-dash-pr-status-org--bucket-tag pr))
        (managed (cons "EPIC" magit-dash-pr-status-org--bucket-tags)))
    (org-with-point-at marker
      (org-back-to-heading t)
      (let* ((current (org-get-tags nil t))
             (kept (seq-remove (lambda (tg) (member tg managed)) current))
             (next (append kept (list tag))))
        (when (and has-epic (not (member "EPIC" next)))
          (setq next (append next (list "EPIC"))))
        (setq next (delete-dups next))
        (unless (equal current next)
          (org-set-tags next))))))

(defun magit-dash-pr-status-org--append-task (pr &optional scope)
  "Append a new task entry for PR under the PR group heading, with checklists.
SCOPE, when `me-reviews', tags the task so `@me' syncs leave it open."
  (org-with-wide-buffer
   (goto-char (magit-dash-pr-status-org--find-group-heading))
   (let* ((stars (make-string (1+ (org-current-level)) ?*))
          (kw (magit-dash-pr-status-org--open-keyword))
          (prefix (format "%s %s" stars (if kw (concat kw " ") "")))
          (l #'magit-dash-pr-status-org--line)
          (author (plist-get pr :author))
          (has-checks (not (null (magit-dash-pr-status-org--failing-alist pr))))
          start)
     (org-end-of-subtree t t)
     (unless (bolp) (insert "\n"))
     (setq start (copy-marker (point)))
     (insert
      (format "%s%s\n:PROPERTIES:\n:REPO: %s\n:PR: %s\n:STEP: %s\n:LAST_SEEN: %s\n:BRANCH: %s\n:URL: %s\n:COOKIE_DATA: checkbox\n%s%s:END:\n%s"
              prefix
              (magit-dash-pr-status-org--pr-heading-text pr (length prefix))
              (funcall l (plist-get pr :repo)) (funcall l (plist-get pr :number))
              (magit-dash-pr-status-org--pr-step pr)
              (funcall l (magit-dash-pr-status-org--pr-field pr :last-seen))
              (funcall l (plist-get pr :branch)) (funcall l (plist-get pr :url))
              (if (and (stringp author) (not (string-empty-p author)))
                  (format ":AUTHOR: %s\n" (funcall l author))
                "")
              (if (eq (plist-get scope :type) 'me-reviews)
                  ":SCOPE: reviews\n"
                "")
              (mapconcat (lambda (s) (concat s "\n"))
                         (delq nil
                               (list (magit-dash-pr-status-org--body-line
                                      (plist-get pr :title))
                                     (magit-dash-pr-status-org--body-line
                                      (magit-dash-pr-status-org--pr-field
                                       pr :delta-reason))))
                         "")))
     (set-marker-insertion-type start t)
     (magit-dash-pr-status-org--sync-bucket-tag start pr has-checks)
     (magit-dash-pr-status-org--sync-actions start pr)
     (set-marker start nil))))

(defun magit-dash-pr-status-org--record-preflight (file repo number fp ok detail)
  "Record a finished fix-ci preflight for REPO#NUMBER in FILE."
  (magit-dash-pr-status-org--edit-file
   file
   (lambda ()
     (when-let* ((parent (cdr (assoc (cons repo (format "%s" number))
                                     (magit-dash-pr-status-org--task-entries)))))
       (if (not ok)
           (magit-dash-pr-status-org--set-prop "PREFLIGHT_ERROR" detail parent)
         (let* ((root (file-name-as-directory
                       (expand-file-name
                        (plist-get (cdr (assoc repo magit-dash-pr-status-ci-preflight))
                                   :dir))))
                (dir (expand-file-name (or (plist-get detail :ci-dir) "") root))
                (index (expand-file-name (or (plist-get detail :ci-index-file) "") root)))
           (org-with-point-at parent (org-entry-delete nil "PREFLIGHT_ERROR"))
           (magit-dash-pr-status-org--set-prop
            "LOGS_FETCHED" (format-time-string "[%F %a %R]") parent)
           (magit-dash-pr-status-org--set-prop "LOGS_FINGERPRINT" fp parent)
           (magit-dash-pr-status-org--set-body-line
            parent "Logs"
            (format "[[file:%s][%s]], [[file:%s][triage index]]"
                    dir (abbreviate-file-name dir) index))
           (when (equal fp (org-with-point-at parent
                             (org-entry-get nil "CI_FINGERPRINT")))
             (org-with-point-at parent (org-entry-delete nil "STALE")))))))))

(defun magit-dash-pr-status-org--start-preflight (file request)
  "Run the preflight for REQUEST, recording the result into FILE."
  (pcase-let* ((`(,repo ,number ,fp ,run-id ,branch) request)
               (cfg (cdr (assoc repo magit-dash-pr-status-ci-preflight)))
               (key (format "%s#%s" repo number))
               (fn (or magit-dash-pr-status-preflight-function
                       (and (fboundp 'agent-shell-workflow-library--fix-ci-pre-op)
                            #'agent-shell-workflow-library--fix-ci-pre-op))))
    (when (and cfg fn (not (gethash key magit-dash-pr-status-org--preflight-procs)))
      (puthash key t magit-dash-pr-status-org--preflight-procs)
      (let ((done (lambda (ok detail)
                    (remhash key magit-dash-pr-status-org--preflight-procs)
                    (condition-case err
                        (magit-dash-pr-status-org--record-preflight
                         file repo number fp ok detail)
                      (error
                       (logx-error :cat 'magit-dash.pr
                                   :msg (format "magit-dash-pr-status: preflight for %s not recorded: %s"
                                                key (error-message-string err))
                                   :pr key
                                   :error (error-message-string err)))))))
        (condition-case err
            (funcall fn
                     (list :args (list :repo repo :branch branch :run-id (string-to-number run-id)
                                       :root (plist-get cfg :dir)))
                     (lambda (ctx) (funcall done t ctx)))
          (error (funcall done nil (magit-dash-pr-status-org--line
                                    (error-message-string err)))))))))

(defun magit-dash-pr-status-org--start-preflights (file)
  "Start every preflight queued by the sync that just wrote FILE."
  (dolist (req (nreverse (delete-dups magit-dash-pr-status-org--preflight-requests)))
    (magit-dash-pr-status-org--start-preflight file req))
  (setq magit-dash-pr-status-org--preflight-requests nil))

(defun magit-dash-pr-status-org--update-task (marker pr &optional scope)
  "Update STEP, heading, tags, actions, and LAST_SEEN of PR at MARKER.
SCOPE adjusts `:SCOPE:' when `me' or `me-reviews' is synced."
  (let ((step (magit-dash-pr-status-org--pr-step pr))
        (state (org-with-point-at marker (org-get-todo-state)))
        (author (plist-get pr :author))
        (has-checks (not (null (magit-dash-pr-status-org--failing-alist pr)))))
    (unless (equal step (org-with-point-at marker (org-entry-get nil "STEP")))
      (magit-dash-pr-status-org--set-prop "STEP" step marker))
    (when (and state (member state org-done-keywords))
      (magit-dash-pr-status-org--set-todo
       marker (or (magit-dash-pr-status-org--open-keyword) "")))
    (let ((prefix-len (org-with-point-at marker
                        (org-back-to-heading t)
                        (when (looking-at org-complex-heading-regexp)
                          (- (match-beginning 4) (line-beginning-position))))))
      (magit-dash-pr-status-org--set-heading-text
       marker (magit-dash-pr-status-org--pr-heading-text pr prefix-len)))
    (magit-dash-pr-status-org--sync-bucket-tag marker pr has-checks)
    (when (and (stringp author) (not (string-empty-p author)))
      (magit-dash-pr-status-org--set-prop "AUTHOR" author marker))
    (pcase (plist-get scope :type)
      ('me-reviews (magit-dash-pr-status-org--set-prop "SCOPE" "reviews" marker))
      ('me (org-with-point-at marker (org-entry-delete nil "SCOPE"))))
    (magit-dash-pr-status-org--set-prop
     "LAST_SEEN"
     (magit-dash-pr-status-org--pr-field pr :last-seen) marker)
    (magit-dash-pr-status-org--sync-actions marker pr)))

(defun magit-dash-pr-status-org--close-task (marker)
  "Mark the task at MARKER DONE and set CLOSED, without prompts or logging."
  (magit-dash-pr-status-org--set-todo
   marker (or (car org-done-keywords) "DONE"))
  (org-with-point-at marker
    (org-back-to-heading t)
    (unless (org-entry-get nil "CLOSED")
      (org-add-planning-info 'closed (org-current-effective-time)))))

(defun magit-dash-pr-status-org--close-with-actions (marker)
  "Close the PR task at MARKER, its subtasks, and its action checkboxes."
  (dolist (c (append (magit-dash-pr-status-org--check-children marker)
                     (magit-dash-pr-status-org--action-children marker)))
    (when (magit-dash-pr-status-org--task-open-p (cdr c))
      (magit-dash-pr-status-org--close-task (cdr c)))
    (set-marker (cdr c) nil))
  (magit-dash-pr-status-org--sync-checklists marker nil)
  (magit-dash-pr-status-org--close-task marker))

(defun magit-dash-pr-status-org--close-allowed-p (prs)
  "Return non-nil when PRS is complete enough to close vanished tasks.
An empty or truncated (>= max-prs) list is never trusted."
  (and prs
       (< (length prs)
          (or (bound-and-true-p magit-dash-pr-status-max-prs) 100))))

(defun magit-dash-pr-status-org--pr-closed-p (pr)
  "Return non-nil when PR has a CLOSED or MERGED state."
  (member (upcase (or (plist-get pr :state) "OPEN")) '("CLOSED" "MERGED")))

(defun magit-dash-pr-status-org--entry-metrics (marker)
  "Return (NEEDS-FIX-P . OPEN-COMMENTS) inferred from PR entry MARKER."
  (org-with-point-at marker
    (org-back-to-heading t)
    (let ((body-start (save-excursion (org-end-of-meta-data nil) (point)))
          (body-end (save-excursion (or (outline-next-heading) (point-max))))
          (needs-fix nil)
          (comments 0))
      (save-excursion
        (goto-char body-start)
        (while (re-search-forward "^- \\[ \\] \\(.+\\)$" body-end t)
          (let ((text (match-string 1)))
            (unless (string-equal text "merge")
              (setq needs-fix t))
            (when (string-match "\\`respond to \\([0-9]+\\) open review thread" text)
              (setq comments (+ comments (string-to-number (match-string 1 text))))))))
      (unless needs-fix
        (when (cl-some #'magit-dash-pr-status-org--task-open-p
                       (mapcar #'cdr (magit-dash-pr-status-org--check-children marker)))
          (setq needs-fix t)))
      (cons needs-fix comments))))

(defun magit-dash-pr-status-org--update-group-heading (open-prs)
  "Refresh the `:GROUP:' heading summary from OPEN-PRS and buffer entries."
  (when-let* ((pos (magit-dash-pr-status-org--find-group-heading)))
    (let* ((group-marker (copy-marker pos t))
           (pr-map (mapcar (lambda (pr)
                             (cons (cons (magit-dash-pr-status-org--line (plist-get pr :repo))
                                         (magit-dash-pr-status-org--line (plist-get pr :number)))
                                   pr))
                           open-prs))
           (entries (magit-dash-pr-status-org--task-entries))
           (routed (magit-dash-pr-status-org--file-routed-repos))
           (repos (delete-dups
                   (delq nil (mapcar (lambda (e) (caar e)) entries))))
           (label (cond
                   ((= (length routed) 1) (car routed))
                   ((and (= (length repos) 1) routed) (car repos))
                   (t "Open PRs")))
           (total (length entries))
           (open-count 0)
           (fix-count 0)
           (comment-count 0))
      (unwind-protect
          (progn
            (dolist (e entries)
              (when (magit-dash-pr-status-org--task-open-p (cdr e))
                (cl-incf open-count)
                (if-let* ((pr (cdr (assoc (car e) pr-map))))
                    (progn
                      (unless (eq (plist-get pr :bucket) 'ready)
                        (cl-incf fix-count))
                      (setq comment-count
                            (+ comment-count (or (plist-get pr :threads-open) 0))))
                  (let ((m (magit-dash-pr-status-org--entry-metrics (cdr e))))
                    (when (car m) (cl-incf fix-count))
                    (setq comment-count (+ comment-count (cdr m)))))))
            (let ((headline
                   (if (zerop open-count)
                       (format "[/] %s: all clear" label)
                     (format "[/] %s: fix %s; %s"
                             label
                             (magit-dash-pr-status-org--plural fix-count "task")
                             (magit-dash-pr-status-org--plural comment-count "open comment")))))
              (magit-dash-pr-status-org--set-heading-text group-marker headline))
            (if (and (> total 0) (zerop open-count))
                (when (magit-dash-pr-status-org--task-open-p group-marker)
                  (magit-dash-pr-status-org--close-task group-marker))
              (unless (magit-dash-pr-status-org--task-open-p group-marker)
                (magit-dash-pr-status-org--set-todo
                 group-marker (or (magit-dash-pr-status-org--open-keyword) ""))
                (org-with-point-at group-marker
                  (org-entry-delete nil "CLOSED")))))
        (dolist (e entries) (set-marker (cdr e) nil))
        (set-marker group-marker nil)))))

(defun magit-dash-pr-status-org--sync-buffer (prs &optional authoritative close-pred scope)
  "Apply PRS to the current Org buffer.
Tasks whose PR vanished are closed when AUTHORITATIVE is non-nil, or when
PRS alone looks complete (see `magit-dash-pr-status-org--close-allowed-p').
CLOSE-PRED, when a function, is called with (REPO PR) at each vanished
open heading and must return non-nil to close it; otherwise every
vanished open task closes and Summary is replaced.  SCOPE tags new/updated
tasks when `me-reviews'."
  (magit-dash-pr-status-org--ensure-skeleton)
  (let* ((raw-entries (magit-dash-pr-status-org--task-entries))
         (grouped (magit-dash-pr-status-org--dedupe-entries raw-entries))
         (seen nil)
         (open-prs nil)
         (closed-keys nil))
    (dolist (pr prs)
      (let* ((repo-str (magit-dash-pr-status-org--line (plist-get pr :repo)))
             (num-str (magit-dash-pr-status-org--line (plist-get pr :number)))
             (key (cons repo-str num-str))
             (norm (magit-dash-pr-status-org--pr-key repo-str num-str))
             (hit (cdr (assoc norm grouped))))
        (push norm seen)
        (if (magit-dash-pr-status-org--pr-closed-p pr)
            (progn
              (push key closed-keys)
              (when hit
                (magit-dash-pr-status-org--update-task (cdr hit) pr scope)
                (when (magit-dash-pr-status-org--task-open-p (cdr hit))
                  (magit-dash-pr-status-org--close-with-actions (cdr hit)))))
          (push pr open-prs)
          (if hit
              (magit-dash-pr-status-org--update-task (cdr hit) pr scope)
            (magit-dash-pr-status-org--append-task pr scope)))))
    (when (or authoritative
              (and (not (functionp close-pred))
                   (magit-dash-pr-status-org--close-allowed-p prs)))
      (dolist (pair grouped)
        (let ((norm (car pair))
              (e (cdr pair)))
          (unless (member norm seen)
            (when (and (magit-dash-pr-status-org--task-open-p (cdr e))
                       (or (not (functionp close-pred))
                           (org-with-point-at (cdr e)
                             (funcall close-pred (caar e) (cdar e)))))
              (push (car e) closed-keys)
              (magit-dash-pr-status-org--close-with-actions (cdr e)))))))
    (setq open-prs (nreverse open-prs))
    (magit-dash-pr-status-org--write-summary
     open-prs (functionp close-pred) closed-keys)
    (magit-dash-pr-status-org--update-group-heading open-prs)
    (org-with-wide-buffer
     (org-update-statistics-cookies t))
    (dolist (pair grouped) (set-marker (cddr pair) nil))))

(defun magit-dash-pr-status-org--edit-file (file fn)
  "Call FN in an Org buffer holding FILE's content.
Then write the result back atomically."
  (let* ((file (expand-file-name file))
         (target (file-truename file))
         (visiting (or (find-buffer-visiting file) (find-buffer-visiting target)))
         (dir (file-name-directory target))
         (magit-dash-pr-status-org--current-file file)
         content mode tmp)
    (when (and visiting (buffer-modified-p visiting))
      (user-error "Buffer %s has unsaved changes; save or revert before syncing PR status"
                  (buffer-name visiting)))
    (make-directory dir t)
    (setq mode (and (file-exists-p target) (file-modes target)))
    (with-temp-buffer
      (let ((inhibit-read-only t)
            (inhibit-message t))
        (when (file-exists-p target) (insert-file-contents target))
        (delay-mode-hooks (org-mode))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                  ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (funcall fn))
        (setq content (buffer-string))))
    (setq tmp (make-temp-file (expand-file-name ".pr-status-" dir)))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region content nil tmp nil 'silent))
          (when mode (set-file-modes tmp mode))
          (rename-file tmp target t)
          (setq tmp nil))
      (when (and tmp (file-exists-p tmp)) (delete-file tmp)))
    (when (and visiting (buffer-live-p visiting))
      (with-current-buffer visiting
        (let ((inhibit-read-only t))
          (revert-buffer t t t))))
    file))

;;;###autoload
(defun magit-dash-pr-status-sync-file (prs &optional file authoritative close-pred scope)
  "Non-destructively sync the PR status Org FILE with PRS.
PRS are PR plists carrying a `:tracking' plist (see
`magit-dash-pr-attach-tracking').  FILE defaults to
`magit-dash-pr-status-file'.  AUTHORITATIVE non-nil means PRS is the
complete set for FILE, even when empty, so vanished tasks close.
CLOSE-PRED, when a function, restricts which vanished tasks close and
preserves out-of-scope Summary rows.  SCOPE carries origin scope metadata.
Signals an error when a buffer visiting FILE has unsaved changes.
Return FILE."
  (let* ((file (expand-file-name (or file magit-dash-pr-status-file))))
    (magit-dash-pr-status-org--edit-file
     file
     (lambda () (magit-dash-pr-status-org--sync-buffer
                 prs authoritative close-pred scope)))
    (magit-dash-pr-status-org--start-preflights file)
    file))

;;;; Sync Dispatch & Timer

(defun magit-dash-pr-status-org--note-failure (reason)
  "Record a consecutive collection failure and report REASON (message or warning)."
  (cl-incf magit-dash-pr-status-org--failures)
  (if (>= magit-dash-pr-status-org--failures
          magit-dash-pr-status-failure-warn-threshold)
      (logx-warn :cat 'magit-dash
                 :msg (format "pr-status-sync: %d consecutive collection failures: %s"
                              magit-dash-pr-status-org--failures reason))
    (logx-info :cat 'magit-dash
               :msg (format "magit-dash: PR status collection failed: %s" reason)
               :failures magit-dash-pr-status-org--failures
               :reason reason
               :echo t)))

(defun magit-dash-pr-status-org--scope-close-pred (scope)
  "Return the vanished-task predicate for SCOPE, or nil for full close."
  (pcase (plist-get scope :type)
    ('me (lambda (_repo _pr) (not (equal (org-entry-get nil "SCOPE") "reviews"))))
    ('me-reviews (lambda (_repo _pr) (equal (org-entry-get nil "SCOPE") "reviews")))
    ('author (let ((author (plist-get scope :value)))
               (lambda (_repo _pr) (equal (org-entry-get nil "AUTHOR") author))))
    ('repo (let ((target (plist-get scope :value)))
             (lambda (repo _pr) (equal repo target))))
    ('org (let ((prefix (concat (plist-get scope :value) "/")))
            (lambda (repo _pr) (string-prefix-p prefix repo))))
    ('repo-set (let ((repos (plist-get scope :repos)))
                 (lambda (repo _pr) (member repo repos))))
    ('dashboard #'ignore)
    (_ nil)))

(defun magit-dash-pr-status-org--scope-repos (scope)
  "Return explicit repository list implied by SCOPE, or nil."
  (pcase (plist-get scope :type)
    ('repo (list (plist-get scope :value)))
    ('repo-set (plist-get scope :repos))
    ('org (let ((prefix (concat (plist-get scope :value) "/")))
            (delq nil
                  (mapcar (lambda (e)
                            (when (string-prefix-p prefix (car e)) (car e)))
                          magit-dash-pr-status-repo-files))))
    (_ nil)))

(defun magit-dash-pr-status-org--route (prs file repos &optional scope)
  "Return an alist (FILE . PRS) of where PRS belong, in file order.
FILE, when non-nil, takes every PR.  Otherwise each PR goes to
`magit-dash-pr-status-file-for' its repository, and existing per-repo
files with no PRs are listed empty so their tasks can close.  REPOS
restricts the result to the files those repositories route to.  SCOPE
further restricts empty-file candidates so scoped syncs skip unrelated
per-repo files."
  (let (groups)
    (dolist (pr prs)
      (let* ((f (expand-file-name
                 (or file (magit-dash-pr-status-file-for (plist-get pr :repo)))))
             (cell (assoc f groups)))
        (if cell
            (setcdr cell (append (cdr cell) (list pr)))
          (setq groups (append groups (list (list f pr)))))))
    (unless (or file (eq (plist-get scope :type) 'dashboard))
      (let* ((global (expand-file-name magit-dash-pr-status-file))
             (candidates
              (pcase (plist-get scope :type)
                ('repo (list (expand-file-name
                              (magit-dash-pr-status-file-for
                               (plist-get scope :value)))))
                ('repo-set (delete-dups
                            (mapcar (lambda (r)
                                      (expand-file-name
                                       (magit-dash-pr-status-file-for r)))
                                    (plist-get scope :repos))))
                ('org (cons global
                            (mapcar (lambda (r)
                                      (expand-file-name
                                       (magit-dash-pr-status-file-for r)))
                                    (magit-dash-pr-status-org--scope-repos scope))))
                (_ (cons global (mapcar (lambda (e)
                                          (expand-file-name
                                           (magit-dash-pr-status-file-for (car e))))
                                        magit-dash-pr-status-repo-files))))))
        (dolist (f candidates)
          (when (and (not (assoc f groups))
                     (or (file-exists-p f)
                         (and (equal f global)
                              (null scope)
                              (null magit-dash-pr-status-repo-files))))
            (setq groups (append groups (list (list f))))))))
    (if (and repos (not file))
        (let ((wanted (mapcar (lambda (r) (expand-file-name
                                           (magit-dash-pr-status-file-for r)))
                              repos)))
          (seq-filter (lambda (g) (member (car g) wanted)) groups))
      groups)))

(defun magit-dash-pr-status-org--apply-sync (collected &optional file callback repos scope close-pred)
  "Apply COLLECTED PR state to the routed files, commit tracking, call CALLBACK.
FILE overrides routing; REPOS limits the sync to the files those
repositories route to.  SCOPE and CLOSE-PRED control partial-sync
maintenance.  CALLBACK is called as (CALLBACK FILES STATUS) where FILES
is the one file synced, or a list of them."
  (setq magit-dash-pr-status-org--failures 0)
  (let* ((prs (mapcar #'magit-dash-pr-attach-tracking collected))
         (complete (or (and (plist-get scope :type)
                            (not (eq (plist-get scope :type) 'dashboard))
                            (not (eq close-pred #'ignore))
                            (< (length prs)
                               (or (bound-and-true-p magit-dash-pr-status-max-prs)
                                   100)))
                       (magit-dash-pr-status-org--close-allowed-p prs)))
         (close-pred (or close-pred (magit-dash-pr-status-org--scope-close-pred scope)))
         (effective-repos (or repos (unless (eq (plist-get scope :type) 'org)
                                      (magit-dash-pr-status-org--scope-repos scope))))
         (groups (magit-dash-pr-status-org--route prs file effective-repos scope))
         synced errors)
    (if (and (null prs)
             (or (null scope) (eq (plist-get scope :type) 'me))
             magit-dash-pr-status-org--fingerprint
             (> magit-dash-pr-status-org--last-count 0))
        (progn
          (logx-warn :cat 'magit-dash.pr
                     :msg "magit-dash: PR collection returned nothing after a non-empty sync; status files left untouched")
          (when callback (funcall callback nil 'empty-after-nonempty)))
      (pcase-dolist (`(,f . ,group) groups)
        (let ((fp (list (magit-dash-pr-tracking-fingerprint group) scope)))
          (unless (and (file-exists-p f)
                       (equal fp (gethash f magit-dash-pr-status-org--file-fingerprints)))
            (condition-case err
                (progn
                  (magit-dash-pr-status-sync-file group f complete close-pred scope)
                  (magit-dash-pr-commit-tracking group)
                  (puthash f fp magit-dash-pr-status-org--file-fingerprints)
                  (push f synced))
              (error
               (push err errors)
               (magit-dash-pr-status-org--note-failure (error-message-string err)))))))
      (unless (or errors scope)
        (setq magit-dash-pr-status-org--fingerprint
              (magit-dash-pr-tracking-fingerprint prs)
              magit-dash-pr-status-org--last-count (length prs)))
      (setq synced (nreverse synced))
      (cond
       (synced
        (logx-info :cat 'magit-dash.pr
                   :msg (format "magit-dash: PR status synced (%d PRs) -> %s" (length prs)
                                (mapconcat #'abbreviate-file-name synced ", "))
                   :count (length prs)
                   :files synced
                   :echo t)
        (when callback (funcall callback (if (cdr synced) synced (car synced)) t)))
       (errors (when callback (funcall callback nil (car errors))))
       (t
        (logx-debug :cat 'magit-dash.pr
                    :msg (format "magit-dash: PR status unchanged (%d PRs); files untouched" (length prs))
                    :count (length prs))
        (when callback (funcall callback nil 'unchanged)))))))

;;;; Dashboard Entry Conversion & Scope Helpers

(defun magit-dash-pr-status-org--pr-from-dashboard-entry (id &optional status)
  "Convert PR dashboard entry ID and optional STATUS plist into a PR plist."
  (let* ((repo (plist-get id :repo))
         (number (plist-get id :number))
         (raw (plist-get id :pr))
         (branch (or (plist-get id :head-ref) (map-elt raw 'headRefName)))
         (base (map-elt raw 'baseRefName))
         (state (or (map-elt raw 'state) "OPEN"))
         (draft (eq t (map-elt raw 'isDraft)))
         (merge-state (or (plist-get id :merge-state-status)
                          (map-elt raw 'mergeStateStatus)))
         (review-dec (let ((d (map-elt raw 'reviewDecision)))
                       (and d (not (equal d "")) d)))
         (status (or status
                     (and (fboundp 'magit-dash-pr-dashboard--status)
                          (magit-dash-pr-dashboard--status repo number))))
         (required (or (plist-get status :required)
                       (magit-dash-pr-status--required-approvals repo)))
         (approvals (or (plist-get status :approvals)
                        (if (equal review-dec "APPROVED") required 0)))
         (changes (or (plist-get status :changes-requested)
                      (if (equal review-dec "CHANGES_REQUESTED") 1 0)))
         (threads-open (or (plist-get status :threads-open) 0))
         (failing (or (plist-get status :failing)
                      (let ((rollup (map-elt raw 'statusCheckRollup)))
                        (when (and (or (listp rollup) (vectorp rollup))
                                   (not (and (consp rollup) (consp (car rollup))
                                             (symbolp (caar rollup))
                                             (or (assq 'state rollup)
                                                 (assq :state rollup)))))
                          (magit-dash-pr-status--failing
                           (magit-dash-gh-latest-checks rollup))))))
         (ci (or (plist-get status :ci)
                 (magit-dash-pr--parse-status-rollup (map-elt raw 'statusCheckRollup))))
         (raw-rrs (or (map-nested-elt raw '(reviewRequests nodes))
                      (let ((rrs (map-elt raw 'reviewRequests)))
                        (if (vectorp rrs) (append rrs nil) rrs))))
         (requested (or (plist-get status :requested)
                        (delq nil
                              (mapcar (lambda (rr)
                                        (let ((r (or (map-elt rr 'requestedReviewer) rr)))
                                          (or (map-elt r 'login) (map-elt r 'name))))
                                      raw-rrs))))
         (pr (list :number number
                   :repo repo
                   :author (map-elt (map-elt raw 'author) 'login)
                   :title (map-elt raw 'title)
                   :url (map-elt raw 'url)
                   :branch branch
                   :base base
                   :state state
                   :draft draft
                   :review-decision review-dec
                   :merge-state merge-state
                   :approvals approvals
                   :changes-requested changes
                   :requested requested
                   :ci ci
                   :failing failing
                   :threads-open threads-open
                   :threads-outdated (or (plist-get status :threads-outdated) 0)
                   :thread-last-authors (plist-get status :thread-last-authors)
                   :reviews-submitted (plist-get status :reviews-submitted)
                   :ticket (magit-dash-pr-status--ticket branch)
                   :truncated (plist-get status :truncated)
                   :required required)))
    (plist-put pr :bucket
               (or (plist-get status :bucket)
                   (magit-dash-pr-status--bucket pr required)))))

(defun magit-dash-pr-status-org--dashboard-view-spec (buf &optional subset-p)
  "Return (:scope SCOPE :close-pred PRED) for PR dashboard buffer BUF.
SUBSET-P non-nil indicates a user-narrowed subset (marks or point)."
  (with-current-buffer buf
    (let* ((filters (bound-and-true-p magit-dash-pr-dashboard--filters))
           (clauses (and (bound-and-true-p dashux-mode)
                         (bound-and-true-p dashux--current)
                         (dashux-state-clauses dashux--current)))
           (all-count (length (or (bound-and-true-p magit-dash-pr-dashboard--all-entries)
                                  tabulated-list-entries)))
           (limit (or (bound-and-true-p magit-dash-pr-dashboard--limit)
                      (bound-and-true-p magit-dash-pr-fetch-limit)
                      100))
           (filtered-p (or subset-p
                           clauses
                           (bound-and-true-p magit-dash-pr-dashboard--hide-failing)
                           (plist-get filters :ci)
                           (plist-get filters :review)
                           (plist-get filters :stack)
                           (plist-get filters :pending-reviews)
                           (plist-get filters :conflicts)
                           (equal (plist-get filters :state) "closed")
                           (>= all-count limit)))
           (scope (if filtered-p
                      '(:type dashboard)
                    (cond
                     ((plist-get filters :repos)
                      (list :type 'repo-set :repos (plist-get filters :repos)))
                     ((plist-get filters :repo)
                      (list :type 'repo :value (plist-get filters :repo)))
                     ((plist-get filters :org)
                      (list :type 'org :value (plist-get filters :org)))
                     ((and (plist-get filters :review-requested)
                           (not (member (plist-get filters :review-requested)
                                        '("any" "none" ""))))
                      (list :type 'me-reviews
                            :value (plist-get filters :review-requested)))
                     ((plist-get filters :author)
                      (let ((a (plist-get filters :author)))
                        (if (equal a "@me")
                            '(:type me)
                          (list :type 'author :value a))))
                     (t '(:type dashboard))))))
      (list :scope scope
            :close-pred (if filtered-p
                            #'ignore
                          (magit-dash-pr-status-org--scope-close-pred scope))))))

(defun magit-dash-pr-status-org--dashboard-collect (buf entries sync file callback &optional subset-p)
  "Sync dashboard ENTRIES from BUF into Org files.
Fetches missing row statuses asynchronously unless SYNC is synchronous.
SUBSET-P non-nil indicates a user-narrowed subset (marks or point)."
  (let* ((spec (magit-dash-pr-status-org--dashboard-view-spec buf subset-p))
         (scope (plist-get spec :scope))
         (close-pred (plist-get spec :close-pred))
         (finish (lambda ()
                   (let ((prs (with-current-buffer buf
                                (magit-dash-pr-status--annotate-stacks
                                 (mapcar #'magit-dash-pr-status-org--pr-from-dashboard-entry
                                         entries)))))
                     (magit-dash-pr-status-org--apply-sync
                      prs file callback nil scope close-pred))))
         (missing (when (or (eq sync 'async) (and (not sync) (not noninteractive)))
                    (with-current-buffer buf
                      (seq-filter
                       (lambda (id)
                         (let ((repo (plist-get id :repo))
                               (num (plist-get id :number)))
                           (and (stringp repo) (integerp num)
                                (not (magit-dash-pr-dashboard--meaningful-status-p
                                      (magit-dash-pr-dashboard--status repo num))))))
                       entries)))))
    (if (not missing)
        (funcall finish)
      (let ((dir (with-current-buffer buf
                   (or (ignore-errors (magit-dash-gh--repo-dir))
                       default-directory))))
        (setq magit-dash-pr-status-org--syncing t)
        (logx-debug :cat 'magit-dash.pr
                    :msg (format "magit-dash: fetching status for %d PR(s) in view..." (length missing))
                    :count (length missing))
        (magit-dash-pr--run-limited
         (append
          (mapcar
           (lambda (id)
             (let ((repo (plist-get id :repo))
                   (num (plist-get id :number))
                   (pr-raw (plist-get id :pr)))
               (lambda (done)
                 (magit-dash-pr-status-fetch-one
                  repo num dir
                  (lambda (status)
                    (unwind-protect
                        (when (buffer-live-p buf)
                          (with-current-buffer buf
                            (when (magit-dash-pr-dashboard--store-status
                                   repo num status pr-raw)
                              (magit-dash-pr-dashboard--rebuild-keys
                               (list (magit-dash-pr-dashboard--norm-key repo num))))))
                      (funcall done)))
                  (lambda (_err) (funcall done))))))
           missing)
          (list
           (lambda (done)
             (setq magit-dash-pr-status-org--syncing nil)
             (unwind-protect
                 (when (buffer-live-p buf)
                   (funcall finish))
               (funcall done)))))
         (or (bound-and-true-p magit-dash-pr-refresh-max-processes) 4))))))

(defun magit-dash-pr-status-org--sync-dashboard (entries &optional sync file callback subset-p)
  "Sync ENTRIES from the current PR dashboard buffer to Org."
  (let* ((buf (current-buffer))
         (spec (magit-dash-pr-status-org--dashboard-view-spec buf subset-p))
         (scope (plist-get spec :scope))
         (close-pred (plist-get spec :close-pred)))
    (cond
     ((and (null entries) (eq (plist-get scope :type) 'dashboard))
      (logx-echo "magit-dash: no visible PRs in current view")
      (when callback (funcall callback nil 'empty-view)))
     ((null entries)
      (magit-dash-pr-status-org--apply-sync nil file callback nil scope close-pred))
     ((and (or (eq sync 'async) (and (not sync) (not noninteractive)))
           magit-dash-pr-status-org--syncing)
      (logx-echo "magit-dash: PR status sync already in progress"))
     (t
      (magit-dash-pr-status-org--dashboard-collect buf entries sync file callback subset-p)))))

;;;###autoload
(defun magit-dash-pr-status-sync (&optional sync file callback repos scope)
  "Collect PR state and sync the Org files PRs are routed to.
When called interactively from a `magit-dash-pr-dashboard-mode' buffer,
only entries visible in the current view are exported, updated, and
maintained.  When called interactively from any other buffer, prompts for
which PRs to sync via `magit-dash-pr--read-scope'.
Routing follows `magit-dash-pr-status-repo-files' and falls back to
`magit-dash-pr-status-file'.  FILE overrides routing for this run.
REPOS, a list of owner/name slugs, limits the sync to the files those
repositories route to.  SCOPE, when non-nil, collects only PRs matching
that bounded scope plist (or `dashboard' for the current PR dashboard).
When SYNC is `async', runs asynchronously.
When SYNC is otherwise non-nil (or non-interactive/batch by default),
runs synchronously.  In interactive sessions with SYNC nil, runs
asynchronously in the background without blocking Emacs.
CALLBACK, when supplied, is called as (CALLBACK FILE-OR-FILES STATUS)."
  (interactive
   (list current-prefix-arg nil nil nil
         (if (derived-mode-p 'magit-dash-pr-dashboard-mode)
             'dashboard
           (magit-dash-pr--read-scope))))
  (cond
   ((and (eq scope 'dashboard) (derived-mode-p 'magit-dash-pr-dashboard-mode))
    (magit-dash-pr-status-org--sync-dashboard
     (mapcar #'car tabulated-list-entries) sync file callback))
   (t
    (when (eq scope 'dashboard)
      (setq scope nil))
    (if (and (not (eq sync 'async))
             (or sync noninteractive))
        (condition-case err
            (let ((collected (if scope
                                 (magit-dash-pr-status-collect-scope scope)
                               (magit-dash-pr-status-collect-all))))
              (magit-dash-pr-status-org--apply-sync
               collected file callback repos scope))
          (error
           (magit-dash-pr-status-org--note-failure (error-message-string err))
           (when callback (funcall callback nil err))))
      (if magit-dash-pr-status-org--syncing
          (logx-echo "magit-dash: PR status sync already in progress")
        (setq magit-dash-pr-status-org--syncing t)
        (logx-debug :cat 'magit-dash.pr
                    :msg "magit-dash: collecting PR status in background...")
        (let ((on-ok (lambda (collected)
                       (setq magit-dash-pr-status-org--syncing nil)
                       (magit-dash-pr-status-org--apply-sync
                        collected file callback repos scope)))
              (on-err (lambda (err)
                        (setq magit-dash-pr-status-org--syncing nil)
                        (magit-dash-pr-status-org--note-failure err)
                        (when callback (funcall callback nil err)))))
          (if scope
              (magit-dash-pr-status-collect-scope-async scope on-ok on-err)
            (magit-dash-pr-status-collect-all-async on-ok on-err))))))))

;;;; Dashboard commands

(declare-function magit-dash-repo-p "magit-dash")
(declare-function magit-dash-repo-repo "magit-dash")
(declare-function magit-dash-repo-clone-url "magit-dash")
(declare-function magit-dash-repo-path "magit-dash")
(declare-function magit-dash--effective-repos "magit-dash")
(declare-function magit-dash-gh--owner-repo-from-url "magit-dash-gh")
(declare-function magit-dash-gh--repo-info "magit-dash-gh")
(declare-function magit-dash-pr-dashboard--marked-or-at-point-entries "magit-dash-pr")

(defun magit-dash-pr-status-repo-slug (repo)
  "Return the owner/name slug of the registered REPO, or nil.
Reads the registry fields first and only then asks git for the remote."
  (or (when-let* ((raw (or (magit-dash-repo-repo repo)
                           (magit-dash-repo-clone-url repo)))
                  (pair (magit-dash-gh--owner-repo-from-url raw)))
        (format "%s/%s" (car pair) (cdr pair)))
      (let ((default-directory (file-name-as-directory (magit-dash-repo-path repo))))
        (when-let* ((info (ignore-errors (magit-dash-gh--repo-info)))
                    (owner (plist-get info :owner))
                    (name (plist-get info :repo)))
          (format "%s/%s" owner name)))))

(defun magit-dash-pr-status--entry-slugs (ids)
  "Return the distinct repository slugs of the PR dashboard entry IDS."
  (delete-dups (delq nil (mapcar (lambda (id) (plist-get id :repo)) ids))))

(defun magit-dash-pr-status--context-slugs (&optional only-point)
  "Return the slugs of the repositories in the current dashboard view.
In the repository list that is the marked repositories, else the visible
ones; in the PR dashboard the marked pull requests, else all listed.
ONLY-POINT non-nil narrows the result to the row at point."
  (let ((at-point (tabulated-list-get-id)))
    (cond
     ((derived-mode-p 'magit-dash-mode)
      (delete-dups
       (delq nil (mapcar #'magit-dash-pr-status-repo-slug
                         (if only-point
                             (and (magit-dash-repo-p at-point) (list at-point))
                           (magit-dash--effective-repos))))))
     ((derived-mode-p 'magit-dash-pr-dashboard-mode)
      (magit-dash-pr-status--entry-slugs
       (cond (only-point (and at-point (list at-point)))
             ((magit-dash-pr-dashboard--marked-or-at-point-entries))
             (t (mapcar #'car tabulated-list-entries))))))))

;;;###autoload
(defun magit-dash-pr-status-sync-here (&optional only-point)
  "Sync the PR status for the current dashboard view or selection.
In `magit-dash-pr-dashboard-mode', syncs the marked PRs (or the row at
point when ONLY-POINT is non-nil), else all visible rows in the view.
In `magit-dash-mode', syncs PRs belonging to the marked/visible
repositories (or the repository at point with ONLY-POINT)."
  (interactive "P")
  (if (derived-mode-p 'magit-dash-pr-dashboard-mode)
      (let* ((at-point (tabulated-list-get-id))
             (marked (unless only-point
                       (magit-dash-pr-dashboard--marked-or-at-point-entries)))
             (entries (cond (only-point (and at-point (list at-point)))
                            (marked marked)
                            (t (mapcar #'car tabulated-list-entries)))))
        (unless entries
          (user-error "No pull requests in this view"))
        (magit-dash-pr-status-org--sync-dashboard
         entries nil nil nil (or only-point marked)))
    (let ((slugs (magit-dash-pr-status--context-slugs only-point)))
      (unless slugs
        (user-error "No repositories with a GitHub slug in this view"))
      (if (derived-mode-p 'magit-dash-mode)
          (magit-dash-pr-status-sync nil nil nil slugs
                                     (list :type 'repo-set :repos slugs))
        (magit-dash-pr-status-sync nil nil nil slugs)))))

;;;###autoload
(defun magit-dash-pr-status-visit-file (&optional slug)
  "Visit the PR status Org file for repository SLUG.
Interactively SLUG comes from the row at point, falling back to the
global `magit-dash-pr-status-file'."
  (interactive
   (list (and (or (derived-mode-p 'magit-dash-mode)
                  (derived-mode-p 'magit-dash-pr-dashboard-mode))
              (car (magit-dash-pr-status--context-slugs t)))))
  (find-file (expand-file-name (magit-dash-pr-status-file-for slug))))

;;;###autoload
(defalias 'magit-dash-pr-status-sync-now #'magit-dash-pr-status-sync)

;;;###autoload
(defun magit-dash-pr-status-start-timer (&optional interval)
  "Start (or restart) the periodic PR status sync timer.
INTERVAL is the seconds between runs (default
`magit-dash-pr-status-timer-interval')."
  (interactive)
  (magit-dash-pr-status-stop-timer)
  (let ((secs (or interval magit-dash-pr-status-timer-interval)))
    (setq magit-dash-pr-status-org--timer
          (run-at-time secs secs
                       (lambda ()
                         (condition-case err
                             (magit-dash-pr-status-sync)
                           (error
                            (logx-error :cat 'magit-dash.pr
                                        :msg (format "magit-dash-pr-status timer: %s"
                                                     (error-message-string err))
                                        :error (error-message-string err)))))))
    (logx-info :cat 'magit-dash.pr
               :msg (format "magit-dash: PR status sync timer started (%ds interval)" secs)
               :interval secs
               :echo t)))

;;;###autoload
(defun magit-dash-pr-status-stop-timer ()
  "Stop the periodic PR status sync timer.  Safe when not running."
  (interactive)
  (when (timerp magit-dash-pr-status-org--timer)
    (cancel-timer magit-dash-pr-status-org--timer)
    (setq magit-dash-pr-status-org--timer nil)))

(provide 'magit-dash-pr-status-org)
;;; magit-dash-pr-status-org.el ends here
