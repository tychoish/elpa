;;; denote-dash.el --- Unified Denote dashboard: list view and dispatch -*- lexical-binding: t; -*-

;; Author: tycho <garen@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (denote "3.0") (denote-sequence "0.3") (denote-review "1.0") (transient "0.4") (annotated-completing-read "0.1") (dashux "0.1") (gen "0.1"))
;; URL: https://github.com/tychoish/denote-dash

;;; Commentary:
;; Provides a tabulated-list browser for Denote notes (denote-dash-mode)
;; and a transient dispatch menu (denote-dash-dispatch), consolidating
;; all Denote-related UI into a single package.
;;
;; Entry points:
;;   `denote-dash'          — open the *denote-dash* list buffer
;;   `denote-dash-dispatch' — open the transient command menu

;;; Code:

(eval-when-compile
  (require 'transient))

(require 'tabulated-list)
(require 'keymap)
(require 'seq)
(require 'map)
(require 'outline)
(require 'org)
(require 'org-element)
(require 'savehist)

(require 'denote)
(require 'denote-sequence)
(require 'denote-review)
(require 'annotated-completing-read)
(require 'dashux)
(require 'gen)

;;; Declarations

(declare-function sprite-fleet-each "sprite-fleet")
(declare-function sprite-fleet-cancel "sprite-fleet")
(declare-function sprite-fleet-running-p "sprite-fleet")

(declare-function transient-setup "transient")
(declare-function transient-quit-one "transient")
(declare-function transient-prefix "transient")
(declare-function transient-suffix "transient")
(declare-function transient--set-layout "transient")

(declare-function consult-denote-mode "consult-denote")
(declare-function consult-notes-denote-mode "consult-notes")
(declare-function consult-denote-find "consult-denote")
(declare-function consult-denote-grep "consult-denote")
(declare-function consult-notes "consult-notes")
(declare-function consult-notes-search-in-all-notes "consult-notes")
(declare-function denote-journal-new-entry "denote-journal")
(declare-function denote-markdown-convert-links-to-markdown-format "denote-markdown")
(declare-function denote-markdown-convert-links-to-denote-format "denote-markdown")
(declare-function denote-review-set-date "denote-review")
(declare-function orgx-denote-capture-open-items "orgx-denote")
(declare-function denote-review-display-list "denote-review")
(declare-function denote-review-search-regexp-for-filetype "denote-review")
(declare-function denote-review-check-date-of-file "denote-review")
(declare-function denote-explore-random-note "denote-explore")
(declare-function denote-explore-missing-links "denote-explore")
(declare-function denote-explore-barchart-keywords "denote-explore")
(declare-function denote-explore-barchart-timeline "denote-explore")
(declare-function denote-explore-duplicate-notes "denote-explore")
(declare-function denote-explore-count-notes "denote-explore")
(declare-function denote-explore-count-keywords "denote-explore")
(declare-function denote-explore-random-link "denote-explore")
(declare-function denote-explore-single-keywords "denote-explore")
(declare-function denote-explore-zero-keywords "denote-explore")
(declare-function denote-explore-rename-keyword "denote-explore")
(declare-function denote-explore-sync-metadata "denote-explore")
(declare-function denote-tree-new-sibling "denote-tree")
(declare-function denote-tree-new-child "denote-tree")
(declare-function denote-tree-new-parent "denote-tree")
(declare-function denote-org-link-to-heading "denote-org")
(declare-function denote-org-backlinks-for-heading "denote-org")
(declare-function denote-org-extract-org-subtree "denote-org")
(declare-function denote-org-dblock-insert-links "denote-org")
(declare-function denote-org-dblock-insert-backlinks "denote-org")
(declare-function denote-org-dblock-insert-files "denote-org")
(autoload 'denote-convert-subtree "denote-convert" nil t)
(declare-function org-back-to-heading "org")
(declare-function org-end-of-meta-data "org")
(declare-function org-end-of-subtree "org")
(declare-function org-get-heading "org")
(declare-function org-get-tags "org")
(declare-function org-map-entries "org")
(declare-function org-read-date "org")
(declare-function org-up-heading-safe "org")
(defvar org-heading-regexp)
(defvar org-agenda-files)
(defvar org-directory)
(defvar orgx-capture-default-agent-plans-file)
(declare-function orgx-capture-plan-file "orgx-capture" ())
(defvar org-not-done-keywords)
(defvar org-todo-keywords)
;;; Declarations for optional extensions

(declare-function denote-tree-lint-sequences "denote-tree")
(declare-function denote-tree-fix-sequence-frontmatter "denote-tree")
(declare-function denote-tree-fix-all-sequence-frontmatter "denote-tree")
(declare-function denote-tree-repack-children "denote-tree")
(declare-function denote-tree-swap-with-parent "denote-tree")
(declare-function denote-tree-swap-with-previous "denote-tree")
(declare-function denote-tree-swap-with-next "denote-tree")
(declare-function denote-tree-reparent "denote-tree")
(declare-function denote-tree-renumber-recursive "denote-tree")
(declare-function denote-tree-insert-sequence-note "denote-tree")
(declare-function denote-tree-retag-sequence "denote-tree")
(declare-function denote-tree-hierarchy-toggle-fold-sequence "denote-tree")
(declare-function denote-tree-hierarchy-clear-fold-sequences "denote-tree")
(declare-function denote-convert-import-from-datetree "denote-convert")
(declare-function denote-convert-file-type "denote-convert")

(defgroup denote-dash nil
  "Unified Denote dashboard and dispatch."
  :group 'denote)

(defcustom denote-dash-agenda-target-file nil
  "Default file where `denote-dash-create-agenda-items' inserts new agenda items.
When nil, use Orgx's configured plan index when available, then
`agentic.org' in `org-directory' or the first agenda file."
  :type '(choice (const :tag "Auto-detect" nil)
                 (file :tag "Agenda file"))
  :group 'denote-dash)

(defcustom denote-dash-agenda-default-status "TODO"
  "Default TODO status for items created by `denote-dash-create-agenda-items'."
  :type 'string
  :group 'denote-dash)

(defcustom denote-dash-filter-shortcuts
  '(("projects"  . (and "project" (not "archive")))
    ("journal"   . "journal")
    ("reference" . "reference"))
  "Named filter shortcuts for the denote-dash buffer.
Each entry is (NAME . FILTER-EXPR) where FILTER-EXPR uses the denote-dash
filter language: strings, (or ...), (and ...), (not ...)."
  :type '(alist :key-type string :value-type sexp)
  :group 'denote-dash)

(defcustom denote-dash-initial-columns '(sequence title id keywords)
  "Columns shown when the *denote-dash* buffer is first created.
Valid symbols: fold, sequence, todo, filename, title, keywords, modified,
id, directory, git, review, reviewdate."
  :type '(repeat (choice (const fold) (const sequence) (const todo)
                         (const filename) (const title) (const keywords)
                         (const modified) (const id) (const directory)
                         (const git) (const review) (const reviewdate)))
  :group 'denote-dash)

(defcustom denote-dash-title-source 'front-matter
  "How to retrieve the title for the title column.
`filename' uses the title encoded in the filename (fast).
`front-matter' reads the title from the file's front matter
\(accurate but slower)."
  :type '(choice (const filename) (const front-matter))
  :group 'denote-dash)

(defcustom denote-dash-default-filter nil
  "Default filter expression applied when a `denote-dash' buffer is initialized.
When non-nil, this is a filter expression in the denote-dash filter language:
a string tag (e.g. \"project\"), or a compound form like `(not \"archive\")',
`(and ...)', or `(or ...)'.
Applied to initial `denote-dash--current-filter' on buffer creation."
  :type 'sexp
  :group 'denote-dash)

(defcustom denote-dash-default-sort-key '("Seq" . nil)
  "Default sort key for `denote-dash-mode'.
A cons cell of (COLUMN-NAME . FLIP), where COLUMN-NAME is the column label
in `tabulated-list-format' and FLIP is non-nil for descending order, or nil for
no sort."
  :type '(choice (const :tag "None" nil)
                 (cons :tag "Column and direction" string boolean))
  :group 'denote-dash)

(defcustom denote-dash-sequence-column-width 6
  "Display width of the sequence ID column."
  :type 'natnum
  :group 'denote-dash)

(defcustom denote-dash-git-column-enabled nil
  "When non-nil, allow enabling the git status column via column toggle."
  :type 'boolean
  :group 'denote-dash)

(defcustom denote-dash-review-interval-days 90
  "Days after a note's last reviewdate before it counts as pending review.
A note with no reviewdate at all always counts as pending."
  :type 'natnum
  :group 'denote-dash)

(defun denote-dash-review-indicator-icon (pending-p)
  "Return an icon-style review indicator string for PENDING-P."
  (if pending-p "●" " "))

(defun denote-dash-review-indicator-text (pending-p)
  "Return a text-style review indicator string for PENDING-P."
  (if pending-p "due" ""))

(defcustom denote-dash-review-indicator-function #'denote-dash-review-indicator-icon
  "Function of one argument, PENDING-P, returning the review column's text.
Built-in choices: `denote-dash-review-indicator-icon' (a filled circle when
pending, blank otherwise) and `denote-dash-review-indicator-text' (\"due\" when
pending, blank otherwise).  Set to a custom function for other presentations."
  :type 'function
  :group 'denote-dash)

(defcustom denote-dash-hierarchy-show-tags nil
  "Whether to display tags (keywords) in `denote-sequence-view-hierarchy' buffers.
When nil (the default), tags are omitted from hierarchy line display."
  :type 'boolean
  :group 'denote-dash)

(defcustom denote-dash-hierarchy-excluded-tags nil
  "List of tag strings to exclude from sequence hierarchy view by default."
  :type '(repeat string)
  :group 'denote-dash)

(defcustom denote-dash-rename-batch-concurrency 1
  "Concurrency limit for batch note renaming.
In single-process Emacs, 1 with cooperative delay yields to the event loop;
when using `sprite-fleet', specifies the number of worker sprites."
  :type 'natnum
  :group 'denote-dash)

(defcustom denote-dash-rename-batch-delay 0.0
  "Cooperative yielding delay (in seconds) between items for batch renaming."
  :type 'number
  :group 'denote-dash)

(defcustom denote-dash-rename-use-sprite-fleet nil
  "When non-nil and `sprite-fleet' is available, dispatch across daemons."
  :type 'boolean
  :group 'denote-dash)

(defcustom denote-dash-rename-progress-interval 5
  "Interval of processed items between progress messages during batch rename."
  :type 'natnum
  :group 'denote-dash)

(defvar-local denote-dash-hierarchy--show-tags :unset
  "Buffer-local tag display toggle for `denote-sequence-hierarchy-mode'.")
(put 'denote-dash-hierarchy--show-tags 'permanent-local t)

(defvar-local denote-dash-hierarchy--tag-filter nil
  "Buffer-local tag filter expression in `denote-sequence-hierarchy-mode'.")
(put 'denote-dash-hierarchy--tag-filter 'permanent-local t)

(defvar-local denote-dash-hierarchy--excluded-tags nil
  "Buffer-local list of excluded tag strings in `denote-sequence-hierarchy-mode'.")
(put 'denote-dash-hierarchy--excluded-tags 'permanent-local t)

;;; Buffer-local state

(defvar-local denote-dash--current-filter nil
  "Active filter expression, or nil to show all notes.")

(defvar denote-dash--filter-history nil
  "Minibuffer history for denote-dash filter expressions.")

(defvar-local denote-dash--grep-filter-history nil
  "Minibuffer history for `denote-dash-filter-grep'.")

(defvar-local denote-dash--narrowed-sequences nil
  "List of sequence-ID strings to narrow to, or nil to show all sequences.")

(defvar-local denote-dash--active-directory nil
  "Directory path restriction, or nil to show notes from all directories.")

(defvar-local denote-dash--grep-filter nil
  "Regexp restricting displayed notes to those whose content matches it.
Independent of `denote-dash--current-filter' (keywords/expression) and
`denote-dash--narrowed-sequences' (sequence prefixes) — all three combine
with AND in `denote-dash--file-visible-p'. nil shows all notes regardless
of content.")

(defvar-local denote-dash--todo-filter nil
  "When non-nil, restrict displayed notes to those with active TODOs.
May be t to match any active TODO keyword, or a list of keyword strings.")

(defvar denote-dash-column-order
  '(sequence fold todo filename title id keywords directory modified git review reviewdate)
  "Canonical display order for columns; determines left-to-right position.")

(defvar denote-dash--persisted-columns nil
  "Column list saved across sessions for `*denote-dash*'.")

(defvar-local denote-dash--visible-columns nil
  "Ordered list of column symbols currently displayed.")

(defvar-local denote-dash--fold-state nil
  "Hash table mapping sequence-id string to fold state symbol.
Absent entries default to `subtree'.  States: `folded', `children', `subtree'.")

(defvar-local denote-dash--global-cycle-depth nil
  "Integer maximum visible depth for global S-TAB cycle, or nil for per-node state.")

(defvar-local denote-dash--show-non-sequence t
  "When nil, notes without a sequence ID are hidden.")

(defvar-local denote-dash--column-widths nil
  "Alist of (COLUMN . WIDTH) overrides for this buffer.")

(cl-defstruct denote-dash-view
  name
  filter
  narrowed-sequences
  active-directory
  grep-filter
  show-non-sequence
  visible-columns
  sort-column
  sort-direction
  column-widths
  todo-filter)

(defvar denote-dash-saved-views nil
  "List of `denote-dash-view' structures representing saved filter views.
Persisted across sessions via `savehist-mode'.")

(defvar-local denote-dash--clone-buffer-name nil
  "Persistent name for a cloned dashboard buffer.")

(defvar-local denote-dash--last-bookmark-name nil
  "Most recently saved or jumped view name in this buffer.")

;;; Module-level cache

(defvar-local denote-dash--git-cache nil
  "Hash table of relative-path → git-status-char, invalidated on refresh.")

(defvar-local denote-dash--entry-cache nil
  "File to (MTIME . METADATA) cache for dashboard and hierarchy views.")

(defvar-local denote-dash--view-files nil
  "Cached scoped file pool for dashboard filtering.")

(defvar-local denote-dash--view-initialized nil
  "Non-nil once this buffer's file pool has been collected.")

(defvar-local denote-dash--legacy-view-signature nil
  "Last synchronized values of the legacy view controls.")

(defvar-local denote-dash--hierarchy-scope nil
  "Prefix and depth of this hierarchy buffer.")
(put 'denote-dash--hierarchy-scope 'permanent-local t)

(defvar-local denote-dash--hierarchy-direct-files nil
  "Files directly matching the hierarchy's filters.")

(defvar-local denote-dash--hierarchy-context-files nil
  "Ancestor files retained only to preserve outline structure.")

;;; Sequence utilities

(defun denote-dash--char-digit-p (c)
  "Return non-nil if character C is an ASCII decimal digit."
  (and (>= c ?0) (<= c ?9)))

(defun denote-dash--sequence-descendant-p (ancestor descendant)
  "Return non-nil if DESCENDANT is a descendant of ANCESTOR.
Both are sequence ID strings using the denote alphanumeric scheme, where
hierarchy levels alternate between digit and letter characters."
  (when (and ancestor descendant
             (not (string= ancestor descendant))
             (string-prefix-p ancestor descendant))
    (let ((next-char (aref descendant (length ancestor)))
          (last-char (aref ancestor (1- (length ancestor)))))
      (not (eq (denote-dash--char-digit-p last-char)
               (denote-dash--char-digit-p next-char))))))

(defun denote-dash--sequence-depth (seq-id)
  "Return the nesting depth of SEQ-ID (0 = root, 1 = first child level, etc.)."
  (if (or (null seq-id) (string-empty-p seq-id))
      0
    (let ((depth 0)
          (prev nil))
      (dolist (c (string-to-list seq-id) depth)
        (when (and prev
                   (not (eq (denote-dash--char-digit-p prev)
                            (denote-dash--char-digit-p c))))
          (setq depth (1+ depth)))
        (setq prev c)))))

(defun denote-dash--direct-child-p (parent child)
  "Return non-nil if CHILD is an immediate child of PARENT.
Both are sequence ID strings in the sequence hierarchy."
  (and (denote-dash--sequence-descendant-p parent child)
       (= (denote-dash--sequence-depth child)
          (1+ (denote-dash--sequence-depth parent)))))

(defun denote-dash--sequence-in-narrow-p (seq-id narrowed)
  "Return non-nil if SEQ-ID equals or descends from a sequence in NARROWED."
  (seq-some (lambda (n) (or (string= n seq-id)
                            (denote-dash--sequence-descendant-p n seq-id)))
            narrowed))

;;; Filter expression evaluator

(defun denote-dash--matches-tags-p (keywords specs)
  "Evaluate left-to-right tag specs SPECS against KEYWORDS.
SPECS is a list of strings, each formatted as \"+tag\" (or bare
\"tag\") or \"-tag\".  If the first spec starts with \"-\", evaluation
starts with t (all included) and \"-tag\" excludes matching notes,
while \"+tag\" re-includes them.  If the first spec starts with \"+\" or
is bare, evaluation starts with nil (none included) and \"+tag\"
includes matching notes, while \"-tag\" excludes them."
  (when specs
    (let* ((first (car specs))
           (start-with-minus (string-prefix-p "-" first))
           (matched (if start-with-minus t nil)))
      (dolist (spec specs matched)
        (let* ((is-minus (string-prefix-p "-" spec))
               (tag (if (or (string-prefix-p "+" spec) (string-prefix-p "-" spec))
                        (substring spec 1)
                      spec))
               (has-tag (member tag keywords)))
          (when has-tag
            (setq matched (not is-minus))))))))

(defun denote-dash--matches-p (keywords expr)
  "Return non-nil if KEYWORDS (list of strings) satisfies filter EXPR.
EXPR may be: nil (match all), a string, (tags ...),
or (or ...), (and ...), (not ...) compound forms."
  (pcase expr
    ('nil           t)
    ((pred stringp) (denote-dash--matches-tags-p keywords (list expr)))
    (`(tags . ,specs) (denote-dash--matches-tags-p keywords specs))
    (`(or  . ,args) (seq-some   (lambda (e) (denote-dash--matches-p keywords e)) args))
    (`(and . ,args) (seq-every-p (lambda (e) (denote-dash--matches-p keywords e)) args))
    (`(not ,arg)    (not (denote-dash--matches-p keywords arg)))))

(defun denote-dash--valid-filter-p (expr)
  "Return non-nil if EXPR is a syntactically valid filter expression."
  (pcase expr
    ('nil t)
    ((pred stringp) t)
    (`(tags . ,specs) (and specs (seq-every-p #'stringp specs)))
    (`(or  . ,args) (seq-every-p #'denote-dash--valid-filter-p args))
    (`(and . ,args) (seq-every-p #'denote-dash--valid-filter-p args))
    (`(not ,arg)    (denote-dash--valid-filter-p arg))
    (_ nil)))

;;; Directory utilities

(defun denote-dash--all-directories ()
  "Return list of all configured denote directories."
  (if (listp denote-directory) denote-directory (list denote-directory)))

(defun denote-dash--denote-root ()
  "Return the first denote directory as an expanded absolute path."
  (expand-file-name (car (denote-dash--all-directories))))

;;; Git status

(defun denote-dash--build-git-cache ()
  "Run git status on denote root and return hash table of path → status char."
  (let ((cache (make-hash-table :test #'equal))
        (root (denote-dash--denote-root)))
    (when (file-directory-p (expand-file-name ".git" root))
      (with-temp-buffer
        (when (zerop (call-process "git" nil t nil "-C" root "status" "--porcelain"))
          (goto-char (point-min))
          (while (re-search-forward "^\\(.\\).? \\(.*\\)$" nil t)
            (setf (map-elt cache (match-string 2)) (match-string 1))))))
    cache))

(defun denote-dash--git-status-char (file)
  "Return git status character for FILE, or space if clean/untracked."
  (when denote-dash--git-cache
    (or (map-elt denote-dash--git-cache
                 (file-relative-name file (denote-dash--denote-root)))
        " ")))

;;; Review status

(defun denote-dash--review-pending-p (file)
  "Return non-nil if FILE has no reviewdate or its reviewdate is stale.
Staleness is controlled by `denote-dash-review-interval-days'."
  (let* ((denote-file-type (denote-filetype-heuristics file))
         (reviewdate (if dashux-mode
                         (plist-get (denote-dash--view-metadata file) :reviewdate)
                       (denote-review-check-date-of-file
                        file (denote-review-search-regexp-for-filetype)))))
    (or (null reviewdate)
        (time-less-p (days-to-time denote-dash-review-interval-days)
                     (time-since (date-to-time reviewdate))))))

;;; Fold state

(defun denote-dash--fold-visible-p (seq-id all-seq-ids)
  "Return non-nil if a note with SEQ-ID is visible given current fold state.
ALL-SEQ-IDS is the precomputed list of all sequence IDs in the collection."
  (if (null seq-id)
      t
    (cond
     (denote-dash--global-cycle-depth
      (<= (denote-dash--sequence-depth seq-id) denote-dash--global-cycle-depth))
     (t
      (seq-every-p
       (lambda (anc)
         (let ((state (map-elt denote-dash--fold-state anc 'subtree)))
           (cond
            ((eq state 'folded)   nil)
            ((eq state 'children) (denote-dash--direct-child-p anc seq-id))
            (t                    t))))
       (seq-filter (lambda (c) (denote-dash--sequence-descendant-p c seq-id))
                   all-seq-ids))))))

(defun denote-dash--fold-indicator (seq-id)
  "Return a bold one-character fold state indicator for SEQ-ID."
  (if (null seq-id)
      " "
    (let ((face (if (facep 'dashux-fold-indicator) 'dashux-fold-indicator 'bold)))
      (pcase (map-elt denote-dash--fold-state seq-id 'subtree)
        ('folded   (propertize "▸" 'face face))
        ('children (propertize "▾" 'face face))
        (_         " ")))))

;;; ID formatting

(defun denote-dash--format-id (id)
  "Format Denote ID string ID (YYYYMMDDTHHmmSS) as YYYY-MM-DD HH:mm:ss."
  (if (and id (= (length id) 15))
      (format "%s-%s-%s %s:%s:%s"
              (substring id 0 4) (substring id 4 6) (substring id 6 8)
              (substring id 9 11) (substring id 11 13) (substring id 13 15))
    (or id "")))

;;; Data layer

(defun denote-dash--file-grep-matches-p (file regexp)
  "Return non-nil if FILE's contents match REGEXP.
Reads the whole file into a temporary buffer; only called while
`denote-dash--grep-filter' is set, i.e. on an explicit refresh with a
content filter active, not on every keystroke."
  (if dashux-mode
      (string-match-p regexp (or (plist-get (denote-dash--view-metadata file) :content) ""))
    (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (re-search-forward regexp nil t))))

(defun denote-dash--file-visible-p (file all-seq-ids)
  "Return non-nil if FILE should appear given current filter and fold state.
Evaluates current filter, directory, grep filter, TODO filter, and fold
state against FILE and ALL-SEQ-IDS."
  (let ((seq-id (denote-retrieve-filename-signature file)))
    (and (denote-dash--matches-p (denote-extract-keywords-from-path file)
                                 denote-dash--current-filter)
         (or (null denote-dash--narrowed-sequences)
             (and seq-id (denote-dash--sequence-in-narrow-p seq-id denote-dash--narrowed-sequences)))
         (or (null denote-dash--active-directory)
             (string-prefix-p (expand-file-name denote-dash--active-directory) file))
         (or (null denote-dash--grep-filter)
             (denote-dash--file-grep-matches-p file denote-dash--grep-filter))
         (or (null denote-dash--todo-filter)
             (denote-dash--note-todo-status
              file (when (listp denote-dash--todo-filter) denote-dash--todo-filter)))
         (or denote-dash--show-non-sequence seq-id)
         (denote-dash--fold-visible-p seq-id all-seq-ids))))

(defun denote-dash--entry-title (file)
  "Return the title for FILE based on `denote-dash-title-source'."
  (if (eq denote-dash-title-source 'front-matter)
      (if dashux-mode
          (plist-get (denote-dash--view-metadata file) :title)
        (denote-retrieve-title-or-filename file (denote-filetype-heuristics file)))
    (or (denote-retrieve-filename-title file) (file-name-base file))))

(defun denote-dash--entry-column-value (file col seq-id)
  "Return the formatted string value for column COL on FILE with SEQ-ID."
  (pcase col
    ('fold        (denote-dash--fold-indicator seq-id))
    ('sequence    (or seq-id ""))
    ('todo        (or (if dashux-mode
                         (plist-get (denote-dash--view-metadata file) :todo)
                       (denote-dash--note-todo-status
                       file (when (listp denote-dash--todo-filter)
                              denote-dash--todo-filter)))
                      ""))
    ('filename    (file-name-nondirectory file))
    ('title       (denote-dash--entry-title file))
    ('keywords    (string-join (denote-extract-keywords-from-path file) " "))
    ('modified    (format-time-string "%Y-%m-%d"
                                      (if dashux-mode
                                          (car (map-elt denote-dash--entry-cache file))
                                        (file-attribute-modification-time (file-attributes file)))))
    ('id          (denote-dash--format-id (denote-retrieve-filename-identifier file)))
    ('directory   (file-relative-name (file-name-directory file) (denote-dash--denote-root)))
    ('git         (or (denote-dash--git-status-char file) " "))
    ('review      (funcall denote-dash-review-indicator-function
                           (denote-dash--review-pending-p file)))
    ('reviewdate  (or (if dashux-mode
                         (plist-get (denote-dash--view-metadata file) :reviewdate)
                       (denote-review-check-date-of-file
                        file (denote-review-search-regexp-for-filetype)))
                      ""))
    (_            "")))

(defun denote-dash--file-entry (file)
  "Return the `tabulated-list-mode' entry for FILE."
  (let* ((seq-id (denote-retrieve-filename-signature file))
         (cols (mapcar (lambda (col) (denote-dash--entry-column-value file col seq-id))
                       denote-dash--visible-columns)))
    (list file (apply #'vector cols))))

(defun denote-dash--compute-entries ()
  "Return the full list of `tabulated-list-mode' entries for the current state."
  (let* ((files (if dashux-mode (denote-dash--view-items) (denote-directory-files)))
         (all-seq-ids (seq-keep #'denote-retrieve-filename-signature files)))
    (thread-last (if dashux-mode
                     (dashux-filter-items (dashux-backend-for-mode) dashux--current files)
                   files)
      (seq-filter (lambda (file)
                    (if dashux-mode
                        (denote-dash--fold-visible-p
                         (denote-retrieve-filename-signature file) all-seq-ids)
                      (denote-dash--file-visible-p file all-seq-ids))))
      (seq-map #'denote-dash--file-entry))))

;;; Column format

(defun denote-dash--column-width (col)
  "Return display width for COL, consulting buffer-local overrides first."
  (if (eq col 'sequence)
      (seq-reduce #'max
                  (seq-map (lambda (entry)
                             (string-width (aref (cadr entry)
                                                 (seq-position denote-dash--visible-columns 'sequence))))
                           tabulated-list-entries)
                  (or (alist-get col denote-dash--column-widths)
                      denote-dash-sequence-column-width))
    (or (alist-get col denote-dash--column-widths)
      (pcase col
        ('fold      1)
        ('todo      12)
        ('filename  40)
        ('title     44)
        ('keywords  25)
        ('modified  10)
        ('id        19)
        ('directory 20)
        ('git       1)
        ('review    3)
        ('reviewdate 10)
        (_          10)))))

(defun denote-dash--sequence-sort-predicate (entry1 entry2)
  "Sort predicate for the Sequence column in `denote-dash'.
Compares ENTRY1 and ENTRY2 by sequence signature using natural sequence
ordering (`denote-sequence--pad'). Unsequenced notes are sorted to the end
in both ascending and descending order."
  (let* ((file1 (car entry1))
         (file2 (car entry2))
         (seq1 (and file1 (denote-retrieve-filename-signature file1)))
         (seq2 (and file2 (denote-retrieve-filename-signature file2)))
         (flip (cdr-safe tabulated-list-sort-key)))
    (cond
     ((and seq1 seq2)
      (string< (denote-sequence--pad seq1 'all)
               (denote-sequence--pad seq2 'all)))
     (seq1 (not flip))
     (seq2 flip)
     (t (string< (or (and file1 (file-name-nondirectory file1)) "")
                 (or (and file2 (file-name-nondirectory file2)) ""))))))

(defun denote-dash--sort-key-valid-p (key)
  "Return non-nil if KEY column exists in `tabulated-list-format'."
  (and key
       (vectorp tabulated-list-format)
       (seq-some (lambda (col) (equal (car col) (car key)))
                 tabulated-list-format)))

(defun denote-dash--setup-columns ()
  "Configure `tabulated-list-format' from visible columns and reinit header."
  (setq tabulated-list-format
        (apply #'vector
               (seq-map (lambda (col)
                          (pcase col
                            ('fold      (list "" (denote-dash--column-width 'fold) nil))
                            ('sequence  (list "Seq" (denote-dash--column-width 'sequence) #'denote-dash--sequence-sort-predicate))
                            ('todo      (list "TODO" (denote-dash--column-width 'todo) t))
                            ('filename  (list "Filename" (denote-dash--column-width 'filename) t))
                            ('title     (list "Title" (denote-dash--column-width 'title) t))
                            ('keywords  (list "Keywords" (denote-dash--column-width 'keywords) t))
                            ('modified  (list "Modified" (denote-dash--column-width 'modified) t))
                            ('id        (list "ID" (denote-dash--column-width 'id) t))
                            ('directory (list "Dir" (denote-dash--column-width 'directory) t))
                            ('git       (list "G" (denote-dash--column-width 'git) nil))
                            ('review    (list "Rev" (denote-dash--column-width 'review) nil))
                            ('reviewdate (list "Reviewdate" (denote-dash--column-width 'reviewdate) t))))
                        denote-dash--visible-columns)))
  (tabulated-list-init-header)
  (unless (denote-dash--sort-key-valid-p tabulated-list-sort-key)
    (if (and denote-dash-default-sort-key
             (denote-dash--sort-key-valid-p denote-dash-default-sort-key))
        (setq tabulated-list-sort-key (copy-sequence denote-dash-default-sort-key))
      (setq tabulated-list-sort-key nil))))

;;; Refresh

(defun denote-dash-refresh ()
  "Rebuild and redisplay the *denote-dash* buffer."
  (interactive)
  (when dashux-mode
    (denote-dash--view-refresh-files)
    (denote-dash--view-import-legacy))
  (when (member 'git denote-dash--visible-columns)
    (setq denote-dash--git-cache (denote-dash--build-git-cache)))
  (setq tabulated-list-entries (denote-dash--compute-entries))
  (denote-dash--setup-columns)
  (tabulated-list-print t)
  (denote-dash--redraw-marks)
  (denote-dash--sync-buffer-name))

;;; Mode definition

(defvar-keymap denote-dash-narrow-map
  :doc "Keymap for sequence narrowing in `denote-dash-mode'.")
(keymap-set denote-dash-narrow-map "s" #'denote-dash-narrow-to-sequence)
(keymap-set denote-dash-narrow-map "t" #'denote-dash-toggle-sequence-narrow)
(keymap-set denote-dash-narrow-map "w" #'denote-dash-widen)

(defvar-keymap denote-dash-bookmark-map
  :doc "Keymap for bookmark/saved view commands in `denote-dash-mode'.")
(keymap-set denote-dash-bookmark-map "s" #'denote-dash-bookmark-save)
(keymap-set denote-dash-bookmark-map "j" #'denote-dash-bookmark-jump)
(keymap-set denote-dash-bookmark-map "o" #'denote-dash-open-view)
(keymap-set denote-dash-bookmark-map "c" #'denote-dash-clone-view)
(keymap-set denote-dash-bookmark-map "d" #'denote-dash-bookmark-delete)
(keymap-set denote-dash-bookmark-map "r" #'denote-dash-bookmark-rename)

(defvar-keymap denote-dash-mode-map
  :doc "Keymap for `denote-dash-mode'.")
(keymap-set denote-dash-mode-map "RET" #'denote-dash-open-note)
(keymap-set denote-dash-mode-map "o" #'denote-dash-open-note-other-window)
(keymap-set denote-dash-mode-map "/" #'denote-dash-filter-menu)
(keymap-set denote-dash-mode-map "f" #'denote-dash-filter)
(keymap-set denote-dash-mode-map "-" #'denote-dash-clear-filter)
(keymap-set denote-dash-mode-map "e" #'denote-dash-filter-expression)
(keymap-set denote-dash-mode-map "s" #'denote-dash-filter-shortcut)
(keymap-set denote-dash-mode-map "d" #'denote-dash-cycle-directory)
(keymap-set denote-dash-mode-map "c" #'denote-dash-column-transient)
(keymap-set denote-dash-mode-map "<tab>" #'denote-dash-cycle-fold)
(keymap-set denote-dash-mode-map "S-<tab>" #'denote-dash-global-cycle)
(keymap-set denote-dash-mode-map "M-<tab>" #'denote-dash-expand-all)
(keymap-set denote-dash-mode-map "z" #'denote-dash-collapse-all)
(keymap-set denote-dash-mode-map "t" #'denote-dash-toggle-non-sequence)
(keymap-set denote-dash-mode-map "r" #'denote-rename-file-using-front-matter)
(keymap-set denote-dash-mode-map "n" #'next-line)
(keymap-set denote-dash-mode-map "p" #'previous-line)
(keymap-set denote-dash-mode-map "g" #'denote-dash-refresh)
(keymap-set denote-dash-mode-map "?" #'denote-dash-dispatch)
(keymap-set denote-dash-mode-map "l" #'denote-tree-lint-sequences)
(keymap-set denote-dash-mode-map "M-r" #'denote-tree-swap-with-parent)
(keymap-set denote-dash-mode-map "M-p" #'denote-tree-swap-with-previous)
(keymap-set denote-dash-mode-map "M-n" #'denote-tree-swap-with-next)
(keymap-set denote-dash-mode-map "k" #'denote-tree-retag-sequence)
(keymap-set denote-dash-mode-map "m" #'denote-tree-reparent)
(keymap-set denote-dash-mode-map "u" #'denote-tree-renumber-recursive)
(keymap-set denote-dash-mode-map "i" #'denote-tree-insert-sequence-note)
(keymap-set denote-dash-mode-map "h" #'denote-tree-fix-sequence-frontmatter)
(keymap-set denote-dash-mode-map "y" #'denote-tree-fix-all-sequence-frontmatter)
(keymap-set denote-dash-mode-map "C-c C-r" #'denote-tree-repack-children)
(keymap-set denote-dash-mode-map "v" (cons "views" dashux-map))
(keymap-set denote-dash-mode-map "x" #'denote-dash-capture-open-items)
(keymap-set denote-dash-mode-map "T" #'denote-dash-toggle-todo-filter)
(keymap-set denote-dash-mode-map "A" #'denote-dash-create-agenda-items)
(keymap-set denote-dash-mode-map "q" #'quit-window)
(keymap-set denote-dash-mode-map "N" #'denote)
(keymap-set denote-dash-mode-map "w" denote-dash-narrow-map)
(keymap-set denote-dash-mode-map "b" (cons "views" dashux-map))


(define-derived-mode denote-dash-mode tabulated-list-mode "ddash"
  "Major mode for browsing and filtering Denote notes.

\\{denote-dash-mode-map}"
  (setq-local denote-dash--fold-state (make-hash-table :test #'equal))
  (setq-local tabulated-list-padding 2)
  (setq-local denote-tree-marked-files-function #'denote-dash--marked-files)
  (unless (local-variable-p 'denote-dash--current-filter)
    (setq-local denote-dash--current-filter denote-dash-default-filter))
  (let ((cols (or denote-dash--persisted-columns denote-dash-initial-columns)))
    (setq-local denote-dash--visible-columns
                (seq-filter (lambda (c) (member c cols)) denote-dash-column-order)))
  (denote-dash--setup-columns)
  (setq-local revert-buffer-function (lambda (&rest _) (denote-dash-refresh)))
  (setq denote-dash--entry-cache (make-hash-table :test #'equal))
  (denote-dash--migrate-views)
  (dashux-mode 1)
  (setq denote-dash--legacy-view-signature (denote-dash--view-legacy-values)))

;;; Entry point

;;;###autoload
(defun denote-dash ()
  "Open or switch to the *denote-dash* buffer."
  (interactive)
  (let ((buf (get-buffer-create "*denote-dash*")))
    (pop-to-buffer buf)
    (unless (derived-mode-p 'denote-dash-mode)
      (denote-dash-mode))
    (denote-dash-refresh)))

;;;###autoload
(defun denote-dash-todo-files ()
  "Open a `denote-dash' buffer listing notes with active TODOs by file name."
  (interactive)
  (let ((buf (get-buffer-create "*denote-dash: active TODOs*")))
    (pop-to-buffer buf)
    (unless (derived-mode-p 'denote-dash-mode)
      (denote-dash-mode))
    (setq-local denote-dash--current-filter nil)
    (setq-local denote-dash--todo-filter t)
    (setq-local denote-dash--clone-buffer-name "*denote-dash: active TODOs*")
    (setq-local denote-dash--visible-columns
                (seq-filter (lambda (c) (member c '(sequence todo filename title keywords)))
                            denote-dash-column-order))
    (setq tabulated-list-sort-key '("Filename" . nil))
    (denote-dash-refresh)
    (denote-dash--view-establish-base "active TODOs")))

;;; Buffer management

(defun denote-dash--note-buffers ()
  "Return the list of live buffers visiting a Denote note file."
  (seq-filter
   (lambda (buf)
     (when-let* ((file (buffer-file-name buf)))
       (denote-file-has-identifier-p file)))
   (buffer-list)))

(defun denote-dash--close-note-buffer (buf)
  "Close Denote note buffer BUF, prompting to save if modified.
Returns a cons cell (SAVED-P . STALE-NAME)."
  (with-current-buffer buf
    (let ((saved nil)
          (stale-name nil)
          (fname (buffer-file-name)))
      (when (buffer-modified-p)
        (cond
         ((not (and fname (file-exists-p fname)))
          (setq stale-name (buffer-name))
          (if (yes-or-no-p
               (format "%s: file no longer exists on disk; save anyway (recreates it)? "
                       (buffer-name)))
              (progn (save-buffer) (setq saved t))
            (set-buffer-modified-p nil)))
         ((y-or-n-p (format "Save %s? " (buffer-name)))
          (save-buffer)
          (setq saved t))
         (t (set-buffer-modified-p nil))))
      (kill-buffer buf)
      (cons saved stale-name))))

;;;###autoload
(defun denote-dash-close-all-notes ()
  "Close every open Denote note buffer, prompting to save modified ones.
For a modified buffer whose file no longer exists on disk — for example
because a sequence operation renamed it out from under the buffer — the
user is informed and asked whether to save (which recreates the file) or
discard the changes."
  (interactive)
  (let ((buffers (denote-dash--note-buffers)))
    (if (null buffers)
        (message "No open Denote note buffers")
      (let ((closed 0)
            (saved 0)
            (stale nil))
        (dolist (buf buffers)
          (pcase-let ((`(,buf-saved . ,buf-stale) (denote-dash--close-note-buffer buf)))
            (when buf-saved (setq saved (1+ saved)))
            (when buf-stale (push buf-stale stale))
            (setq closed (1+ closed))))
        (message "Closed %d Denote buffer%s (%d saved)%s"
                 closed (if (= closed 1) "" "s") saved
                 (if stale
                     (format "; %d had missing files: %s"
                             (length stale) (string-join (nreverse stale) ", "))
                   ""))))))

;;;###autoload
(defun denote-dash-save-and-kill-all-notes ()
  "Save every modified Denote note buffer, then kill all Denote note buffers.
Unlike `denote-dash-close-all-notes', this does not prompt per buffer:
modified buffers are saved unconditionally before every Denote buffer is
killed."
  (interactive)
  (let ((buffers (denote-dash--note-buffers))
        (saved 0))
    (if (null buffers)
        (message "No open Denote note buffers")
      (seq-do
       (lambda (buf)
         (with-current-buffer buf
           (when (buffer-modified-p)
             (save-buffer)
             (setq saved (1+ saved))))
         (kill-buffer buf))
       buffers)
      (message "Saved %d and killed %d Denote buffer%s"
               saved (length buffers) (if (= (length buffers) 1) "" "s")))))

;;; Sequence hierarchy switch-or-view

;;;###autoload
(defun denote-dash-hierarchy-switch-or-view ()
  "Select a visible hierarchy view window, or open a new one.
When a window already displays a `denote-sequence-hierarchy-mode' buffer,
select it instead of opening a duplicate view via
`denote-sequence-view-hierarchy'."
  (interactive)
  (if-let* ((window (seq-find (lambda (win)
                                 (with-current-buffer (window-buffer win)
                                   (derived-mode-p 'denote-sequence-hierarchy-mode)))
                               (window-list))))
      (select-window window)
    (call-interactively #'denote-sequence-view-hierarchy)))

;;;###autoload
(defun denote-dash-hierarchy-view-by-note (&optional depth)
  "View the sequence hierarchy scoped to a note chosen via ACR.
Prompts for a Denote note with `denote-dash-note-prompt' and uses its
sequence signature as the prefix for `denote-sequence-view-hierarchy',
rather than typing a raw sequence string.  With a prefix argument, also
prompt for DEPTH via `denote-sequence-depth-prompt'."
  (interactive (list (when current-prefix-arg (denote-sequence-depth-prompt))))
  (let* ((file (denote-dash-note-prompt "Hierarchy for note: "))
         (prefix (or (denote-retrieve-filename-signature file)
                     (user-error "Selected note has no sequence signature"))))
    (denote-sequence-view-hierarchy prefix depth)))

;;; Sequence hierarchy buffer directory

(defun denote-dash--hierarchy-sync-directory ()
  "Set `default-directory' to point's file, else first Denote directory.
Each line in a `denote-sequence-view-hierarchy' buffer carries the note
path in the `denote-sequence-hierarchy-file' text property; in a
`denote-dash-mode' buffer it is the row id."
  (setq default-directory
        (or (when-let* ((file (if (derived-mode-p 'denote-dash-mode)
                                  (tabulated-list-get-id)
                                (get-text-property (point) 'denote-sequence-hierarchy-file))))
              (file-name-directory file))
            (car (denote-directories))
            default-directory)))

(defun denote-dash--hierarchy-setup-directory ()
  "Initialize hierarchy `default-directory' and track point movement."
  (denote-dash--hierarchy-sync-directory)
  (add-hook 'post-command-hook #'denote-dash--hierarchy-sync-directory nil t))

(add-hook 'denote-sequence-hierarchy-mode-hook #'denote-dash--hierarchy-setup-directory)
(add-hook 'denote-dash-mode-hook #'denote-dash--hierarchy-setup-directory)

;; `denote-sequence-hierarchy-find-file' opens via `denote-open-link-function',
;; which defaults to `find-file-other-window'.  Selecting a note from the
;; hierarchy should replace it in the current window instead; `winner-mode'
;; (enabled globally) lets the user get back with `winner-undo'.
(defun denote-dash--hierarchy-use-same-window ()
  "Make note selection in a hierarchy buffer open in the current window."
  (setq-local denote-open-link-function #'find-file))

(add-hook 'denote-sequence-hierarchy-mode-hook #'denote-dash--hierarchy-use-same-window)

(defun denote-dash--hierarchy-file-matches-filter-p (file)
  "Return non-nil if FILE satisfies the active hierarchy tag filter."
  (let* ((keywords (denote-extract-keywords-from-path file))
         (excluded (or denote-dash-hierarchy--excluded-tags denote-dash-hierarchy-excluded-tags))
         (filter denote-dash-hierarchy--tag-filter))
    (and (if excluded
             (not (seq-some (lambda (tag) (member tag keywords)) excluded))
           t)
         (if filter
             (denote-dash--matches-p keywords filter)
           t))))

(defun denote-dash--advice-hierarchy-format-entry (orig-fn indent sequence title keywords)
  "Advice to optionally omit KEYWORDS in hierarchy format entry.
Respects `denote-dash-hierarchy--show-tags'
(or `denote-dash-hierarchy-show-tags')."
  (let ((show (if (eq denote-dash-hierarchy--show-tags :unset)
                  denote-dash-hierarchy-show-tags
                denote-dash-hierarchy--show-tags)))
    (funcall orig-fn indent sequence title (if show keywords nil))))

(defun denote-dash--advice-hierarchy-insert (orig-fn file)
  "Conditionally insert FILE in hierarchy if it matches tag filter."
  (cond
   ((and dashux-mode (derived-mode-p 'denote-sequence-hierarchy-mode))
    (when (or (member file denote-dash--hierarchy-direct-files)
              (member file denote-dash--hierarchy-context-files))
      (let* ((sequence (denote-retrieve-filename-signature file))
             (depth (denote-sequence-depth sequence))
             (metadata (denote-dash--view-metadata file))
             (entry (denote-sequence--format-hierarchy-entry
                     (make-string (* (1- depth) denote-sequence-hierarchy-indentation) ?\s)
                     sequence (plist-get metadata :title)
                     (string-join (plist-get metadata :keywords) "_")))
             (start (point)))
        (insert (propertize entry 'denote-sequence-hierarchy-level depth
                            'denote-sequence-hierarchy-file file) "\n")
        (when (member file denote-dash--hierarchy-context-files)
          (add-face-text-property start (point) 'shadow t)))))
   ((denote-dash--hierarchy-file-matches-filter-p file) (funcall orig-fn file))))

(defun denote-dash--hierarchy-setup-filters ()
  "Initialize hierarchy buffer local variables for filtering and tag display."
  (when (eq denote-dash-hierarchy--show-tags :unset)
    (setq-local denote-dash-hierarchy--show-tags denote-dash-hierarchy-show-tags))
  (unless (local-variable-p 'denote-dash-hierarchy--excluded-tags)
    (setq-local denote-dash-hierarchy--excluded-tags (copy-sequence denote-dash-hierarchy-excluded-tags)))
  (unless denote-dash--entry-cache
    (setq denote-dash--entry-cache (make-hash-table :test #'equal)))
  (dashux-mode 1)
  (when denote-dash--hierarchy-scope
    (denote-dash--hierarchy-view-render dashux--current)))

(add-hook 'denote-sequence-hierarchy-mode-hook #'denote-dash--hierarchy-setup-filters)

;;;###autoload
(defun denote-dash-hierarchy-toggle-show-tags ()
  "Toggle display of tags in the current sequence hierarchy buffer."
  (interactive)
  (let ((current (if (eq denote-dash-hierarchy--show-tags :unset)
                     denote-dash-hierarchy-show-tags
                   denote-dash-hierarchy--show-tags)))
    (setq denote-dash-hierarchy--show-tags (not current)))
  (revert-buffer)
  (message "Hierarchy tags display: %s" (if denote-dash-hierarchy--show-tags "shown" "hidden")))

;;;###autoload
(defun denote-dash-hierarchy-filter (tag)
  "Filter hierarchy view to notes matching TAG.
TAG can be a tag string or a filter expression."
  (interactive
   (list
    (let ((all-tags (denote-dash--all-keywords)))
      (completing-read "Filter hierarchy by tag: " all-tags nil t))))
  (if dashux-mode
      (dashux-add-clause (list (if (stringp tag) 'tag 'expression) '+ tag))
    (setq denote-dash-hierarchy--tag-filter tag)
    (revert-buffer)
    (message "Filtered hierarchy by: %s" tag)))

;;;###autoload
(defun denote-dash-hierarchy-exclude-tag (tag)
  "Exclude notes with TAG from the hierarchy view."
  (interactive
   (list
    (let ((all-tags (denote-dash--all-keywords)))
      (completing-read "Exclude tag from hierarchy: " all-tags nil t))))
  (if dashux-mode
      (dashux-add-clause (list 'tag '- tag))
    (let ((current (or denote-dash-hierarchy--excluded-tags denote-dash-hierarchy-excluded-tags)))
    (setq denote-dash-hierarchy--excluded-tags (cons tag current)))
  (revert-buffer)
  (message "Excluded tag '%s' from hierarchy" tag)))

;;;###autoload
(defun denote-dash-hierarchy-clear-filter ()
  "Clear active tag filters in the current sequence hierarchy buffer."
  (interactive)
  (if dashux-mode
      (dashux-reset-to-base)
    (setq denote-dash-hierarchy--tag-filter nil)
  (setq denote-dash-hierarchy--excluded-tags nil)
  (revert-buffer)
  (message "Cleared hierarchy tag filters")))


;;; Sequence hierarchy origin tracking

(defvar-local denote-dash--hierarchy-origin-buffer nil
  "Hierarchy buffer the current note was opened from, or nil.")

(defun denote-dash--hierarchy-kill-return-to-origin ()
  "Switch windows showing this buffer back to its hierarchy origin, if live.
Added to `kill-buffer-hook' by `denote-dash--advice-hierarchy-track-origin' so
that killing a note opened from a hierarchy view returns focus to that
view rather than to whatever `switch-to-prev-buffer' picks next."
  (when (buffer-live-p denote-dash--hierarchy-origin-buffer)
    (seq-do (lambda (window) (set-window-buffer window denote-dash--hierarchy-origin-buffer))
            (get-buffer-window-list (current-buffer) nil t))))

(defun denote-dash--advice-hierarchy-track-origin (fn &rest args)
  "Record the hierarchy buffer FN was called from on the note buffer it opens.
`denote-sequence-hierarchy-find-file' is only invoked from a
`denote-sequence-hierarchy-mode' buffer, so the buffer current when FN is
called is always that origin."
  (let ((origin (current-buffer)))
    (apply fn args)
    (unless (eq (current-buffer) origin)
      (setq-local denote-dash--hierarchy-origin-buffer origin)
      (add-hook 'kill-buffer-hook #'denote-dash--hierarchy-kill-return-to-origin nil t))))


;;; Sequence prefix matching

(defun denote-dash--advice-sequence-prefix-p (prefix sequence)
  "Return non-nil if SEQUENCE starts with the components in PREFIX.
Replaces `denote-sequence--sequence-prefix-p', which also demands that
SEQUENCE use `denote-sequence-scheme'.  With a numeric scheme and notes
signed in the alphanumeric scheme (7a11, 7a11a2), that demand rejects every
note, so a hierarchy view scoped to a sequence reports \"No sequences
found\".  `denote-sequence-split' already reads either scheme."
  (let ((components (denote-sequence-split sequence)))
    (equal prefix (seq-take components (length prefix)))))

;;; Series and buffer naming

(defun denote-dash--series-label (seq)
  "Return \"SEQ Title\" for sequence SEQ, or just SEQ without a titled note."
  (if-let* ((file (denote-sequence-get-path seq))
            (title (denote-retrieve-title-or-filename file (denote-filetype-heuristics file)))
            ((not (string-blank-p title))))
      (format "%s %s" seq title)
    seq))

(defun denote-dash--sequences-label (seqs)
  "Return a short label for the sequence list SEQS, or nil when empty."
  (when seqs
    (concat (denote-dash--series-label (car seqs))
            (when (cdr seqs)
              (format " +%d" (length (cdr seqs)))))))

(defun denote-dash--hierarchy-buffer-name (prefix depth)
  "Return the name of the hierarchy buffer scoped to PREFIX and DEPTH.
Names what the view holds: the series (sequence and note title) when PREFIX
is set, \"all\" otherwise, with the depth limit when given."
  (format "*denote-hierarchy: %s%s*"
          (if (and prefix (not (string-blank-p prefix)))
              (denote-dash--series-label prefix)
            "all")
          (if depth (format " (depth %s)" depth) "")))

(defun denote-dash--advice-hierarchy-get-buffer (prefix depth)
  "Return the hierarchy buffer for PREFIX and DEPTH, named for its contents.
Replaces `denote-sequence--hierarchy-get-buffer', which names the buffer
after the raw arguments."
  (let ((buffer (get-buffer-create (denote-dash--hierarchy-buffer-name prefix depth)))
        (inhibit-read-only t))
    (with-current-buffer buffer
      (erase-buffer)
      (setq-local denote-dash--hierarchy-scope
                  (list :directory (denote-dash--denote-root) :prefix prefix :depth depth))
      (setq-local revert-buffer-function
                  (lambda (_ignore-auto _no-confirm)
                    (denote-sequence-view-hierarchy prefix depth))))
    buffer))

(defun denote-dash--buffer-name ()
  "Return the buffer name for the current `denote-dash-mode' state.
Saved views keep their view name; narrowed buffers are named for the
series they show; everything else is the plain \"*denote-dash*\"."
  (cond
   (denote-dash--clone-buffer-name denote-dash--clone-buffer-name)
   (denote-dash--last-bookmark-name
    (denote-dash--view-buffer-name denote-dash--last-bookmark-name))
   (denote-dash--narrowed-sequences
    (format "*denote-dash: %s*" (denote-dash--sequences-label denote-dash--narrowed-sequences)))
   (denote-dash--todo-filter "*denote-dash: active TODOs*")
   (t "*denote-dash*")))

(defun denote-dash--sync-buffer-name ()
  "Rename the current `denote-dash-mode' buffer to match what it shows."
  (if dashux-mode
      (dashux--sync-buffer-name)
    (let ((name (denote-dash--buffer-name)))
    (unless (equal name (buffer-name))
      (rename-buffer name :unique)))))

;;; Open a dash for a series

(defun denote-dash--series-default ()
  "Return the sequence of the note at point or visited, or nil."
  (when-let* ((file (denote-dash--file-at-point)))
    (denote-retrieve-filename-signature file)))

(defun denote-dash--sequence-candidates ()
  "Return an alist of sequence IDs and their note titles.
Read signatures and titles once from `denote-directory-files'.
Sequences without a backing note have nil titles."
  (let ((titles (make-hash-table :test #'equal)))
    (seq-do
     (lambda (file)
       (when-let* ((seq (denote-retrieve-filename-signature file))
                   ((not (string-empty-p seq)))
                   ((not (map-elt titles seq)))
                   (title (or (ignore-errors
                                (denote-retrieve-title-or-filename
                                 file (denote-filetype-heuristics file)))
                              (denote-retrieve-filename-title file)))
                   ((not (string-blank-p title))))
         (setf (map-elt titles seq) title)))
     (denote-directory-files))
    (thread-last (denote-sequence-get-all-sequences)
                 (seq-uniq)
                 (seq-map (lambda (seq) (cons seq (map-elt titles seq)))))))

(defun denote-dash--sequence-completion-table ()
  "Return a completion table of sequences annotated with note titles.
Use `denote-dash--sequence-candidates' for the shared sequence/title data,
exposing an `annotation-function' in completion metadata."
  (let* ((candidates (denote-dash--sequence-candidates))
         (seqs (map-keys candidates))
         (max-len (seq-reduce #'max (seq-map #'string-width seqs) 0))
         (annotate
          (lambda (seq)
            (when-let* ((title (map-elt candidates seq)))
              (let ((pad (make-string
                          (max 2 (+ 2 (- max-len (string-width seq))))
                          ?\s)))
                (propertize (concat pad title)
                            'face 'completions-annotations))))))
    (lambda (str pred action)
      (if (eq action 'metadata)
          `(metadata (annotation-function . ,annotate))
        (complete-with-action action seqs str pred)))))

(defun denote-dash--series-prompt ()
  "Read a sequence id, annotated with note titles; default to the one at point."
  (let ((default (denote-dash--series-default)))
    (annotated-completing-read
     (denote-dash--sequence-candidates)
     :prompt (if default
                 (format "Series (default %s): " default)
               "Series: ")
     :default default
     :require-match t)))

;;;###autoload
(defun denote-dash-open-series (seq)
  "Open a dash buffer narrowed to the series SEQ and its descendants.
Interactively, prompt for SEQ, defaulting to the series of the note at
point.  The buffer is named for the series and reused when it exists."
  (interactive (list (denote-dash--series-prompt)))
  (unless (denote-sequence-p seq)
    (user-error "Not a sequence id: %s" seq))
  (let ((buf (get-buffer-create (format "*denote-dash: %s*" (denote-dash--series-label seq)))))
    (pop-to-buffer buf)
    (unless (derived-mode-p 'denote-dash-mode)
      (denote-dash-mode))
    (setq denote-dash--narrowed-sequences (list seq))
    (denote-dash-refresh)
    (denote-dash--view-establish-base (denote-dash--series-label seq))))

;;; Marking and nesting

(defvar denote-tree-marked-files-function)
(declare-function denote-tree-create-nest "denote-tree")

(defvar-local denote-dash--marked-files nil
  "Files marked in this `denote-dash-mode' or hierarchy buffer.")
(put 'denote-dash--marked-files 'permanent-local t)

(defun denote-dash--marked-files ()
  "Return the marked files, falling back to the note at point."
  (or (seq-filter #'file-exists-p denote-dash--marked-files)
      (when-let* ((file (denote-dash--file-at-point)))
        (list file))))

(defun denote-dash--hierarchy-mark-overlay (file)
  "Return the mark overlay on FILE's line in a hierarchy buffer, or nil."
  (seq-find (lambda (ov)
              (and (overlay-get ov 'denote-dash-mark)
                   (equal file (get-text-property (overlay-start ov)
                                                  'denote-sequence-hierarchy-file))))
            (overlays-in (point-min) (point-max))))

(defun denote-dash--redraw-marks ()
  "Show a mark on every row or line whose file is marked."
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (if (derived-mode-p 'denote-dash-mode)
          (when (member (tabulated-list-get-id) denote-dash--marked-files)
            (tabulated-list-put-tag "*"))
        (when-let* ((file (get-text-property (point) 'denote-sequence-hierarchy-file))
                    ((member file denote-dash--marked-files))
                    ((not (denote-dash--hierarchy-mark-overlay file))))
          (let ((ov (make-overlay (line-beginning-position) (line-beginning-position))))
            (overlay-put ov 'denote-dash-mark t)
            (overlay-put ov 'before-string (propertize "* " 'face 'warning)))))
      (forward-line 1))))

(defun denote-dash-toggle-mark ()
  "Toggle the mark on the note at point, then move to the next row."
  (interactive)
  (let ((file (or (denote-dash--file-at-point) (user-error "No note at point"))))
    (setq denote-dash--marked-files
          (if (member file denote-dash--marked-files)
              (remove file denote-dash--marked-files)
            (cons file denote-dash--marked-files)))
    (if (derived-mode-p 'denote-dash-mode)
        (tabulated-list-put-tag (if (member file denote-dash--marked-files) "*" " ") t)
      (if-let* ((ov (denote-dash--hierarchy-mark-overlay file)))
          (delete-overlay ov)
        (denote-dash--redraw-marks))
      (forward-line 1))))

(defun denote-dash-clear-marks ()
  "Remove every mark in this buffer."
  (interactive)
  (setq denote-dash--marked-files nil)
  (revert-buffer))

;;;###autoload
(defun denote-dash-create-nest (title)
  "Create a note titled TITLE and nest the marked notes under it.
Works in dash and hierarchy buffers; uses the note at point when nothing is
marked.  Needs `denote-tree'; see `denote-tree-create-nest'."
  (interactive
   (list (read-string (format "Nest title (%d note%s): "
                              (length (denote-dash--marked-files))
                              (if (cdr (denote-dash--marked-files)) "s" "")))))
  (unless (fboundp 'denote-tree-create-nest)
    (user-error "Nesting needs the denote-tree package"))
  (denote-tree-create-nest (denote-dash--marked-files) title)
  (setq denote-dash--marked-files nil)
  (revert-buffer))

(defun denote-dash--hierarchy-setup-marks ()
  "Let `denote-tree-create-nest' see marks, and redraw them after a revert."
  (setq-local denote-tree-marked-files-function #'denote-dash--marked-files)
  (remove-overlays (point-min) (point-max) 'denote-dash-mark t)
  (denote-dash--redraw-marks))

(add-hook 'denote-sequence-hierarchy-mode-hook #'denote-dash--hierarchy-setup-marks)

(defvar-keymap denote-dash-mark-map
  :doc "Keymap for marking and nesting notes in `denote-dash-mode'."
  "m" #'denote-dash-toggle-mark
  "c" #'denote-dash-clear-marks
  "n" #'denote-dash-create-nest)
(keymap-set denote-dash-mode-map "*" (cons "mark" denote-dash-mark-map))

;;; Navigation

(defun denote-dash-open-note ()
  "Open the Denote note at point."
  (interactive)
  (when-let* ((file (tabulated-list-get-id)))
    (find-file file)))

(defun denote-dash-open-note-other-window ()
  "Open the Denote note at point in another window."
  (interactive)
  (when-let* ((file (tabulated-list-get-id)))
    (find-file-other-window file)))

(defun denote-dash--advice-review-set-date-target-file (orig-fn &rest args)
  "Make `denote-review-set-date' target the current note or note at point."
  (if (and buffer-file-name (denote-file-has-identifier-p buffer-file-name))
      (apply orig-fn args)
    (when-let* ((file (or (denote-dash--file-at-point)
                          (denote-dash-note-prompt "select denote: "))))
      (let* ((existing (get-file-buffer file))
             (buf (find-file-noselect file)))
        (with-current-buffer buf
          (apply orig-fn args)
          (save-buffer))
        (unless existing (kill-buffer buf))
        (when (derived-mode-p 'denote-dash-mode)
          (denote-dash-refresh))))))


(defun denote-dash-schedule-review-at-point ()
  "Set today's reviewdate on the note at point, without leaving denote-dash."
  (interactive)
  (denote-review-set-date))

(defun denote-dash-capture-open-items ()
  "Capture a linked heading for each note in this view that has open TODOs.
Hands the files currently listed to `orgx-denote-capture-open-items',
which prompts for TODO keywords and a target.  Requires orgx."
  (interactive)
  (unless (fboundp 'orgx-denote-capture-open-items)
    (user-error "orgx is not available: cannot capture open items"))
  (if-let* ((files (seq-map #'car (if (functionp tabulated-list-entries)
                                      (funcall tabulated-list-entries)
                                    tabulated-list-entries))))
      (orgx-denote-capture-open-items files)
    (user-error "No notes in this view")))

;;; Agenda items workflow for denote notes with TODOs

(defun denote-dash--file-id (file)
  "Return the denote identifier of FILE."
  (or (denote-retrieve-filename-identifier file)
      (let ((base (file-name-nondirectory file)))
        (when (string-match "\\`\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)" base)
          (match-string 1 base)))))

(defun denote-dash--file-title (file)
  "Return a cleaned title of FILE for an org link description."
  (let ((raw (or (ignore-errors
                   (denote-retrieve-title-or-filename file (denote-filetype-heuristics file)))
                 (file-name-base file))))
    (thread-last
      raw
      (replace-regexp-in-string "[][]" "")
      (string-trim))))

(defun denote-dash--active-todo-keywords ()
  "Return list of active (non-done) Org TODO keywords."
  (or (and (boundp 'org-not-done-keywords) org-not-done-keywords)
      (let ((from-org
             (when (boundp 'org-todo-keywords)
               (seq-mapcat
                (lambda (seq-def)
                  (let* ((items (if (symbolp (car seq-def))
                                    (cdr seq-def)
                                  seq-def))
                         (bar-pos (seq-position items "|"))
                         (raw (if bar-pos
                                  (seq-take items bar-pos)
                                (butlast items))))
                    (seq-map (lambda (item)
                               (replace-regexp-in-string "(.*)" "" item))
                             raw)))
                org-todo-keywords))))
        (delete-dups (append from-org '("TODO" "INPROGRESS" "WAIT" "HOLD"))))))

(defun denote-dash--note-todo-status (file &optional keywords)
  "Return the first open TODO keyword found in denote note FILE, or nil.
KEYWORDS is an optional list of TODO keyword strings to look for."
  (when (and file (string-suffix-p ".org" file) (file-readable-p file))
    (let* ((kws (or keywords (denote-dash--active-todo-keywords)))
           (re (format "^\\*+[ \t]+%s[ \t]" (regexp-opt kws t))))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (when (re-search-forward re nil t)
          (match-string-no-properties 1))))))

(defun denote-dash--agenda-files ()
  "Return the list of active org agenda files."
  (let ((raw (cond
              ((and (fboundp 'org-agenda-files) (ignore-errors (org-agenda-files)))
               (org-agenda-files))
              ((boundp 'org-agenda-files)
               org-agenda-files)
              ((boundp 'org-directory)
               (let ((agentic (expand-file-name "agentic.org" org-directory)))
                 (when (file-exists-p agentic)
                   (list agentic))))
              (t nil))))
    (seq-filter #'file-exists-p
                (seq-mapcat
                 (lambda (entry)
                   (cond
                    ((file-directory-p entry)
                     (directory-files entry t "\\.org\\'"))
                    ((file-regular-p entry)
                     (list (expand-file-name entry)))
                    (t nil)))
                 (if (listp raw) raw (list raw))))))

(defun denote-dash--agenda-has-link-p (id &optional agenda-files)
  "Return non-nil if ID is already linked from any file in AGENDA-FILES."
  (let ((files (or agenda-files (denote-dash--agenda-files)))
        (re (format "\\[\\[denote:%s\\(?:[]\\[=]\\)" (regexp-quote id)))
        found)
    (while (and files (not found))
      (let ((file (pop files)))
        (when (and (file-readable-p file) (file-regular-p file))
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (when (re-search-forward re nil t)
              (setq found file))))))
    found))

(defun denote-dash--agenda-todo-candidates (&optional files agenda-files keywords)
  "Return candidate plists for notes in FILES not yet in AGENDA-FILES.
Candidates must have open TODOs, matching KEYWORDS if specified.
Each plist has keys :file, :id, :title, and :status."
  (let* ((candidates (or files (denote-directory-files)))
         (ag-files (or agenda-files (denote-dash--agenda-files)))
         items)
    (dolist (file candidates (nreverse items))
      (when-let* ((id (denote-dash--file-id file))
                  (status (denote-dash--note-todo-status file keywords)))
        (unless (denote-dash--agenda-has-link-p id ag-files)
          (push (list :file file
                      :id id
                      :title (denote-dash--file-title file)
                      :status (or status denote-dash-agenda-default-status))
                items))))))

(defun denote-dash--format-agenda-item (status id title &optional level)
  "Format an org agenda heading with STATUS and a denote link to ID and TITLE.
LEVEL is the outline heading depth (default 1)."
  (let ((stars (make-string (max 1 (or level 1)) ?*))
        (clean-title (replace-regexp-in-string "[][]" "" (or title id))))
    (format "%s %s [[denote:%s][%s]]"
            stars
            (or status denote-dash-agenda-default-status "TODO")
            id
            clean-title)))

(defun denote-dash--resolve-agenda-target-file ()
  "Determine the target agenda file for inserting new items."
  (or denote-dash-agenda-target-file
      (when (fboundp 'orgx-capture-plan-file)
        (orgx-capture-plan-file))
      (when (and (bound-and-true-p orgx-capture-default-agent-plans-file)
                 (bound-and-true-p org-directory))
        (expand-file-name orgx-capture-default-agent-plans-file org-directory))
      (let* ((files (denote-dash--agenda-files))
             (agentic (seq-find (lambda (f) (string-equal (file-name-nondirectory f) "agentic.org")) files)))
        (or agentic
            (car files)
            (and (boundp 'org-directory) (expand-file-name "agentic.org" org-directory))
            (read-file-name "Agenda target file: " nil nil t)))))

(defun denote-dash--insert-agenda-items (items target-file &optional target-heading)
  "Insert agenda ITEMS into TARGET-FILE under TARGET-HEADING.
ITEMS is a list of plists as returned by `denote-dash--agenda-todo-candidates'.
Returns the number of items inserted."
  (unless items
    (user-error "No items to insert"))
  (let ((count 0)
        (expanded (expand-file-name target-file)))
    (unless (file-writable-p (file-name-directory expanded))
      (user-error "Directory for target file `%s' is not writable" expanded))
    (with-current-buffer (find-file-noselect expanded)
      (save-excursion
        (save-restriction
          (widen)
          (let ((level 1)
                insert-pos)
            (cond
             (target-heading
              (goto-char (point-min))
              (if (re-search-forward (format "^\\(\\*+\\)[ \t]+%s[ \t]*$" (regexp-quote target-heading)) nil t)
                  (progn
                    (setq level (1+ (length (match-string 1))))
                    (org-end-of-subtree t t)
                    (setq insert-pos (point)))
                (goto-char (point-max))
                (unless (bolp) (insert "\n"))
                (insert (format "* %s\n" target-heading))
                (setq level 2)
                (setq insert-pos (point))))
             ((progn
                (goto-char (point-min))
                (re-search-forward "^\\(\\*+\\)[ \t]+Tasks[ \t]*$" nil t))
              (setq level (1+ (length (match-string 1))))
              (org-end-of-subtree t t)
              (setq insert-pos (point)))
             (t
              (goto-char (point-max))
              (setq insert-pos (point))))
            (goto-char insert-pos)
            (unless (bolp) (insert "\n"))
            (dolist (item items)
              (let ((entry (denote-dash--format-agenda-item
                            (plist-get item :status)
                            (plist-get item :id)
                            (plist-get item :title)
                            level)))
                (insert entry "\n")
                (setq count (1+ count)))))))
      (save-buffer))
    count))

;;;###autoload
(defun denote-dash-create-agenda-items (&optional arg)
  "Create an org agenda item for every denote note with an open TODO.
Validates that each note does not already have an agenda item linking to it.
Links consist only of the TODO status and a link to the denote note.

When called in `denote-dash-mode', scans notes currently listed in the view;
otherwise scans all notes in `denote-directory'.
With prefix ARG, prompts for the target agenda file and target heading."
  (interactive "P")
  (let* ((files (if (derived-mode-p 'denote-dash-mode)
                    (if-let* ((view-files (seq-map #'car (if (functionp tabulated-list-entries)
                                                             (funcall tabulated-list-entries)
                                                           tabulated-list-entries))))
                        view-files
                      (user-error "No notes in current view"))
                  (denote-directory-files)))
         (agenda-files (denote-dash--agenda-files))
         (candidates (denote-dash--agenda-todo-candidates files agenda-files)))
    (if (null candidates)
        (message "All denote notes with TODOs already have agenda items.")
      (let* ((target-file (if arg
                              (read-file-name "Target agenda file: " nil nil t (car agenda-files))
                            (denote-dash--resolve-agenda-target-file)))
             (target-heading (when arg
                               (let ((h (read-string "Target heading (optional, empty for top/Tasks): ")))
                                 (unless (string-empty-p h) h))))
             (selected
              (if (or noninteractive (<= (length candidates) 1))
                  candidates
                (let* ((prompt (format "Found %d denote note(s) with TODOs. Create agenda items? "
                                       (length candidates)))
                       (choice (completing-read
                                prompt
                                '("all" "choose" "cancel")
                                nil t nil nil "all")))
                  (pcase choice
                    ("all" candidates)
                    ("cancel" (user-error "Aborted"))
                    ("choose"
                     (let* ((items-by-name
                             (mapcar (lambda (c)
                                       (cons (format "[%s] %s (%s)"
                                                     (plist-get c :status)
                                                     (plist-get c :title)
                                                     (plist-get c :id))
                                             c))
                                     candidates))
                            (chosen (completing-read-multiple
                                     "Select notes to create agenda items for: "
                                     (mapcar #'car items-by-name)
                                     nil t)))
                       (unless chosen
                         (user-error "No notes selected"))
                       (mapcar (lambda (k) (cdr (assoc k items-by-name))) chosen)))
                    (_ (user-error "Aborted"))))))
             (count (denote-dash--insert-agenda-items selected target-file target-heading)))
        (message "Created %d agenda item(s) in %s" count (file-name-nondirectory target-file))))))

(defalias 'denote-dash-create-agenda-todos #'denote-dash-create-agenda-items)

;;; Review list functionality

(defun denote-dash--review-timeframe-status (reviewdate)
  "Return timeframe symbol for REVIEWDATE string.
Possible values are `past', `today', `week', or `later'."
  (if-let* ((date-time (ignore-errors (date-to-time reviewdate))))
      (let* ((review-day (time-to-days date-time))
             (today-day (time-to-days (current-time)))
             (diff (- review-day today-day)))
        (cond
         ((< diff 0) 'past)
         ((= diff 0) 'today)
         ((<= diff 7) 'week)
         (t 'later)))
    'later))

(defun denote-dash--review-file-matches-filter-p (filename reviewdate filter)
  "Return non-nil if FILENAME and REVIEWDATE match FILTER.
FILTER can be a keyword string or a timeframe symbol (`due', `past',
`today', `week', `all')."
  (let ((status (denote-dash--review-timeframe-status reviewdate)))
    (pcase filter
      ('due   (memq status '(past today week)))
      ('past  (eq status 'past))
      ('today (eq status 'today))
      ('week  (eq status 'week))
      ('all   t)
      ((pred symbolp) (memq status '(past today week)))
      ((pred stringp)
       (or (string-empty-p filter)
           (string-match (rx "_" (literal filter)) filename)))
      (_ t))))

(defun denote-dash--review-file-entry (filename search-regexp filter)
  "Return a review list entry for FILENAME if it matches FILTER, or nil."
  (and-let* ((reviewdate (denote-review-check-date-of-file filename search-regexp)))
    (when (denote-dash--review-file-matches-filter-p filename reviewdate filter)
      (let ((status-str (pcase (denote-dash--review-timeframe-status reviewdate)
                          ('past "past")
                          ('today "today")
                          ('week "< 1 week")
                          (_ "later"))))
        (list filename
              (vector status-str reviewdate (file-name-nondirectory filename)))))))

(defun denote-dash--review-collect-files (denotepath-and-filter)
  "Fetch reviewdate from the files in DENOTEPATH-AND-FILTER.
Filter filenames according to DENOTEPATH-AND-FILTER (cons of path and filter)."
  (let* ((path (or (car-safe denotepath-and-filter) (denote-dash--denote-root)))
         (filter (if (consp denotepath-and-filter) (cdr denotepath-and-filter) denotepath-and-filter))
         (search-regexp (denote-review-search-regexp-for-filetype))
         (denote-directory path)
         (entries (seq-keep (lambda (f)
                              (denote-dash--review-file-entry f search-regexp filter))
                            (denote-directory-files nil t nil))))
    (or entries
        (user-error "No files with a reviewdate found (filter: %s)" filter))))

(defun denote-dash-review-select-filter-prompt ()
  "Prompt for a review timeframe or keyword filter."
  (let* ((choices '(("due (past, today, < 1 week)" . due)
                    ("past (overdue)"             . past)
                    ("today"                      . today)
                    ("in < 1 week"                . week)
                    ("all notes with reviewdate"  . all)
                    ("filter by keyword..."       . keyword)))
         (picked (completing-read "Review filter: " choices nil t)))
    (if (equal picked "filter by keyword...")
        (if (fboundp 'denote-review-select-keyword)
            (denote-review-select-keyword)
          (cons (denote-dash--denote-root) (completing-read "Keyword: " (denote-dash--all-keywords))))
      (cdr (assoc picked choices)))))

;;;###autoload
(defun denote-dash-review-display-list (&optional filter)
  "Show buffer with reviewdates.
FILTER can be a timeframe symbol (`due', `past', `today', `week', `all'),
a cons of (PATH . KEYWORD-OR-TIMEFRAME), or nil.
By default (when FILTER is nil or called interactively without prefix arg),
filters to notes due for review (past, today, or in < 1 week).
With a prefix argument C-u when called interactively, prompts for a filter."
  (interactive
   (list (if current-prefix-arg
             (denote-dash-review-select-filter-prompt)
           'due)))
  (let* ((filter-spec (or filter 'due))
         (path (cond ((consp filter-spec) (car filter-spec))
                     (t (denote-dash--denote-root))))
         (arg (if (consp filter-spec) (cdr filter-spec) filter-spec))
         (cons-arg (cons path arg)))
    (with-current-buffer (get-buffer-create "*denote-review-results*")
      (if (fboundp 'denote-review-mode)
          (denote-review-mode)
        (tabulated-list-mode))
      (setq tabulated-list-format
            [("Status" 10 t)
             ("Reviewdate" 12 t)
             ("Filename" 60 t)])
      (setq tabulated-list-sort-key (cons "Reviewdate" nil))
      (tabulated-list-init-header)
      (setq tabulated-list-entries (lambda () (denote-dash--review-collect-files cons-arg)))
      (tabulated-list-print t)
      (display-buffer (current-buffer))
      (setq mode-line-buffer-identification
            (format "*denote-review-results* [%s | %s]"
                    path
                    (cond
                     ((symbolp arg) (symbol-name arg))
                     ((stringp arg) (if (string-empty-p arg) "all" arg))
                     (t "due"))))
      (force-mode-line-update))))

(defun denote-dash--advice-review-display-list (_orig-fn &optional filter)
  "Make `denote-review-display-list' use `denote-dash-review-display-list'."
  (if (or filter current-prefix-arg (not (called-interactively-p 'any)))
      (denote-dash-review-display-list filter)
    (denote-dash-review-display-list 'due)))

;;; Filter commands

(defun denote-dash--keyword-counts ()
  "Return a hash table mapping each Denote keyword to its note count."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (file (denote-directory-files) counts)
      (dolist (kw (seq-uniq (denote-extract-keywords-from-path file)))
        (setf (map-elt counts kw) (1+ (map-elt counts kw 0)))))))

(defun denote-dash--all-keywords ()
  "Return a sorted, deduplicated list of all keywords across all Denote notes."
  (seq-sort #'string< (map-keys (denote-dash--keyword-counts))))

(defun denote-dash--tag-completion-table ()
  "Return a completion table of tag filter candidates with note counts.
Counts are computed once from `denote-directory-files' and exposed via
`annotation-function' metadata for bare, `+', and `-' candidates."
  (let* ((counts (denote-dash--keyword-counts))
         (keywords (seq-sort #'string< (map-keys counts)))
         (candidates (seq-mapcat (lambda (k)
                                   (list k (concat "+" k) (concat "-" k)))
                                 keywords))
         (annotate
          (lambda (cand)
            (let ((kw (if (or (string-prefix-p "+" cand)
                              (string-prefix-p "-" cand))
                          (substring cand 1)
                        cand)))
              (when-let* ((count (map-elt counts kw)))
                (propertize (format " (%d)" count)
                            'face 'completions-annotations))))))
    (lambda (str pred action)
      (if (eq action 'metadata)
          `(metadata (display-sort-function . identity)
                     (annotation-function . ,annotate))
        (complete-with-action action candidates str pred)))))

(defun denote-dash-filter (&optional arg)
  "Choose a composable filter; with ARG, enter a legacy Lisp expression."
  (interactive "P")
  (cond
   (arg (call-interactively #'denote-dash-filter-expression))
   (dashux-mode (dashux-filter))
   (t (denote-dash--legacy-filter))))

(defun denote-dash--legacy-filter (&optional arg)
  "Filter notes by multi-tag selection with `+' and `-' prefixes.
Prompts for one or more tags or tag specs (e.g. \"+tag\", \"-tag\").
Filters are evaluated left-to-right.  If the first spec starts with
\"-\", all notes are initially included and \"-tag\" removes matches.
If the first spec starts with \"+\" or is bare, only matching notes are
added.  Empty input clears the filter.
With prefix ARG, prompt for a raw filter expression instead."
  (interactive "P")
  (if arg
      (call-interactively #'denote-dash-filter-expression)
    (let* ((selected (seq-remove #'string-empty-p
                                 (seq-map #'string-trim
                                          (completing-read-multiple
                                           "Filter tags (+tag, -tag): "
                                           (denote-dash--tag-completion-table))))))
      (setq denote-dash--current-filter
            (cond
             ((null selected) nil)
             ((and (= (length selected) 1)
                   (not (string-prefix-p "+" (car selected)))
                   (not (string-prefix-p "-" (car selected))))
              (car selected))
             (t `(tags ,@selected))))
      (denote-dash-refresh))))

(defun denote-dash-clear-filter ()
  "Remove the current filter and show all notes."
  (interactive)
  (if dashux-mode
      (dashux-reset-to-base)
    (setq denote-dash--current-filter nil)
    (denote-dash-refresh)))

(defun denote-dash-filter-expression ()
  "Set the filter from a raw Lisp expression entered in the minibuffer."
  (interactive)
  (let* ((initial (when denote-dash--current-filter
                    (format "%S" denote-dash--current-filter)))
         (input (read-string "Filter expression: " initial 'denote-dash--filter-history))
         (expr (condition-case nil
                   (car (read-from-string input))
                 (error (user-error "Unreadable filter expression: %s" input)))))
    (unless (denote-dash--valid-filter-p expr)
      (user-error "Invalid filter expression: %s" input))
    (setq denote-dash--current-filter expr)
    (denote-dash-refresh)))

(defun denote-dash-filter-shortcut ()
  "Apply a named filter shortcut from `denote-dash-filter-shortcuts'."
  (interactive)
  (unless denote-dash-filter-shortcuts
    (user-error "No shortcuts configured; customize `denote-dash-filter-shortcuts'"))
  (let* ((chosen (completing-read "Shortcut: "
                                  (seq-map #'car denote-dash-filter-shortcuts)
                                  nil t))
         (expr (cdr (assoc chosen denote-dash-filter-shortcuts))))
    (setq denote-dash--current-filter expr)
    (denote-dash-refresh)))

(defun denote-dash-filter-grep (regexp)
  "Restrict displayed notes to those whose content matches REGEXP.
Independent of the keyword/expression filter and sequence narrowing —
combines with both via AND. Empty input clears the content filter."
  (interactive (list (read-string "Grep filter (regexp): "
                                  denote-dash--grep-filter
                                  'denote-dash--grep-filter-history)))
  (setq denote-dash--grep-filter (unless (string-empty-p regexp) regexp))
  (denote-dash-refresh))

(defun denote-dash-clear-grep-filter ()
  "Clear the current content (grep) filter."
  (interactive)
  (setq denote-dash--grep-filter nil)
  (denote-dash-refresh))

(defun denote-dash-toggle-todo-filter (&optional arg)
  "Toggle filtering notes to those with active TODO headings.
With prefix ARG, prompt for specific TODO keywords to match."
  (interactive "P")
  (setq denote-dash--todo-filter
        (cond
         (arg
          (let ((chosen (seq-remove #'string-empty-p
                                    (completing-read-multiple
                                     "Filter TODO keywords (empty to clear): "
                                     (denote-dash--active-todo-keywords)
                                     nil t))))
            (when chosen chosen)))
         (denote-dash--todo-filter nil)
         (t t)))
  (message "TODO filter: %s"
           (cond
            ((listp denote-dash--todo-filter)
             (string-join denote-dash--todo-filter ", "))
            (denote-dash--todo-filter "active TODOs")
            (t "cleared")))
  (denote-dash-refresh))

;;; Sequence narrowing

(defun denote-dash-narrow-to-sequence ()
  "Narrow the displayed notes to one or more sequences, selected all at once."
  (interactive)
  (let ((selected (completing-read-multiple
                   "Narrow to sequences: "
                   (denote-dash--sequence-completion-table))))
    (setq denote-dash--narrowed-sequences selected)
    (denote-dash-refresh)))

(defun denote-dash-toggle-sequence-narrow ()
  "Toggle a single sequence in or out of the current narrow set."
  (interactive)
  (let ((seq-id (annotated-completing-read
                 (denote-dash--sequence-candidates)
                 :prompt "Toggle sequence: "
                 :require-match t)))
    (when (and seq-id (not (string-empty-p seq-id)))
      (setq denote-dash--narrowed-sequences
            (if (member seq-id denote-dash--narrowed-sequences)
                (remove seq-id denote-dash--narrowed-sequences)
              (cons seq-id denote-dash--narrowed-sequences)))
      (denote-dash-refresh))))

(defun denote-dash-widen ()
  "Clear sequence narrowing and show notes from all sequences."
  (interactive)
  (setq denote-dash--narrowed-sequences nil)
  (denote-dash-refresh))

;;; Unified filter menu

(defconst denote-dash-filter-menu-actions
  '(("tags: filter (multi)"      denote-dash-filter                  "filter by tags (+tag, -tag), picking several at once")
    ("tags: clear"               denote-dash-clear-filter            "clear the keyword filter")
    ("sequence: narrow (multi)"  denote-dash-narrow-to-sequence      "replace the narrow set, picking several at once")
    ("sequence: toggle one"      denote-dash-toggle-sequence-narrow "add/remove one sequence prefix from the narrow set")
    ("sequence: widen (clear)"   denote-dash-widen                   "clear sequence narrowing")
    ("expression: raw filter"    denote-dash-filter-expression       "set the filter from a Lisp (and/or/not ...) expression")
    ("expression: shortcut"      denote-dash-filter-shortcut         "apply a named preset from `denote-dash-filter-shortcuts'")
    ("content: grep"             denote-dash-filter-grep             "restrict to notes whose content matches a regexp")
    ("content: clear grep"       denote-dash-clear-grep-filter       "clear the content (grep) filter")
    ("todo: toggle active TODOs" denote-dash-toggle-todo-filter      "restrict to notes with active TODO headings")
    ("directory: cycle"          denote-dash-cycle-directory         "cycle through configured Denote directories"))
  "Actions for `denote-dash-filter-menu', as (NAME FN DESCRIPTION).
Grouped by independent filter dimension — tags/keywords, sequence
prefix, raw expression, content (grep), and directory — since each
combines with the others via AND in `denote-dash--file-visible-p' rather
than replacing it; picking one dimension here never resets another.")

(defun denote-dash-filter-menu ()
  "Pick and run one filter/narrow action, grouped by dimension.
Single entry point over the existing sequence-narrow, keyword-filter,
expression-filter, content-filter, and directory commands — those
dimensions stay independent (see `denote-dash-filter-menu-actions');
this only adds a discoverable `/' in front of them."
  (interactive)
  (let* ((table (seq-map (lambda (e) (cons (car e) (nth 2 e))) denote-dash-filter-menu-actions))
         (choice (annotated-completing-read
                  table
                  :prompt "Filter/narrow: "
                  :require-match t
                  :category 'command))
         (fn (nth 1 (assoc choice denote-dash-filter-menu-actions))))
    (call-interactively fn)))

;;; Directory restriction

(defun denote-dash-cycle-directory ()
  "Cycle directory restriction: all → each configured silo → all."
  (interactive)
  (let* ((dirs (denote-dash--all-directories))
         (next (if (null denote-dash--active-directory)
                   (car dirs)
                 (car (cdr (member denote-dash--active-directory dirs))))))
    (setq denote-dash--active-directory next)
    (message "Directory filter: %s" (or next "all"))
    (denote-dash-refresh)))

;;; Sequence fold commands

(defun denote-dash-cycle-fold ()
  "Cycle fold state on sequence note at point: subtree -> folded -> children."
  (interactive)
  (when-let* ((file (tabulated-list-get-id))
              (seq-id (denote-retrieve-filename-signature file)))
    (setf (map-elt denote-dash--fold-state seq-id)
          (pcase (map-elt denote-dash--fold-state seq-id 'subtree)
            ('subtree  'folded)
            ('folded   'children)
            ('children 'subtree)))
    (setq denote-dash--global-cycle-depth nil)
    (denote-dash-refresh)))

(defun denote-dash-collapse-all ()
  "Collapse all sequence notes to folded state."
  (interactive)
  (setq denote-dash--global-cycle-depth nil)
  (seq-do (lambda (seq-id)
            (setf (map-elt denote-dash--fold-state seq-id) 'folded))
          (thread-last
	    (denote-directory-files)
            (seq-map #'denote-retrieve-filename-signature)
            (seq-filter #'identity)))
  (denote-dash-refresh))

(defun denote-dash-expand-all ()
  "Expand all sequence notes to show full subtrees."
  (interactive)
  (setq denote-dash--global-cycle-depth nil)
  (clrhash denote-dash--fold-state)
  (denote-dash-refresh))

(defun denote-dash--max-sequence-depth ()
  "Return the maximum sequence depth across all Denote files."
  (let ((seqs (seq-keep #'denote-retrieve-filename-signature (denote-directory-files))))
    (seq-reduce #'max (mapcar #'denote-dash--sequence-depth seqs) 0)))

(defun denote-dash-global-cycle ()
  "Step through global fold depths: 0 -> 1 -> ... -> nil (all expanded)."
  (interactive)
  (let* ((max-depth (denote-dash--max-sequence-depth))
         (next (cond
                ((null denote-dash--global-cycle-depth) 0)
                ((>= denote-dash--global-cycle-depth max-depth) nil)
                (t (1+ denote-dash--global-cycle-depth)))))
    (setq denote-dash--global-cycle-depth next)
    (message "Global fold depth: %s" (if next (number-to-string next) "all"))
    (denote-dash-refresh)))

(defun denote-dash-toggle-non-sequence ()
  "Toggle visibility of notes without a sequence identifier."
  (interactive)
  (setq denote-dash--show-non-sequence (not denote-dash--show-non-sequence))
  (message "Non-sequence notes: %s"
           (if denote-dash--show-non-sequence "shown" "hidden"))
  (denote-dash-refresh))
;;; Saved views (Bookmarks)

(defun denote-dash--view-buffer-name (name)
  "Return standard buffer name for saved view NAME."
  (if (or (null name) (string-blank-p name))
      "*denote-dash*"
    (format "*denote-dash: %s*" name)))

(defun denote-dash--apply-view (view)
  "Apply VIEW state to the current `denote-dash-mode' buffer."
  (setq-local denote-dash--current-filter (denote-dash-view-filter view))
  (setq-local denote-dash--narrowed-sequences (copy-sequence (denote-dash-view-narrowed-sequences view)))
  (setq-local denote-dash--active-directory (denote-dash-view-active-directory view))
  (setq-local denote-dash--grep-filter (denote-dash-view-grep-filter view))
  (setq-local denote-dash--show-non-sequence (denote-dash-view-show-non-sequence view))
  (let ((cols (denote-dash-view-visible-columns view)))
    (setq-local denote-dash--visible-columns
                (seq-filter (lambda (c) (member c denote-dash-column-order)) cols)))
  (if (denote-dash-view-sort-column view)
      (setq tabulated-list-sort-key
            (cons (denote-dash-view-sort-column view)
                  (denote-dash-view-sort-direction view)))
    (setq tabulated-list-sort-key nil))
  (when (and (fboundp 'denote-dash-view-column-widths)
             (denote-dash-view-column-widths view))
    (setq-local denote-dash--column-widths (copy-sequence (denote-dash-view-column-widths view))))
  (setq-local denote-dash--todo-filter
              (ignore-errors (copy-sequence (denote-dash-view-todo-filter view))))
  (setq-local denote-dash--last-bookmark-name (denote-dash-view-name view))
  (denote-dash-refresh)
  (when dashux-mode (denote-dash--view-establish-base (denote-dash-view-name view))))

(defun denote-dash-bookmark-save (&optional name)
  "Save current filter, narrow, column, and sort state as a named view.
Prompts for NAME (defaulting to the buffer's most recent view name, if any).
If NAME matches an existing view, confirms before overwriting."
  (interactive
   (list
    (let* ((names (seq-map #'denote-dash-view-name denote-dash-saved-views))
           (default denote-dash--last-bookmark-name)
           (prompt (if default
                       (format "Save view name (default %s): " default)
                     "Save view name: "))
           (input (completing-read prompt names nil nil nil nil default)))
      (if (string-blank-p input) default input))))
  (when (or (null name) (string-blank-p name))
    (user-error "View name cannot be empty"))
  (when-let* ((existing (seq-find (lambda (v) (equal (denote-dash-view-name v) name))
                                  denote-dash-saved-views)))
    (unless (yes-or-no-p (format "View '%s' already exists. Overwrite? " name))
      (user-error "Aborted")))
  (let* ((sort-col (car tabulated-list-sort-key))
         (sort-dir (cdr tabulated-list-sort-key))
         (view (make-denote-dash-view
                :name name
                :filter denote-dash--current-filter
                :narrowed-sequences (copy-sequence denote-dash--narrowed-sequences)
                :active-directory denote-dash--active-directory
                :grep-filter denote-dash--grep-filter
                :show-non-sequence denote-dash--show-non-sequence
                :visible-columns (copy-sequence denote-dash--visible-columns)
                :sort-column sort-col
                :sort-direction sort-dir
                :column-widths (copy-sequence denote-dash--column-widths)
                :todo-filter (copy-sequence denote-dash--todo-filter))))
    (setq denote-dash-saved-views
          (cons view (seq-remove (lambda (v) (equal (denote-dash-view-name v) name))
                                  denote-dash-saved-views)))
    (setq-local denote-dash--last-bookmark-name name)
    (message "Saved view '%s'" name)))

(defun denote-dash--bookmark-annotate (name)
  "Annotation function for `denote-dash-bookmark-jump' minibuffer completion."
  (when-let* ((view (seq-find (lambda (v) (equal (denote-dash-view-name v) name))
                              denote-dash-saved-views)))
    (format "  [filter: %s, narrow: %s, dir: %s%s]"
            (or (denote-dash-view-filter view) "all")
            (or (mapconcat #'identity (denote-dash-view-narrowed-sequences view) ",") "all")
            (or (denote-dash-view-active-directory view) "all")
            (if-let* ((tf (ignore-errors (denote-dash-view-todo-filter view))))
                (format ", todo: %s" tf)
              ""))))

;;;###autoload
(defun denote-dash-open-view (&optional name)
  "Open saved view NAME in a dedicated `*denote-dash: NAME*' buffer.
When called interactively, prompts for an existing view from
`denote-dash-saved-views'.  Refreshes and manages the view in its
own buffer independently."
  (interactive
   (list
    (if (null denote-dash-saved-views)
        (user-error "No saved views exist; use `b s' to save a view first")
      (let ((completion-extra-properties
             '(:annotation-function denote-dash--bookmark-annotate)))
        (completing-read "Open view buffer: "
                         (seq-map #'denote-dash-view-name denote-dash-saved-views)
                         nil t)))))
  (unless name
    (user-error "No view selected"))
  (let* ((view (or (seq-find (lambda (v) (equal (denote-dash-view-name v) name))
                             denote-dash-saved-views)
                   (user-error "No view named '%s'" name)))
         (buf-name (denote-dash--view-buffer-name name))
         (buf (get-buffer-create buf-name)))
    (pop-to-buffer buf)
    (unless (derived-mode-p 'denote-dash-mode)
      (denote-dash-mode))
    (denote-dash--apply-view view)
    (message "Opened view buffer '%s'" buf-name)))

;;;###autoload
(defun denote-dash-clone-view (&optional name)
  "Clone the current cached view, optionally establishing NAME as its base."
  (interactive)
  (if dashux-mode
      (progn
        (denote-dash--view-import-legacy)
        (let ((buffer (dashux-clone)))
          (when name
            (with-current-buffer buffer (denote-dash--view-establish-base name)))
          buffer))
    (denote-dash--legacy-clone-view name)))

(defun denote-dash--legacy-clone-view (&optional name)
  "Clone the current view into a new independent buffer named NAME.
The clone is not saved as a bookmark.  It can be saved separately with
`denote-dash-bookmark-save'."
  (interactive (list (read-string "Clone view name: ")))
  (when (or (null name) (string-blank-p name))
    (user-error "View name cannot be empty"))
  (let* ((variables '(denote-dash--current-filter denote-dash--narrowed-sequences
                      denote-dash--active-directory
                      denote-dash--grep-filter denote-dash--todo-filter
                      denote-dash--show-non-sequence
                      denote-dash--visible-columns denote-dash--column-widths
                      denote-dash--fold-state denote-dash--global-cycle-depth
                      denote-dash--marked-files tabulated-list-sort-key))
         (state (seq-map (lambda (variable)
                           (let ((value (symbol-value variable)))
                             (cons variable (if (hash-table-p value)
                                                (copy-hash-table value)
                                              (copy-tree value)))))
                         variables))
         (buffer (generate-new-buffer (denote-dash--view-buffer-name name))))
    (with-current-buffer buffer
      (denote-dash-mode)
      (dashux-mode -1)
      (rename-buffer (denote-dash--view-buffer-name name) t)
      (seq-do (lambda (entry) (set (make-local-variable (car entry)) (cdr entry)))
              state)
      (setq-local denote-dash--clone-buffer-name (buffer-name))
      (setq-local denote-dash--last-bookmark-name nil)
      (denote-dash-refresh))
    (pop-to-buffer buffer)))

(defun denote-dash-bookmark-jump (&optional name in-new-buffer)
  "Restore a saved view by NAME.
With prefix argument IN-NEW-BUFFER (C-u), open in a dedicated buffer
named `*denote-dash: NAME*'."
  (interactive
   (list
    (if (null denote-dash-saved-views)
        (user-error "No saved views exist")
      (let ((completion-extra-properties
             '(:annotation-function denote-dash--bookmark-annotate)))
        (completing-read "Jump to view: "
                         (seq-map #'denote-dash-view-name denote-dash-saved-views)
                         nil t)))
    current-prefix-arg))
  (if in-new-buffer
      (denote-dash-open-view name)
    (unless name
      (user-error "No view selected"))
    (let ((view (or (seq-find (lambda (v) (equal (denote-dash-view-name v) name))
                              denote-dash-saved-views)
                    (user-error "No view named '%s'" name))))
      (denote-dash--apply-view view)
      (message "Applied view '%s'" name))))

(defun denote-dash-bookmark-delete (&optional name)
  "Delete a saved view by NAME."
  (interactive
   (list
    (if (null denote-dash-saved-views)
        (user-error "No saved views exist")
      (completing-read "Delete view: "
                       (seq-map #'denote-dash-view-name denote-dash-saved-views)
                       nil t))))
  (unless name
    (user-error "No view selected"))
  (unless (seq-find (lambda (v) (equal (denote-dash-view-name v) name))
                    denote-dash-saved-views)
    (user-error "No view named '%s'" name))
  (setq denote-dash-saved-views
        (seq-remove (lambda (v) (equal (denote-dash-view-name v) name))
                    denote-dash-saved-views))
  (message "Deleted view '%s'" name))

(defun denote-dash-bookmark-rename (&optional old-name new-name)
  "Rename saved view OLD-NAME to NEW-NAME."
  (interactive
   (if (null denote-dash-saved-views)
       (user-error "No saved views exist")
     (let* ((old (completing-read "Rename view: "
                                  (seq-map #'denote-dash-view-name denote-dash-saved-views)
                                  nil t))
            (new (read-string (format "New name for '%s': " old) old)))
       (list old new))))
  (when (or (null old-name) (string-blank-p old-name))
    (user-error "Original view name required"))
  (when (or (null new-name) (string-blank-p new-name))
    (user-error "New view name cannot be empty"))
  (let ((view (or (seq-find (lambda (v) (equal (denote-dash-view-name v) old-name))
                            denote-dash-saved-views)
                  (user-error "No view named '%s'" old-name))))
    (unless (equal old-name new-name)
      (when-let* ((target (seq-find (lambda (v) (equal (denote-dash-view-name v) new-name))
                                    denote-dash-saved-views)))
        (unless (yes-or-no-p (format "View '%s' already exists. Overwrite? " new-name))
          (user-error "Aborted"))
        (setq denote-dash-saved-views
              (seq-remove (lambda (v) (equal (denote-dash-view-name v) new-name))
                          denote-dash-saved-views)))
      (setf (denote-dash-view-name view) new-name)
      (when (equal denote-dash--last-bookmark-name old-name)
        (setq-local denote-dash--last-bookmark-name new-name)))
    (message "Renamed view '%s' to '%s'" old-name new-name)))


;;; Column ordering and toggle



(defun denote-dash--toggle-column (col)
  "Toggle visibility of column COL and refresh the buffer."
  (let ((cols (if (member col denote-dash--visible-columns)
                  (seq-remove (lambda (c) (eq c col)) denote-dash--visible-columns)
                (cons col denote-dash--visible-columns))))
    (setq denote-dash--visible-columns
          (seq-filter (lambda (c) (member c cols)) denote-dash-column-order))
    (setq denote-dash--persisted-columns denote-dash--visible-columns))
  (denote-dash-refresh))

(defun denote-dash-toggle-sequence-column ()
  "Toggle the sequence ID column."
  (interactive) (denote-dash--toggle-column 'sequence))

(defun denote-dash-toggle-fold-column ()
  "Toggle the fold indicator column."
  (interactive) (denote-dash--toggle-column 'fold))

(defun denote-dash-toggle-todo-column ()
  "Toggle the active TODO status column."
  (interactive) (denote-dash--toggle-column 'todo))

(defun denote-dash-toggle-filename-column ()
  "Toggle the filename column."
  (interactive) (denote-dash--toggle-column 'filename))

(defun denote-dash-toggle-title-column ()
  "Toggle the title column."
  (interactive) (denote-dash--toggle-column 'title))

(defun denote-dash-toggle-keywords-column ()
  "Toggle the keywords column."
  (interactive) (denote-dash--toggle-column 'keywords))

(defun denote-dash-toggle-modified-column ()
  "Toggle the last-modified date column."
  (interactive) (denote-dash--toggle-column 'modified))

(defun denote-dash-toggle-id-column ()
  "Toggle the Denote ID column."
  (interactive) (denote-dash--toggle-column 'id))

(defun denote-dash-toggle-directory-column ()
  "Toggle the directory column."
  (interactive) (denote-dash--toggle-column 'directory))

(defun denote-dash-toggle-git-column ()
  "Toggle the git status column."
  (interactive)
  (unless denote-dash-git-column-enabled
    (user-error "Set `denote-dash-git-column-enabled' to t to enable the git column"))
  (denote-dash--toggle-column 'git))

(defun denote-dash-toggle-review-column ()
  "Toggle the review-pending status column."
  (interactive) (denote-dash--toggle-column 'review))

(defun denote-dash-toggle-reviewdate-column ()
  "Toggle the reviewdate column."
  (interactive) (denote-dash--toggle-column 'reviewdate))

(defun denote-dash-set-column-width ()
  "Interactively set the display width for a visible column."
  (interactive)
  (let* ((col (intern (completing-read "Column: "
                                       (seq-map #'symbol-name denote-dash--visible-columns)
                                       nil t)))
         (current (denote-dash--column-width col))
         (width (read-number (format "Width for %s (current %d): " col current) current)))
    (setf (alist-get col denote-dash--column-widths) width)
    (denote-dash-refresh)))

;;; Column sort

(defun denote-dash--sortable-column-names ()
  "Return names of columns in the current `tabulated-list-format' that sort."
  (thread-last tabulated-list-format
               (seq-filter (lambda (col) (aref col 2)))
               (seq-map (lambda (col) (aref col 0)))))

(defun denote-dash-select-sort-column ()
  "Choose which column to sort the *denote-dash* buffer by."
  (interactive)
  (let ((name (completing-read "Sort by column: "
                               (denote-dash--sortable-column-names) nil t)))
    (setq tabulated-list-sort-key (cons name nil))
    (denote-dash-refresh)))

(defun denote-dash-toggle-sort-direction ()
  "Flip the direction of the active sort in the *denote-dash* buffer."
  (interactive)
  (unless tabulated-list-sort-key
    (user-error "No sort column selected"))
  (setcdr tabulated-list-sort-key (not (cdr tabulated-list-sort-key)))
  (denote-dash-refresh))

(defun denote-dash-clear-sort ()
  "Clear the active sort, restoring the default file order."
  (interactive)
  (setq tabulated-list-sort-key nil)
  (denote-dash-refresh))

(defun denote-dash--sort-description ()
  "Transient label showing the active sort column and direction."
  (if tabulated-list-sort-key
      (format "sort: %s %s" (car tabulated-list-sort-key)
              (if (cdr tabulated-list-sort-key) "▼" "▲"))
    "sort: (none)"))



;;; Savehist

(defun denote-dash--register-savehist-variables ()
  "Add denote-dash's persisted variables to `savehist-additional-variables'."
  (seq-do (lambda (var) (add-to-list 'savehist-additional-variables var))
          '(denote--title-history
            denote--keywords-history
            denote-dash--filter-history
            denote-dash--persisted-columns
            denote-dash-saved-views)))

(add-hook 'savehist-mode-hook #'denote-dash--register-savehist-variables)
(add-hook 'denote-dash-mode-hook #'denote-dash--register-savehist-variables)

(defvar denote-dash--rename-all-handle nil
  "Active async handle for batch note renaming, or nil.")

(defun denote-dash-rename-all-running-p ()
  "Return non-nil if a batch note rename operation is currently in progress."
  (and denote-dash--rename-all-handle
       (cond
        ((functionp denote-dash--rename-all-handle)
         (not (funcall denote-dash--rename-all-handle :finished-p)))
        ((fboundp 'sprite-fleet-running-p)
         (sprite-fleet-running-p denote-dash--rename-all-handle))
        (t t))))

(defun denote-dash-rename-all-cancel ()
  "Cancel an in-progress batch note rename operation."
  (interactive)
  (if (not (denote-dash-rename-all-running-p))
      (message "No batch rename is currently running.")
    (cond
     ((functionp denote-dash--rename-all-handle)
      (funcall denote-dash--rename-all-handle :cancel))
     ((and (fboundp 'sprite-fleet-cancel)
           (not (functionp denote-dash--rename-all-handle)))
      (sprite-fleet-cancel denote-dash--rename-all-handle)))
    (setq denote-dash--rename-all-handle nil)
    (message "Batch rename cancelled.")))

(cl-defun denote-dash-rename-all-files-using-front-matter
    (&key files concurrency delay use-sprite-fleet on-done (confirm t))
  "Rename every Denote note's filename to match its front matter.
Inverse of `denote-tree-fix-all-sequence-frontmatter': that command makes
frontmatter match the filename, this makes the filename match frontmatter,
for every note, via `denote-rename-file-using-front-matter'.

Uses `gen.el' yielding generator iterators to process notes cooperatively
without blocking the Emacs event loop.  When USE-SPRITE-FLEET or
`denote-dash-rename-use-sprite-fleet' is non-nil and `sprite-fleet' is
available, dispatches across worker daemons.

Optional keyword arguments:
FILES: list of note files to process (default `denote-directory-files').
CONCURRENCY: concurrent items or workers (default
  `denote-dash-rename-batch-concurrency').
DELAY: delay in seconds between items (default
  `denote-dash-rename-batch-delay').
USE-SPRITE-FLEET: boolean to force or bypass sprite-fleet.
ON-DONE: callback `(lambda (stats))' called upon completion with a plist
  `(:renamed N :errors N :total N)'.
CONFIRM: if nil, skips confirmation prompt (default t when interactive)."
  (interactive)
  (when (denote-dash-rename-all-running-p)
    (if (and confirm (called-interactively-p 'any))
        (if (yes-or-no-p "A batch rename is already running. Cancel it and restart? ")
            (denote-dash-rename-all-cancel)
          (user-error "Aborted: batch rename already in progress"))
      (denote-dash-rename-all-cancel)))
  (let* ((target-files (or files (denote-directory-files)))
         (n (length target-files)))
    (when (zerop n)
      (user-error "No Denote notes found"))
    (when (and confirm (called-interactively-p 'any))
      (unless (yes-or-no-p (format "Rename %d note%s from front matter? "
                                   n (if (= n 1) "" "s")))
        (user-error "Cancelled")))
    (let* ((conc (or concurrency denote-dash-rename-batch-concurrency))
           (del (or delay denote-dash-rename-batch-delay))
           (fleet-p (if (null use-sprite-fleet)
                        denote-dash-rename-use-sprite-fleet
                      use-sprite-fleet))
           (renamed 0)
           (errors 0)
           (processed 0)
           (interval (max 1 (or denote-dash-rename-progress-interval 1)))
           (finish-fn
            (lambda ()
              (setq denote-dash--rename-all-handle nil)
              (message "Renamed %d/%d note%s%s."
                       renamed n (if (= renamed 1) "" "s")
                       (if (> errors 0) (format " (%d errors)" errors) ""))
              (when (derived-mode-p 'denote-dash-mode)
                (denote-dash-refresh))
              (when on-done
                (funcall on-done (list :renamed renamed :errors errors :total n))))))
      (cond
       ;; Sprite fleet dispatch if requested and available
       ((and fleet-p
             (require 'sprite-fleet nil t)
             (fboundp 'sprite-fleet-each))
        (let ((denote-dir (if (fboundp 'denote-directories) (car (denote-directories)) denote-directory)))
          (message "Starting batch rename of %d notes across sprite fleet..." n)
          (setq denote-dash--rename-all-handle
                (sprite-fleet-each
                 (lambda (file)
                   (require 'denote)
                   (setq denote-directory denote-dir)
                   (let ((denote-rename-confirmations nil))
                     (condition-case err
                         (progn
                           (denote-rename-file-using-front-matter file)
                           (list :ok file))
                       (error
                        (list :error (error-message-string err) file)))))
                 target-files
                 :fleet-size conc
                 :delay del
                 :on-item (lambda (_item res _idx)
                            (cl-incf processed)
                            (if (eq (car res) :ok)
                                (cl-incf renamed)
                              (cl-incf errors)
                              (message "Skipped %s: %s"
                                       (file-name-nondirectory (caddr res))
                                       (cadr res)))
                            (when (or (= processed n) (zerop (mod processed interval)))
                              (message "Renaming from front matter [%d/%d]..." processed n)))
                 :on-done (lambda (_results)
                            (funcall finish-fn))))))
       ;; Default: gen.el yielding generator iterator with cooperative async event loop drainage
       ((fboundp 'gen-run-async)
        (let* ((stream (gen-wrap (iter-make (dolist (file target-files) (iter-yield file))))))
          (message "Renaming %d notes from front matter asynchronously..." n)
          (let ((runner
                 (gen-run-async
                  (lambda (file done-cb)
                    (unwind-protect
                        (condition-case err
                            (let ((denote-rename-confirmations nil))
                              (denote-rename-file-using-front-matter file)
                              (cl-incf renamed))
                          (error
                           (cl-incf errors)
                           (message "Skipped %s: %s"
                                    (file-name-nondirectory file)
                                    (error-message-string err))))
                      (cl-incf processed)
                      (when (or (= processed n) (zerop (mod processed interval)))
                        (message "Renaming from front matter [%d/%d]..." processed n))
                      (funcall done-cb)))
                  stream
                  :concurrency conc
                  :delay del
                  :on-done finish-fn
                  :on-error (lambda (err)
                              (setq denote-dash--rename-all-handle nil)
                              (message "Batch rename error: %S" err)))))
            (if (and (functionp runner) (funcall runner :finished-p))
                (setq denote-dash--rename-all-handle nil)
              (setq denote-dash--rename-all-handle runner)))))
       ;; Fallback to synchronous dolist if gen-run-async is not loaded
       (t
        (let ((denote-rename-confirmations nil))
          (dolist (file target-files)
            (condition-case err
                (progn
                  (denote-rename-file-using-front-matter file)
                  (cl-incf renamed))
              (error
               (cl-incf errors)
               (message "Skipped %s: %s"
                        (file-name-nondirectory file)
                        (error-message-string err)))))
          (funcall finish-fn))))
      denote-dash--rename-all-handle)))

;;; Target file resolution

(defun denote-dash--file-at-point ()
  "Return the Denote file implied by the current point/buffer context, or nil.
Recognizes the row at point in `denote-dash-mode', the
`denote-sequence-hierarchy-file' text property in
`denote-sequence-hierarchy-mode', the file at point in Dired, and any
buffer already visiting a Denote note.  This is the \"obvious\" note for a
command invoked without an explicit argument; when it returns nil, the
caller has no context to fall back on and must prompt."
  (cond
   ((derived-mode-p 'denote-dash-mode) (tabulated-list-get-id))
   ((derived-mode-p 'denote-sequence-hierarchy-mode)
    (get-text-property (point) 'denote-sequence-hierarchy-file))
   ((derived-mode-p 'dired-mode) (dired-get-filename nil t))
   ((and buffer-file-name (denote-file-has-identifier-p buffer-file-name))
    buffer-file-name)))

(defun denote-dash--target-file ()
  "Return the target file for sequence operations.
Uses `denote-dash--file-at-point', else prompts among sequence-bearing
notes only, since sequence operations require one."
  (or (denote-dash--file-at-point)
      (denote-dash-note-prompt "File: " nil (seq-filter #'denote-sequence-file-p
                                                        (denote-directory-files)))))

;;; Buffer renaming and link formatting

;;;###autoload
(defun denote-dash-rename-buffer (&optional buffer)
  "Rename denote BUFFER to `[d:SEQ] TITLE' or just TITLE without sequence.
BUFFER defaults to the current buffer.  Suitable as a value for
`denote-rename-buffer-function'."
  (let ((buffer (or buffer (current-buffer))))
    (when-let* ((file (buffer-file-name buffer))
                ((denote-file-has-identifier-p file)))
      (let* ((type  (denote-filetype-heuristics file))
             (sig   (denote-retrieve-filename-signature file))
             (title (or (denote-retrieve-title-or-filename file type)
                        (denote-retrieve-filename-title file)
                        (file-name-base file)))
             (name  (if (and sig (not (string-empty-p sig)))
                        (format "[d:%s] %s" sig title)
                      title)))
        (with-current-buffer buffer
          (rename-buffer name :unique))))))

(defun denote-dash-rename-existing-buffers ()
  "Rename every open buffer that visits a Denote file.
`denote-rename-buffer-mode' only renames buffers as files are visited, so
notes opened before the mode was enabled, such as those restored from a
desktop, keep their raw file names until this runs."
  (let ((rename (or denote-rename-buffer-function #'denote-dash-rename-buffer)))
    (seq-do (lambda (buffer)
              (when (buffer-file-name buffer)
                (with-current-buffer buffer
                  (funcall rename buffer))))
            (buffer-list))))

(defconst denote-dash--link-description-terminator "\u200b"
  "Zero-width space that ends a link description whose text ends in `]'.
Org reads the first `]]' as the end of a link, so a description such as
`Title [1a]' needs this trailing character to stay intact.")

;;;###autoload
(defun denote-dash-link-description-format (file &optional file-type)
  "Format Denote link description for FILE with optional FILE-TYPE.
Format as `<title> [<signature>]`.  Falls back to region text if active,
or `<title>`, or `[<signature>]`.  A description ending in the bracketed
signature gets a trailing zero-width space so Org parses the whole text.
Suitable as a value for `denote-link-description-format'."
  (let* ((type (or file-type (denote-filetype-heuristics file)))
         (signature (denote-retrieve-filename-signature file))
         (title (denote-retrieve-title-or-filename file type))
         (region-text (when (fboundp 'denote--get-active-region-content)
                        (denote--get-active-region-content))))
    (cond
     (region-text region-text)
     ((and signature title (not (string-empty-p signature)))
      (concat (format "%s [%s]" title signature)
              denote-dash--link-description-terminator))
     (title (format "%s" title))
     ((and signature (not (string-empty-p signature)))
      (concat (format "[%s]" signature) denote-dash--link-description-terminator))
     (t ""))))

(defun denote-dash--advice-link-ol-get-heading-org-only (fn &rest args)
  "Only call FN in `org-mode' buffers.
`denote-link-ol-store' calls `denote-link-ol-get-heading' unconditionally
even when visiting non-Org Denote files (e.g. Markdown), which causes
`org-get-heading' to fail with an `rx' range error outside Org buffers."
  (when (derived-mode-p 'org-mode)
    (apply fn args)))

;;; Annotated note selection
;;
;; The standard way to ask the user "which Denote note?" when the context
;; (buffer, Dired, denote-dash row, hierarchy row) doesn't already make it
;; obvious.  Candidates are labeled the way the note's buffer would be named
;; by `denote-dash-rename-buffer' (`[d:SIGNATURE] TITLE') and annotated
;; with keywords and last-modified date, and default to the file implied by
;; `denote-dash--file-at-point' so the obvious note can be accepted with RET.

(defun denote-dash--note-label (file)
  "Return the `[d:SIGNATURE] TITLE' label FILE's buffer would be named.
Mirrors `denote-dash-rename-buffer' so a candidate reads the same as
the buffer name a user would see after visiting FILE."
  (if-let* ((title (denote-retrieve-title-or-filename file (denote-filetype-heuristics file)))
            (sig (denote-retrieve-filename-signature file))
            ((not (string-empty-p sig))))
      (format "[d:%s] %s" sig title)
    title))

(defun denote-dash--note-annotation (file)
  "Return a keywords + last-modified-date annotation string for FILE."
  (string-join
   (append (denote-extract-keywords-from-path file)
           (list (format-time-string "%Y-%m-%d" (file-attribute-modification-time (file-attributes file)))))
   "  "))

(defun denote-dash--note-labels (files)
  "Return an alist of (LABEL . FILE) for FILES, disambiguating duplicate labels.
Two notes can share a label (e.g. the same title with no distinguishing
signature); any label that collides gets its Denote identifier appended so
every entry stays individually selectable."
  (let ((labeled (seq-map (lambda (f) (cons (denote-dash--note-label f) f)) files))
        (counts (make-hash-table :test #'equal)))
    (seq-do (lambda (pair) (setf (map-elt counts (car pair)) (1+ (or (map-elt counts (car pair)) 0))))
            labeled)
    (seq-map (lambda (pair)
               (if (> (map-elt counts (car pair)) 1)
                   (cons (format "%s (%s)" (car pair) (denote-retrieve-filename-identifier (cdr pair)))
                         (cdr pair))
                 pair))
             labeled)))

(defun denote-dash-note-prompt (&optional prompt default-file files)
  "Read a Denote note file via an annotated-completing-read UI.
Candidates cover FILES, or every note in `denote-directory-files' when nil —
every configured Denote directory, including the journal.  PROMPT overrides
the default prompt text.  DEFAULT-FILE, or `denote-dash--file-at-point' when
nil, seeds the minibuffer so the note already implied by context (buffer at
point, Dired, denote-dash row, hierarchy row) can be accepted with RET
instead of retyped."
  (let* ((labels (denote-dash--note-labels (or files (denote-directory-files))))
         (table (map-into
                 (seq-map (lambda (pair) (cons (car pair) (denote-dash--note-annotation (cdr pair))))
                          labels)
                 'hash-table))
         (default (or default-file (denote-dash--file-at-point)))
         (initial (car (seq-find (lambda (pair) (equal (cdr pair) default)) labels)))
         (choice (annotated-completing-read
                  table
                  :prompt (or prompt "Denote note: ")
                  :require-match t
                  :category 'file
                  :initial-input initial)))
    (or (cdr (assoc choice labels)) choice)))

(defun denote-dash--rename-with-prompts (file prompts)
  "Run `denote-rename-file' on FILE, prompting only for PROMPTS.
Reuses the same title/keywords/signature/date/identifier resolution as
`denote-rename-file' itself, so the only thing this changes is how FILE is
selected."
  (let* ((denote-prompts prompts)
	 (target (denote--rename-get-file-info-from-prompts-or-existing file))
	 (output (apply #'denote-rename-file file target)))
    (message "[denote]: renamed %s" target)
    output))

;;;###autoload
(defun denote-dash-rename-file (&optional file)
  "Rename FILE per `denote-prompts', selecting via `denote-dash-note-prompt'.
Same effect as `denote-rename-file', except FILE selection always uses the
annotated, context-defaulting prompt instead of that command's own fallback
to a plain `read-file-name', which is unusable from a `denote-dash' or
sequence-hierarchy buffer since neither visits a file."
  (interactive)
  (denote-dash--rename-with-prompts (denote-dash--resolve-file-interactive file) denote-prompts))

;;;###autoload
(defun denote-dash-retag-file (&optional file)
  "Change FILE's keywords, selecting FILE via `denote-dash-note-prompt'.
Same effect as `denote-rename-file-keywords', except FILE selection always
uses the annotated, context-defaulting prompt instead of that command's own
fallback to a plain `read-file-name'."
  (interactive)
  (denote-dash--rename-with-prompts (denote-dash--resolve-file-interactive file) '(keywords)))

;;;###autoload
(defun denote-dash-backlinks (&optional file)
  "Display backlinks for FILE (or file from context / prompt)."
  (interactive)
  (let ((target (or file (denote-dash--resolve-file-interactive))))
    (with-current-buffer (find-file-noselect target)
      (denote-backlinks))))

;;;###autoload
(defun denote-dash-rename-file-using-front-matter (&optional file)
  "Rename FILE from its front matter, via `denote-dash-note-prompt'.
Same effect as `denote-rename-file-using-front-matter', except FILE
selection always uses the annotated, context-defaulting prompt.  Also
suppresses confirmation prompts by let-binding `denote-rename-confirmations'
to nil."
  (interactive)
  (let ((denote-rename-confirmations nil))
    (denote-rename-file-using-front-matter (denote-dash--resolve-file-interactive file))))

(defun denote-dash--resolve-file-interactive (&optional file)
  "Return FILE, or resolve it from context, prompting only as a last resort.
Uses `denote-dash--file-at-point' — the same context resolution as
`denote-dash--target-file' — so a `denote-dash-mode' row, a
`denote-sequence-hierarchy-mode' row, Dired, or a visited Denote buffer is
all it takes to avoid any prompt at all.  Previously this checked
`called-interactively-p' before trying `buffer-file-name', which fails
when the command is invoked through a keymap or transient binding that
does not preserve interactive-call framing — that alone forced the
fallback prompt even when the visited buffer unambiguously named FILE."
  (or file
      (denote-dash--file-at-point)
      (denote-dash-note-prompt "select denote: ")
      (user-error "must specify denote file")))

;;; Hierarchy-view actions menu

(defun denote-dash--hierarchy-actions ()
  "Return active actions for `denote-dash-hierarchy-actions-menu'."
  (let ((actions
         `(("rename"             denote-dash-rename-file                   "change title/keywords/signature")
           ("rename from fm"     denote-dash-rename-file-using-front-matter "sync filename to front matter")
           ("retag"              denote-dash-retag-file                     "add/remove keywords")
           ,@(when (fboundp 'denote-tree-reparent)
               '(("reparent"           denote-tree-reparent                       "move under a new (or no) parent")
                 ("renumber"           denote-tree-renumber-recursive             "move to a specific sequence, recursively")
                 ("swap with parent"   denote-tree-swap-with-parent               "swap sequence position with parent")
                 ("swap with previous" denote-tree-swap-with-previous             "swap with previous sibling (with descendants)")
                 ("swap with next"     denote-tree-swap-with-next                 "swap with next sibling (with descendants)")))
           ("filter by tag"       denote-dash-hierarchy-filter               "show only notes with tag")
           ("exclude tag"         denote-dash-hierarchy-exclude-tag          "hide notes with tag")
           ("clear filter"        denote-dash-hierarchy-clear-filter        "remove active tag filter")
           ("toggle tags display" denote-dash-hierarchy-toggle-show-tags    "toggle tags on/off"))))
    actions))

;;;###autoload
(defun denote-dash-hierarchy-actions-menu ()
  "Pick and run a rename/retag/sequence action on the hierarchy row at point.
Candidates come from `denote-dash--hierarchy-actions'; each is one of the
existing rename/retag/sequence commands. Refreshes the hierarchy view in
place afterward via `revert-buffer'."
  (interactive)
  (unless (denote-dash--file-at-point)
    (user-error "No note at point"))
  (let* ((actions (denote-dash--hierarchy-actions))
         (table (seq-map (lambda (e) (cons (car e) (nth 2 e))) actions))
         (choice (annotated-completing-read
                  table
                  :prompt "Hierarchy action: "
                  :require-match t
                  :category 'command))
         (fn (nth 1 (assoc choice actions))))
    (call-interactively fn)
    (when (derived-mode-p 'denote-sequence-hierarchy-mode)
      (revert-buffer))))


;;; Dispatch transient
;;
;; Row 1: Find, Create, Rename, Sequence, View
;; Row 2: Review, Link, Convert
;; Row 3: Explore, Columns, Narrow, Org
;;
;; Key layout — all prefix groups share a first character, no single-char
;; binding shadows a multi-char prefix:
;;   f* = find (ff, fg, fn, fs, fo, fb)
;;   s* = sequence (ss, sh, sp)
;;   r* = rename (rr, rf, rp)
;;   a* = sequence (al=lint, af=fix all, ak=retag)
;;   v* = view (vv=dash, vh, vc, vk, fd)
;;   c* = convert (cm, cd)
;;   l* = link (ll, lp)
;;   e* = explore (er, em, ek, et, ed)
;;   o* = org commands (ox, or, ol, ob, od, op, of)
;;   w* = narrow (ws, wt, ww, wg)
;;   n, j, id = bare single-key create commands

(defun denote-dash--denote-review-available-p ()
  "Return non-nil if `denote-review' is available."
  (require 'denote-review nil t))

(defun denote-dash--denote-explore-available-p ()
  "Return non-nil if `denote-explore' is available."
  (require 'denote-explore nil t))

(defun denote-dash--denote-tree-available-p ()
  "Return non-nil if `denote-tree' is available."
  (or (featurep 'denote-tree) (require 'denote-tree nil t)))

(defun denote-dash--denote-convert-available-p ()
  "Return non-nil if `denote-convert' is available."
  (or (featurep 'denote-convert) (require 'denote-convert nil t)))

(defun denote-dash--front-matter-description ()
  "Transient label showing current title source."
  (if (eq denote-dash-title-source 'front-matter)
      "titles: front-matter [on]"
    "titles: front-matter [off]"))

(defvar denote-dash--transients-initialized nil
  "Non-nil if transient menus for denote-dash have been defined.")

(defun denote-dash--setup-transients (&optional force)
  "Initialize transient menus for `denote-dash'.
When FORCE is non-nil, re-initialize even if already initialized."
  (when (or force (not denote-dash--transients-initialized))
    (setq denote-dash--transients-initialized t)
    (require 'transient)
    (transient-define-prefix denote-dash-sort-transient ()
      "Select and modify the active sort column in the *denote-dash* buffer."
      [:description #'denote-dash--sort-description
       ("s" "select column"    denote-dash-select-sort-column)
       ("d" "toggle direction" denote-dash-toggle-sort-direction)
       ("x" "clear"            denote-dash-clear-sort)])
    (transient-define-suffix denote-dash-toggle-front-matter-titles ()
      "Toggle title rendering between filename and front-matter sources."
      :description #'denote-dash--front-matter-description
      (interactive)
      (setq-local denote-dash-title-source
                  (if (eq denote-dash-title-source 'front-matter) 'filename 'front-matter))
      (message "Title source: %s" denote-dash-title-source)
      (denote-dash-refresh))
    (transient-define-prefix denote-dash-column-transient ()
      "Toggle columns and display options in the *denote-dash* buffer."
      [["Columns"
        ("s" "sequence"  denote-dash-toggle-sequence-column)
        ("f" "fold"      denote-dash-toggle-fold-column)
        ("T" "todo"      denote-dash-toggle-todo-column)
        ("n" "filename"  denote-dash-toggle-filename-column)
        ("t" "title"     denote-dash-toggle-title-column)
        ("k" "keywords"  denote-dash-toggle-keywords-column)
        ("m" "modified"  denote-dash-toggle-modified-column)
        ("i" "id"        denote-dash-toggle-id-column)
        ("d" "directory" denote-dash-toggle-directory-column)
        ("g" "git"       denote-dash-toggle-git-column)
        ("v" "review status" denote-dash-toggle-review-column)
        ("r" "review date"   denote-dash-toggle-reviewdate-column)
        ("o" "sort…"     denote-dash-sort-transient)]
       ["Display"
        ("e" denote-dash-toggle-front-matter-titles)
        ("w" "set column width" denote-dash-set-column-width)]])
(transient-define-prefix denote-dash-hierarchy-dispatch ()
  "Filter the sequence hierarchy view and act on the note at point."
  [["Filter"
    ("t" "by tag"           denote-dash-hierarchy-filter)
    ("x" "exclude tag"      denote-dash-hierarchy-exclude-tag)
    ("c" "clear filters"    denote-dash-hierarchy-clear-filter)
    ("s" "toggle tag display" denote-dash-hierarchy-toggle-show-tags)]
   ["View"
    ("v" "scope to note"    denote-dash-hierarchy-view-by-note)
    ("d" "dash for series"  denote-dash-open-series)
    ("g" "refresh"          revert-buffer)]
   ["Note at point"
    ("r" "rename"           denote-dash-rename-file)
    ("f" "rename from fm"   denote-dash-rename-file-using-front-matter)
    ("e" "retag"            denote-dash-retag-file)]
   ["Move" :if denote-dash--denote-tree-available-p
    ("m" "reparent"         denote-tree-reparent)
    ("n" "renumber"         denote-tree-renumber-recursive)
    ("^" "swap with parent" denote-tree-swap-with-parent)
    ("[" "swap with previous" denote-tree-swap-with-previous)
    ("]" "swap with next"   denote-tree-swap-with-next)
    ("i" "insert at seq"    denote-tree-insert-sequence-note)
    ("b" "series from recipe" denote-tree-create-series)]])
;;;###autoload
(transient-define-prefix denote-dash-dispatch ()
  "Dispatch Denote commands by area."
  [["Find"
    ("ff" "find file"          consult-denote-find)
    ("fg" "grep"               consult-denote-grep)
    ("fn" "notes"              consult-notes)
    ("fs" "search all notes"   consult-notes-search-in-all-notes)
    ("fo" "open or create"     denote-open-or-create)
    ("fb" "backlinks"          denote-backlinks)]
   ["Create"
    ("n"  "new note"           denote)
    ("j"  "journal entry"      denote-journal-new-entry)
    ("ss" "seq sibling"        denote-sequence-new-sibling)
    ("sh" "seq child"          denote-sequence-new-child)
    ("sp" "seq parent"         denote-sequence-new-parent)
    ("si" "insert at seq"      denote-tree-insert-sequence-note
     :if denote-dash--denote-tree-available-p)
    ("sb" "series from recipe" denote-tree-create-series
     :if denote-dash--denote-tree-available-p)
    ("id" "from org datetree"  denote-convert-import-from-datetree
     :if denote-dash--denote-convert-available-p)
    ("ta" "agenda TODOs"       denote-dash-create-agenda-items)]
   ["Rename"
    ("rr" "rename file"        denote-dash-rename-file)
    ("rf" "rename from fm"     denote-dash-rename-file-using-front-matter)
    ("rt" "retag (keywords)"   denote-dash-retag-file)
    ("rc" "convert file type"  denote-convert-file-type
     :if denote-dash--denote-convert-available-p)
    ("ra" "update all from fm" denote-dash-rename-all-files-using-front-matter)
    ("rx" "cancel rename all"  denote-dash-rename-all-cancel
     :if denote-dash-rename-all-running-p)]
   ["Sequence" :if denote-dash--denote-tree-available-p
    ("al" "lint sequences"     denote-tree-lint-sequences)
    ("ah" "fix frontmatter"    denote-tree-fix-sequence-frontmatter)
    ("af" "fix all frontmatter" denote-tree-fix-all-sequence-frontmatter)
    ("ar" "repack children"    denote-tree-repack-children)
    ("as" "swap with parent"   denote-tree-swap-with-parent)
    ("ap" "swap with previous" denote-tree-swap-with-previous)
    ("an" "swap with next"     denote-tree-swap-with-next)
    ("ak" "retag sequence"     denote-tree-retag-sequence)]]
  [["Splice" :if denote-dash--denote-tree-available-p
    ("rp" "reparent (asks recursive)" denote-tree-reparent)
    ("rn" "renumber recursive" denote-tree-renumber-recursive)]
   ["Review" :if denote-dash--denote-review-available-p
    ("rd" "set review date"    denote-review-set-date)
    ("rl" "review list"        denote-dash-review-display-list)]
   ["Link"
    ("ll" "insert link"        denote-link)
    ("lp" "link (sequence)"    denote-sequence-link)]
   ["Convert" :if-derived markdown-mode
    ("cm" "links → markdown"   denote-markdown-convert-links-to-file-paths)
    ("cd" "links → denote"     denote-markdown-convert-links-to-denote-type)]]
  [["View"
    ("vv" "note list (dash)"   denote-dash
     :inapt-if-derived denote-dash-mode)
    ("va" "active TODO notes"  denote-dash-todo-files)
    ("vo" "open view buffer"   denote-dash-open-view)
    ("vh" "sequence hierarchy" denote-sequence-view-hierarchy
     :inapt-if-derived denote-sequence-hierarchy-mode)
    ("vs" "dash for series"    denote-dash-open-series)
    ("vt" "hierarchy for note" denote-dash-hierarchy-view-by-note)
    ("vf" "dired"              denote-dired)
    ("vc" "close all notes"    denote-dash-close-all-notes)
    ("vk" "save+kill all notes" denote-dash-save-and-kill-all-notes)]
   ["Explore" :if denote-dash--denote-explore-available-p
    ("er" "random note"        denote-explore-random-note)
    ("em" "missing links"      denote-explore-missing-links)
    ("ek" "keyword chart"      denote-explore-barchart-keywords)
    ("et" "timeline"           denote-explore-barchart-timeline)
    ("ed" "duplicates"         denote-explore-duplicate-notes)]
   ["Dash" :if-derived denote-dash-mode
    ("c" "toggle columns…"     denote-dash-column-transient)
    ("fm" "filter menu"        denote-dash-filter-menu)
    ("fk" "filter tags (+/-)"  denote-dash-filter)
    ("f-" "clear filter"       denote-dash-clear-filter)
    ("ft" "toggle TODO filter" denote-dash-toggle-todo-filter)
    ("fc" "clear grep filter"  denote-dash-clear-grep-filter)
    ("ws" "narrow to seq(s)"   denote-dash-narrow-to-sequence)
    ("wt" "toggle seq"         denote-dash-toggle-sequence-narrow)
    ("ww" "widen"              denote-dash-widen)
    ("wg" "grep filter"        denote-dash-filter-grep)]
   ["Hierarchy" :if-derived denote-sequence-hierarchy-mode
    ("ha" "actions menu"       denote-dash-hierarchy-actions-menu)
    ("hz" "toggle persist fold" denote-tree-hierarchy-toggle-fold-sequence
     :if denote-dash--denote-tree-available-p)
    ("hc" "clear persisted folds" denote-tree-hierarchy-clear-fold-sequences
     :if denote-dash--denote-tree-available-p)]
   ["Org" :if-derived org-mode
    ("ox" "extract subtree"    denote-org-extract-org-subtree)
    ("or" "extract + link"     denote-convert-subtree)
    ("ol" "link to heading"    denote-org-link-to-heading)
    ("ob" "heading backlinks"  denote-org-backlinks-for-heading)
    ("od" "dblock: links"      denote-org-dblock-insert-links)
    ("op" "dblock: backlinks"  denote-org-dblock-insert-backlinks)
    ("of" "dblock: files"      denote-org-dblock-insert-files)]])))


(defun denote-dash-sort-transient (&optional args)
  "Select and modify the active sort column in the *denote-dash* buffer.
Optional ARGS are passed to `transient-setup' as scope."
  (interactive)
  (denote-dash--setup-transients)
  (transient-setup 'denote-dash-sort-transient nil nil :scope args))

(defun denote-dash-toggle-front-matter-titles ()
  "Toggle title rendering between filename and front-matter sources."
  (interactive)
  (denote-dash--setup-transients)
  (call-interactively #'denote-dash-toggle-front-matter-titles))

(defun denote-dash-column-transient (&optional args)
  "Toggle columns and display options in the *denote-dash* buffer.
Optional ARGS are passed to `transient-setup' as scope."
  (interactive)
  (denote-dash--setup-transients)
  (transient-setup 'denote-dash-column-transient nil nil :scope args))

;;;###autoload
(defun denote-dash-hierarchy-dispatch (&optional args)
  "Filter the sequence hierarchy view and act on the note at point.
Optional ARGS are passed to `transient-setup' as scope."
  (interactive)
  (denote-dash--setup-transients)
  (transient-setup 'denote-dash-hierarchy-dispatch nil nil :scope args))

;;;###autoload
(defun denote-dash-dispatch (&optional args)
  "Dispatch Denote commands by area.
Optional ARGS are passed to `transient-setup' as scope."
  (interactive)
  (denote-dash--setup-transients)
  (transient-setup 'denote-dash-dispatch nil nil :scope args))

;;; Refresh listeners for denote-tree and denote-convert

(defun denote-dash-refresh-all-buffers (&rest _)
  "Refresh all live `denote-dash-mode' buffers.
Ignores any hook arguments."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'denote-dash-mode)
        (denote-dash-refresh)))))

;;; Keymaps and Global Minor Mode

(defvar-keymap denote-dash-sequence-map
  :doc "Keymap for Denote sequence commands."
  "s" (if (fboundp 'denote-tree-new-sibling) #'denote-tree-new-sibling #'denote-sequence-new-sibling)
  "c" (if (fboundp 'denote-tree-new-child)   #'denote-tree-new-child   #'denote-sequence-new-child)
  "p" (if (fboundp 'denote-tree-new-parent)  #'denote-tree-new-parent  #'denote-sequence-new-parent)
  "r" (if (fboundp 'denote-tree-repack-children) #'denote-tree-repack-children #'denote-sequence-rename-as-parent)
  "m" (when (fboundp 'denote-tree-reparent) #'denote-tree-reparent)
  "n" (when (fboundp 'denote-tree-renumber-recursive) #'denote-tree-renumber-recursive)
  "i" (when (fboundp 'denote-tree-insert-sequence-note) #'denote-tree-insert-sequence-note)
  "b" (when (fboundp 'denote-tree-create-series) #'denote-tree-create-series)
  "l" #'denote-sequence-link)

(defvar-keymap denote-dash-org-map
  :doc "Keymap for Denote Org-mode integration commands."
  "t" #'denote-dash-todo-files
  "l" #'denote-org-link-to-heading
  "b" #'denote-org-backlinks-for-heading
  "x" #'denote-org-extract-org-subtree
  "d" #'denote-org-dblock-insert-links
  "p" #'denote-org-dblock-insert-backlinks
  "f" #'denote-org-dblock-insert-files)

(defvar-keymap denote-dash-explore-map
  :doc "Keymap for Denote Explore commands."
  "n" #'denote-explore-count-notes
  "c" #'denote-explore-count-keywords
  "r" #'denote-explore-random-note
  "l" #'denote-explore-random-link
  "d" #'denote-explore-duplicate-notes
  "s" #'denote-explore-single-keywords
  "z" #'denote-explore-zero-keywords
  "k" #'denote-explore-rename-keyword
  "m" #'denote-explore-missing-links
  "y" #'denote-explore-sync-metadata
  "b" #'denote-explore-barchart-keywords
  "t" #'denote-explore-barchart-timeline)

(defvar-keymap denote-dash-review-map
  :doc "Keymap for Denote Review commands."
  "d" #'denote-review-set-date
  "l" #'denote-review-display-list)

(defvar-keymap denote-dash-hierarchy-map
  :doc "Keymap for Denote sequence hierarchy commands."
  "v" #'denote-dash-hierarchy-switch-or-view
  "t" #'denote-dash-hierarchy-view-by-note
  "s" #'denote-dash-open-series)

(defvar denote-dash-global-map)

(defcustom denote-dash-consult-delay 0.5
  "Idle delay in seconds before initializing consult integrations.
If nil, do not initialize automatically on idle; wait until a
consult command is used."
  :type '(choice (number :tag "Seconds")
                 (const :tag "Never automatically" nil))
  :group 'denote-dash)

(defvar denote-dash--consult-timer nil
  "Timer for lazy initialization of consult-denote and consult-notes modes.")

(defvar denote-dash--consult-initialized nil
  "Non-nil if consult integrations for denote-dash have been initialized.")

(defun denote-dash--setup-consult (&optional force)
  "Initialize `consult-denote-mode' and `consult-notes-denote-mode' if available.
When FORCE is non-nil, re-run initialization even if already run.
Also updates `denote-dash-global-map' to bind the active commands."
  (when denote-dash--consult-timer
    (cancel-timer denote-dash--consult-timer)
    (setq denote-dash--consult-timer nil))
  (when (or force (not denote-dash--consult-initialized))
    (setq denote-dash--consult-initialized t)
    ;; 1. consult-denote integration
    (when (or (featurep 'consult-denote)
              (locate-library "consult-denote"))
      (require 'consult-denote nil t)
      (when (fboundp 'consult-denote-mode)
        (unless (bound-and-true-p consult-denote-mode)
          (consult-denote-mode 1)))
      (when (and (boundp 'denote-dash-global-map) (fboundp 'consult-denote-find))
        (keymap-set denote-dash-global-map "f" #'consult-denote-find))
      (when (and (boundp 'denote-dash-global-map) (fboundp 'consult-denote-grep))
        (keymap-set denote-dash-global-map "g" #'consult-denote-grep)))
    ;; 2. consult-notes integration
    (when (or (featurep 'consult-notes)
              (locate-library "consult-notes"))
      (require 'consult-notes nil t)
      (when (fboundp 'consult-notes-denote-mode)
        (unless (bound-and-true-p consult-notes-denote-mode)
          (consult-notes-denote-mode 1)))
      (when (and (boundp 'denote-dash-global-map) (fboundp 'consult-notes))
        (keymap-set denote-dash-global-map ";" #'consult-notes))
      (when (and (boundp 'denote-dash-global-map) (fboundp 'consult-notes-search-in-all-notes))
        (keymap-set denote-dash-global-map "/" #'consult-notes-search-in-all-notes)))))

(defun denote-dash-find-file ()
  "Find a Denote file using `consult-denote-find' or fallback."
  (interactive)
  (denote-dash--setup-consult)
  (call-interactively (if (fboundp 'consult-denote-find)
                          #'consult-denote-find
                        #'denote-open-or-create)))

(defun denote-dash-grep ()
  "Search Denote files using `consult-denote-grep' or fallback."
  (interactive)
  (denote-dash--setup-consult)
  (call-interactively (if (fboundp 'consult-denote-grep)
                          #'consult-denote-grep
                        #'denote-grep)))

(defun denote-dash-consult-notes ()
  "Open notes using `consult-notes' if available."
  (interactive)
  (denote-dash--setup-consult)
  (if (fboundp 'consult-notes)
      (call-interactively #'consult-notes)
    (user-error "consult-notes is not available")))

(defun denote-dash-consult-notes-search ()
  "Search notes using `consult-notes-search-in-all-notes' if available."
  (interactive)
  (denote-dash--setup-consult)
  (if (fboundp 'consult-notes-search-in-all-notes)
      (call-interactively #'consult-notes-search-in-all-notes)
    (user-error "consult-notes is not available")))

(defvar-keymap denote-dash-global-map
  :doc "Global prefix keymap for Denote and denote-dash commands."
  "," #'denote-dash
  "." #'denote-dash-dispatch
  "n" #'denote
  "m" #'denote-open-or-create
  "l" #'denote-link
  "b" #'denote-dash-backlinks
  "r" #'denote-dash-rename-file
  "f" (if (fboundp 'consult-denote-find) #'consult-denote-find #'denote-dash-find-file)
  "u" (cons "rename-using-front-matter" #'denote-dash-rename-file-using-front-matter)
  "k" #'denote-dash-save-and-kill-all-notes
  "g" (if (fboundp 'consult-denote-grep) #'consult-denote-grep #'denote-dash-grep)
  "j" (when (fboundp 'denote-journal-new-entry) #'denote-journal-new-entry)
  ";" (if (fboundp 'consult-notes) #'consult-notes #'denote-dash-consult-notes)
  "/" (if (fboundp 'consult-notes-search-in-all-notes) #'consult-notes-search-in-all-notes #'denote-dash-consult-notes-search)
  "s" (cons "sequence" denote-dash-sequence-map)
  "o" (cons "org" denote-dash-org-map)
  "e" (cons "explore" denote-dash-explore-map)
  "c" (cons "review" denote-dash-review-map)
  "h" (cons "hierarchy" denote-dash-hierarchy-map))

(defun denote-dash--update-sequence-map ()
  "Ensure `denote-dash-sequence-map' references `denote-tree' if available."
  (when (fboundp 'denote-tree-new-sibling)
    (keymap-set denote-dash-sequence-map "s" #'denote-tree-new-sibling))
  (when (fboundp 'denote-tree-new-child)
    (keymap-set denote-dash-sequence-map "c" #'denote-tree-new-child))
  (when (fboundp 'denote-tree-new-parent)
    (keymap-set denote-dash-sequence-map "p" #'denote-tree-new-parent))
  (when (fboundp 'denote-tree-repack-children)
    (keymap-set denote-dash-sequence-map "r" #'denote-tree-repack-children))
  (when (fboundp 'denote-tree-reparent)
    (keymap-set denote-dash-sequence-map "m" #'denote-tree-reparent))
  (when (fboundp 'denote-tree-create-series)
    (keymap-set denote-dash-sequence-map "b" #'denote-tree-create-series))
  (when (fboundp 'denote-tree-renumber-recursive)
    (keymap-set denote-dash-sequence-map "n" #'denote-tree-renumber-recursive))
  (when (fboundp 'denote-tree-insert-sequence-note)
    (keymap-set denote-dash-sequence-map "i" #'denote-tree-insert-sequence-note)))

(defcustom denote-dash-global-prefix "C-c d"
  "Prefix key sequence for `denote-dash-global-mode'."
  :type 'string
  :group 'denote-dash)

(defcustom denote-dash-global-managed-settings
  '((denote-rename-buffer-function . denote-dash-rename-buffer)
    (denote-link-description-format . denote-dash-link-description-format)
    (denote-save-buffers . t))
  "Alist of (SYMBOL . VALUE) settings managed globally.
Applied when `denote-dash-global-mode' is enabled."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'denote-dash)

(defvar denote-dash-global--saved-settings nil
  "Alist of (SYMBOL . (BOUNDP . VALUE)) saved before enabling mode.
Restored when `denote-dash-global-mode' is disabled.")

(defun denote-dash-global--apply-settings ()
  "Save previous values and apply `denote-dash-global-managed-settings'."
  (setq denote-dash-global--saved-settings nil)
  (dolist (pair denote-dash-global-managed-settings)
    (let ((sym (car pair))
          (val (cdr pair)))
      (push (cons sym (if (boundp sym) (cons t (symbol-value sym)) (cons nil nil)))
            denote-dash-global--saved-settings)
      (set sym val))))

(defun denote-dash-global--revert-settings ()
  "Restore variables to their state prior to `denote-dash-global-mode'."
  (dolist (entry denote-dash-global--saved-settings)
    (let ((sym (car entry))
          (status (cdr entry)))
      (if (car status)
          (set sym (cdr status))
        (makunbound sym))))
  (setq denote-dash-global--saved-settings nil))

(defun denote-dash-global--enable-advice ()
  "Enable advice managed by `denote-dash-global-mode'."
  (advice-add 'denote-sequence--format-hierarchy-entry :around #'denote-dash--advice-hierarchy-format-entry)
  (advice-add 'denote-sequence--hierarchy-insert :around #'denote-dash--advice-hierarchy-insert)
  (advice-add 'denote-sequence--sequence-prefix-p :override #'denote-dash--advice-sequence-prefix-p)
  (advice-add 'denote-sequence--hierarchy-get-buffer :override #'denote-dash--advice-hierarchy-get-buffer)
  (advice-add 'denote-sequence-hierarchy-find-file :around #'denote-dash--advice-hierarchy-track-origin)
  (advice-add 'denote-review-set-date :around #'denote-dash--advice-review-set-date-target-file)
  (advice-add 'denote-review-display-list :around #'denote-dash--advice-review-display-list)
  (advice-add 'denote-link-ol-get-heading :around #'denote-dash--advice-link-ol-get-heading-org-only))

(defun denote-dash-global--disable-advice ()
  "Disable advice managed by `denote-dash-global-mode'."
  (advice-remove 'denote-sequence--format-hierarchy-entry #'denote-dash--advice-hierarchy-format-entry)
  (advice-remove 'denote-sequence--hierarchy-insert #'denote-dash--advice-hierarchy-insert)
  (advice-remove 'denote-sequence--sequence-prefix-p #'denote-dash--advice-sequence-prefix-p)
  (advice-remove 'denote-sequence--hierarchy-get-buffer #'denote-dash--advice-hierarchy-get-buffer)
  (advice-remove 'denote-sequence-hierarchy-find-file #'denote-dash--advice-hierarchy-track-origin)
  (advice-remove 'denote-review-set-date #'denote-dash--advice-review-set-date-target-file)
  (advice-remove 'denote-review-display-list #'denote-dash--advice-review-display-list)
  (advice-remove 'denote-link-ol-get-heading #'denote-dash--advice-link-ol-get-heading-org-only))

(defun denote-dash-global--enable-hierarchy-keys ()
  "Bind denote-dash keys in `denote-sequence-hierarchy-mode-map'."
  (when (boundp 'denote-sequence-hierarchy-mode-map)
    (keymap-set denote-sequence-hierarchy-mode-map "/" #'denote-dash-hierarchy-filter)
    (keymap-set denote-sequence-hierarchy-mode-map "-" #'denote-dash-hierarchy-clear-filter)
    (keymap-set denote-sequence-hierarchy-mode-map "t" #'denote-dash-hierarchy-toggle-show-tags)
    (keymap-set denote-sequence-hierarchy-mode-map "a" #'denote-dash-hierarchy-actions-menu)
    (keymap-set denote-sequence-hierarchy-mode-map "?" #'denote-dash-hierarchy-dispatch)
    (keymap-set denote-sequence-hierarchy-mode-map "*" (cons "mark" denote-dash-mark-map))))

(defun denote-dash-global--disable-hierarchy-keys ()
  "Unbind denote-dash keys in `denote-sequence-hierarchy-mode-map'."
  (when (boundp 'denote-sequence-hierarchy-mode-map)
    (keymap-unset denote-sequence-hierarchy-mode-map "/" t)
    (keymap-unset denote-sequence-hierarchy-mode-map "-" t)
    (keymap-unset denote-sequence-hierarchy-mode-map "t" t)
    (keymap-unset denote-sequence-hierarchy-mode-map "a" t)
    (keymap-unset denote-sequence-hierarchy-mode-map "?" t)
    (keymap-unset denote-sequence-hierarchy-mode-map "*" t)))

(defvar denote-dash-global-mode-map
  (let ((map (make-sparse-keymap)))
    map)
  "Keymap used by `denote-dash-global-mode'.")

(defvar denote-dash-global-mode)

(defun denote-dash-global--on-consult-loaded (file)
  "Configure consult integration when `consult-denote' or `consult-notes' loads.
FILE is the loaded file path provided by `after-load-functions'."
  (when (and denote-dash-global-mode
             (stringp file)
             (or (string-match-p "consult-denote" file)
                 (string-match-p "consult-notes" file)))
    (denote-dash--setup-consult)))

;;;###autoload
(define-minor-mode denote-dash-global-mode
  "Global minor mode for Denote dashboard, sequence, and note keybindings."
  :global t
  :group 'denote-dash
  :keymap denote-dash-global-mode-map
  (if denote-dash-global-mode
      (progn
        (denote-dash--register-savehist-variables)
        (denote-dash-global--apply-settings)
        (denote-dash-global--enable-advice)
        (denote-dash-rename-existing-buffers)
        (denote-dash-global--enable-hierarchy-keys)
        (add-hook 'denote-sequence-hierarchy-mode-hook #'denote-dash-global--enable-hierarchy-keys)
        (add-hook 'after-load-functions #'denote-dash-global--on-consult-loaded)
        (when denote-dash-global-prefix
          (keymap-set denote-dash-global-mode-map denote-dash-global-prefix denote-dash-global-map))
        (when denote-dash--consult-timer
          (cancel-timer denote-dash--consult-timer)
          (setq denote-dash--consult-timer nil))
        (when (numberp denote-dash-consult-delay)
          (setq denote-dash--consult-timer
                (run-with-idle-timer denote-dash-consult-delay nil #'denote-dash--setup-consult))))
    (denote-dash-global--revert-settings)
    (denote-dash-global--disable-advice)
    (remove-hook 'denote-sequence-hierarchy-mode-hook #'denote-dash-global--enable-hierarchy-keys)
    (remove-hook 'after-load-functions #'denote-dash-global--on-consult-loaded)
    (denote-dash-global--disable-hierarchy-keys)
    (when denote-dash-global-prefix
      (keymap-unset denote-dash-global-mode-map denote-dash-global-prefix t))
    (when denote-dash--consult-timer
      (cancel-timer denote-dash--consult-timer)
      (setq denote-dash--consult-timer nil))))

(add-hook 'denote-dash-mode-hook #'denote-dash--update-sequence-map)
(add-hook 'denote-dash-global-mode-hook #'denote-dash--update-sequence-map)
(add-hook 'denote-convert-after-conversion-functions #'denote-dash-refresh-all-buffers)
(add-hook 'denote-tree-after-rename-functions #'denote-dash-refresh-all-buffers)
(add-hook 'denote-tree-after-reseq-functions #'denote-dash-refresh-all-buffers)
(add-hook 'denote-tree-after-swap-functions #'denote-dash-refresh-all-buffers)
(add-hook 'denote-tree-after-lint-fix-functions #'denote-dash-refresh-all-buffers)

(defun denote-dash--view-metadata (file &optional refresh)
  "Return cached metadata for FILE; check its mtime when REFRESH is non-nil."
  (unless denote-dash--entry-cache
    (setq denote-dash--entry-cache (make-hash-table :test #'equal)))
  (let* ((cached (map-elt denote-dash--entry-cache file))
         (mtime (when (or refresh (null cached))
                  (file-attribute-modification-time (file-attributes file)))))
    (if (and cached (or (not refresh) (equal mtime (car cached))))
        (cdr cached)
      (let* ((readable (file-readable-p file))
             (content (if readable
                          (with-temp-buffer (insert-file-contents file) (buffer-string))
                        ""))
             (todos (when (string-suffix-p ".org" file)
                      (with-temp-buffer
                        (insert content)
                        (let ((org-todo-keywords
                               (list (append '(sequence)
                                             (denote-dash--active-todo-keywords)
                                             '("|" "DONE")))))
                          (delay-mode-hooks (org-mode)))
                        (thread-last
                            (org-element-map (org-element-parse-buffer 'headline) 'headline
                              (lambda (headline) (org-element-property :todo-keyword headline)))
                          (seq-filter (lambda (keyword)
                                        (member keyword (denote-dash--active-todo-keywords))))
                          seq-uniq))))
             (metadata
              (list :title (if readable
                               (denote-retrieve-title-or-filename file (denote-filetype-heuristics file))
                             (denote-retrieve-filename-title file))
                    :keywords (denote-extract-keywords-from-path file)
                    :todo (car todos) :todos todos :content content
                    :reviewdate (when readable
                                  (let ((denote-file-type (denote-filetype-heuristics file)))
                                    (denote-review-check-date-of-file
                                     file (denote-review-search-regexp-for-filetype)))))))
        (setf (map-elt denote-dash--entry-cache file) (cons mtime metadata))
        metadata))))

(defun denote-dash--view-scoped-files ()
  "Collect the file universe for this view's current scope."
  (if (derived-mode-p 'denote-sequence-hierarchy-mode)
      (let* ((scope (and dashux--current (dashux-state-scope dashux--current)))
             (prefix (plist-get scope :prefix))
             (depth (plist-get scope :depth))
             (files (if (and prefix (not (string-empty-p prefix)))
                        (denote-sequence-get-all-files-with-prefix prefix)
                      (denote-sequence-get-all-files))))
        (if depth
            (denote-sequence-get-all-files-with-max-depth depth files)
          files))
    (denote-directory-files)))

(defun denote-dash--view-items ()
  "Return the cached scoped file pool, initializing it once if necessary."
  (unless denote-dash--view-initialized
    (setq denote-dash--view-files (denote-dash--view-scoped-files))
    (seq-do #'denote-dash--view-metadata denote-dash--view-files)
    (setq denote-dash--view-initialized t))
  denote-dash--view-files)

(defun denote-dash--view-refresh-files ()
  "Discover files and refresh metadata for visible, new, or Git-dirty notes."
  (let ((visible (if (derived-mode-p 'denote-dash-mode)
                     (seq-map #'car tabulated-list-entries)
                   denote-dash--view-files)))
    (setq denote-dash--view-files (denote-dash--view-scoped-files))
    (seq-do (lambda (file)
              (denote-dash--view-metadata
               file (or (member file visible)
                        (let ((status (denote-dash--git-status-char file)))
                          (and status (not (equal status " ")))))))
            denote-dash--view-files)
    (when denote-dash--entry-cache
      (seq-do (lambda (file)
                (unless (member file denote-dash--view-files)
                  (map-delete denote-dash--entry-cache file)))
              (map-keys denote-dash--entry-cache)))
    (setq denote-dash--view-initialized t)))

(defun denote-dash--view-clauses (filter sequences directory grep todo non-sequence)
  "Convert legacy FILTER, SEQUENCES, DIRECTORY, GREP, TODO, NON-SEQUENCE state."
  (append
   (when filter (list (list 'expression '+ filter)))
   (seq-map (lambda (sequence) (list 'seq '+ sequence)) sequences)
   (when directory (list (list 'dir '+ directory)))
   (when grep (list (list 'grep '+ grep)))
   (when todo (seq-map (lambda (keyword) (list 'todo '+ keyword))
                       (if (listp todo) todo (list 'any))))
   (unless non-sequence '((non-seq - true)))))

(defun denote-dash--view-extra ()
  "Capture printable columns, sorting, folds, and legacy expression state."
  (list :columns denote-dash--visible-columns :widths denote-dash--column-widths
        :sort tabulated-list-sort-key :folds (when denote-dash--fold-state (map-pairs denote-dash--fold-state))
        :global-depth denote-dash--global-cycle-depth :legacy-filter-expr denote-dash--current-filter))

(defconst denote-dash--view-legacy-variables
  '(denote-dash--current-filter denote-dash--narrowed-sequences
    denote-dash--active-directory denote-dash--grep-filter denote-dash--todo-filter
    denote-dash--show-non-sequence)
  "Legacy controls mirrored by clauses in modern note views.")

(defun denote-dash--view-establish-base (name)
  "Establish the current view as a named base NAME without persisting it."
  (when dashux-mode
    (setq dashux--current (dashux--snapshot))
    (setf (dashux-state-name dashux--current) name)
    (setq dashux--base (dashux-copy-state dashux--current))
    (dashux--sync-buffer-name))
  (current-buffer))

(defun denote-dash--view-legacy-values ()
  "Capture independent values of legacy filter controls."
  (seq-map (lambda (variable) (copy-tree (symbol-value variable)))
            denote-dash--view-legacy-variables))

(defun denote-dash--view-import-legacy ()
  "Merge changed legacy controls into guarded state, preserving other clauses."
  (let ((values (denote-dash--view-legacy-values))
        (previous denote-dash--legacy-view-signature))
    (when (and previous (not (equal values previous)))
      (let ((next (dashux--snapshot))
            (attributes '(expression seq dir grep todo non-seq)))
        (seq-mapn
         (lambda (attribute value old)
           (unless (equal value old)
             (setf (dashux-state-clauses next)
                   (seq-remove (lambda (clause) (eq attribute (car clause)))
                               (dashux-state-clauses next)))
             (seq-do (lambda (clause)
                       (when (eq attribute (car clause))
                         (setq next (dashux-merge-clause next clause))))
                     (apply #'denote-dash--view-clauses values))))
         attributes values previous)
        (condition-case failure
            (dashux--commit-state next)
          (error
           (seq-mapn (lambda (variable value) (set variable value))
                     denote-dash--view-legacy-variables previous)
           (signal (car failure) (cdr failure))))))))

(defun denote-dash--view-sync-legacy (state)
  "Mirror STATE's clauses for legacy UI commands without losing clause state."
  (let ((clauses (dashux-state-clauses state)))
    (setq denote-dash--current-filter
          (nth 2 (seq-find (lambda (clause) (eq (car clause) 'expression)) clauses)))
    (setq denote-dash--narrowed-sequences
          (thread-last clauses
            (seq-filter (lambda (clause) (and (eq (car clause) 'seq) (eq (cadr clause) '+))))
            (seq-map (lambda (clause) (nth 2 clause)))))
    (setq denote-dash--active-directory
          (nth 2 (seq-find (lambda (clause) (and (eq (car clause) 'dir) (eq (cadr clause) '+))) clauses)))
    (setq denote-dash--grep-filter
          (nth 2 (seq-find (lambda (clause) (and (eq (car clause) 'grep) (eq (cadr clause) '+))) clauses)))
    (setq denote-dash--todo-filter
          (thread-last clauses
            (seq-filter (lambda (clause) (and (eq (car clause) 'todo) (eq (cadr clause) '+))))
            (seq-map (lambda (clause) (nth 2 clause)))))
    (when (memq 'any denote-dash--todo-filter) (setq denote-dash--todo-filter t))
    (setq denote-dash--show-non-sequence (not (member '(non-seq - true) clauses))))
  (setq denote-dash--legacy-view-signature (denote-dash--view-legacy-values)))

(defun denote-dash--view-render (state)
  "Render STATE from cached file metadata without rescanning the directory."
  (denote-dash--view-sync-legacy state)
  (let ((directory (plist-get (dashux-state-scope state) :directory)))
    (when (and directory (not (equal directory (denote-dash--denote-root))))
      (if (file-directory-p directory)
          (progn
            (setq-local denote-directory directory)
            (setq denote-dash--view-initialized nil))
        (message "Saved Denote directory is missing: %s" directory))))
  (if (derived-mode-p 'denote-sequence-hierarchy-mode)
      (denote-dash--hierarchy-view-render state)
    (denote-dash--view-items)
    (setq tabulated-list-entries (denote-dash--compute-entries))
    (denote-dash--setup-columns)
    (tabulated-list-print t)
    (denote-dash--redraw-marks)))

(defun denote-dash--view-sequence-prompt (state)
  "Prompt for a sequence signature from cached view notes matching STATE."
  (let* ((all-files (denote-dash--view-items))
         (backend (dashux-backend-for-mode))
         (has-pos-seq (seq-some (lambda (clause)
                                  (and (eq (car clause) 'seq)
                                       (eq (cadr clause) '+)))
                                (dashux-state-clauses state)))
         (probe-state (if has-pos-seq
                          (let ((copy (dashux-copy-state state)))
                            (setf (dashux-state-clauses copy)
                                  (seq-remove (lambda (clause)
                                                (eq (car clause) 'seq))
                                              (dashux-state-clauses copy)))
                            copy)
                        state))
         (pool (or (dashux-filter-items backend probe-state all-files)
                   all-files))
         (titles (make-hash-table :test #'equal))
         (seen (make-hash-table :test #'equal))
         (seqs nil))
    (seq-do
     (lambda (file)
       (when-let* ((seq (denote-retrieve-filename-signature file))
                   ((not (string-empty-p seq)))
                   ((not (map-elt titles seq)))
                   (title (plist-get (denote-dash--view-metadata file) :title))
                   ((not (string-blank-p title))))
         (setf (map-elt titles seq) title)))
     all-files)
    (seq-do
     (lambda (file)
       (when-let* ((seq (denote-retrieve-filename-signature file))
                   ((not (string-empty-p seq))))
         (let ((prefixes (list seq))
               (i (1- (length seq))))
           (while (> i 0)
             (unless (eq (denote-dash--char-digit-p (aref seq i))
                         (denote-dash--char-digit-p (aref seq (1- i))))
               (push (substring seq 0 i) prefixes))
             (setq i (1- i)))
           (seq-do
            (lambda (prefix)
              (unless (map-elt seen prefix)
                (setf (map-elt seen prefix) t)
                (push prefix seqs)))
            prefixes))))
     pool)
    (unless seqs
      (user-error "No sequences in current view"))
    (annotated-completing-read
     (thread-last (nreverse seqs)
       (seq-map (lambda (seq) (cons seq (map-elt titles seq)))))
     :prompt "Sequence: "
     :require-match t
     :or-nil t)))

(defun denote-dash--view-attributes (&optional hierarchy)
  "Return cached note attributes, including depth when HIERARCHY is non-nil."
  (append
   (seq-map
    (lambda (name)
      (let ((value-fn
             (pcase name
               ('tag (lambda (file) (plist-get (denote-dash--view-metadata file) :keywords)))
               ('todo (lambda (file) (plist-get (denote-dash--view-metadata file) :todos)))
               ('dir (lambda (file) (list (file-name-directory file))))
               ('depth (lambda (file) (list (denote-dash--sequence-depth
                                             (denote-retrieve-filename-signature file)))))
               ('non-seq (lambda (file) (list (if (denote-retrieve-filename-signature file) 'false 'true)))))))
        (apply #'dashux-attribute-create
         :name name :label (symbol-name name)
         :cardinality (if (memq name '(tag todo)) 'multi 'single)
         :values-fn (when (or (eq name 'dir)
                             (not (fboundp 'dashux-attribute-item-values-fn)))
                      (lambda (files)
                        (thread-last files (seq-mapcat value-fn)
                          (seq-filter #'identity) seq-uniq (seq-map #'list))))
         :match-fn
         (lambda (file value)
           (pcase name
             ('dir (string-prefix-p (file-name-as-directory (expand-file-name value))
                                    (expand-file-name file)))
             ('todo (if (eq value 'any)
                        (plist-get (denote-dash--view-metadata file) :todos)
                      (member value (funcall value-fn file))))
             (_ (member value (funcall value-fn file)))))
         (when (fboundp 'dashux-attribute-item-values-fn)
           (list :item-values-fn (unless (eq name 'dir) value-fn))))))
    (append '(tag dir todo non-seq) (when hierarchy '(depth))))
   (list
    (dashux-attribute-create
     :name 'seq :label "seq" :cardinality 'single
     :prompt-fn #'denote-dash--view-sequence-prompt
     :match-fn (lambda (file value)
                 (let ((sequence (denote-retrieve-filename-signature file)))
                   (or (equal sequence value)
                       (denote-dash--sequence-descendant-p value sequence)))))
    (dashux-attribute-create
     :name 'grep :label "content" :cardinality 'multi
     :prompt-fn (lambda (_) (read-regexp "Note content regexp: "))
     :match-fn #'denote-dash--file-grep-matches-p)
    (dashux-attribute-create
     :name 'expression :label "expression" :cardinality 'multi
     :format-fn (lambda (_) "custom")
     :match-fn (lambda (file expression)
                 (denote-dash--matches-p
                  (plist-get (denote-dash--view-metadata file) :keywords) expression))))))

(defun denote-dash--migrate-views ()
  "Migrate saved legacy note views without overwriting existing dashux records."
  (seq-do
   (lambda (view)
     (unless (seq-some (lambda (record)
                        (and (eq 'denote-dash (dashux-record-mode record))
                             (equal (denote-dash-view-name view) (dashux-record-name record))))
                      dashux-saved-views)
       (push
        (dashux-record-create
         :name (denote-dash-view-name view) :mode 'denote-dash
         :state
         (dashux-state-create
          :name (denote-dash-view-name view)
          :scope (list :directory (denote-dash--denote-root))
          :clauses (denote-dash--view-clauses
                    (denote-dash-view-filter view) (denote-dash-view-narrowed-sequences view)
                    (denote-dash-view-active-directory view) (denote-dash-view-grep-filter view)
                    (denote-dash-view-todo-filter view) (denote-dash-view-show-non-sequence view))
          :extra (list :columns (denote-dash-view-visible-columns view)
                       :widths (denote-dash-view-column-widths view)
                       :sort (cons (denote-dash-view-sort-column view) (denote-dash-view-sort-direction view))
                       :legacy-filter-expr (denote-dash-view-filter view))))
        dashux-saved-views)))
   denote-dash-saved-views))

(dashux-register-backend
 (dashux-backend-create
  :id 'denote-dash :mode 'denote-dash-mode
  :format-buffer-name (lambda (tag) (if tag (format "*denote-dash: %s*" tag) "*denote-dash*"))
  :items-fn #'denote-dash--view-items
  :attributes (denote-dash--view-attributes)
  :default-state-fn
  (lambda ()
    (dashux-state-create
     :scope (list :directory (denote-dash--denote-root))
     :clauses (denote-dash--view-clauses
               denote-dash--current-filter denote-dash--narrowed-sequences
               denote-dash--active-directory denote-dash--grep-filter
               denote-dash--todo-filter denote-dash--show-non-sequence)
     :extra (denote-dash--view-extra)))
  :apply-fn #'denote-dash--view-render
  :capture-extra-fn #'denote-dash--view-extra
  :restore-extra-fn
  (lambda (extra)
    (when (plist-get extra :columns)
      (setq denote-dash--visible-columns
            (seq-filter (lambda (column) (memq column denote-dash-column-order))
                        (plist-get extra :columns))))
    (setq denote-dash--column-widths (plist-get extra :widths))
    (setq tabulated-list-sort-key (plist-get extra :sort))
    (setq denote-dash--global-cycle-depth (plist-get extra :global-depth))
    (setq denote-dash--fold-state
          (map-into (plist-get extra :folds) '(hash-table :test equal))))
  :clone-fn
  (lambda (source target _state)
    (with-current-buffer target
      (seq-do (lambda (variable)
                (set (make-local-variable variable)
                     (dashux-copy-cache (buffer-local-value variable source))))
              '(denote-dash--entry-cache denote-dash--git-cache denote-dash--view-files
                denote-dash--view-initialized denote-dash--marked-files denote-directory))))
  :open-buffer-fn
  (lambda (_state)
    (let ((buffer (generate-new-buffer "*denote-dash*")))
      (with-current-buffer buffer (denote-dash-mode))
      buffer))))

(defun denote-dash-hierarchy-refresh ()
  "Refresh this hierarchy in place while preserving its view and outline state."
  (interactive)
  (denote-dash--view-refresh-files)
  (denote-dash--view-render dashux--current)
  (dashux--sync-buffer-name))

(defun denote-dash--hierarchy-file-position (file)
  "Find FILE's rendered heading without assuming path strings are identical."
  (save-excursion
    (goto-char (point-min))
    (let (position)
      (while (and (not position) (not (eobp)))
        (when (equal file (get-text-property (point) 'denote-sequence-hierarchy-file))
          (setq position (point)))
        (forward-line 1))
      position)))

(defun denote-dash--hierarchy-view-render (state)
  "Render directly matching files and their context ancestors for STATE."
  (let* ((scope (dashux-state-scope state))
         (changed (not (equal scope denote-dash--hierarchy-scope)))
         (current-file (get-text-property (line-beginning-position) 'denote-sequence-hierarchy-file))
         (narrow-root (when (buffer-narrowed-p)
                        (get-text-property (point-min) 'denote-sequence-hierarchy-file)))
         (folded (save-restriction
                   (widen)
                   (thread-last (overlays-in (point-min) (point-max))
                     (seq-filter (lambda (overlay) (eq (overlay-get overlay 'invisible) 'outline)))
                     (seq-map (lambda (overlay)
                                (save-excursion
                                  (goto-char (overlay-start overlay))
                                  (get-text-property (line-beginning-position)
                                                     'denote-sequence-hierarchy-file))))
                     (seq-filter #'identity))))
         (inhibit-read-only t))
    (when changed (setq denote-dash--view-initialized nil))
    (setq denote-dash--hierarchy-scope (copy-tree scope))
    (denote-dash--view-items)
    (setq denote-dash--hierarchy-direct-files
          (dashux-filter-items (dashux-backend-for-mode) state denote-dash--view-files))
    (setq denote-dash--hierarchy-context-files
          (seq-filter
           (lambda (file)
             (and (not (member file denote-dash--hierarchy-direct-files))
                  (let ((sequence (denote-retrieve-filename-signature file)))
                    (seq-some (lambda (match)
                                (denote-dash--sequence-descendant-p
                                 sequence (denote-retrieve-filename-signature match)))
                              denote-dash--hierarchy-direct-files))))
           denote-dash--view-files))
    (widen)
    (erase-buffer)
    (seq-do (lambda (file)
              (denote-dash--advice-hierarchy-insert #'denote-sequence--hierarchy-insert file))
            (denote-sequence-sort-files denote-dash--view-files))
    (seq-do (lambda (file)
              (when-let* ((position (denote-dash--hierarchy-file-position file)))
                (goto-char position)
                (outline-hide-subtree)))
            folded)
    (when-let* ((position (and narrow-root (denote-dash--hierarchy-file-position narrow-root))))
      (goto-char position)
      (let ((start (point)))
        (outline-end-of-subtree)
        (narrow-to-region start (point))))
    (goto-char (or (and current-file (denote-dash--hierarchy-file-position current-file))
                   (point-min)))))

(dashux-register-backend
 (dashux-backend-create
  :id 'denote-hierarchy :mode 'denote-sequence-hierarchy-mode
  :format-buffer-name (lambda (tag) (format "*denote-hierarchy: %s*" (or tag "all")))
  :items-fn #'denote-dash--view-items
  :attributes (denote-dash--view-attributes t)
  :default-state-fn
  (lambda ()
    (dashux-state-create
     :scope (or denote-dash--hierarchy-scope
                (list :directory (denote-dash--denote-root)))
     :clauses (append
               (when denote-dash-hierarchy--tag-filter
                 (list (list 'expression '+ denote-dash-hierarchy--tag-filter)))
               (seq-map (lambda (tag) (list 'tag '- tag)) denote-dash-hierarchy--excluded-tags))))
  :apply-fn #'denote-dash--view-render
  :capture-extra-fn (lambda () (list :show-tags denote-dash-hierarchy--show-tags))
  :restore-extra-fn (lambda (extra)
                      (when (plist-member extra :show-tags)
                        (setq denote-dash-hierarchy--show-tags (plist-get extra :show-tags))))
  :scope-format-fn
  (lambda (scope)
    (let ((prefix (plist-get scope :prefix))
          (depth (plist-get scope :depth)))
      (when (or prefix depth)
        (concat (or prefix "all") (when depth (format " depth:%d" depth))))))
  :scope-prompt-fn
  (lambda ()
    (let ((prefix (read-string "Sequence prefix (empty for all): "))
          (depth (read-number "Maximum depth (0 for all): " 0)))
      (when (< depth 0) (user-error "Depth must be non-negative"))
      (list :directory (denote-dash--denote-root)
            :prefix (unless (string-empty-p prefix) prefix)
            :depth (unless (= depth 0) depth))))
  :clone-fn
  (lambda (source target _state)
    (with-current-buffer target
      (seq-do (lambda (variable)
                (set (make-local-variable variable)
                     (dashux-copy-cache (buffer-local-value variable source))))
              '(denote-dash--entry-cache denote-dash--git-cache denote-dash--view-files
                denote-dash--view-initialized denote-dash--hierarchy-scope
                denote-dash--marked-files denote-directory))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (with-current-buffer source
                  (save-restriction (widen) (buffer-substring (point-min) (point-max)))))))
    (if (fboundp 'denote-tree-copy-hierarchy-overlays)
        (denote-tree-copy-hierarchy-overlays source target)
      (message "denote-tree overlay copying unavailable; cloned hierarchy is expanded")))
  :open-buffer-fn
  (lambda (state)
    (let ((buffer (generate-new-buffer "*denote-hierarchy: new*")))
      (with-current-buffer buffer
        (let ((denote-sequence-hierarchy-mode-hook nil))
          (denote-sequence-hierarchy-mode))
        (setq denote-dash--hierarchy-scope (copy-tree (dashux-state-scope state)))
        (dashux-mode 1))
      buffer))))

(provide 'denote-dash)
;;; denote-dash.el ends here
