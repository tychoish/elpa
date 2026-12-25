;;; magit-dash-diffrx.el --- Enhanced diff-review UX, menus, and sessions -*- lexical-binding: t; -*-

;; Author: tychoish
;; Maintainer: tychoish
;; Version: 0.1
;; Keywords: vc, tools, git, review

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Layers enhanced interactive ergonomics onto `diff-review' without
;; modifying `diff-review.el':
;;
;; 1. Mode-specific transient menus (`magit-dash-diffrx-overview-menu',
;;    `magit-dash-diffrx-file-menu', `magit-dash-diffrx-raw-menu').
;; 2. Clear routes out of diff-review (to `code-review', Magit, overview,
;;    and quit) plus write-protected raw JSON buffers with safe exits.
;; 3. State-directory storage, independent diffs, versioned review files,
;;    and comment-free fresh reviews.
;; 4. Visually distinct alternating gray shades for comment threads.
;; 5. Real Markdown/GFM major mode in the comment composition buffer.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'map)
(require 'logx)
(require 'color)
(require 'eieio)
(require 'transient)
(require 'magit-diff)
(require 'magit-dash-review)

;; Optional external variables and functions (`diff-review' and `code-review'
;; are not required at compile/load time so CI without them stays clean).
(defvar diff-review-mode-map)
(defvar diff-review-file-command-map)
(defvar diff-review-raw-mode-map)
(defvar diff-review-raw-mode)
(defvar diff-review-file-mode)
(defvar diff-review-file-header-keys)
(defvar diff-review--root)
(defvar diff-review--base-name)
(defvar diff-review--head-name)
(defvar diff-review--head)
(defvar diff-review--data)
(defvar diff-review--comments)
(defvar diff-review--overlays)
(defvar diff-review--file-path)
(defvar magit-dash-review-directory)
(defvar magit-insert-section--current)
(defvar code-review-mode-map)

(declare-function diff-review-open-at-point "diff-review" ())
(declare-function diff-review-next-file "diff-review" ())
(declare-function diff-review-previous-file "diff-review" ())
(declare-function diff-review-next-unviewed "diff-review" ())
(declare-function diff-review-toggle-viewed "diff-review" ())
(declare-function diff-review-refresh "diff-review" ())
(declare-function diff-review-approve "diff-review" ())
(declare-function diff-review-request-changes "diff-review" ())
(declare-function diff-review-overview "diff-review" ())
(declare-function diff-review-quit "diff-review" ())
(declare-function diff-review-toggle-sidebar "diff-review" ())
(declare-function diff-review-toggle-raw "diff-review" ())
(declare-function diff-review-next-hunk "diff-review" ())
(declare-function diff-review-previous-hunk "diff-review" ())
(declare-function diff-review-viewed-and-next "diff-review" ())
(declare-function diff-review-toggle-focus "diff-review" ())
(declare-function diff-review-toggle-inline-removed "diff-review" ())
(declare-function diff-review-comment "diff-review" ())
(declare-function diff-review-reply "diff-review" ())
(declare-function diff-review-toggle-resolved "diff-review" ())
(declare-function diff-review-toggle-threads "diff-review" ())
(declare-function diff-review-delete-comment "diff-review" ())
(declare-function diff-review-next-comment "diff-review" ())
(declare-function diff-review-previous-comment "diff-review" ())
(autoload 'diff-review-find-file "diff-review" nil t)
(declare-function diff-review--review-buffer "diff-review" ())
(declare-function diff-review--file-buffers "diff-review" ())
(declare-function diff-review--file-comments "diff-review" (path))
(declare-function diff-review--comment "diff-review" (id))
(declare-function diff-review--comment-id "diff-review" ())
(declare-function diff-review--comment-lines "diff-review" (comment))
(declare-function diff-review--author "diff-review" ())
(declare-function diff-review--message "diff-review" (author body &optional table))
(declare-function diff-review--modify-comments "diff-review" (fn))
(declare-function diff-review--add-comment "diff-review" (path lines blob body))
(declare-function diff-review--read-body "diff-review" (prompt))
(declare-function diff-review--file "diff-review" (&optional index))
(declare-function diff-review--file-index "diff-review" (path))
(declare-function diff-review--open "diff-review" (i))
(declare-function diff-review--goto-line "diff-review" (line))
(declare-function diff-review--index-at-point "diff-review" ())
(declare-function diff-review--line-pos "diff-review" (line))
(declare-function diff-review--thread-string "diff-review" (comment first last stale open))
(declare-function diff-review--thread-overlays "diff-review" ())
(declare-function diff-review--track-threads "diff-review" ())
(declare-function diff-review--redraw-thread "diff-review" (overlay open))
(declare-function diff-review--redecorate-files "diff-review" ())
(declare-function diff-review--key-hints "diff-review" (hints))
(declare-function diff-review--git-at "diff-review" (directory &rest args))
(declare-function diff-review--default-base "diff-review" (root))
(declare-function magit-section-value-if "magit-section" (type))
(declare-function magit-current-section "magit-section" ())
(declare-function magit-file-section-p "magit-diff" (section))
(declare-function magit-status-setup-buffer "magit-status" (&optional directory))
(declare-function magit-dash-pr "magit-dash-pr" ())
(declare-function magit-dash--repo-at-point "magit-dash" ())
(declare-function magit-dash-repo-path "magit-dash" (repo))
(declare-function magit-dash-review-analysis-refresh "magit-dash-review-analysis" (&optional file))
(declare-function magit-dash-review-analysis-mode "magit-dash-review-analysis" (&optional arg))
(declare-function annotated-completing-read "annotated-completing-read" (collection &rest args))
(declare-function code-review-db-get-pullreq "code-review-db" ())
(declare-function code-review--resolve-worktree-position "code-review-actions" ())

(defgroup magit-dash-diffrx nil
  "Enhanced interactive ergonomics layered onto `diff-review'."
  :group 'magit-dash-review)

(defcustom magit-dash-diffrx-comment-major-mode '(gfm-mode markdown-mode)
  "Major mode to use when composing `diff-review' comments.
May be a single major mode symbol, a list of mode symbols tried in order,
or nil to keep `string-edit-mode'."
  :type '(choice (const :tag "Default string-edit-mode" nil)
                 symbol
                 (repeat symbol))
  :group 'magit-dash-diffrx)

(defcustom magit-dash-diffrx-protect-raw-json t
  "When non-nil, make `diff-review-raw-mode' buffers read-only by default.
Prevents accidental edits from corrupting the review JSON file."
  :type 'boolean
  :group 'magit-dash-diffrx)

(defcustom magit-dash-diffrx-alternate-comments t
  "When non-nil, alternate comment thread shades for visual distinction."
  :type 'boolean
  :group 'magit-dash-diffrx)

(defcustom magit-dash-diffrx-code-review-defer nil
  "When non-nil, redirect `code-review' comment-editing commands to `diff-review'.
Inside `code-review-mode', invoking comment add/edit or single-comment
commands opens `diff-review' at the file and line at point instead of
creating local `code-review' drafts."
  :type 'boolean
  :group 'magit-dash-diffrx)

(defface magit-dash-diffrx-comment-even
  '((t :inherit diff-review-comment :extend t))
  "Face for even-indexed comment threads."
  :group 'magit-dash-diffrx)

(defface magit-dash-diffrx-comment-odd
  '((t :inherit diff-review-comment :extend t))
  "Face for odd-indexed comment threads."
  :group 'magit-dash-diffrx)

(defface magit-dash-diffrx-comment-range-even
  '((t :inherit diff-review-comment-range :extend t))
  "Face for source lines of an open even-indexed comment thread."
  :group 'magit-dash-diffrx)

(defface magit-dash-diffrx-comment-range-odd
  '((t :inherit diff-review-comment-range :extend t))
  "Face for source lines of an open odd-indexed comment thread."
  :group 'magit-dash-diffrx)

(defvar magit-dash-diffrx--in-read-body nil
  "Non-nil while `diff-review--read-body' is setting up the comment buffer.")

(defvar magit-dash-diffrx--in-insert-comments nil
  "Non-nil while `diff-review--insert-comments' is populating the overview.")

(defvar magit-dash-diffrx--edit-buffer nil
  "Buffer created by `string-edit' during comment composition.")

(defvar magit-dash-diffrx--thread-counter nil
  "Counter used while decorating comments in a file buffer.")

(defvar magit-dash-diffrx--overview-counter nil
  "Counter used while rendering review-wide comments in the overview.")

(defvar magit-dash-diffrx--hidden-reviews (make-hash-table :test #'eq)
  "Set of review buffers whose inline comment overlays are temporarily hidden.")

(defvar-local magit-dash-diffrx--saved-raw-state nil
  "Saved (READ-ONLY . HEADER-LINE) from before `diff-review-raw-mode' setup.")

(defvar magit-dash-diffrx--installed nil
  "Non-nil when `diff-review' hooks, advice, and keybindings are installed.")

(defvar magit-dash-diffrx--cr-installed nil
  "Non-nil when `code-review' integration bindings and advice are installed.")

(defvar magit-dash-diffrx--saved-keys nil
  "Saved keymap entries overwritten when installing diffrx bindings.")

;;; Theme-Adaptive Alternating Comment Faces

(defun magit-dash-diffrx--compute-shade (bg light-p step)
  "Return a gray-shifted background from BG.
LIGHT-P selects darkening instead of lightening; STEP is a percentage."
  (when (and (stringp bg) (color-defined-p bg))
    (if light-p
        (color-darken-name bg step)
      (color-lighten-name bg step))))

(defun magit-dash-diffrx-refresh-faces (&rest _)
  "Recompute alternating comment faces from the active theme background."
  (let* ((bg (face-background 'default nil t))
         (light-p (eq (frame-parameter nil 'background-mode) 'light))
         (even-bg (magit-dash-diffrx--compute-shade bg light-p (if light-p 6 8)))
         (odd-bg (magit-dash-diffrx--compute-shade bg light-p (if light-p 13 17)))
         (range-even (magit-dash-diffrx--compute-shade bg light-p (if light-p 4 5)))
         (range-odd (magit-dash-diffrx--compute-shade bg light-p (if light-p 9 11))))
    (when (and even-bg odd-bg)
      (set-face-attribute 'magit-dash-diffrx-comment-even nil
                          :background even-bg :extend t)
      (set-face-attribute 'magit-dash-diffrx-comment-odd nil
                          :background odd-bg :extend t)
      (set-face-attribute 'magit-dash-diffrx-comment-range-even nil
                          :background range-even :extend t)
      (set-face-attribute 'magit-dash-diffrx-comment-range-odd nil
                          :background range-odd :extend t))))

(defun magit-dash-diffrx--replace-comment-face (text target-face)
  "Return a copy of TEXT with `diff-review-comment' replaced by TARGET-FACE."
  (let ((copy (copy-sequence text))
        (len (length text))
        (pos 0))
    (while (< pos len)
      (let* ((next (next-single-property-change pos 'face copy len))
             (face (get-text-property pos 'face copy)))
        (when face
          (let ((updated
                 (cond
                  ((eq face 'diff-review-comment) target-face)
                  ((listp face)
                   (seq-map (lambda (f) (if (eq f 'diff-review-comment) target-face f))
                            face))
                  (t face))))
            (put-text-property pos next 'face updated copy)))
        (setq pos next)))
    copy))

(defun magit-dash-diffrx--comments-hidden-p ()
  "Return non-nil when comments are hidden for the current review."
  (when-let* ((review (and (fboundp 'diff-review--review-buffer)
                           (diff-review--review-buffer))))
    (map-elt magit-dash-diffrx--hidden-reviews review)))

(defun magit-dash-diffrx--overlay-index (overlay)
  "Return or assign the alternating visual index of OVERLAY."
  (or (overlay-get overlay 'magit-dash-diffrx-index)
      (let ((idx (if (integerp magit-dash-diffrx--thread-counter)
                     (prog1 magit-dash-diffrx--thread-counter
                       (setq magit-dash-diffrx--thread-counter
                             (1+ magit-dash-diffrx--thread-counter)))
                   0)))
        (overlay-put overlay 'magit-dash-diffrx-index idx)
        idx)))

(defun magit-dash-diffrx--overlay-faces (overlay)
  "Return (THREAD-FACE . RANGE-FACE) for OVERLAY."
  (if (zerop (mod (magit-dash-diffrx--overlay-index overlay) 2))
      (cons 'magit-dash-diffrx-comment-even 'magit-dash-diffrx-comment-range-even)
    (cons 'magit-dash-diffrx-comment-odd 'magit-dash-diffrx-comment-range-odd)))

(defun magit-dash-diffrx--redraw-thread-advice (orig overlay open)
  "Render file-only overlays above line 1 and apply shades around ORIG.
OVERLAY is the thread overlay and OPEN indicates expanded state."
  (if (overlay-get overlay 'magit-dash-diffrx-file-only)
      (progn
        (overlay-put overlay 'diff-review-open open)
        (overlay-put overlay 'face nil)
        (overlay-put overlay 'after-string nil)
        (if (magit-dash-diffrx--comments-hidden-p)
            (overlay-put overlay 'before-string nil)
          (let* ((text (diff-review--thread-string
                        (overlay-get overlay 'diff-review-comment)
                        nil nil nil open))
                 (styled (if magit-dash-diffrx-alternate-comments
                             (magit-dash-diffrx--replace-comment-face
                              text (car (magit-dash-diffrx--overlay-faces overlay)))
                           text)))
            (overlay-put overlay 'before-string styled))))
    (funcall orig overlay open)
    (when-let* ((text (overlay-get overlay 'after-string)))
      (cond
       ((magit-dash-diffrx--comments-hidden-p)
        (overlay-put overlay 'face nil)
        (overlay-put overlay 'after-string nil))
       (magit-dash-diffrx-alternate-comments
        (let ((faces (magit-dash-diffrx--overlay-faces overlay)))
          (overlay-put overlay 'face (and open (cdr faces)))
          (overlay-put overlay 'after-string
                       (magit-dash-diffrx--replace-comment-face text (car faces)))))))))

(defun magit-dash-diffrx--decorate-comments-advice (orig &rest args)
  "Add file-only overlays and alternating thread faces around ORIG with ARGS."
  (let ((magit-dash-diffrx--thread-counter 0))
    (apply orig args))
  (when (and (bound-and-true-p diff-review-file-mode)
             (fboundp 'diff-review--review-buffer)
             (fboundp 'diff-review--file-comments)
             (fboundp 'diff-review--comment-lines)
             (fboundp 'diff-review--line-pos))
    (when-let* ((review (diff-review--review-buffer))
                (path diff-review--file-path)
                (file-only (seq-filter
                            (lambda (c) (null (diff-review--comment-lines c)))
                            (with-current-buffer review
                              (diff-review--file-comments path)))))
      (seq-do
       (lambda (comment)
         (let* ((existing (seq-find
                           (lambda (overlay)
                             (let ((other (overlay-get overlay 'diff-review-comment)))
                               (and (map-elt comment "id")
                                    (equal (map-elt other "id")
                                           (map-elt comment "id")))))
                           (diff-review--thread-overlays)))
                (pos (diff-review--line-pos 1))
                (overlay (or existing (make-overlay pos pos nil t nil))))
           (unless existing
             (overlay-put overlay 'diff-review-comment comment)
             (overlay-put overlay 'diff-review-stale nil)
             (overlay-put overlay 'priority 2)
             (push overlay diff-review--overlays))
           (overlay-put overlay 'magit-dash-diffrx-file-only t)
           (diff-review--redraw-thread overlay nil)))
       file-only)
      (when (fboundp 'diff-review--track-threads)
        (diff-review--track-threads))))
  (when (and magit-dash-diffrx-alternate-comments
             (fboundp 'diff-review--thread-overlays)
             (fboundp 'diff-review--redraw-thread))
    (let ((idx 0))
      (seq-do
       (lambda (overlay)
         (unless (eql (overlay-get overlay 'magit-dash-diffrx-index) idx)
           (overlay-put overlay 'magit-dash-diffrx-index idx)
           (diff-review--redraw-thread overlay (overlay-get overlay 'diff-review-open)))
         (setq idx (1+ idx)))
       (diff-review--thread-overlays)))))

(defun magit-dash-diffrx--insert-comments-advice (orig &rest args)
  "Render file-only threads and alternate thread faces while ORIG runs with ARGS."
  (let ((magit-dash-diffrx--overview-counter 0)
        (magit-dash-diffrx--in-insert-comments t))
    (apply orig args)))

(defun magit-dash-diffrx--insert-heading-advice (&rest _)
  "Insert full thread text for file-only comments in the overview."
  (when (and magit-dash-diffrx--in-insert-comments
             (bound-and-true-p magit-insert-section--current)
             (eq (slot-value magit-insert-section--current 'type) 'diff-review-comment)
             (fboundp 'diff-review--comment)
             (fboundp 'diff-review--comment-lines)
             (fboundp 'diff-review--thread-string))
    (when-let* ((id (slot-value magit-insert-section--current 'value))
                (comment (diff-review--comment id))
                ((map-elt comment "path"))
                ((null (diff-review--comment-lines comment))))
      (insert (diff-review--thread-string comment nil nil nil t)))))

(defun magit-dash-diffrx--thread-here-advice ()
  "Resolve thread at point in `diff-review-mode' overview sections."
  (when (and (derived-mode-p 'diff-review-mode)
             (fboundp 'diff-review--comment))
    (let ((id (or (and (fboundp 'magit-section-value-if)
                       (magit-section-value-if 'diff-review-comment))
                  (get-text-property (line-beginning-position) 'diff-review-comment))))
      (or (and id (diff-review--comment id))
          (user-error "No comment on this line")))))

(defun magit-dash-diffrx--add-comment-advice (orig path lines blob body)
  "Allow nil LINES with non-nil PATH in `diff-review--add-comment' (ORIG)."
  (if (and path (null lines))
      (let ((c (make-hash-table :test #'equal)))
        (setf (map-elt c "id") (diff-review--comment-id))
        (setf (map-elt c "path") path)
        (diff-review--message (diff-review--author) body c)
        (setf (map-elt c "replies") [])
        (diff-review--modify-comments
         (lambda ()
           (setq diff-review--comments (vconcat diff-review--comments (vector c)))))
        c)
    (funcall orig path lines blob body)))

;;;###autoload
(defun magit-dash-diffrx-comment-file ()
  "Comment on the current file as a whole (path without lines or blob)."
  (interactive)
  (let* ((review (or (and (fboundp 'diff-review--review-buffer)
                          (diff-review--review-buffer))
                     (user-error "Not in a review")))
         (path (cond
                ((bound-and-true-p diff-review-file-mode)
                 diff-review--file-path)
                ((and (fboundp 'diff-review--index-at-point)
                      (fboundp 'diff-review--file))
                 (when-let* ((idx (diff-review--index-at-point)))
                   (with-current-buffer review
                     (plist-get (diff-review--file idx) :path))))
                (t nil))))
    (unless path
      (user-error "No file at point"))
    (let ((body (diff-review--read-body (format "Comment on %s" path))))
      (with-current-buffer review
        (diff-review--add-comment path nil nil body)))))

(defun magit-dash-diffrx--thread-string-advice (text)
  "Restyle overview thread TEXT with alternating shades when appropriate."
  (if (and magit-dash-diffrx-alternate-comments
           (integerp magit-dash-diffrx--overview-counter))
      (let* ((idx magit-dash-diffrx--overview-counter)
             (face (if (zerop (mod idx 2))
                       'magit-dash-diffrx-comment-even
                     'magit-dash-diffrx-comment-odd)))
        (setq magit-dash-diffrx--overview-counter (1+ idx))
        (magit-dash-diffrx--replace-comment-face text face))
    text))

;;; Comment Buffer Real Major Mode (`gfm-mode' / `markdown-mode')

(defun magit-dash-diffrx--resolve-comment-mode ()
  "Return the configured major mode symbol if available, or nil."
  (let ((candidates (if (listp magit-dash-diffrx-comment-major-mode)
                        magit-dash-diffrx-comment-major-mode
                      (list magit-dash-diffrx-comment-major-mode))))
    (seq-find
     (lambda (mode)
       (and (symbolp mode)
            (or (fboundp mode)
                (and (memq mode '(gfm-mode markdown-mode))
                     (locate-library "markdown-mode")
                     (progn
                       (require 'markdown-mode)
                       (fboundp mode))))))
     candidates)))

(defun magit-dash-diffrx--read-body-advice (orig &rest args)
  "Mark dynamic comment composition context around ORIG with ARGS."
  (let ((magit-dash-diffrx--in-read-body t))
    (apply orig args)))

(defun magit-dash-diffrx--string-edit-advice (orig prompt string success-callback &rest rest)
  "Inject `magit-dash-diffrx-comment-major-mode' into `string-edit'.
ORIG, PROMPT, STRING, SUCCESS-CALLBACK, and REST are forwarded."
  (let ((mode (and magit-dash-diffrx--in-read-body
                   (not (plist-get rest :major-mode-sym))
                   (magit-dash-diffrx--resolve-comment-mode)))
        (magit-dash-diffrx--edit-buffer nil))
    (prog1
        (apply orig prompt string success-callback
               (if mode
                   (append rest (list :major-mode-sym mode))
                 rest))
      (when (and magit-dash-diffrx--in-read-body
                 (buffer-live-p magit-dash-diffrx--edit-buffer))
        (with-current-buffer magit-dash-diffrx--edit-buffer
          ;; Modes like `markdown-mode' put `rear-nonsticky' in
          ;; `font-lock-extra-managed-props', stripping it from `string-edit's
          ;; read-only prompt separator and trapping `point-max' as read-only.
          (font-lock-set-defaults)
          (setq-local font-lock-extra-managed-props
                      (remq 'rear-nonsticky font-lock-extra-managed-props))
          (when (get-text-property (point-min) 'string-edit--prompt)
            (let ((prompt-end (next-single-property-change
                               (point-min) 'string-edit--prompt nil (point-max))))
              (when (and (> prompt-end (point-min))
                         (get-text-property (1- prompt-end) 'read-only))
                (with-silent-modifications
                  (put-text-property (1- prompt-end) prompt-end 'rear-nonsticky t)))))
          (visual-line-mode 1)
          (setq-local header-line-format
                      (substitute-command-keys
                       (format " %s · \\<string-edit-minor-mode-map>\\[string-edit-done] submit · \\[string-edit-abort] abort"
                               (symbol-name major-mode)))))))))

(defun magit-dash-diffrx--on-string-edit-minor-mode ()
  "Record the active edit buffer for diff-review comment composition."
  (when (and magit-dash-diffrx--in-read-body
             (bound-and-true-p string-edit-minor-mode))
    (setq magit-dash-diffrx--edit-buffer (current-buffer))))

;;; File Storage Location Redirection for Native `diff-review'

(defun magit-dash-diffrx--branch-file-advice (orig root branch)
  "Redirect `diff-review--branch-file' to `magit-dash-review-dir' when set.
Calls ORIG with ROOT and BRANCH when `magit-dash-review-directory' is nil."
  (if magit-dash-review-directory
      (expand-file-name (concat branch ".json") (magit-dash-review-dir root))
    (funcall orig root branch)))

(defun magit-dash-diffrx--range-file-advice (orig root old new)
  "Redirect `diff-review--range-file' to `magit-dash-review-dir' when set.
Calls ORIG with ROOT, OLD, and NEW when `magit-dash-review-directory' is nil."
  (if magit-dash-review-directory
      (expand-file-name
       (apply #'format "%s..%s.json"
              (seq-map (lambda (rev)
                         (diff-review--git-at root "rev-parse" "--short"
                                              (concat rev "^{commit}")))
                       (list old new)))
       (magit-dash-review-dir root))
    (funcall orig root old new)))

;;; File Header & Raw JSON Protection

(defun magit-dash-diffrx--file-header-advice (header)
  "Append route-out key hints to `diff-review--file-header' HEADER."
  (if (and (bound-and-true-p diff-review-file-header-keys)
           (stringp header)
           (fboundp 'diff-review--key-hints))
      (concat header
              (propertize " · " 'face 'shadow)
              (diff-review--key-hints
               '((magit-dash-diffrx-file-menu . "menu")
                 (magit-dash-review-open-backend . "code-review"))))
    header))

(defun magit-dash-diffrx--raw-exit ()
  "Return from `diff-review-raw-mode' back to the diff-review overview."
  (interactive)
  (when (fboundp 'diff-review-toggle-raw)
    (diff-review-toggle-raw)))

(defun magit-dash-diffrx--on-raw-mode ()
  "Protect `diff-review-raw-mode' against accidental edits and show exits."
  (cond
   ((bound-and-true-p diff-review-raw-mode)
    (unless magit-dash-diffrx--saved-raw-state
      (setq magit-dash-diffrx--saved-raw-state
            (cons buffer-read-only header-line-format)))
    (when magit-dash-diffrx-protect-raw-json
      (read-only-mode 1))
    (setq-local header-line-format
                " Raw JSON (read-only) · C-c C-c / q back to review · b code-review · ? menu · C-x C-q edit"))
   (magit-dash-diffrx--saved-raw-state
    (let ((was-ro (car magit-dash-diffrx--saved-raw-state))
          (old-header (cdr magit-dash-diffrx--saved-raw-state)))
      (setq-local header-line-format old-header)
      (read-only-mode (if was-ro 1 -1))
      (kill-local-variable 'magit-dash-diffrx--saved-raw-state)))))

;;; Navigation & Session Management

;;;###autoload
(defun magit-dash-diffrx-review-dwim (&optional revision)
  "Review REVISION or the commit/range selected in Magit with diff-review.
A single revision reviews that commit against its first parent.  Ranges
follow Magit's two-dot and three-dot semantics.  Without commit context,
prompt for a commit or range; a prefix argument always prompts.
Resolved revisions identify a persistent review in the review directory,
so reopening the same comparison preserves its comments and viewed files."
  (interactive (list (and current-prefix-arg t)))
  (let* ((default-directory
          (or (and (derived-mode-p 'magit-dash-mode)
                   (magit-dash-repo-path (magit-dash--repo-at-point)))
              (magit-toplevel)
              (user-error "No Git repository here")))
         (context (unless revision (magit-diff--dwim)))
         (revision (or (and (stringp revision) revision)
                       (pcase context
                         (`(commit . ,commit) commit)
                         ((pred stringp) context))
                       (magit-read-range "Review commit or range" "HEAD")))
         (range-p (and (stringp revision) (string-match-p "\\.\\." revision)))
         (range (and range-p (magit-split-range revision)))
         (head (and (stringp revision)
                    (magit-rev-parse-safe "--verify" "--end-of-options"
                                          (concat (if range-p (cdr range) revision)
                                                  "^{commit}"))))
         (base (and head
                    (if range-p
                        (and (car range)
                             (magit-rev-parse-safe "--verify" "--end-of-options"
                                                   (concat (car range) "^{commit}")))
                      (or (magit-rev-parse-safe "--verify" (concat head "^"))
                          (magit-git-string "hash-object" "-t" "tree" "/dev/null"))))))
    (unless (and base head)
      (user-error "Invalid review commit or range: %s" revision))
    (let* ((root (magit-toplevel))
           (file (expand-file-name (format "commits-%s-%s.json" base head)
                                   (magit-dash-review-dir root))))
      (unless (file-exists-p file)
        (let ((data (make-hash-table :test #'equal)))
          (setf (map-elt data "format") "diff-review/1"
                (map-elt data "root") root
                (map-elt data "base") base
                (map-elt data "head") head
                (map-elt data "viewed") (make-hash-table :test #'equal)
                (map-elt data "comments") [])
          (magit-dash-review-json-write-file file data :missing)))
      (diff-review-find-file file))))

(defun magit-dash-diffrx--current-root ()
  "Return the git repository root for the current diff-review context."
  (let* ((review (and (fboundp 'diff-review--review-buffer)
                      (diff-review--review-buffer)))
         (file (magit-dash-review--current-review-file))
         (from-review (and review (buffer-local-value 'diff-review--root review)))
         (from-file (and file (file-exists-p file)
                         (ignore-errors
                           (map-elt (magit-dash-review-json-read-file file) "root")))))
    (or (and (stringp from-review) (file-directory-p from-review) from-review)
        (and (stringp from-file) (file-directory-p from-file) from-file)
        (magit-dash-worktree-main-dir default-directory)
        default-directory)))

;;;###autoload
(defun magit-dash-diffrx-open-magit ()
  "Open `magit-status' for the current diff-review repository."
  (interactive)
  (let ((root (magit-dash-diffrx--current-root)))
    (unless (and root (file-directory-p root))
      (user-error "Cannot resolve repository root for this review"))
    (magit-status-setup-buffer root)))

;;;###autoload
(defun magit-dash-diffrx-toggle-comments ()
  "Toggle visibility of inline comment overlays for the current review."
  (interactive)
  (let ((review (and (fboundp 'diff-review--review-buffer)
                     (diff-review--review-buffer))))
    (unless review
      (user-error "Not in an active diff-review buffer"))
    (let ((hidden (not (map-elt magit-dash-diffrx--hidden-reviews review))))
      (if hidden
          (setf (map-elt magit-dash-diffrx--hidden-reviews review) t)
        (map-delete magit-dash-diffrx--hidden-reviews review))
      (with-current-buffer review
        (when (fboundp 'diff-review--redecorate-files)
          (diff-review--redecorate-files)))
      (logx-echo "diff-review comments %s" (if hidden "hidden" "shown")))))

(defun magit-dash-diffrx--write-independent-review (file source-data root base head variant no-comments)
  "Create independent review JSON at FILE for ROOT comparing BASE to HEAD.
Copies optional PR metadata from SOURCE-DATA, applies VARIANT and
NO-COMMENTS, and opens FILE in `diff-review-find-file'."
  (let ((data (make-hash-table :test #'equal))
        (src-md (and (hash-table-p source-data) (map-elt source-data "magit_dash"))))
    (setf (map-elt data "format") "diff-review/1")
    (setf (map-elt data "root") (file-name-as-directory (expand-file-name root)))
    (setf (map-elt data "base") base)
    (when (and head (not (string-empty-p head)))
      (setf (map-elt data "head") head))
    (setf (map-elt data "viewed") (make-hash-table :test #'equal))
    (setf (map-elt data "comments") [])
    (when (hash-table-p src-md)
      (let ((md (magit-dash-review-json-deep-copy src-md)))
        (when variant
          (setf (map-elt md "variant") variant))
        (when no-comments
          (setf (map-elt md "skip_remote_comments") t))
        (setf (map-elt data "magit_dash") md)))
    (when (and (not (hash-table-p src-md)) (or variant no-comments))
      (let ((md (make-hash-table :test #'equal)))
        (when variant
          (setf (map-elt md "variant") variant))
        (when no-comments
          (setf (map-elt md "skip_remote_comments") t))
        (setf (map-elt data "magit_dash") md)))
    (magit-dash-review-json-write-file file data :missing)
    (if (fboundp 'diff-review-find-file)
        (diff-review-find-file file root base head)
      (find-file file))
    file))

;;;###autoload
(defun magit-dash-diffrx-fresh-review (&optional variant)
  "Open a new independent comment-free review for the current target.
Preserves repository, base, head, and PR link in a new versioned JSON
file without existing comments or viewed marks.  With VARIANT, uses that
variant label instead of auto-numbering."
  (interactive)
  (let* ((file (or (magit-dash-review--current-review-file)
                   (user-error "No active review file to branch from")))
         (source (magit-dash-review-json-read-file file))
         (root (or (map-elt source "root") (magit-dash-diffrx--current-root)))
         (base (or (map-elt source "base")
                   (and (fboundp 'diff-review--default-base)
                        (diff-review--default-base root))
                   "main"))
         (head (map-elt source "head"))
         (dir (magit-dash-review-dir root))
         (raw-stem (file-name-sans-extension (file-name-nondirectory file)))
         (stem (replace-regexp-in-string "--.*\\'" "" raw-stem))
         (chosen (or (magit-dash-review--sanitize-variant variant)
                     (magit-dash-review-next-variant dir stem "clean")))
         (new-file (magit-dash-review-variant-file dir stem chosen)))
    (magit-dash-diffrx--write-independent-review
     new-file source root base head chosen t)))

;;;###autoload
(defun magit-dash-diffrx-new-review (base head variant &optional include-comments)
  "Create a new independent diff review comparing BASE to HEAD.
VARIANT names the review file (empty auto-generates a version).  When
INCLUDE-COMMENTS is non-nil and a current PR review has remote comments,
syncs them; otherwise starts without comments."
  (interactive
   (let* ((file (magit-dash-review--current-review-file))
          (data (and file (ignore-errors (magit-dash-review-json-read-file file))))
          (root (magit-dash-diffrx--current-root))
          (default-base (or (and data (map-elt data "base"))
                            (and (fboundp 'diff-review--default-base)
                                 (diff-review--default-base root))
                            "main"))
          (default-head (or (and data (map-elt data "head")) ""))
          (b (read-string (format "Base revision (default %s): " default-base)
                          nil nil default-base))
          (h (read-string (format "Head revision (empty for worktree, default %s): "
                                  (if (string-empty-p default-head) "worktree" default-head))
                          nil nil default-head))
          (v (read-string "Review label/variant (empty for auto): "))
          (inc (y-or-n-p "Include existing remote comments? ")))
     (list b h v inc)))
  (let* ((cur-file (magit-dash-review--current-review-file))
         (source (and cur-file (ignore-errors (magit-dash-review-json-read-file cur-file))))
         (root (or (and source (map-elt source "root"))
                   (magit-dash-diffrx--current-root)))
         (md (and source (map-elt source "magit_dash")))
         (repo (and (hash-table-p md) (map-elt md "repo")))
         (num (and (hash-table-p md) (map-elt md "number")))
         (head-val (unless (string-empty-p (string-trim (or head ""))) (string-trim head)))
         (dir (magit-dash-review-dir root))
         (stem (cond
                ((and repo num)
                 (format "pr-%s-%s"
                         (replace-regexp-in-string "[^A-Za-z0-9._-]" "_" repo)
                         num))
                (head-val
                 (replace-regexp-in-string "[^A-Za-z0-9._-]+" "_" head-val))
                (t
                 (format "worktree-%s"
                         (file-name-nondirectory (directory-file-name root))))))
         (chosen (or (magit-dash-review--sanitize-variant variant)
                     (magit-dash-review-next-variant
                      dir stem (unless include-comments "clean"))))
         (new-file (magit-dash-review-variant-file dir stem chosen)))
    (if (and include-comments repo num)
        (magit-dash-review-pr
         (list :repo repo :number num) root
         (list :variant chosen
               :base-ref base
               :head-ref head-val))
      (magit-dash-diffrx--write-independent-review
       new-file source root base head-val chosen (not include-comments)))))

;;;###autoload
(defun magit-dash-diffrx-switch-review ()
  "Select and open an existing review session for the current repository."
  (interactive)
  (let* ((root (magit-dash-diffrx--current-root))
         (files (magit-dash-review-list-files root)))
    (unless files
      (user-error "No review files found for %s" root))
    (let* ((entries
            (seq-map
             (lambda (jf)
               (let* ((data (ignore-errors (magit-dash-review-json-read-file jf)))
                      (name (file-name-sans-extension (file-name-nondirectory jf)))
                      (base (and data (map-elt data "base")))
                      (head (and data (map-elt data "head")))
                      (viewed (and data (hash-table-p (map-elt data "viewed"))
                                   (hash-table-count (map-elt data "viewed"))))
                      (comments (and data (append (or (map-elt data "comments") []) nil)))
                      (md (and data (map-elt data "magit_dash")))
                      (clean-p (and (hash-table-p md)
                                    (eq (map-elt md "skip_remote_comments") t)))
                      (ann (format "%s<-%s  %d viewed  %d comments%s"
                                   (or head "worktree") (or base "?")
                                   (or viewed 0) (length comments)
                                   (if clean-p "  [clean]" ""))))
                 (cons (format "%s" name) (cons ann jf))))
             files))
           (table (seq-map (lambda (e) (cons (car e) (cadr e))) entries))
           (choice (if (fboundp 'annotated-completing-read)
                       (annotated-completing-read
                        table
                        :prompt "Switch to review: "
                        :require-match t
                        :category 'magit-dash-review)
                     (completing-read "Switch to review: " table nil t)))
           (picked (cddr (assoc choice entries))))
      (unless picked
        (user-error "Unknown review %s" choice))
      (if (fboundp 'diff-review-find-file)
          (diff-review-find-file picked)
        (find-file picked)))))

;;; code-review Companion Navigation & Optional Edit Deferral

(defvar magit-dash-diffrx-mode)

(defun magit-dash-diffrx--code-review-target ()
  "Return PR and position plist from the current `code-review-mode' buffer."
  (unless (derived-mode-p 'code-review-mode)
    (user-error "Not in a code-review buffer"))
  (unless (fboundp 'code-review-db-get-pullreq)
    (user-error "Package `code-review' is not loaded"))
  (let* ((pr (or (code-review-db-get-pullreq)
                 (user-error "No pull request associated with this code-review buffer")))
         (owner (with-no-warnings (slot-value pr 'owner)))
         (repo (with-no-warnings (slot-value pr 'repo)))
         (num (with-no-warnings (slot-value pr 'number)))
         (slug (and owner repo (format "%s/%s" owner repo)))
         (cur (and (fboundp 'magit-current-section) (magit-current-section)))
         (path nil)
         (line nil))
    (while (and cur (not path))
      (let ((val (and (slot-boundp cur 'value) (funcall #'slot-value cur 'value))))
        (cond
         ((and (fboundp 'magit-file-section-p) (magit-file-section-p cur) (stringp val))
          (setq path (replace-regexp-in-string "\\`[ab]/" "" (substring-no-properties val))))
         ((and (listp val) (stringp (alist-get 'path val)))
          (setq path (alist-get 'path val)))))
      (unless path
        (setq cur (and (slot-boundp cur 'parent) (funcall #'slot-value cur 'parent)))))
    (when (fboundp 'code-review--resolve-worktree-position)
      (when-let* ((pos (ignore-errors (code-review--resolve-worktree-position))))
        (when (integerp (cdr pos))
          (setq line (cdr pos)))))
    (list :repo slug
          :number num
          :dir (or (and (boundp 'code-review-repo-worktree)
                        (stringp code-review-repo-worktree)
                        (file-directory-p code-review-repo-worktree)
                        code-review-repo-worktree)
                   (magit-dash-worktree-main-dir default-directory)
                   default-directory)
          :path path
          :line line)))

;;;###autoload
(defun magit-dash-diffrx-open-diff-review ()
  "Open `diff-review' for the PR shown in the current `code-review' buffer.
When point is inside a file or hunk section, opens that file (and jumps
to its line) in `diff-review'."
  (interactive)
  (let* ((target (magit-dash-diffrx--code-review-target))
         (slug (plist-get target :repo))
         (num (plist-get target :number))
         (dir (plist-get target :dir))
         (path (plist-get target :path))
         (line (plist-get target :line))
         (num-int (cond
                   ((integerp num) num)
                   ((stringp num) (string-to-number num))))
         (existing (and slug num-int
                        (magit-dash-review-file dir num-int slug)))
         (rev-buf (cond
                   ((and existing (file-readable-p existing) (fboundp 'diff-review-find-file))
                    (diff-review-find-file existing))
                   ((and slug num-int)
                    (let ((rf (magit-dash-review-pr (list :repo slug :number num-int) dir)))
                      (or (find-buffer-visiting rf) (current-buffer))))
                   (t
                    (user-error "Cannot resolve PR metadata for diff-review")))))
    (when (and (buffer-live-p rev-buf) path
               (fboundp 'diff-review--file-index)
               (fboundp 'diff-review--open))
      (with-current-buffer rev-buf
        (when-let* ((idx (diff-review--file-index path))
                    (fbuf (diff-review--open idx)))
          (when (and line (fboundp 'diff-review--goto-line))
            (with-current-buffer fbuf
              (diff-review--goto-line line))))))))

(defun magit-dash-diffrx--code-review-defer-advice (orig &rest args)
  "Redirect `code-review' comment-editing ORIG (with ARGS) to `diff-review'."
  (if (and magit-dash-diffrx-mode
           magit-dash-diffrx-code-review-defer
           (derived-mode-p 'code-review-mode))
      (progn
        (logx-echo "Editing is handled in diff-review; opening diff-review")
        (magit-dash-diffrx-open-diff-review))
    (apply orig args)))

;;; Keymaps and Transient Menus

(defvar-keymap magit-dash-diffrx-overview-comment-map
  :doc "Comment commands in `diff-review-mode' under `c'."
  "f" #'magit-dash-diffrx-comment-file
  "r" #'diff-review-reply
  "x" #'diff-review-toggle-resolved
  "d" #'diff-review-delete-comment)

;;;###autoload (autoload 'magit-dash-diffrx-overview-menu "magit-dash-diffrx" nil t)
(transient-define-prefix magit-dash-diffrx-overview-menu ()
  "Review actions from the diff-review overview or sidebar."
  [["Files"
    ("RET" "Open at point"          diff-review-open-at-point)
    ("n"   "Next file"              diff-review-next-file)
    ("p"   "Previous file"          diff-review-previous-file)
    ("u"   "Next unviewed"          diff-review-next-unviewed)
    ("v"   "Toggle viewed"          diff-review-toggle-viewed)
    ("t"   "Toggle sidebar"         diff-review-toggle-sidebar)]
   ["Comments"
    ("cf"  "Comment on file"        magit-dash-diffrx-comment-file)
    ("cr"  "Reply to thread"        diff-review-reply)
    ("cx"  "Resolve / reopen"       diff-review-toggle-resolved)
    ("cd"  "Delete comment"         diff-review-delete-comment)]
   ["Review"
    ("xa"  "Approve"                diff-review-approve)
    ("xc"  "Request changes"        diff-review-request-changes)
    ("g"   "Refresh diff"           diff-review-refresh)
    ("y"   "Sync from GitHub"       magit-dash-review-sync)
    ("s"   "Submit to GitHub"       magit-dash-review-submit)]
   ["Agents & Analysis"
    ("e"   "Send to agent"          magit-dash-review-send-to-agent)
    ("h"   "Stage HITL plan"        magit-dash-review-stage-hitl)
    ("ar"  "Refresh analysis"       magit-dash-review-analysis-refresh)
    ("at"  "Toggle analysis mode"   magit-dash-review-analysis-mode)]]
  [["Sessions"
    ("rn"  "New independent diff"   magit-dash-diffrx-new-review)
    ("rf"  "Fresh (no comments)"    magit-dash-diffrx-fresh-review)
    ("rs"  "Switch review file"     magit-dash-diffrx-switch-review)
    ("rj"  "View raw JSON"          diff-review-toggle-raw)]
   ["Open & Exit"
    ("b"   "Open in code-review"    magit-dash-review-open-backend)
    ("om"  "Open Magit status"      magit-dash-diffrx-open-magit)
    ("op"  "Open PR dashboard"      magit-dash-pr)
    ("rq"  "Quit review"            diff-review-quit)
    ("q"   "Dismiss menu"           transient-quit-one)]])

;;;###autoload (autoload 'magit-dash-diffrx-file-menu "magit-dash-diffrx" nil t)
(transient-define-prefix magit-dash-diffrx-file-menu ()
  "Review actions inside a file buffer under `diff-review-file-mode'."
  [["Hunks & View"
    ("n"   "Next hunk"              diff-review-next-hunk)
    ("p"   "Previous hunk"          diff-review-previous-hunk)
    ("v"   "Mark viewed & next"     diff-review-viewed-and-next)
    ("d"   "Toggle removed lines"   diff-review-toggle-inline-removed)
    ("z"   "Toggle focus folds"     diff-review-toggle-focus)
    ("t"   "Toggle sidebar"         diff-review-toggle-sidebar)]
   ["Comments"
    ("c"   "New comment"            diff-review-comment)
    ("f"   "Comment on file"        magit-dash-diffrx-comment-file)
    ("r"   "Reply to thread"        diff-review-reply)
    ("x"   "Resolve / reopen"       diff-review-toggle-resolved)
    ("o"   "Toggle all threads"     diff-review-toggle-threads)
    ("mn"  "Next comment"           diff-review-next-comment)
    ("mp"  "Previous comment"       diff-review-previous-comment)
    ("mh"  "Hide/show comments"     magit-dash-diffrx-toggle-comments)
    ("md"  "Delete comment"         diff-review-delete-comment)]
   ["Agents & Submit"
    ("k"   "Critique hunk"          magit-dash-review-critique-hunk)
    ("w"   "Draft test"             magit-dash-review-draft-test)
    ("a"   "Promote draft"          magit-dash-review-promote-draft)
    ("e"   "Send to agent"          magit-dash-review-send-to-agent)
    ("h"   "Stage HITL"             magit-dash-review-stage-hitl)
    ("y"   "Sync from GitHub"       magit-dash-review-sync)
    ("s"   "Submit to GitHub"       magit-dash-review-submit)]]
  [["Sessions"
    ("gn"  "New independent diff"   magit-dash-diffrx-new-review)
    ("gf"  "Fresh (no comments)"    magit-dash-diffrx-fresh-review)
    ("gs"  "Switch review file"     magit-dash-diffrx-switch-review)]
   ["Open & Exit"
    ("l"   "Back to overview"       diff-review-overview)
    ("b"   "Open in code-review"    magit-dash-review-open-backend)
    ("gm"  "Open Magit status"      magit-dash-diffrx-open-magit)
    ("gq"  "Quit review"            diff-review-quit)
    ("q"   "Dismiss menu"           transient-quit-one)]])

;;;###autoload (autoload 'magit-dash-diffrx-raw-menu "magit-dash-diffrx" nil t)
(transient-define-prefix magit-dash-diffrx-raw-menu ()
  "Exit and navigation actions from `diff-review-raw-mode'."
  ["JSON Buffer"
   ("r" "Back to review overview" diff-review-toggle-raw)
   ("b" "Open in code-review"     magit-dash-review-open-backend)
   ("m" "Open Magit status"       magit-dash-diffrx-open-magit)
   ("s" "Switch review file"      magit-dash-diffrx-switch-review)
   ("w" "Toggle read-only"        read-only-mode)
   ("q" "Dismiss menu"            transient-quit-one)])

;;; Mode Installation & Teardown

(defun magit-dash-diffrx--bind-key (map key cmd)
  "Bind KEY to CMD in MAP, saving the previous binding for teardown."
  (when (keymapp map)
    (push (list map key (keymap-lookup map key nil t))
          magit-dash-diffrx--saved-keys)
    (keymap-set map key cmd)))

(defun magit-dash-diffrx--restore-keys ()
  "Restore keybindings saved by `magit-dash-diffrx--bind-key'."
  (seq-do
   (lambda (entry)
     (pcase-let ((`(,map ,key ,prev) entry))
       (when (keymapp map)
         (if prev
             (keymap-set map key prev)
           (keymap-unset map key t)))))
   magit-dash-diffrx--saved-keys)
  (setq magit-dash-diffrx--saved-keys nil))

(defun magit-dash-diffrx--install-diff-review ()
  "Install diffrx keybindings, advice, and hooks into `diff-review'."
  (when (and (featurep 'diff-review) (not magit-dash-diffrx--installed))
    (setq magit-dash-diffrx--installed t)
    (magit-dash-diffrx-refresh-faces)
    (add-hook 'enable-theme-functions #'magit-dash-diffrx-refresh-faces)
    (add-hook 'diff-review-raw-mode-hook #'magit-dash-diffrx--on-raw-mode)
    (add-hook 'string-edit-minor-mode-hook #'magit-dash-diffrx--on-string-edit-minor-mode)
    (advice-add 'diff-review--redraw-thread :around
                #'magit-dash-diffrx--redraw-thread-advice)
    (advice-add 'diff-review--decorate-comments :around
                #'magit-dash-diffrx--decorate-comments-advice)
    (advice-add 'diff-review--insert-comments :around
                #'magit-dash-diffrx--insert-comments-advice)
    (advice-add 'magit-insert-heading :after
                #'magit-dash-diffrx--insert-heading-advice)
    (advice-add 'diff-review--thread-here :before-until
                #'magit-dash-diffrx--thread-here-advice)
    (advice-add 'diff-review--add-comment :around
                #'magit-dash-diffrx--add-comment-advice)
    (advice-add 'diff-review--thread-string :filter-return
                #'magit-dash-diffrx--thread-string-advice)
    (advice-add 'diff-review--read-body :around
                #'magit-dash-diffrx--read-body-advice)
    (advice-add 'string-edit :around
                #'magit-dash-diffrx--string-edit-advice)
    (advice-add 'diff-review--branch-file :around
                #'magit-dash-diffrx--branch-file-advice)
    (advice-add 'diff-review--range-file :around
                #'magit-dash-diffrx--range-file-advice)
    (advice-add 'diff-review--file-header :filter-return
                #'magit-dash-diffrx--file-header-advice)
    (when (boundp 'diff-review-mode-map)
      (magit-dash-diffrx--bind-key diff-review-mode-map "?" #'magit-dash-diffrx-overview-menu)
      (magit-dash-diffrx--bind-key diff-review-mode-map "m" #'magit-dash-diffrx-overview-menu)
      (magit-dash-diffrx--bind-key diff-review-mode-map "b" #'magit-dash-review-open-backend)
      (magit-dash-diffrx--bind-key diff-review-mode-map "c"
                                   (cons "comment" magit-dash-diffrx-overview-comment-map))
      (magit-dash-diffrx--bind-key diff-review-mode-map "o m" #'magit-dash-diffrx-open-magit)
      (magit-dash-diffrx--bind-key diff-review-mode-map "o p" #'magit-dash-pr)
      (magit-dash-diffrx--bind-key diff-review-mode-map "r"
                                   (make-sparse-keymap))
      (magit-dash-diffrx--bind-key diff-review-mode-map "r n" #'magit-dash-diffrx-new-review)
      (magit-dash-diffrx--bind-key diff-review-mode-map "r f" #'magit-dash-diffrx-fresh-review)
      (magit-dash-diffrx--bind-key diff-review-mode-map "r s" #'magit-dash-diffrx-switch-review)
      (magit-dash-diffrx--bind-key diff-review-mode-map "r j" #'diff-review-toggle-raw))
    (when (boundp 'diff-review-file-command-map)
      (magit-dash-diffrx--bind-key diff-review-file-command-map "?" #'magit-dash-diffrx-file-menu)
      (magit-dash-diffrx--bind-key diff-review-file-command-map "m" #'magit-dash-diffrx-file-menu)
      (magit-dash-diffrx--bind-key diff-review-file-command-map "b" #'magit-dash-review-open-backend)
      (magit-dash-diffrx--bind-key diff-review-file-command-map "f" #'magit-dash-diffrx-comment-file)
      (magit-dash-diffrx--bind-key diff-review-file-command-map "g m" #'magit-dash-diffrx-open-magit)
      (magit-dash-diffrx--bind-key diff-review-file-command-map "g n" #'magit-dash-diffrx-new-review)
      (magit-dash-diffrx--bind-key diff-review-file-command-map "g f" #'magit-dash-diffrx-fresh-review)
      (magit-dash-diffrx--bind-key diff-review-file-command-map "g s" #'magit-dash-diffrx-switch-review)
      (magit-dash-diffrx--bind-key diff-review-file-command-map "g h" #'magit-dash-diffrx-toggle-comments))
    (when (boundp 'diff-review-raw-mode-map)
      (magit-dash-diffrx--bind-key diff-review-raw-mode-map "C-c ?" #'magit-dash-diffrx-raw-menu)
      (magit-dash-diffrx--bind-key
       diff-review-raw-mode-map "q"
       '(menu-item "" magit-dash-diffrx--raw-exit
                   :filter (lambda (cmd) (when buffer-read-only cmd))))
      (magit-dash-diffrx--bind-key
       diff-review-raw-mode-map "?"
       '(menu-item "" magit-dash-diffrx-raw-menu
                   :filter (lambda (cmd) (when buffer-read-only cmd))))
      (magit-dash-diffrx--bind-key
       diff-review-raw-mode-map "b"
       '(menu-item "" magit-dash-review-open-backend
                   :filter (lambda (cmd) (when buffer-read-only cmd)))))))

(defun magit-dash-diffrx--install-code-review ()
  "Install `diff-review' bindings and edit deferral in `code-review'."
  (when (and (featurep 'code-review) (not magit-dash-diffrx--cr-installed))
    (setq magit-dash-diffrx--cr-installed t)
    (when (boundp 'code-review-mode-map)
      (magit-dash-diffrx--bind-key code-review-mode-map "b" #'magit-dash-diffrx-open-diff-review))
    (advice-add 'code-review-comment-add-or-edit :around
                #'magit-dash-diffrx--code-review-defer-advice)
    (advice-add 'code-review-submit-single-diff-comment-at-point :around
                #'magit-dash-diffrx--code-review-defer-advice)
    (advice-add 'code-review-comment-code-suggestion :around
                #'magit-dash-diffrx--code-review-defer-advice)))

(defun magit-dash-diffrx--install ()
  "Install diffrx integrations for any loaded review packages."
  (magit-dash-diffrx--install-diff-review)
  (magit-dash-diffrx--install-code-review))

(defun magit-dash-diffrx--uninstall ()
  "Remove diffrx keybindings, advice, and hooks from review packages."
  (when magit-dash-diffrx--installed
    (setq magit-dash-diffrx--installed nil)
    (remove-hook 'enable-theme-functions #'magit-dash-diffrx-refresh-faces)
    (remove-hook 'diff-review-raw-mode-hook #'magit-dash-diffrx--on-raw-mode)
    (remove-hook 'string-edit-minor-mode-hook #'magit-dash-diffrx--on-string-edit-minor-mode)
    (advice-remove 'diff-review--redraw-thread #'magit-dash-diffrx--redraw-thread-advice)
    (advice-remove 'diff-review--decorate-comments #'magit-dash-diffrx--decorate-comments-advice)
    (advice-remove 'diff-review--insert-comments #'magit-dash-diffrx--insert-comments-advice)
    (advice-remove 'magit-insert-heading #'magit-dash-diffrx--insert-heading-advice)
    (advice-remove 'diff-review--thread-here #'magit-dash-diffrx--thread-here-advice)
    (advice-remove 'diff-review--add-comment #'magit-dash-diffrx--add-comment-advice)
    (advice-remove 'diff-review--thread-string #'magit-dash-diffrx--thread-string-advice)
    (advice-remove 'diff-review--read-body #'magit-dash-diffrx--read-body-advice)
    (advice-remove 'string-edit #'magit-dash-diffrx--string-edit-advice)
    (advice-remove 'diff-review--branch-file #'magit-dash-diffrx--branch-file-advice)
    (advice-remove 'diff-review--range-file #'magit-dash-diffrx--range-file-advice)
    (advice-remove 'diff-review--file-header #'magit-dash-diffrx--file-header-advice))
  (when magit-dash-diffrx--cr-installed
    (setq magit-dash-diffrx--cr-installed nil)
    (advice-remove 'code-review-comment-add-or-edit #'magit-dash-diffrx--code-review-defer-advice)
    (advice-remove 'code-review-submit-single-diff-comment-at-point
                   #'magit-dash-diffrx--code-review-defer-advice)
    (advice-remove 'code-review-comment-code-suggestion
                   #'magit-dash-diffrx--code-review-defer-advice))
  (magit-dash-diffrx--restore-keys))

(defvar magit-dash-diffrx-mode)

(defun magit-dash-diffrx--on-after-load (file)
  "Install diffrx integrations when `diff-review' or `code-review' loads from FILE."
  (when (and magit-dash-diffrx-mode
             (stringp file)
             (or (and (string-match-p "diff-review" file) (featurep 'diff-review))
                 (and (string-match-p "code-review" file) (featurep 'code-review))))
    (magit-dash-diffrx--install)))

;;;###autoload
(define-minor-mode magit-dash-diffrx-mode
  "Global minor mode layering enhanced UX onto `diff-review'.
Adds mode-specific transient menus, file-only thread rendering and
commands, clear routes between `diff-review', `code-review', and Magit,
write-protected raw JSON buffers, alternating comment gray shades, real
Markdown/GFM mode for comment composition, and state-directory /
independent session helpers.  Safe to enable before `diff-review' or
`code-review' loads."
  :global t
  :group 'magit-dash-diffrx
  (if magit-dash-diffrx-mode
      (progn
        (add-hook 'after-load-functions #'magit-dash-diffrx--on-after-load)
        (magit-dash-diffrx--install))
    (remove-hook 'after-load-functions #'magit-dash-diffrx--on-after-load)
    (magit-dash-diffrx--uninstall)))

(provide 'magit-dash-diffrx)
;;; magit-dash-diffrx.el ends here
