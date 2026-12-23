;;; orgx-diff.el --- Native Org Babel diff-apply backend and review loop -*- lexical-binding: t; -*-

;; Author: tychoish <tychoish@tychoish.com>
;; URL: https://github.com/tychoish/orgx
;; Keywords: org, tools, convenience

;;; Commentary:
;; Native Emacs Lisp Org Babel language `diff-apply' and its matching
;; human-in-the-loop review loop (`orgx-diff' domain in `hitl-plan').
;; Uses `diff-mode' for splitting and decoding hunks and implements exact
;; nearest-match placement, path policing, confirmation gating, atomic
;; single-undo application, and step-by-step review.

;;; Code:

(require 'cl-lib)
(require 'diff)
(require 'diff-mode)
(require 'hitl-plan)
(require 'hitl-plan-ui)
(require 'map)
(require 'ob)
(require 'org)
(require 'org-src)
(require 'orgx)
(require 'orgx-bulk)
(require 'orgx-custom-id)
(require 'seq)
(require 'subr-x)

(defvar denote-directory)
(defvar org-done-keywords)
(declare-function denote-directories "denote")
(declare-function ediff-buffers "ediff")

(defgroup orgx-diff nil
  "Native Org Babel diff-apply language and review loop."
  :group 'orgx
  :prefix "orgx-diff-")

(defcustom orgx-diff-allow-unattended nil
  "When non-nil, allow `diff-apply' execution outside interactive sessions.
By default nil, so batch and unattended callers are refused."
  :type 'boolean
  :group 'orgx-diff)

(defcustom orgx-diff-default-fuzz 'none
  "Default fuzz policy for `diff-apply' blocks.
`none' requires exact context matching; `whitespace' permits
whitespace-normalized matches."
  :type '(choice (const :tag "Exact match only" none)
                 (const :tag "Allow whitespace-only differences" whitespace))
  :group 'orgx-diff)

(defcustom orgx-diff-default-save 'if-clean
  "Default save policy after applying hunks to a target buffer.
`if-clean' saves only if the buffer was not modified before the apply;
t always saves; nil never saves."
  :type '(choice (const :tag "Save when previously clean" if-clean)
                 (const :tag "Always save" t)
                 (const :tag "Never save" nil))
  :group 'orgx-diff)

(defcustom orgx-diff-plan-directory (locate-user-emacs-file "orgx-diff-plans")
  "Directory where saved `orgx-diff' review plans (`.eld') are stored."
  :type 'directory
  :group 'orgx-diff)

(defvar orgx-diff-review-choice-function nil
  "Optional override function for `orgx-diff' review decisions.
When non-nil, called with `(STEP-INFO)' and must return either a choice
symbol (`accept', `edit', `skip', `needs-input', `show-in-ediff', `quit')
or a cons `(CHOICE . ARG)' (e.g. `(skip . \"reason\")').")

(defvar orgx-diff-review-edit-function nil
  "Optional override function invoked when reviewer chooses `edit'.
Called with `(MARKER)' with the Org note buffer current at the block.")

;;; Hunk Blank-Context Normalization

(defconst orgx-diff--hunk-header-re
  "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
  "Regexp matching a unified diff hunk header line.")

(defun orgx-diff--hunk-body-line-p (line)
  "Return non-nil if LINE looks like a diff hunk body line rather than a header."
  (or (string-prefix-p " " line)
      (and (string-prefix-p "-" line)
           (not (string-prefix-p "--- " line)))
      (and (string-prefix-p "+" line)
           (not (string-prefix-p "+++ " line)))))

(defun orgx-diff--normalize-hunks (text)
  "Restore empty blank-context lines in unified diff TEXT.
Editors and save hooks frequently strip the leading space from blank
context lines, causing `diff-mode' to treat them as the end of the hunk.
Uses the line counts in each `@@ -a,b +c,d @@' header to restore empty
lines inside unexhausted hunks to a single space.  Leaves `\\ No newline'
markers untouched and signals an error naming the hunk on miscounts."
  (unless (stringp text)
    (user-error "Diff body must be a string"))
  (when (and (not (string-empty-p text))
             (not (string-suffix-p "\n" text)))
    (setq text (concat text "\n")))
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((hunk-num 0)
          (in-hunk nil)
          (just-finished nil)
          (old-rem 0)
          (new-rem 0))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))))
          (cond
           (in-hunk
            (cond
             ((string-prefix-p "\\" line)
              nil)
             ((string-empty-p line)
              (unless (and (> old-rem 0) (> new-rem 0))
                (error "Hunk #%d: unexpected empty line (old=%d, new=%d remaining)"
                       hunk-num old-rem new-rem))
              (insert " ")
              (cl-decf old-rem)
              (cl-decf new-rem))
             ((string-prefix-p " " line)
              (unless (and (> old-rem 0) (> new-rem 0))
                (error "Hunk #%d: miscounted context line (old=%d, new=%d remaining)"
                       hunk-num old-rem new-rem))
              (cl-decf old-rem)
              (cl-decf new-rem))
             ((and (string-prefix-p "-" line)
                   (not (string-prefix-p "--- " line)))
              (unless (> old-rem 0)
                (error "Hunk #%d: miscounted removed line (old=%d remaining)"
                       hunk-num old-rem))
              (cl-decf old-rem))
             ((and (string-prefix-p "+" line)
                   (not (string-prefix-p "+++ " line)))
              (unless (> new-rem 0)
                (error "Hunk #%d: miscounted added line (new=%d remaining)"
                       hunk-num new-rem))
              (cl-decf new-rem))
             (t
              (error "Hunk #%d: truncated before header counts (old=%d, new=%d remaining)"
                     hunk-num old-rem new-rem)))
            (when (and (= old-rem 0) (= new-rem 0))
              (setq in-hunk nil
                    just-finished t)))
           ((string-match orgx-diff--hunk-header-re line)
            (setq hunk-num (1+ hunk-num)
                  old-rem (if (match-string 2 line)
                              (string-to-number (match-string 2 line))
                            1)
                  new-rem (if (match-string 4 line)
                              (string-to-number (match-string 4 line))
                            1)
                  in-hunk (or (> old-rem 0) (> new-rem 0))
                  just-finished (not in-hunk)))
           ((and just-finished (not (string-prefix-p "\\" line)))
            (when (orgx-diff--hunk-body-line-p line)
              (error "Hunk #%d: extra hunk lines past header counts" hunk-num))
            (setq just-finished nil))))
        (forward-line 1))
      (when in-hunk
        (error "Hunk #%d: truncated at end of diff (old=%d, new=%d remaining)"
               hunk-num old-rem new-rem)))
    (buffer-string)))

;;; Target Path Resolution and Containment

(defun orgx-diff--local-path-p (path)
  "Return non-nil if PATH is a syntactically valid local file path string."
  (and (stringp path)
       (not (string-empty-p path))
       (not (string-match-p "[[:cntrl:]]" path))
       (not (string-match-p "\\`/[^/]*:" path))
       (not (file-remote-p path))))

(defun orgx-diff--strip-components (path count)
  "Strip COUNT leading path components from PATH, or signal `user-error'."
  (if (<= count 0)
      path
    (let ((parts (split-string path "/")))
      (when (<= (length parts) count)
        (user-error "Cannot strip %d path component(s) from %s" count path))
      (let ((rest (string-join (nthcdr count parts) "/")))
        (when (string-empty-p rest)
          (user-error "Cannot strip %d path component(s) from %s" count path))
        rest))))

(defun orgx-diff--resolve-strip (strip old-name new-name)
  "Compute numeric strip count from STRIP and optional OLD-NAME/NEW-NAME."
  (cond
   ((integerp strip)
    (when (< strip 0)
      (user-error "Invalid strip count: %d" strip))
    strip)
   ((and (stringp strip) (string-match-p "\\`[0-9]+\\'" strip))
    (string-to-number strip))
   ((or (null strip) (eq strip 'auto) (equal strip "auto"))
    (if (and (stringp old-name) (stringp new-name)
             (string-prefix-p "a/" old-name)
             (string-prefix-p "b/" new-name))
        1
      0))
   (t (user-error "Invalid :strip value: %S" strip))))

(defun orgx-diff--denote-roots ()
  "Return configured Denote root directories as a list of strings."
  (cond
   ((fboundp 'denote-directories) (denote-directories))
   ((boundp 'denote-directory)
    (cond ((stringp denote-directory) (list denote-directory))
          ((and (consp denote-directory)
                (cl-every #'stringp denote-directory))
           denote-directory)))))

(defun orgx-diff--denote-id-p (target)
  "Return non-nil if TARGET string looks like a Denote identifier."
  (and (stringp target)
       (string-match-p "\\`[0-9]\\{8\\}T[0-9]\\{6\\}\\'" target)))

(defun orgx-diff--resolve-denote-id (id)
  "Resolve Denote identifier ID to a unique file across all Denote roots.
Search every root, including files excluded from Denote's index.
Signal `user-error' if zero or multiple files match."
  (let* ((roots (orgx-diff--denote-roots))
         (rx (concat "\\`" (regexp-quote id) "\\(?:==\\|--\\|__\\|\\.\\)"))
         (matches nil))
    (unless roots
      (user-error "Cannot resolve Denote identifier %s: `denote-directory' is unset" id))
    (seq-do
     (lambda (root)
       (when (and (stringp root) (file-directory-p root))
         (seq-do (lambda (file)
                   (when (file-regular-p file)
                     (push file matches)))
                 (directory-files-recursively root rx))))
     roots)
    (setq matches (seq-uniq (mapcar #'file-truename matches) #'equal))
    (cond
     ((null matches)
      (user-error "No file found for Denote identifier %s" id))
     ((cdr matches)
      (user-error "Ambiguous Denote identifier %s (%d files matched)"
                  id (length matches)))
     (t (car matches)))))

(define-error 'orgx-diff-refused "Target path refused" 'user-error)

(defun orgx-diff-resolve-target (file dir &optional strip paired-names)
  "Resolve target FILE against root DIR using STRIP, enforcing containment.
FILE may be a path string, a Denote identifier (`YYYYMMDDTHHMMSS'), or a
\(OLD . NEW) pair of diff header names; PAIRED-NAMES optionally supplies
\(OLD . NEW) for `:strip auto' when FILE is a string.  Never visits FILE
or creates a buffer.  Signals `user-error' when the resolved truename
escapes DIR, is invalid, ambiguous, or does not exist."
  (let* ((pair (cond ((consp file) file)
                     ((consp paired-names) paired-names)))
         (raw (if (consp file)
                  (if (and (stringp (cdr file)) (not (equal (cdr file) "/dev/null")))
                      (cdr file)
                    (car file))
                file))
         (denote-path (when (orgx-diff--denote-id-p raw)
                        (orgx-diff--resolve-denote-id raw)))
         (effective (or denote-path raw))
         (root (or dir default-directory)))
    (unless (orgx-diff--local-path-p effective)
      (signal 'orgx-diff-refused (list (format "Invalid target path: %S" raw))))
    (unless (orgx-diff--local-path-p root)
      (signal 'orgx-diff-refused (list (format "Invalid root directory: %S" root))))
    (let ((root-exp (expand-file-name root)))
      (unless (file-directory-p root-exp)
        (user-error "Root directory does not exist: %s" root))
      (let* ((count (if denote-path
                        0
                      (orgx-diff--resolve-strip strip (car pair) (cdr pair))))
             (stripped (orgx-diff--strip-components effective count))
             (root-true (file-truename root-exp))
             (target-exp (expand-file-name stripped root-exp))
             (target-true (file-truename target-exp)))
        (unless (file-in-directory-p target-true root-true)
          (signal 'orgx-diff-refused
                  (list (format "Refusing target outside root %s: %s" root raw))))
        (when (hitl-plan-restricted-p)
          (unless (and (fboundp 'orgx-bulk-file-allowed-p)
                       (orgx-bulk-file-allowed-p target-true))
            (signal 'orgx-diff-refused
                    (list (format "Refusing target outside allowlist: %s" raw)))))
        (unless (and (file-exists-p target-true)
                     (file-regular-p target-true))
          (user-error "Target file does not exist: %s" raw))
        target-true))))

;;; Target Buffer Acquisition

(defun orgx-diff--safe-find-file-noselect (file)
  "Visit FILE with `find-file-noselect', suppressing local vars when restricted."
  (let ((restricted (and (fboundp 'hitl-plan-restricted-p)
                         (hitl-plan-restricted-p))))
    (let ((enable-local-variables (if restricted nil enable-local-variables))
          (enable-dir-local-variables (if restricted nil enable-dir-local-variables)))
      (find-file-noselect file))))

(defun orgx-diff--acquire-target (file &optional read-only)
  "Acquire target FILE and return a state plist without surprises.
Returns `(:buffer BUF :already-visited BOOL :already-modified BOOL
:temporary BOOL)'.  When READ-ONLY is non-nil and FILE has no visiting
buffer, reads FILE into a temporary non-visiting buffer (:temporary t)
which the caller must kill via `orgx-diff--release-target' (or use
`orgx-diff--with-target')."
  (if-let* ((visiting (find-buffer-visiting file)))
      (list :buffer visiting
            :already-visited t
            :already-modified (with-current-buffer visiting (buffer-modified-p))
            :temporary nil)
    (if read-only
        (let ((tmp (generate-new-buffer " *orgx-diff-ro*")))
          (with-current-buffer tmp
            (insert-file-contents file))
          (list :buffer tmp
                :already-visited nil
                :already-modified nil
                :temporary t))
      (let ((buf (orgx-diff--safe-find-file-noselect file)))
        (list :buffer buf
              :already-visited nil
              :already-modified nil
              :temporary nil)))))

(defun orgx-diff--release-target (acquired)
  "Release ACQUIRED target plist, killing any temporary buffer."
  (when-let* (((plist-get acquired :temporary))
              (buf (plist-get acquired :buffer))
              ((buffer-live-p buf)))
    (let ((kill-buffer-query-functions nil))
      (kill-buffer buf))))

(defun orgx-diff--call-with-target (file read-only fn)
  "Call FN with the buffer and target plist for FILE.
When READ-ONLY is non-nil and FILE is unvisited, runs inside a temporary
buffer and guarantees `(buffer-list)' is unchanged on return."
  (let ((visiting (find-buffer-visiting file)))
    (if (and read-only (not visiting))
        (with-temp-buffer
          (insert-file-contents file)
          (funcall fn (list :buffer (current-buffer)
                            :already-visited nil
                            :already-modified nil
                            :temporary t)))
      (let ((acquired (orgx-diff--acquire-target file read-only)))
        (unwind-protect
            (with-current-buffer (plist-get acquired :buffer)
              (funcall fn acquired))
          (orgx-diff--release-target acquired))))))

;;; Diff Parsing

(defun orgx-diff--header-name (line prefix)
  "Extract filename from unified diff header LINE starting with PREFIX."
  (let ((rest (string-trim-right (substring line (length prefix)))))
    (car (split-string rest "\t" t))))

(defun orgx-diff--split-file-sections (normalized)
  "Split NORMALIZED diff string into raw file-section strings."
  (with-temp-buffer
    (insert normalized)
    (goto-char (point-min))
    (let ((starts nil)
          (saw-git nil))
      (while (not (eobp))
        (cond
         ((looking-at-p "^diff --git ")
          (setq saw-git t)
          (push (point) starts))
         ((and (not saw-git)
               (looking-at-p "^--- ")
               (save-excursion
                 (forward-line 1)
                 (looking-at-p "^\\+\\+\\+ ")))
          (push (point) starts))
         ((and saw-git
               (looking-at-p "^--- ")
               (save-excursion
                 (forward-line 1)
                 (looking-at-p "^\\+\\+\\+ ")))
          ;; Only treat as a new section if not already right after diff --git
          (unless (save-excursion
                    (let ((cur (point)))
                      (and starts
                           (re-search-backward "^diff --git " (car starts) t)
                           (not (re-search-forward "^@@ " cur t)))))
            (setq saw-git nil)
            (push (point) starts))))
        (forward-line 1))
      (setq starts (nreverse starts))
      (if (null starts)
          (list normalized)
        (let ((sections nil)
              (pos starts))
          (while pos
            (let ((beg (car pos))
                  (end (or (cadr pos) (point-max))))
              (push (buffer-substring-no-properties beg end) sections))
            (setq pos (cdr pos)))
          (nreverse sections))))))

(defun orgx-diff--section-meta (section)
  "Inspect SECTION string for file names and unsupported diff markers.
Returns plist `(:old-name OLD :new-name NEW :unsupported REASON)'."
  (let (old-name new-name reason)
    (dolist (line (split-string section "\n"))
      (cond
       ((string-prefix-p "diff --git " line)
        (when (string-match "\\`diff --git a/\\(.*\\) b/\\(.*\\)\\'" line)
          (unless old-name (setq old-name (concat "a/" (match-string 1 line))))
          (unless new-name (setq new-name (concat "b/" (match-string 2 line))))))
       ((string-prefix-p "--- " line)
        (setq old-name (orgx-diff--header-name line "--- ")))
       ((string-prefix-p "+++ " line)
        (setq new-name (orgx-diff--header-name line "+++ ")))
       ((string-prefix-p "new file mode " line)
        (setq reason (or reason 'new-file)))
       ((string-prefix-p "deleted file mode " line)
        (setq reason (or reason 'deleted-file)))
       ((or (string-prefix-p "rename from " line)
            (string-prefix-p "rename to " line)
            (string-prefix-p "copy from " line)
            (string-prefix-p "copy to " line))
        (setq reason (or reason 'rename)))
       ((or (string-match-p "\\`Binary files .* differ\\'" line)
            (string-equal "GIT binary patch" line))
        (setq reason (or reason 'binary)))))
    (cond
     ((equal old-name "/dev/null") (setq reason (or reason 'new-file)))
     ((equal new-name "/dev/null") (setq reason (or reason 'deleted-file))))
    (list :old-name old-name :new-name new-name :unsupported reason)))

(defun orgx-diff--parse-hunk-header (line hunk-num)
  "Parse unified diff header LINE for HUNK-NUM into line numbers and counts."
  (unless (string-match orgx-diff--hunk-header-re line)
    (error "Hunk #%d: malformed hunk header %S" hunk-num line))
  (list :old-line (string-to-number (match-string 1 line))
        :old-count (if (match-string 2 line)
                       (string-to-number (match-string 2 line))
                     1)
        :new-line (string-to-number (match-string 3 line))
        :new-count (if (match-string 4 line)
                       (string-to-number (match-string 4 line))
                     1)))

(defun orgx-diff--parse-section-hunks (section start-index)
  "Parse all hunks in normalized SECTION starting at START-INDEX.
Returns (HUNKS . NEXT-INDEX)."
  (with-temp-buffer
    (insert section)
    (diff-mode)
    (goto-char (point-min))
    (let ((idx start-index)
          (hunks nil))
      (while (re-search-forward orgx-diff--hunk-header-re nil t)
        (goto-char (match-beginning 0))
        (let* ((header-line (buffer-substring-no-properties
                             (line-beginning-position) (line-end-position)))
               (coords (orgx-diff--parse-hunk-header header-line idx))
               (end (save-excursion
                      (condition-case err
                          (progn (diff-end-of-hunk) (point))
                        (error
                         (error "Hunk #%d: %s" idx (error-message-string err))))))
               (raw (buffer-substring-no-properties (point) end))
               (old-pair (condition-case err
                             (diff-hunk-text raw nil 0)
                           (error
                            (error "Hunk #%d: %s" idx (error-message-string err)))))
               (new-pair (condition-case err
                             (diff-hunk-text raw t 0)
                           (error
                            (error "Hunk #%d: %s" idx (error-message-string err))))))
          (push (append (list :index idx
                              :header-line header-line
                              :old-text (car old-pair)
                              :new-text (car new-pair)
                              :raw raw)
                        coords)
                hunks)
          (setq idx (1+ idx))
          (goto-char end)))
      (cons (nreverse hunks) idx))))

(defun orgx-diff-parse (body)
  "Parse unified diff BODY into file entries and hunks.
Normalizes stripped blank-context lines first.  Returns a list of plists:
`(:old-name OLD :new-name NEW :status ok :hunks (...))' or, for
new/deleted/renamed/binary files, `:status unsupported :reason REASON'."
  (let* ((normalized (orgx-diff--normalize-hunks body))
         (sections (orgx-diff--split-file-sections normalized))
         (next-idx 1)
         (entries nil))
    (dolist (section sections)
      (unless (string-empty-p (string-trim section))
        (let* ((meta (orgx-diff--section-meta section))
               (reason (plist-get meta :unsupported)))
          (if reason
              (progn
                ;; Advance hunk counter past any hunks in unsupported sections.
                (with-temp-buffer
                  (insert section)
                  (goto-char (point-min))
                  (while (re-search-forward orgx-diff--hunk-header-re nil t)
                    (setq next-idx (1+ next-idx))))
                (push (list :old-name (plist-get meta :old-name)
                            :new-name (plist-get meta :new-name)
                            :status 'unsupported
                            :reason reason
                            :hunks nil)
                      entries))
            (pcase-let ((`(,hunks . ,new-idx)
                         (orgx-diff--parse-section-hunks section next-idx)))
              (setq next-idx new-idx)
              (when hunks
                (push (list :old-name (plist-get meta :old-name)
                            :new-name (plist-get meta :new-name)
                            :status 'ok
                            :hunks hunks)
                      entries)))))))
    (setq entries (nreverse entries))
    (unless entries
      (user-error "No diff hunks found"))
    entries))

;;; Candidate Location and Status Classification

(defun orgx-diff--line-at (pos)
  "Return the 1-based line number of POS in the widened current buffer."
  (save-excursion
    (save-restriction
      (widen)
      (line-number-at-pos pos))))

(defun orgx-diff--locate-candidates (text buffer from-line)
  "Find all exact occurrences of TEXT in BUFFER relative to FROM-LINE.
Returns a plist `(:count N :nearest POS :offset LINES :positions LIST)'."
  (if (or (null text) (string-empty-p text))
      (list :count 0 :nearest nil :offset nil :positions nil)
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (forward-line (max 0 (1- from-line)))
          (let ((from-pos (point))
                (case-fold-search nil)
                (positions nil))
            (goto-char (point-min))
            (while (search-forward text nil t)
              (push (match-beginning 0) positions)
              (goto-char (1+ (match-beginning 0))))
            (setq positions (nreverse positions))
            (if (null positions)
                (list :count 0 :nearest nil :offset nil :positions nil)
              (let ((nearest
                     (car (sort (copy-sequence positions)
                                (lambda (a b)
                                  (< (abs (- a from-pos))
                                     (abs (- b from-pos))))))))
                (list :count (length positions)
                      :nearest nearest
                      :offset (- (orgx-diff--line-at nearest) from-line)
                      :positions positions)))))))))

(defun orgx-diff--approx-tokens (text)
  "Split TEXT into non-empty whitespace-delimited tokens."
  (split-string (or text "") "[ \t\r\n]+" t))

(defun orgx-diff--locate-approx (text buffer from-line)
  "Find whitespace-approximate matches of TEXT in BUFFER near FROM-LINE.
Returns `(:count N :nearest (BEG . END) :offset LINES)' or nil."
  (let ((tokens (orgx-diff--approx-tokens text)))
    (when tokens
      (with-current-buffer buffer
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (point-min))
            (forward-line (max 0 (1- from-line)))
            (let* ((from-pos (point))
                   (case-fold-search nil)
                   (prefix-tokens (seq-take tokens 24))
                   (rx (concat "\\(?:^\\|[ \t]\\)"
                               (mapconcat #'regexp-quote prefix-tokens "[ \t\r\n]+")))
                   (norm-expected (string-join tokens " "))
                   (matches nil))
              (goto-char (point-min))
              (while (re-search-forward rx nil t)
                (let ((beg (save-excursion
                             (goto-char (match-beginning 0))
                             (line-beginning-position))))
                  (goto-char (match-end 0))
                  (let ((ok t)
                        (rem (nthcdr (length prefix-tokens) tokens)))
                    (while (and ok rem)
                      (skip-chars-forward " \t\r\n")
                      (let ((tok (car rem)))
                        (if (looking-at (regexp-quote tok))
                            (progn
                              (goto-char (match-end 0))
                              (setq rem (cdr rem)))
                          (setq ok nil))))
                    (when ok
                      (let ((end (if (string-suffix-p "\n" text)
                                     (save-excursion
                                       (end-of-line)
                                       (if (< (point) (point-max))
                                           (1+ (point))
                                         (point)))
                                   (point))))
                        (when (equal (string-join
                                      (orgx-diff--approx-tokens
                                       (buffer-substring-no-properties beg end))
                                      " ")
                                     norm-expected)
                          (push (cons beg end) matches))))
                    (goto-char (1+ beg)))))
              (setq matches (nreverse matches))
              (when matches
                (let ((best (car (sort (copy-sequence matches)
                                       (lambda (a b)
                                         (< (abs (- (car a) from-pos))
                                            (abs (- (car b) from-pos))))))))
                  (list :count (length matches)
                        :nearest best
                        :offset (- (orgx-diff--line-at (car best)) from-line)))))))))))

(defun orgx-diff-classify (hunks buffer &optional fuzz)
  "Classify each hunk in HUNKS against target BUFFER under FUZZ policy.
FUZZ may be `none' (default) or `whitespace'.  Returns a list of plists,
each containing `:index', `:status', `:offset', `:pos', `:end', `:old-text',
`:new-text', and `:candidates'."
  (let ((fuzz (or fuzz orgx-diff-default-fuzz 'none)))
    (mapcar
     (lambda (hunk)
       (let* ((idx (plist-get hunk :index))
              (old-text (plist-get hunk :old-text))
              (new-text (plist-get hunk :new-text))
              (old-line (plist-get hunk :old-line))
              (new-line (plist-get hunk :new-line))
              (old-loc (orgx-diff--locate-candidates old-text buffer old-line))
              (new-loc (orgx-diff--locate-candidates new-text buffer new-line))
              (old-cnt (plist-get old-loc :count))
              (new-cnt (plist-get new-loc :count))
              (old-pos (plist-get old-loc :nearest))
              (old-off (plist-get old-loc :offset)))
         (cond
          ((and (> old-cnt 0) (> new-cnt 0))
           (list :index idx :status 'both-present :offset old-off
                 :pos old-pos :end (+ old-pos (length old-text))
                 :old-text old-text :new-text new-text
                 :candidates old-cnt))
          ((> old-cnt 0)
           (if (and (> old-cnt 1) (not (zerop old-off)))
               (list :index idx :status 'ambiguous :offset old-off
                     :pos old-pos :end (+ old-pos (length old-text))
                     :old-text old-text :new-text new-text
                     :candidates old-cnt)
             (list :index idx :status 'pending :offset old-off
                   :pos old-pos :end (+ old-pos (length old-text))
                   :old-text old-text :new-text new-text
                   :candidates old-cnt)))
          ((> new-cnt 0)
           (list :index idx :status 'already-applied
                 :offset (plist-get new-loc :offset)
                 :pos (plist-get new-loc :nearest)
                 :end (+ (plist-get new-loc :nearest) (length new-text))
                 :old-text old-text :new-text new-text
                 :candidates new-cnt))
          (t
           (if-let* ((approx (orgx-diff--locate-approx old-text buffer old-line))
                     (bounds (plist-get approx :nearest)))
               (list :index idx
                     :status 'approximate
                     :fuzz-allowed (eq fuzz 'whitespace)
                     :offset (plist-get approx :offset)
                     :pos (car bounds)
                     :end (cdr bounds)
                     :old-text old-text :new-text new-text
                     :candidates (plist-get approx :count))
             (list :index idx :status 'no-match :offset nil
                   :pos nil :end nil
                   :old-text old-text :new-text new-text
                   :candidates 0))))))
     hunks)))

;;; Atomic Apply Engine and Save Policy

(defun orgx-diff--item-applicable-p (item)
  "Return non-nil if classified hunk ITEM can be applied."
  (or (eq (plist-get item :status) 'pending)
      (and (eq (plist-get item :status) 'approximate)
           (plist-get item :fuzz-allowed))))

(defun orgx-diff--item-clean-p (item)
  "Return non-nil if classified hunk ITEM is clean (applied or already-applied)."
  (or (orgx-diff--item-applicable-p item)
      (memq (plist-get item :status) '(applied already-applied))))

(defun orgx-diff--mark-overlaps (classified)
  "Check applicable items in CLASSIFIED for overlapping buffer regions.
Returns updated list where overlapping items become `ambiguous'."
  (let* ((applicable (seq-filter #'orgx-diff--item-applicable-p classified))
         (sorted (sort (copy-sequence applicable)
                       (lambda (a b) (< (plist-get a :pos) (plist-get b :pos)))))
         (bad nil))
    (while (cdr sorted)
      (let ((a (car sorted))
            (b (cadr sorted)))
        (when (> (plist-get a :end) (plist-get b :pos))
          (push (plist-get a :index) bad)
          (push (plist-get b :index) bad)))
      (setq sorted (cdr sorted)))
    (if (null bad)
        classified
      (mapcar (lambda (item)
                (if (memq (plist-get item :index) bad)
                    (plist-put (copy-sequence item) :status 'ambiguous)
                  item))
              classified))))

(cl-defun orgx-diff-apply (hunks buffer &key partial fuzz)
  "Apply HUNKS to target BUFFER atomically in one undo step.
Computes all positions against the unmodified buffer under FUZZ.  Unless
PARTIAL is non-nil, refuses the entire block when any hunk is not clean.
Applies edits bottom-up inside one `atomic-change-group' with an explicit
undo boundary.  Returns the list of classified/updated status plists."
  (let* ((classified (orgx-diff--mark-overlaps
                      (orgx-diff-classify hunks buffer fuzz)))
         (all-clean (cl-every #'orgx-diff--item-clean-p classified)))
    (if (and (not partial) (not all-clean))
        (mapcar (lambda (item) (plist-put (copy-sequence item) :applied nil))
                classified)
      (let* ((to-apply (sort (seq-filter #'orgx-diff--item-applicable-p classified)
                             (lambda (a b)
                               (> (plist-get a :pos) (plist-get b :pos)))))
             (applied-indices (mapcar (lambda (item) (plist-get item :index))
                                      to-apply)))
        (when to-apply
          (with-current-buffer buffer
            (save-excursion
              (save-restriction
                (widen)
                (undo-boundary)
                (atomic-change-group
                  (dolist (item to-apply)
                    (goto-char (plist-get item :pos))
                    (delete-region (plist-get item :pos) (plist-get item :end))
                    (insert (plist-get item :new-text))))
                (undo-boundary)))))
        (mapcar
         (lambda (item)
           (let ((copy (copy-sequence item)))
             (if (memq (plist-get copy :index) applied-indices)
                 (progn
                   (when (eq (plist-get copy :status) 'pending)
                     (setq copy (plist-put copy :status 'applied)))
                   (plist-put copy :applied t))
               (plist-put copy :applied nil))))
         classified)))))

(defun orgx-diff--apply-save-policy (acquired save-policy)
  "Save ACQUIRED target buffer according to SAVE-POLICY.
Returns non-nil when the buffer was saved."
  (let ((buf (plist-get acquired :buffer))
        (already-mod (plist-get acquired :already-modified)))
    (with-current-buffer buf
      (when (and buffer-file-name
                 (buffer-modified-p)
                 (or (eq save-policy t)
                     (and (eq save-policy 'if-clean) (not already-mod))))
        (let ((inhibit-message t))
          (save-buffer))
        t))))

;;; Babel Language, Confirmation, Preview, and Execution

;;;###autoload
(defvar org-babel-default-header-args:diff-apply
  '((:results . "value") (:exports . "results"))
  "Default header arguments for `diff-apply' Babel blocks.")

(add-to-list 'org-src-lang-modes '("diff-apply" . diff))

(defun orgx-diff--parse-bool (val)
  "Interpret Org Babel boolean header value VAL."
  (cond
   ((member val '(nil :json-false :false "nil" "no" "false" "")) nil)
   (t t)))

(defun orgx-diff--parse-fuzz (val)
  "Interpret `:fuzz' header value VAL as `none' or `whitespace'."
  (let ((s (cond ((null val) nil)
                 ((symbolp val) (symbol-name val))
                 ((stringp val) (downcase val))
                 (t (user-error "Invalid :fuzz value: %S" val)))))
    (pcase s
      ((or 'nil "none" "nil" "no") 'none)
      ("whitespace" 'whitespace)
      (_ (user-error "Unsupported :fuzz policy: %s" s)))))

(defun orgx-diff--parse-save (val)
  "Interpret `:save' header value VAL as `if-clean', t, or nil."
  (cond
   ((or (eq val 'if-clean) (equal val "if-clean")) 'if-clean)
   ((member val '(t "t" "yes" "true")) t)
   ((member val '(nil :json-false :false "nil" "no" "false")) nil)
   (t (user-error "Unsupported :save policy: %S" val))))

(defun orgx-diff--format-offset (offset)
  "Format numeric OFFSET for display in tables and prompts."
  (cond
   ((null offset) "-")
   ((> offset 0) (format "+%d" offset))
   (t (format "%d" offset))))

(defun orgx-diff--results-table (results)
  "Format per-hunk RESULTS plists as an Org Babel table."
  (cons (list "Hunk" "File" "Status" "Offset")
        (cons 'hline
              (mapcar (lambda (r)
                        (list (or (plist-get r :index) "-")
                              (or (plist-get r :file) "-")
                              (symbol-name (plist-get r :status))
                              (orgx-diff--format-offset (plist-get r :offset))))
                      results))))

(defun orgx-diff--build-prompt (plans)
  "Build an approval prompt string from dry-run file PLANS."
  (let* ((apply-items
          (seq-mapcat (lambda (fp)
                        (seq-filter #'orgx-diff--item-applicable-p
                                    (plist-get fp :classified)))
                      plans))
         (files (seq-uniq (delq nil (mapcar (lambda (fp)
                                              (when-let* ((f (plist-get fp :file)))
                                                (file-name-nondirectory f)))
                                            plans))
                          #'equal))
         (file-label (if (= 1 (length files))
                         (car files)
                       (format "%d files" (length files))))
         (offsets (mapconcat (lambda (item)
                               (orgx-diff--format-offset (plist-get item :offset)))
                             apply-items ", "))
         (count (length apply-items)))
    (format "Apply %d %s to %s (%s %s)? "
            count
            (if (= count 1) "hunk" "hunks")
            file-label
            (if (= count 1) "offset" "offsets")
            offsets)))

(defun orgx-diff--preview-plans (plans partial fuzz)
  "Open `ediff-buffers' for each applicable target in PLANS.
Applies with PARTIAL and FUZZ into temporary preview buffers and returns
the list of preview buffers created."
  (let ((previews nil))
    (dolist (fp plans)
      (when (eq (plist-get fp :plan-status) 'ok)
        (let* ((file (plist-get fp :file))
               (hunks (plist-get fp :hunks))
               (acquired (orgx-diff--acquire-target file t))
               (src-buf (plist-get acquired :buffer))
               (preview-buf (generate-new-buffer
                             (format "*orgx-diff-preview: %s*"
                                     (file-name-nondirectory file)))))
          (with-current-buffer preview-buf
            (insert-buffer-substring src-buf)
            (orgx-diff-apply hunks preview-buf :partial partial :fuzz fuzz))
          (push preview-buf previews)
          (ediff-buffers src-buf preview-buf))))
    (nreverse previews)))

(defun orgx-diff--plan-entries (entries header-file dir strip fuzz read-only)
  "Resolve targets and classify parsed ENTRIES in READ-ONLY or writable mode.
HEADER-FILE, DIR, STRIP, and FUZZ supply the block's target resolution
and matching parameters.  Returns a list of file-plan plists."
  (when (and header-file
             (> (length (seq-filter (lambda (e) (eq (plist-get e :status) 'ok))
                                    entries))
                1))
    (user-error ":file header cannot be used with a multi-file diff"))
  (mapcar
   (lambda (entry)
     (if (eq (plist-get entry :status) 'unsupported)
         (let ((name (or header-file
                         (plist-get entry :new-name)
                         (plist-get entry :old-name)
                         "-")))
           (list :plan-status 'unsupported
                 :reason (plist-get entry :reason)
                 :file name
                 :hunks nil
                 :classified (list (list :index "-"
                                         :file name
                                         :status 'unsupported
                                         :offset nil
                                         :applied nil))))
       (let* ((pair (unless header-file
                      (cons (plist-get entry :old-name)
                            (plist-get entry :new-name))))
              (spec (or header-file pair))
              (effective-strip (if header-file 0 strip))
              (hunks (plist-get entry :hunks))
              (resolved nil)
              (refused-msg nil))
         (condition-case err
             (setq resolved (orgx-diff-resolve-target
                             spec dir effective-strip pair))
           (orgx-diff-refused
            (setq refused-msg (error-message-string err))))
         (if refused-msg
             (list :plan-status 'refused
                   :error refused-msg
                   :file (if (consp spec) (or (cdr spec) (car spec)) spec)
                   :hunks hunks
                   :classified (mapcar (lambda (h)
                                         (list :index (plist-get h :index)
                                               :file (if (consp spec)
                                                         (or (cdr spec) (car spec))
                                                       spec)
                                               :status 'refused
                                               :offset nil
                                               :applied nil
                                               :message refused-msg))
                                       hunks))
           (let ((classified nil))
             (orgx-diff--call-with-target
              resolved read-only
              (lambda (info)
                (setq classified (orgx-diff-classify
                                  hunks (plist-get info :buffer) fuzz))))
             (list :plan-status 'ok
                   :file resolved
                   :hunks hunks
                   :classified (mapcar (lambda (c)
                                         (plist-put (copy-sequence c)
                                                    :file (file-name-nondirectory resolved)))
                                       classified)))))))
   entries))

(defun orgx-diff--flatten-results (plans)
  "Flatten per-file PLANS into one ordered list of hunk result plists."
  (seq-mapcat
   (lambda (fp)
     (let ((fname (let ((f (plist-get fp :file)))
                    (if (and (stringp f) (file-name-absolute-p f))
                        (file-name-nondirectory f)
                      f))))
       (mapcar (lambda (c)
                 (let ((copy (copy-sequence c)))
                   (unless (plist-get copy :file)
                     (setq copy (plist-put copy :file fname)))
                   copy))
               (plist-get fp :classified))))
   plans))

(defun orgx-diff--set-heading-todo (marker state)
  "Set the TODO state of the Org heading containing MARKER to STATE."
  (when (and marker (marker-buffer marker) (stringp state)
             (not (string-empty-p state)))
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char marker)
          (when (ignore-errors (org-back-to-heading t) t)
            (unless (equal (org-get-todo-state) state)
              (let ((org-inhibit-logging (if noninteractive t org-inhibit-logging)))
                (org-todo state)))))))))

(defun orgx-diff--run (body params marker &optional confirm-fn)
  "Execute diff BODY with Babel PARAMS at MARKER and optional CONFIRM-FN.
Returns outcome plist with `:clean', `:aborted', `:dry-run', `:saved',
`:results', and `:table'."
  (let* ((header-file (let ((v (alist-get :file params)))
                        (unless (member v '(nil "" "none")) v)))
         (default-dir (if (and marker (marker-buffer marker)
                               (buffer-file-name (marker-buffer marker)))
                          (file-name-directory (buffer-file-name (marker-buffer marker)))
                        default-directory))
         (raw-dir (let ((v (alist-get :dir params)))
                    (unless (member v '(nil "" "none")) v)))
         (dir (if raw-dir
                  (progn
                    (unless (orgx-diff--local-path-p raw-dir)
                      (signal 'orgx-diff-refused
                              (list (format "Invalid root directory: %S" raw-dir))))
                    (expand-file-name raw-dir default-dir))
                default-dir))
         (strip (if (assq :strip params) (alist-get :strip params) 'auto))
         (fuzz (orgx-diff--parse-fuzz
                (if (assq :fuzz params) (alist-get :fuzz params) orgx-diff-default-fuzz)))
         (partial (orgx-diff--parse-bool (alist-get :partial params)))
         (save-policy (orgx-diff--parse-save
                       (if (assq :save params) (alist-get :save params) orgx-diff-default-save)))
         (dry-run (orgx-diff--parse-bool (alist-get :dry-run params)))
         (preview (orgx-diff--parse-bool (alist-get :preview params)))
         (todo (let ((v (alist-get :todo params)))
                 (when (and (stringp v) (not (string-empty-p (string-trim v))))
                   (string-trim v))))
         (entries (orgx-diff-parse body))
         (plans (orgx-diff--plan-entries entries header-file dir strip fuzz t))
         (flat (orgx-diff--flatten-results plans))
         (applicable-count (seq-count #'orgx-diff--item-applicable-p flat))
         (all-supported (cl-every (lambda (fp) (eq (plist-get fp :plan-status) 'ok)) plans))
         (all-clean (and all-supported
                         (cl-every #'orgx-diff--item-clean-p flat))))
    (cond
     (dry-run
      (list :clean all-clean :aborted nil :dry-run t :saved nil
            :results flat :table (orgx-diff--results-table flat)))
     ((and noninteractive (not orgx-diff-allow-unattended) (null confirm-fn))
      (user-error "Refusing unattended diff-apply execution (set `orgx-diff-allow-unattended' to allow)"))
     ((and (not partial) (not all-clean))
      (list :clean nil :aborted nil :dry-run nil :saved nil
            :results flat :table (orgx-diff--results-table flat)))
     ((= applicable-count 0)
      (when (and all-clean todo)
        (orgx-diff--set-heading-todo marker todo))
      (list :clean all-clean :aborted nil :dry-run nil :saved nil
            :results flat :table (orgx-diff--results-table flat)))
     (t
      (when preview
        (orgx-diff--preview-plans plans partial fuzz))
      (let* ((prompt (orgx-diff--build-prompt plans))
             (approved (cond
                        (confirm-fn (funcall confirm-fn prompt))
                        ((and noninteractive orgx-diff-allow-unattended) t)
                        (t (yes-or-no-p prompt)))))
        (if (not approved)
            (list :clean nil :aborted t :dry-run nil :saved nil
                  :results flat :table (orgx-diff--results-table flat))
          (let ((saved-any nil)
                (final-plans nil))
            (dolist (fp plans)
              (if (not (eq (plist-get fp :plan-status) 'ok))
                  (push fp final-plans)
                (let* ((file (plist-get fp :file))
                       (hunks (plist-get fp :hunks))
                       (acquired (orgx-diff--acquire-target file nil))
                       (buf (plist-get acquired :buffer))
                       (applied-res (orgx-diff-apply hunks buf :partial partial :fuzz fuzz))
                       (did-apply (seq-some (lambda (r) (plist-get r :applied)) applied-res)))
                  (when (and did-apply (orgx-diff--apply-save-policy acquired save-policy))
                    (setq saved-any t))
                  (push (list :plan-status 'ok
                              :file file
                              :hunks hunks
                              :classified (mapcar (lambda (c)
                                                    (plist-put (copy-sequence c)
                                                               :file (file-name-nondirectory file)))
                                                  applied-res))
                        final-plans))))
            (setq final-plans (nreverse final-plans))
            (let* ((final-flat (orgx-diff--flatten-results final-plans))
                   (final-clean (and (cl-every (lambda (fp)
                                                 (eq (plist-get fp :plan-status) 'ok))
                                               final-plans)
                                     (cl-every #'orgx-diff--item-clean-p final-flat))))
              (when (and final-clean todo)
                (orgx-diff--set-heading-todo marker todo))
              (list :clean final-clean :aborted nil :dry-run nil :saved saved-any
                    :results final-flat
                    :table (orgx-diff--results-table final-flat))))))))))

(defun orgx-diff--babel-body (body)
  "Restore the trailing newline stripped from Babel BODY."
  (if (stringp body)
      (concat body "\n")
    body))

(defun orgx-diff--override-param (params key value supplied-p)
  "Override KEY in Babel PARAMS alist with VALUE when SUPPLIED-P is non-nil."
  (if supplied-p
      (cons (cons key value) (assq-delete-all key (copy-sequence params)))
    params))

(cl-defun orgx-diff-run-block
    (marker &key confirm (save nil save-p) (fuzz nil fuzz-p)
            (partial nil partial-p) (dry-run nil dry-run-p)
            (preview nil preview-p) (todo nil todo-p))
  "Execute the `diff-apply' Babel block at MARKER and return its status plist.
Optional keyword arguments CONFIRM, SAVE, FUZZ, PARTIAL, DRY-RUN,
PREVIEW, and TODO override the block's own header arguments."
  (unless (and (or (markerp marker) (integerp marker))
               (if (markerp marker) (marker-buffer marker) t))
    (user-error "Invalid block location: %S" marker))
  (let ((buf (if (markerp marker) (marker-buffer marker) (current-buffer)))
        (own-marker (unless (markerp marker) (copy-marker marker))))
    (unwind-protect
        (with-current-buffer buf
          (save-excursion
            (save-restriction
              (widen)
              (goto-char (or own-marker marker))
              (let ((info (org-babel-get-src-block-info)))
                (unless (and info (equal (nth 0 info) "diff-apply"))
                  (user-error "No diff-apply block at marker"))
                (let* ((body (orgx-diff--babel-body (nth 1 info)))
                       (params (nth 2 info))
                       (params (orgx-diff--override-param params :save save save-p))
                       (params (orgx-diff--override-param params :fuzz fuzz fuzz-p))
                       (params (orgx-diff--override-param params :partial partial partial-p))
                       (params (orgx-diff--override-param params :dry-run dry-run dry-run-p))
                       (params (orgx-diff--override-param params :preview preview preview-p))
                       (params (orgx-diff--override-param params :todo todo todo-p)))
                  (orgx-diff--run body params (or own-marker marker) confirm))))))
      (when own-marker (set-marker own-marker nil)))))

;;;###autoload
(defun org-babel-execute:diff-apply (body params)
  "Execute a `diff-apply' Org Babel source block with BODY and PARAMS."
  (let* ((marker (point-marker))
         (outcome (unwind-protect
                      (orgx-diff--run (orgx-diff--babel-body body)
                                      params marker nil)
                    (set-marker marker nil))))
    (when (plist-get outcome :aborted)
      (user-error "Diff apply declined"))
    (plist-get outcome :table)))

;;; Block Construction

(defun orgx-diff-make-diff (target-file old-or-beg replacement-or-end &optional replacement)
  "Build a unified diff with 3 lines of context against TARGET-FILE.
Accepts either OLD-OR-BEG as old text and REPLACEMENT-OR-END as new text,
or OLD-OR-BEG and REPLACEMENT-OR-END as character positions with
REPLACEMENT as the new text."
  (let* ((file (expand-file-name target-file))
         (by-region (and (integer-or-marker-p old-or-beg)
                         (integer-or-marker-p replacement-or-end)))
         (new-text (if by-region replacement replacement-or-end))
         (old-buf (generate-new-buffer " *orgx-diff-old*"))
         (new-buf (generate-new-buffer " *orgx-diff-new*"))
         (diff-buf nil))
    (unless (file-regular-p file)
      (kill-buffer old-buf)
      (kill-buffer new-buf)
      (user-error "Target file does not exist: %s" file))
    (unless (stringp new-text)
      (kill-buffer old-buf)
      (kill-buffer new-buf)
      (user-error "Replacement text must be a string"))
    (unwind-protect
        (let ((orig (with-temp-buffer
                      (insert-file-contents file)
                      (buffer-string)))
              (modified nil))
          (if by-region
              (with-temp-buffer
                (insert orig)
                (delete-region old-or-beg replacement-or-end)
                (goto-char old-or-beg)
                (insert new-text)
                (setq modified (buffer-string)))
            (unless (stringp old-or-beg)
              (user-error "Old text must be a string"))
            (with-temp-buffer
              (insert orig)
              (goto-char (point-min))
              (let ((case-fold-search nil))
                (unless (search-forward old-or-beg nil t)
                  (user-error "Old text not found in %s" file))
                (let ((mb (match-beginning 0))
                      (me (match-end 0)))
                  (when (search-forward old-or-beg nil t)
                    (user-error "Old text matches multiple locations in %s" file))
                  (delete-region mb me)
                  (goto-char mb)
                  (insert new-text)))
              (setq modified (buffer-string))))
          (when (equal orig modified)
            (user-error "Replacement text is identical to target"))
          (with-current-buffer old-buf (insert orig))
          (with-current-buffer new-buf (insert modified))
          (setq diff-buf (diff-no-select old-buf new-buf "-U 3" t))
          (let ((raw (with-current-buffer diff-buf (buffer-string)))
                (rel (file-name-nondirectory file)))
            (with-temp-buffer
              (insert raw)
              (goto-char (point-min))
              (unless (re-search-forward "^@@ " nil t)
                (user-error "Diff produced no hunks"))
              (goto-char (match-beginning 0))
              (let ((hunk-body (buffer-substring-no-properties (point) (point-max))))
                (setq hunk-body
                      (replace-regexp-in-string
                       "\n+Diff finished\\..*\\'" "\n" hunk-body))
                (concat (format "--- a/%s\n+++ b/%s\n" rel rel)
                        hunk-body)))))
      (when (buffer-live-p diff-buf) (kill-buffer diff-buf))
      (when (buffer-live-p old-buf) (kill-buffer old-buf))
      (when (buffer-live-p new-buf) (kill-buffer new-buf)))))

(defun orgx-diff-format-block (diff-body target-file &optional note-dir root-dir)
  "Format DIFF-BODY as a `diff-apply' Org source block for TARGET-FILE.
NOTE-DIR is the directory of the Org note (defaults to `default-directory');
ROOT-DIR is the `:dir' root (defaults to TARGET-FILE's directory)."
  (let* ((target-abs (file-truename (expand-file-name target-file)))
         (note-base (file-name-as-directory
                     (expand-file-name (or note-dir default-directory))))
         (root-abs (file-name-as-directory
                    (file-truename
                     (expand-file-name (or root-dir (file-name-directory target-abs))))))
         (dir-rel (let ((r (directory-file-name (file-relative-name root-abs note-base))))
                    (if (string-empty-p r) "." r)))
         (file-rel (file-relative-name target-abs root-abs))
         (escaped (org-escape-code-in-string
                   (if (string-suffix-p "\n" diff-body)
                       diff-body
                     (concat diff-body "\n")))))
    (format "#+begin_src diff-apply :file %s :dir %s\n%s#+end_src\n"
            file-rel dir-rel escaped)))

;;;###autoload
(defun orgx-diff-insert-block (target-file old-or-beg replacement-or-end &optional replacement root-dir)
  "Build and insert a `diff-apply' block at point for TARGET-FILE.
OLD-OR-BEG and REPLACEMENT-OR-END give either old/new text strings or
buffer positions (with REPLACEMENT supplying the new text); ROOT-DIR sets
`:dir'.  Interactively, prompts for TARGET-FILE and replacement text."
  (interactive
   (let* ((file (read-file-name "Target file: " nil nil t (buffer-file-name)))
          (buf (find-buffer-visiting file))
          (beg (if (and buf (with-current-buffer buf (use-region-p)))
                   (with-current-buffer buf (region-beginning))
                 (read-string "Old text: ")))
          (end (if (integerp beg)
                   (with-current-buffer buf (region-end))
                 (read-string "Replacement text: ")))
          (rep (when (integerp beg) (read-string "Replacement text: "))))
     (list file beg end rep)))
  (let* ((by-region (and (integer-or-marker-p old-or-beg)
                         (integer-or-marker-p replacement-or-end)))
         (diff-body (if by-region
                        (orgx-diff-make-diff target-file old-or-beg
                                             replacement-or-end replacement)
                      (orgx-diff-make-diff target-file old-or-beg
                                           replacement-or-end)))
         (root (if by-region root-dir replacement))
         (note-dir (if (buffer-file-name)
                       (file-name-directory (buffer-file-name))
                     default-directory))
         (block (orgx-diff-format-block diff-body target-file note-dir root)))
    (unless (bolp) (insert "\n"))
    (insert block)
    block))

;;; Editing-Plan Note Collection and Digest Guard

(define-error 'orgx-diff-block-changed "Diff block modified since plan creation")

(defun orgx-diff--block-digest (body)
  "Return SHA-256 digest of normalized diff BODY."
  (let ((norm (condition-case nil
                  (orgx-diff--normalize-hunks body)
                (error body))))
    (secure-hash 'sha256 norm)))

(defun orgx-diff--heading-body-end ()
  "Return buffer position where the current heading's direct body ends."
  (save-excursion
    (end-of-line)
    (if (outline-next-heading) (point) (point-max))))

(defun orgx-diff--collect-blocks-in-heading ()
  "Collect `diff-apply' blocks directly under the heading at point.
Returns a list of block plists in document order."
  (save-excursion
    (org-back-to-heading t)
    (let* ((head-beg (point))
           (body-end (orgx-diff--heading-body-end))
           (positions nil)
           (blocks nil)
           (idx 0))
      (save-restriction
        (narrow-to-region head-beg body-end)
        (let ((tree (org-element-parse-buffer)))
          (org-element-map tree 'src-block
            (lambda (sb)
              (when (equal (org-element-property :language sb) "diff-apply")
                (push (org-element-property :begin sb) positions))))))
      (dolist (pos (nreverse positions))
        (goto-char pos)
        (let* ((info (org-babel-get-src-block-info))
               (body (orgx-diff--babel-body (nth 1 info)))
               (params (nth 2 info))
               (digest (orgx-diff--block-digest body))
               (entries (orgx-diff-parse body)))
          (push (list :index idx
                      :begin pos
                      :body body
                      :params params
                      :digest digest
                      :entries entries)
                blocks)
          (setq idx (1+ idx))))
      (nreverse blocks))))

(defun orgx-diff--extract-heading-prose ()
  "Return the direct prose of the heading at point, excluding blocks and drawers."
  (save-excursion
    (org-back-to-heading t)
    (let ((head-beg (point))
          (body-end (orgx-diff--heading-body-end)))
      (org-end-of-meta-data t)
      (let* ((start (min (point) body-end))
             (raw (buffer-substring-no-properties start body-end)))
        (with-temp-buffer
          (insert raw)
          (delay-mode-hooks (org-mode))
          ;; Remove src blocks and #+RESULTS: sections from displayed prose.
          (let ((ranges nil))
            (org-element-map (org-element-parse-buffer) '(src-block drawer)
              (lambda (el)
                (push (cons (org-element-property :begin el)
                            (org-element-property :end el))
                      ranges)))
            (dolist (r (sort ranges (lambda (a b) (> (car a) (car b)))))
              (delete-region (car r) (cdr r))))
          (goto-char (point-min))
          (while (re-search-forward "^#\\+RESULTS:.*\\(?:\n[:|].*\\)*\n?" nil t)
            (replace-match ""))
          (let ((text (string-trim (buffer-string))))
            (ignore head-beg)
            text))))))

(defun orgx-diff--heading-done-p (todo)
  "Return non-nil if TODO state is a completed/terminal state."
  (and todo
       (member todo (append org-done-keywords
                            '("DONE" "CANCELED" "SKIPPED" "ANSWERED"
                              "INCOMPLETE" "MOVED" "DELEGATED" "REJECTED" "DISMISSED")))))

(defun orgx-diff-plan-collect (file)
  "Collect editing-plan steps from FILE in read-only mode.
Returns `(:file FILE :steps STEPS :missing-ids MISSING :total-blocks N)'.
Skips headings that are already done or have no `diff-apply' blocks.
Headings with blocks that lack both CUSTOM_ID and ID are reported in
`:missing-ids' rather than synthesized."
  (let* ((abs (file-truename (expand-file-name file)))
         (steps nil)
         (missing-ids nil)
         (total-blocks 0))
    (unless (file-regular-p abs)
      (user-error "Editing-plan note does not exist: %s" file))
    (orgx-diff--call-with-target
     abs t
     (lambda (info)
       (let ((was-org (derived-mode-p 'org-mode)))
         (when (and (plist-get info :temporary) (not was-org))
           (let ((enable-local-variables nil)
                 (enable-dir-local-variables nil))
             (delay-mode-hooks (org-mode))))
         (save-excursion
           (save-restriction
             (widen)
             (goto-char (point-min))
             (org-map-entries
              (lambda ()
                (let ((todo (org-get-todo-state)))
                  (when (and todo (not (orgx-diff--heading-done-p todo)))
                    (let ((blocks (orgx-diff--collect-blocks-in-heading)))
                      (when blocks
                        (let* ((cid (org-string-nw-p (org-entry-get (point) "CUSTOM_ID")))
                               (oid (org-string-nw-p (org-entry-get (point) "ID")))
                               (id (or cid oid))
                               (id-type (cond (cid "CUSTOM_ID") (oid "ID")))
                               (title (org-get-heading t t t t)))
                          (if (not id)
                              (push (list :title title
                                          :line (line-number-at-pos (point))
                                          :block-count (length blocks))
                                    missing-ids)
                            (setq total-blocks (+ total-blocks (length blocks)))
                            (push (list :file abs
                                        :id id
                                        :id-type id-type
                                        :title title
                                        :todo todo
                                        :tags (mapcar #'substring-no-properties
                                                      (org-get-tags nil t))
                                        :prose (orgx-diff--extract-heading-prose)
                                        :blocks blocks)
                                  steps))))))))))))))
    (list :file abs
          :steps (nreverse steps)
          :missing-ids (nreverse missing-ids)
          :total-blocks total-blocks)))

;;; HITL Domain Registration and Digest Guard

(defun orgx-diff--find-heading-by-id (id)
  "Return marker at heading in current buffer matching CUSTOM_ID or ID."
  (save-excursion
    (save-restriction
      (widen)
      (let ((found nil))
        (org-map-entries
         (lambda ()
           (when (and (not found)
                      (or (equal (org-entry-get (point) "CUSTOM_ID") id)
                          (equal (org-entry-get (point) "ID") id)))
             (setq found (point-marker)))))
        found))))

(defun orgx-diff--target-from-step (step)
  "Build a serializable `hitl-plan' target plist from collected STEP."
  (let ((blocks (plist-get step :blocks)))
    (list :file (plist-get step :file)
          :id (plist-get step :id)
          :id-type (or (plist-get step :id-type) "CUSTOM_ID")
          :title (plist-get step :title)
          :block-index 0
          :block-count (length blocks)
          :digests (mapcar (lambda (b) (plist-get b :digest)) blocks))))

(defun orgx-diff--domain-resolve-target (target)
  "Resolve `orgx-diff' TARGET plist to a marker at its first `diff-apply' block.
Returns nil if the file, heading, or block no longer exists."
  (let ((file (and (consp target) (plist-get target :file)))
        (id (and (consp target) (plist-get target :id)))
        (bidx (or (and (consp target) (plist-get target :block-index)) 0)))
    (when (and (stringp file) (stringp id)
               (or (not (hitl-plan-restricted-p))
                   (and (fboundp 'orgx-bulk-file-allowed-p)
                        (orgx-bulk-file-allowed-p file)))
               (file-regular-p file))
      (with-current-buffer (orgx-diff--safe-find-file-noselect file)
        (unless (derived-mode-p 'org-mode)
          (let ((enable-local-variables nil)
                (enable-dir-local-variables nil))
            (delay-mode-hooks (org-mode))))
        (when-let* ((hmark (orgx-diff--find-heading-by-id id)))
          (unwind-protect
              (save-excursion
                (save-restriction
                  (widen)
                  (goto-char hmark)
                  (let ((blocks (orgx-diff--collect-blocks-in-heading)))
                    (when (and blocks (integerp bidx) (>= bidx 0)
                               (< bidx (length blocks)))
                      (copy-marker (plist-get (nth bidx blocks) :begin))))))
            (set-marker hmark nil)))))))

(defun orgx-diff--domain-capture-target ()
  "Capture an `orgx-diff' target plist for the heading at point."
  (unless (and (derived-mode-p 'org-mode) (buffer-file-name))
    (user-error "Must be in a file-visiting org-mode buffer"))
  (save-excursion
    (org-back-to-heading t)
    (let* ((cid (org-string-nw-p (org-entry-get (point) "CUSTOM_ID")))
           (oid (org-string-nw-p (org-entry-get (point) "ID")))
           (id (or cid oid))
           (blocks (orgx-diff--collect-blocks-in-heading)))
      (unless id
        (user-error "Heading lacks CUSTOM_ID or ID property"))
      (unless blocks
        (user-error "Heading has no diff-apply blocks"))
      (list :file (file-truename (buffer-file-name))
            :id id
            :id-type (if cid "CUSTOM_ID" "ID")
            :title (org-get-heading t t t t)
            :block-index 0
            :block-count (length blocks)
            :digests (mapcar (lambda (b) (plist-get b :digest)) blocks)))))

(defun orgx-diff--domain-format-target (target)
  "Return (FILE-COL . LABEL-COL) strings describing `orgx-diff' TARGET."
  (cons (if-let* ((file (plist-get target :file)))
            (file-name-nondirectory file)
          "")
        (or (plist-get target :title)
            (plist-get target :id)
            "<unnamed>")))

(defun orgx-diff--domain-visit-target (target &optional other-window)
  "Visit TARGET's heading/block in Emacs, in another window if OTHER-WINDOW."
  (let ((marker (orgx-diff--domain-resolve-target target)))
    (unless (and marker (marker-buffer marker))
      (user-error "Target heading or block no longer resolves"))
    (if other-window
        (pop-to-buffer (marker-buffer marker))
      (switch-to-buffer (marker-buffer marker)))
    (goto-char marker)
    (org-fold-show-context 'agenda)
    t))

(defun orgx-diff--domain-sanitize-target (target)
  "Verify and re-derive caller-supplied TARGET against the real note."
  (unless (and (consp target) (plistp target))
    (error "Target must be a plist"))
  (let* ((hitl-plan-restricted t)
         (file (plist-get target :file))
         (id (plist-get target :id))
         (bidx (or (plist-get target :block-index) 0))
         (digests (plist-get target :digests)))
    (unless (and (stringp file) (not (string-empty-p file)))
      (error "Target requires :file"))
    (unless (and (stringp id) (not (string-empty-p id)))
      (error "Target requires :id"))
    (unless (and (integerp bidx) (>= bidx 0))
      (error "Target :block-index must be a non-negative integer"))
    (setq file (orgx-bulk--check-file file))
    (let* ((collected (orgx-diff-plan-collect file))
           (step (seq-find (lambda (s) (equal (plist-get s :id) id))
                           (plist-get collected :steps))))
      (unless step
        (error "Target heading %s not found or has no diff-apply blocks" id))
      (let ((fresh (orgx-diff--target-from-step step)))
        (when (>= bidx (plist-get fresh :block-count))
          (error "Target :block-index %d out of range for %s" bidx id))
        (when (and digests (not (equal digests (plist-get fresh :digests))))
          (error "Target digests disagree with note blocks for %s" id))
        (when (and (plist-get target :title)
                   (not (equal (plist-get target :title) (plist-get fresh :title))))
          (error "Target title disagrees with heading %s" id))
        fresh))))

(defun orgx-diff--domain-build-batch (scope)
  "Build targets for `orgx-diff' from SCOPE plist `(:file FILE)'."
  (let ((file (and (consp scope) (plist-get scope :file))))
    (unless (and (stringp file) (not (string-empty-p file)))
      (error "Scope requires :file"))
    (when (hitl-plan-restricted-p)
      (setq file (orgx-bulk--check-file file)))
    (let ((collected (orgx-diff-plan-collect file)))
      (when-let* ((missing (plist-get collected :missing-ids)))
        (user-error "Headings lack CUSTOM_ID/ID (%d); run orgx-fill-custom-ids first"
                    (length missing)))
      (cons nil (mapcar #'orgx-diff--target-from-step
                        (plist-get collected :steps))))))

(defun orgx-diff--domain-regenerate (plan)
  "Rebuild fresh targets for PLAN from its source note."
  (let* ((scope (hitl-plan-scope plan))
         (file (or (plist-get scope :file)
                   (when-let* ((first (car (hitl-plan-steps plan))))
                     (plist-get (hitl-plan-step-target first) :file)))))
    (unless file
      (user-error "Plan has no source file to regenerate from"))
    (cdr (orgx-diff--domain-build-batch (list :file file)))))

(defun orgx-diff--verify-target-digests (target blocks)
  "Signal `orgx-diff-block-changed' if BLOCKS differ from TARGET's digests."
  (let ((expected (plist-get target :digests))
        (actual (mapcar (lambda (b) (plist-get b :digest)) blocks)))
    (unless (and expected (equal expected actual))
      (signal 'orgx-diff-block-changed
              (list (format "changed: block(s) for %s modified since plan creation"
                            (or (plist-get target :id) "heading")))))))

;;; Step Execution, Review Loop UI, and Note State Sync

(defvar orgx-diff--step-outcome nil
  "Dynamic communication channel between step ops and the domain driver.")

(defun orgx-diff--step-dry-run-summary (file id)
  "Collect current heading info and dry-run results for ID in FILE."
  (let* ((collected (orgx-diff-plan-collect file))
         (step (seq-find (lambda (s) (equal (plist-get s :id) id))
                         (plist-get collected :steps))))
    (unless step
      (user-error "Heading %s not found in %s" id file))
    (let ((block-summaries nil))
      (with-current-buffer (orgx-diff--safe-find-file-noselect file)
        (unless (derived-mode-p 'org-mode)
          (let ((enable-local-variables nil)
                (enable-dir-local-variables nil))
            (delay-mode-hooks (org-mode))))
        (let ((hmark (orgx-diff--find-heading-by-id id)))
          (unwind-protect
              (save-excursion
                (goto-char hmark)
                (dolist (blk (orgx-diff--collect-blocks-in-heading))
                  (let* ((marker (copy-marker (plist-get blk :begin)))
                         (res (unwind-protect
                                  (orgx-diff-run-block marker :dry-run t)
                                (set-marker marker nil))))
                    (push (list :block blk :dry-run res) block-summaries))))
            (when hmark (set-marker hmark nil)))))
      (list :step step :blocks (nreverse block-summaries)))))

(defun orgx-diff--render-review-buffer (plan step-obj summary step-num total-steps)
  "Render review presentation for STEP-OBJ of PLAN using SUMMARY."
  (let* ((buf (get-buffer-create "*orgx-diff-review*"))
         (step-info (plist-get summary :step))
         (blocks (plist-get summary :blocks)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize
                 (format "Org Diff Review [%s]  Step %d/%d\n"
                         (hitl-plan-ui-clean-string (hitl-plan-id plan) 40)
                         step-num total-steps)
                 'face 'bold))
        (insert (format "Heading: [%s] %s%s\n"
                        (or (plist-get step-info :todo) "TODO")
                        (hitl-plan-ui-clean-string (plist-get step-info :title) 120)
                        (if-let* ((tags (plist-get step-info :tags)))
                            (format "  :%s:" (string-join tags ":"))
                          "")))
        (insert (format "ID:      %s\n\n" (plist-get step-info :id)))
        (let ((prose (plist-get step-info :prose)))
          (unless (string-empty-p prose)
            (insert (propertize "Problem / Context:\n" 'face 'bold)
                    prose "\n\n")))
        (seq-do-indexed
         (lambda (entry idx)
           (let* ((blk (plist-get entry :block))
                  (dry (plist-get entry :dry-run))
                  (table (plist-get dry :table)))
             (insert (propertize (format "Block #%d:\n" (1+ idx)) 'face 'bold))
             (insert (plist-get blk :body))
             (unless (string-suffix-p "\n" (plist-get blk :body))
               (insert "\n"))
             (insert "\nDry-run status:\n")
             (dolist (row (cddr table))
               (insert (format "  Hunk %s  %-20s  %-16s  %s\n"
                               (nth 0 row) (nth 1 row) (nth 2 row) (nth 3 row))))
             (insert "\n")))
         blocks)
        (goto-char (point-min))
        (special-mode)))
    (ignore step-obj)
    buf))

(defun orgx-diff--prompt-review-choice (summary)
  "Prompt the user for a review decision on SUMMARY."
  (if orgx-diff-review-choice-function
      (funcall orgx-diff-review-choice-function summary)
    (let* ((choices '(("accept" . accept)
                      ("edit" . edit)
                      ("skip" . skip)
                      ("needs-input" . needs-input)
                      ("show-in-ediff" . show-in-ediff)
                      ("quit" . quit)))
           (pick (completing-read
                  "Review action (accept/edit/skip/needs-input/show-in-ediff/quit): "
                  choices nil t nil nil "accept")))
      (cdr (assoc pick choices)))))

(defun orgx-diff--format-logbook-table (results)
  "Format combined hunk RESULTS as a compact plain-text summary for LOGBOOK."
  (mapconcat (lambda (r)
               (format "- hunk %s (%s): %s (offset %s)"
                       (or (plist-get r :index) "-")
                       (or (plist-get r :file) "-")
                       (plist-get r :status)
                       (orgx-diff--format-offset (plist-get r :offset))))
             results "\n"))

(defun orgx-diff--sync-heading-outcome (file id action &optional detail)
  "Record ACTION (`accept', `skip', `needs-input') on heading ID in FILE.
Leaves headings tagged `:question:' open even on `accept'.  Saves FILE."
  (with-current-buffer (orgx-diff--safe-find-file-noselect file)
    (unless (derived-mode-p 'org-mode)
      (let ((enable-local-variables nil)
            (enable-dir-local-variables nil))
        (delay-mode-hooks (org-mode))))
    (let ((hmark (orgx-diff--find-heading-by-id id)))
      (unless hmark
        (user-error "Cannot sync heading %s in %s: not found" id file))
      (unwind-protect
          (save-excursion
            (save-restriction
              (widen)
              (goto-char hmark)
              (let ((question-p (member "question" (org-get-tags nil t))))
                (pcase action
                  ('accept
                   (unless question-p
                     (orgx-entry-set-todo "DONE" hmark "Applied diff-apply blocks"))
                   (orgx-entry-log-note
                    (concat "Applied diff-apply blocks"
                            (when question-p " (kept open: :question:)")
                            (when (and (stringp detail) (not (string-empty-p detail)))
                              (concat "\n" detail)))
                    hmark))
                  ('skip
                   (orgx-entry-log-note
                    (if (and (stringp detail) (not (string-empty-p detail)))
                        (format "Skipped: %s" detail)
                      "Skipped during diff review")
                    hmark))
                  ('needs-input
                   (unless (member "needs_input" (org-get-tags nil t))
                     (org-toggle-tag "needs_input" 'on))
                   (orgx-entry-log-note
                    (if (and (stringp detail) (not (string-empty-p detail)))
                        (format "Needs input: %s" detail)
                      "Needs input")
                    hmark))))
              (when (and buffer-file-name (buffer-modified-p))
                (let ((inhibit-message t))
                  (save-buffer)))))
        (set-marker hmark nil)))))

(defun orgx-diff--apply-heading-blocks (file id target)
  "Verify digests and apply all `diff-apply' blocks for heading ID in FILE.
Returns combined per-hunk result list or signals an error on failure."
  (let ((all-results nil)
        (all-clean t))
    (with-current-buffer (orgx-diff--safe-find-file-noselect file)
      (unless (derived-mode-p 'org-mode)
        (let ((enable-local-variables nil)
              (enable-dir-local-variables nil))
          (delay-mode-hooks (org-mode))))
      (let ((hmark (orgx-diff--find-heading-by-id id)))
        (unless hmark
          (user-error "Heading %s not found in %s" id file))
        (unwind-protect
            (save-excursion
              (goto-char hmark)
              (let ((blocks (orgx-diff--collect-blocks-in-heading)))
                (orgx-diff--verify-target-digests target blocks)
                (dolist (blk blocks)
                  (let* ((marker (copy-marker (plist-get blk :begin)))
                         (res (unwind-protect
                                  (orgx-diff-run-block marker
                                                      :confirm (lambda (_) t))
                                (set-marker marker nil))))
                    (unless (plist-get res :clean)
                      (setq all-clean nil))
                    (setq all-results (append all-results
                                              (plist-get res :results)))))))
          (set-marker hmark nil))))
    (unless all-clean
      (error "Diff apply failed for %s: %s"
             id (orgx-diff--format-logbook-table all-results)))
    all-results))

(defun orgx-diff--preview-heading-blocks (file id)
  "Run `ediff-buffers' preview for all `diff-apply' blocks of ID in FILE."
  (with-current-buffer (orgx-diff--safe-find-file-noselect file)
    (let ((hmark (orgx-diff--find-heading-by-id id)))
      (unwind-protect
          (save-excursion
            (goto-char hmark)
            (dolist (blk (orgx-diff--collect-blocks-in-heading))
              (let* ((marker (copy-marker (plist-get blk :begin)))
                     (info (unwind-protect
                               (progn (goto-char marker)
                                      (org-babel-get-src-block-info))
                             (set-marker marker nil)))
                     (body (orgx-diff--babel-body (nth 1 info)))
                     (params (nth 2 info))
                     (header-file (let ((v (alist-get :file params)))
                                    (unless (member v '(nil "" "none")) v)))
                     (note-dir (file-name-directory file))
                     (raw-dir (let ((v (alist-get :dir params)))
                                (unless (member v '(nil "" "none")) v)))
                     (dir (if raw-dir (expand-file-name raw-dir note-dir) note-dir))
                     (strip (if (assq :strip params) (alist-get :strip params) 'auto))
                     (fuzz (orgx-diff--parse-fuzz
                            (if (assq :fuzz params) (alist-get :fuzz params) orgx-diff-default-fuzz)))
                     (partial (orgx-diff--parse-bool (alist-get :partial params)))
                     (entries (orgx-diff-parse body))
                     (plans (orgx-diff--plan-entries entries header-file dir strip fuzz t)))
                (orgx-diff--preview-plans plans partial fuzz))))
        (when hmark (set-marker hmark nil))))))

(defun orgx-diff--edit-heading-block (file id target)
  "Open the block for ID in FILE for editing and refresh TARGET digests."
  (with-current-buffer (orgx-diff--safe-find-file-noselect file)
    (let ((hmark (orgx-diff--find-heading-by-id id)))
      (unwind-protect
          (save-excursion
            (goto-char hmark)
            (let* ((blocks (orgx-diff--collect-blocks-in-heading))
                   (bmark (copy-marker (plist-get (car blocks) :begin))))
              (unwind-protect
                  (progn
                    (goto-char bmark)
                    (if orgx-diff-review-edit-function
                        (funcall orgx-diff-review-edit-function bmark)
                      (switch-to-buffer (current-buffer))
                      (goto-char bmark)
                      (message "Edit block and press C-M-c (exit-recursive-edit) to continue review")
                      (recursive-edit))
                    (when (and buffer-file-name (buffer-modified-p))
                      (let ((inhibit-message t))
                        (save-buffer)))
                    (goto-char hmark)
                    (let ((updated (orgx-diff--collect-blocks-in-heading)))
                      (plist-put target :digests
                                 (mapcar (lambda (b) (plist-get b :digest))
                                         updated))
                      (plist-put target :block-count (length updated))))
                (set-marker bmark nil))))
        (when hmark (set-marker hmark nil))))))

(defun orgx-diff--op-apply (&rest _args)
  "Apply operation for the `orgx-diff' HITL domain."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (target (hitl-plan-step-target step))
         (file (plist-get target :file))
         (id (plist-get target :id))
         (interactive-loop (or orgx-diff-review-choice-function
                               (not noninteractive))))
    (condition-case err
        (if (not interactive-loop)
            (if (not orgx-diff-allow-unattended)
                (user-error "Interactive review or `orgx-diff-allow-unattended' required")
              (let ((results (orgx-diff--apply-heading-blocks file id target)))
                (orgx-diff--sync-heading-outcome
                 file id 'accept (orgx-diff--format-logbook-table results))
                t))
          (let ((steps (hitl-plan-steps plan))
                (done nil)
                (ret t))
            (while (not done)
              (let* ((summary (orgx-diff--step-dry-run-summary file id))
                     (step-num (1+ (or (seq-position steps step #'eq) 0)))
                     (review-buf (orgx-diff--render-review-buffer
                                  plan step summary step-num (length steps))))
                (unless noninteractive
                  (display-buffer review-buf))
                (let* ((raw-choice (orgx-diff--prompt-review-choice summary))
                       (choice (if (consp raw-choice) (car raw-choice) raw-choice))
                       (arg (when (consp raw-choice) (cdr raw-choice))))
                  (pcase choice
                    ('accept
                     (let ((results (orgx-diff--apply-heading-blocks file id target)))
                       (orgx-diff--sync-heading-outcome
                        file id 'accept (orgx-diff--format-logbook-table results))
                       (setq done t ret t)))
                    ('show-in-ediff
                     (orgx-diff--preview-heading-blocks file id))
                    ('edit
                     (orgx-diff--edit-heading-block file id target)
                     (when plan (hitl-plan-save plan)))
                    ('skip
                     (let ((reason (or arg
                                       (unless noninteractive
                                         (read-string "Skip reason (optional): ")))))
                       (orgx-diff--sync-heading-outcome file id 'skip reason)
                       (setq done t ret (hitl-plan-skip reason))))
                    ('needs-input
                     (let ((note (or arg
                                     (unless noninteractive
                                       (read-string "Needs-input note (optional): "))
                                     "needs input")))
                       (orgx-diff--sync-heading-outcome file id 'needs-input note)
                       (setq orgx-diff--step-outcome (cons 'needs-input note))
                       (error "Deferred: %s" note)))
                    ('quit
                     (setq quit-flag t)
                     (signal 'quit nil))
                    (_
                     (user-error "Unknown review choice: %S" choice))))))
            ret))
      (orgx-diff-block-changed
       (setq orgx-diff--step-outcome 'changed)
       (signal 'orgx-diff-block-changed (cdr err))))))

(defun orgx-diff--op-skip (&optional reason)
  "Skip operation for `orgx-diff', logging REASON on the heading."
  (let* ((target (hitl-plan-step-target hitl-plan-current-step))
         (file (plist-get target :file))
         (id (plist-get target :id)))
    (orgx-diff--sync-heading-outcome file id 'skip reason)
    (hitl-plan-skip reason)))

(defun orgx-diff--op-defer (&optional note)
  "Defer operation for `orgx-diff', keeping the step pending with NOTE."
  (let* ((target (hitl-plan-step-target hitl-plan-current-step))
         (file (plist-get target :file))
         (id (plist-get target :id))
         (msg (or (and (stringp note) (not (string-empty-p note)) note)
                  "needs input")))
    (orgx-diff--sync-heading-outcome file id 'needs-input msg)
    (setq orgx-diff--step-outcome (cons 'needs-input msg))
    (error "Deferred: %s" msg)))

(defun orgx-diff--op-edit (&rest _args)
  "Edit operation for `orgx-diff': edits block, updates digest, and reviews."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (target (hitl-plan-step-target step))
         (file (plist-get target :file))
         (id (plist-get target :id)))
    (orgx-diff--edit-heading-block file id target)
    (when plan (hitl-plan-save plan))
    (orgx-diff--op-apply)))

(defun orgx-diff--domain-driver (plan op _pending-steps resolved)
  "Execute OP across RESOLVED steps of PLAN, handling `changed' and `needs-input'."
  (let ((quitted nil))
    (dolist (cell resolved)
      (unless quitted
        (let* ((step (car cell))
               (marker (cdr cell))
               (orgx-diff--step-outcome nil))
          (hitl-plan-run-step plan step op marker)
          (cond
           ((eq orgx-diff--step-outcome 'changed)
            (setf (hitl-plan-step-status step) 'changed)
            (hitl-plan-save plan))
           ((eq (car-safe orgx-diff--step-outcome) 'needs-input)
            (setf (hitl-plan-step-status step) 'pending
                  (hitl-plan-step-note step) (cdr orgx-diff--step-outcome)
                  (hitl-plan-step-message step) (cdr orgx-diff--step-outcome))
            (hitl-plan-save plan)))
          (when quit-flag
            (setq quit-flag nil quitted t)))))
    (when quitted
      (signal 'quit nil))))

(hitl-plan-register-domain 'orgx-diff
  :label "Org Diff Review"
  :resolve-target #'orgx-diff--domain-resolve-target
  :capture-target #'orgx-diff--domain-capture-target
  :format-target #'orgx-diff--domain-format-target
  :visit-target #'orgx-diff--domain-visit-target
  :build-batch #'orgx-diff--domain-build-batch
  :regenerate #'orgx-diff--domain-regenerate
  :driver #'orgx-diff--domain-driver
  :unresolved-status 'missing
  :unresolved-message "Target heading or block not found"
  :sanitize-target #'orgx-diff--domain-sanitize-target
  :directory (lambda () orgx-diff-plan-directory))

(hitl-plan-register-op 'orgx-diff 'apply
  :key ?a
  :label "Apply diff hunks"
  :read-args (lambda () nil)
  :validate (lambda (&rest _) nil)
  :describe (lambda (&rest _) "review and apply diff hunks")
  :apply #'orgx-diff--op-apply
  :queueable t)

(hitl-plan-register-op 'orgx-diff 'skip
  :key ?s
  :label "Skip heading"
  :read-args (lambda ()
               (let ((r (read-string "Skip reason (optional): ")))
                 (unless (string-empty-p r) (list r))))
  :validate (lambda (&optional reason &rest _)
              (when (and reason (not (stringp reason)))
                "Skip reason must be a string"))
  :describe (lambda (&optional reason)
              (if reason (format "skip (%s)" reason) "skip heading"))
  :apply #'orgx-diff--op-skip
  :queueable t)

(hitl-plan-register-op 'orgx-diff 'defer
  :key ?d
  :label "Defer / needs input"
  :read-args (lambda ()
               (let ((n (read-string "Note (optional): ")))
                 (unless (string-empty-p n) (list n))))
  :validate (lambda (&optional note &rest _)
              (when (and note (not (stringp note)))
                "Defer note must be a string"))
  :describe (lambda (&optional note)
              (if note (format "defer (%s)" note) "defer (needs input)"))
  :apply #'orgx-diff--op-defer
  :queueable t)

(hitl-plan-register-op 'orgx-diff 'edit
  :key ?e
  :label "Edit block and apply"
  :read-args (lambda () nil)
  :validate (lambda (&rest _) nil)
  :describe (lambda (&rest _) "edit diff block then apply")
  :apply #'orgx-diff--op-edit
  :queueable t)

;;;###autoload
(defun orgx-diff-find-active-plan (file)
  "Return an active (`draft', `paused', `running') `orgx-diff' plan for FILE."
  (let ((abs (file-truename (expand-file-name file))))
    (seq-find
     (lambda (p)
       (equal (let ((f (plist-get (hitl-plan-scope p) :file)))
                (and (stringp f) (file-truename f)))
              abs))
     (hitl-plan-list '(draft paused running)
                     orgx-diff-plan-directory 'orgx-diff))))

;;;###autoload
(cl-defun orgx-diff-plan-create (file &key description id (reuse t) metadata)
  "Derive a `hitl-plan' in the `orgx-diff' domain from editing-plan FILE.
DESCRIPTION, ID, and METADATA populate the created plan.  Skips done
headings and headings without `diff-apply' blocks.  If any task headings
lack CUSTOM_ID/ID, offers `orgx-fill-custom-ids' interactively or
signals `user-error'.  When REUSE is non-nil (default), returns an
existing in-progress plan for FILE instead of creating a duplicate."
  (interactive
   (list (read-file-name "Editing-plan note: " nil nil t (buffer-file-name))))
  (let* ((abs (file-truename (expand-file-name file)))
         (existing (when reuse (orgx-diff-find-active-plan abs))))
    (if existing
        existing
      (let ((collected (orgx-diff-plan-collect abs)))
        (when-let* ((missing (plist-get collected :missing-ids)))
          (if (and (not noninteractive)
                   (not (hitl-plan-restricted-p))
                   (yes-or-no-p
                    (format "%d heading(s) lack CUSTOM_ID; fill them with prefix \"task-\"? "
                            (length missing))))
              (progn
                (with-current-buffer (orgx-diff--safe-find-file-noselect abs)
                  (orgx-fill-custom-ids :only-todo t :prefix "task-")
                  (when (buffer-modified-p) (save-buffer)))
                (setq collected (orgx-diff-plan-collect abs)))
            (user-error "Headings in %s lack identities (%s); run `orgx-fill-custom-ids'"
                        (file-name-nondirectory abs)
                        (mapconcat (lambda (m) (plist-get m :title))
                                   missing ", "))))
        (let ((targets (mapcar #'orgx-diff--target-from-step
                               (plist-get collected :steps))))
          (unless targets
            (user-error "No open headings with diff-apply blocks in %s"
                        (file-name-nondirectory abs)))
          (hitl-plan-create
           :domain 'orgx-diff
           :directory orgx-diff-plan-directory
           :scope (list :file abs)
           :targets targets
           :ops (list '(apply))
           :description (or description
                            (format "Diff review: %s" (file-name-nondirectory abs)))
           :metadata metadata
           :id id))))))

(defun orgx-diff-block-status-in-file (file match-prop match-val &optional block-index)
  "Dry-run `diff-apply' blocks for heading MATCH-PROP=MATCH-VAL in FILE.
Optional BLOCK-INDEX restricts to one 0-based block.  Runs read-only
without creating visiting buffers and returns a structured status plist."
  (let ((note-dir (file-name-directory file))
        (blocks nil))
    (orgx-diff--call-with-target
     file t
     (lambda (info)
       (when (plist-get info :temporary)
         (delay-mode-hooks (org-mode)))
       (let ((hmark (orgx--entry-target match-prop match-val)))
         (unwind-protect
             (save-excursion
               (goto-char hmark)
               (let ((default-directory note-dir))
                 (setq blocks (orgx-diff--collect-blocks-in-heading))))
           (set-marker hmark nil)))))
    (when (and block-index
               (or (not (integerp block-index))
                   (< block-index 0)
                   (>= block-index (length blocks))))
      (user-error "Block index %S out of range (heading has %d block(s))"
                  block-index (length blocks)))
    (let* ((selected (if block-index (list (nth block-index blocks)) blocks))
           (default-directory note-dir)
           (block-results
            (mapcar
             (lambda (blk)
               (let* ((params (cons (cons :dry-run "yes")
                                    (assq-delete-all :dry-run
                                                     (copy-sequence (plist-get blk :params)))))
                      (out (orgx-diff--run (plist-get blk :body) params nil nil)))
                 (list :index (plist-get blk :index)
                       :clean (plist-get out :clean)
                       :results (plist-get out :results))))
             selected)))
      (list :file file
            :match_property match-prop
            :match_value match-val
            :blocks block-results))))

(cl-defun orgx-diff-create-block-in-file
    (file match-prop match-val target-file &key old-text new-text diff dir)
  "Insert a `diff-apply' block under heading MATCH-PROP=MATCH-VAL in FILE.
TARGET-FILE is the diff target; supply either DIFF or OLD-TEXT and
NEW-TEXT, plus optional DIR root.  Never modifies TARGET-FILE."
  (let* ((note-dir (file-name-directory file))
         (root-dir (when dir
                     (unless (stringp dir) (user-error "`dir' must be a string"))
                     (expand-file-name dir note-dir)))
         (diff-body (cond
                     ((and (stringp diff) (not (string-empty-p diff)))
                      (orgx-diff-parse diff)
                      (orgx-diff--normalize-hunks diff))
                     ((and (stringp old-text) (stringp new-text))
                      (orgx-diff-make-diff target-file old-text new-text))
                     (t (user-error "Provide either `diff' or both `old_text' and `new_text'"))))
         (block-str (orgx-diff-format-block diff-body target-file note-dir root-dir)))
    (orgx-entry-update-in-file
     file match-prop match-val
     (lambda (pos)
       (orgx--entry-append-text block-str pos t)
       (list :target_file target-file :inserted t)))))

(provide 'orgx-diff)
;;; orgx-diff.el ends here
