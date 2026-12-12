;;; orgx-capture-shell.el --- Non-modal capture shell and REPL for Org mode -*- lexical-binding: t; -*-

;; Author: tychoish <tychoish@tychoish.com>
;; URL: https://github.com/tychoish/orgx
;; Keywords: org, capture, convenience, comm

;;; Commentary:
;; A non-modal comint REPL and capture shell for Org mode.
;; Provides continuous, rapid logging into Org headings without interrupting
;; window configurations or entering modal capture buffers.
;;
;; Features:
;; - Comint-based REPL with customizable prompt and completion
;; - Cascading target resolution via `orgx-capture-shell-target-directory-alist'
;; - Dedicated bottom popup window (15 lines) with toggle command
;; - Slash commands (/target, /template, /form, /denote, /undo, /recent, /help)
;; - Capture form: end a line with `orgx-capture-shell-form-trigger' or press
;;   C-RET to be prompted for title, template, target and body
;; - Undo stack for rolling back captured entries

;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'crm)
(require 'pcomplete)
(require 'annotated-completing-read)
(require 'button)
(require 'seq)
(require 'subr-x)
(require 'map)
(require 'org)
(require 'transient)

(defvar org-capture-templates)
(defvar org-capture-initial)
(defvar org-directory)
(defvar org-tag-alist)
(defvar org-tags-history)
(defvar org-time-was-given)
(defvar org-end-time-was-given)

(defcustom orgx-capture-shell-submitted-input-style 'bold
  "How submitted capture-shell input appears in the transcript.
Applies to future submissions; editable input and output keep their faces."
  :type '(radio (const :tag "Bold" bold)
                (const :tag "Dim" dim)
                (const :tag "Italic" italic)
                (const :tag "Plain" plain))
  :group 'orgx-capture-shell)

(declare-function denote-directory-files "denote")
(declare-function denote-retrieve-filename-title "denote")
(declare-function org-capture "org-capture" (&optional goto keys))
(declare-function org-datetree-find-date-create "org-datetree" (d &optional keep-restriction))
(declare-function calendar-current-date "calendar" (&optional offset))
(declare-function cape-dabbrev "cape")
(declare-function cape-dict "cape")
(declare-function cape-file "cape")
(declare-function tempel-complete "tempel")
(declare-function flyspell-mode "flyspell")
(declare-function corfu-mode "corfu")

(defgroup orgx-capture-shell nil
  "Continuous capture shell and REPL for Org mode."
  :group 'orgx
  :prefix "orgx-capture-shell-")

(defcustom orgx-capture-shell-buffer-name "*orgx-capture-shell*"
  "Name of the orgx capture shell buffer."
  :type 'string
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-default-file "agentic.org"
  "Default target Org file when no directory-specific target matches."
  :type 'string
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-default-headline "Tasks"
  "Default target headline within the target file."
  :type 'string
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-target-directory-alist nil
  "Alist mapping directory path patterns to default (FILE . HEADLINE) targets.
Each entry is of the form (DIRECTORY-PATTERN . (FILE . HEADLINE)) or
\(DIRECTORY-PATTERN . FILE).
When capturing, if `default-directory' matches DIRECTORY-PATTERN,
that file and headline are used as the default target."
  :type '(alist :key-type (choice string regexp)
                :value-type (choice (cons string string) string))
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-popup-height 15
  "Height in lines for the bottom popup window."
  :type 'integer
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-window-rule t
  "When non-nil, automatically register `display-buffer' rule for bottom popup."
  :type 'boolean
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-form-trigger ";"
  "String that, when ending a line of input, opens the capture form.
The trigger is stripped and the rest of the line becomes the initial title.
Set to nil to disable; \\`C-RET' always opens the form."
  :type '(choice (const :tag "Disabled" nil) string)
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-form-style 'prompt
  "How the capture form collects values.
`prompt' asks for each field in the minibuffer; `transient' opens a
transient menu with editable fields."
  :type '(choice (const prompt) (const transient))
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-headline-separator "/"
  "Separator for nested outline paths in a target headline (e.g. \"Projects/Tasks\")."
  :type 'string
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-prepend 'follow
  "Where new entries go within the target section.
`follow' uses the `:prepend' setting of the matching `org-capture-templates'
entry (see `orgx-capture-shell--resolve-prepend'); t always inserts at the top
of the section, before its first child; nil appends.  Either way an entry
never lands after a trailing child tagged with `org-archive-tag'."
  :type '(choice (const :tag "Follow the capture template" follow)
                 (const :tag "Always prepend" t)
                 (const :tag "Always append" nil))
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-sync-target-on-template t
  "Non-nil means track the target file of the activated capture template.
When non-nil, activating a template with a concrete target file
automatically updates `orgx-capture-shell-current-file' and
`orgx-capture-shell-current-headline'."
  :type 'boolean
  :group 'orgx-capture-shell)

(defconst orgx-capture-shell-templates '(task note journal plain)
  "Recognized capture templates.")

(defconst orgx-capture-shell--prompt-regexp
  (rx bol (in "●✓✗") " [" (*? nonl) "] ❯ ")
  "Regexp matching the shell prompt.")

;;; State variables (buffer-local)

(defvar-local orgx-capture-shell-current-file nil
  "Current target Org file for this shell buffer.")

(defvar-local orgx-capture-shell-current-headline nil
  "Current target headline within `orgx-capture-shell-current-file'.")

(defvar-local orgx-capture-shell-current-template 'task
  "Current active template: a built-in symbol (`task', `note', `journal', `plain')
or an `org-capture-templates' key string (e.g. \"tq\", \"tt\", \"atq\").")

(defcustom orgx-capture-shell-undo-ring-max 50
  "Maximum number of captured items to retain in `orgx-capture-shell-undo-ring'."
  :type 'integer
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-show-welcome nil
  "When non-nil, display welcome banner when initializing `orgx-capture-shell'."
  :type 'boolean
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-hide-slash-commands nil
  "When non-nil, hide slash command completion and disallow execution.
Users can access commands via `orgx-capture-shell-transient'
or `orgx-capture-shell-command-menu'."
  :type 'boolean
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-enable-flyspell t
  "When non-nil, enable `flyspell-mode' in `orgx-capture-shell-mode'."
  :type 'boolean
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-enable-corfu t
  "When non-nil, enable `corfu-mode' in `orgx-capture-shell-mode'."
  :type 'boolean
  :group 'orgx-capture-shell)

(defcustom orgx-capture-shell-enable-abbrev t
  "When non-nil, enable `abbrev-mode' in `orgx-capture-shell-mode'."
  :type 'boolean
  :group 'orgx-capture-shell)

(defvar orgx-capture-shell-undo-ring nil
  "List of recently captured items: ((FILE POSITION TEXT MARKER)...).
Buffer-local in `orgx-capture-shell-mode' buffers.")

;;; Target resolution cascade

(defun orgx-capture-shell--resolve-target (&optional dir)
  "Resolve the default (FILE . HEADLINE) target for DIR or `default-directory'."
  (let* ((target-dir (file-name-as-directory (expand-file-name (or dir default-directory))))
         (matched nil))
    (seq-do
     (lambda (entry)
       (when (and (not matched)
                  (let ((pat (car entry)))
                    (if (string-prefix-p "^" pat)
                        (string-match-p pat target-dir)
                      (string-prefix-p (expand-file-name pat) target-dir))))
         (setq matched (cdr entry))))
     orgx-capture-shell-target-directory-alist)
    (cond
     ((consp matched)
      (cons (expand-file-name (car matched)) (cdr matched)))
     ((stringp matched)
      (let* ((file (expand-file-name matched))
             (tpl (orgx-capture-shell--find-template-for-file file)))
        (cons file (if tpl
                       (orgx-capture-shell--target-headline (nth 3 tpl))
                     orgx-capture-shell-default-headline))))
     (t
      (let* ((base-file (if (boundp 'org-directory)
                            (expand-file-name orgx-capture-shell-default-file org-directory)
                          (expand-file-name orgx-capture-shell-default-file)))
             (tpl (orgx-capture-shell--find-template-for-file base-file)))
        (cons base-file (if tpl
                            (orgx-capture-shell--target-headline (nth 3 tpl))
                          orgx-capture-shell-default-headline)))))))

(defun orgx-capture-shell--set-target (file &optional headline keep-headline)
  "Set target FILE and optional HEADLINE, updating `default-directory'.
If KEEP-HEADLINE is non-nil and HEADLINE is nil, keep the existing headline."
  (when file
    (let* ((exp (expand-file-name file))
           (dir (file-name-directory exp)))
      (setq orgx-capture-shell-current-file exp)
      (unless (and keep-headline (null headline))
        (setq orgx-capture-shell-current-headline
              (and headline (not (string-empty-p (string-trim headline))) headline)))
      (when (and dir (file-directory-p dir))
        (setq default-directory (file-name-as-directory dir))))))

(defun orgx-capture-shell--buffers ()
  "Return all live `orgx-capture-shell-mode' buffers in MRU order."
  (seq-filter (lambda (buf)
                (and (not (string-prefix-p " " (buffer-name buf)))
                     (with-current-buffer buf
                       (derived-mode-p 'orgx-capture-shell-mode))))
              (buffer-list)))

(defun orgx-capture-shell--find-buffer ()
  "Return the active capture shell buffer, if any.
Prefers the current buffer when it is a capture shell, then an
already-visible capture shell buffer, then the most recent live shell."
  (if (derived-mode-p 'orgx-capture-shell-mode)
      (current-buffer)
    (let ((shells (orgx-capture-shell--buffers)))
      (or (seq-find #'get-buffer-window shells)
          (seq-find (lambda (buf) (get-buffer-window buf t)) shells)
          (car shells)))))

(defun orgx-capture-shell--buffer-display-name ()
  "Return a descriptive buffer name for the current capture shell."
  (let ((file-part (if orgx-capture-shell-current-file
                       (file-name-nondirectory orgx-capture-shell-current-file)
                     "none"))
        (tpl-part (if (symbolp orgx-capture-shell-current-template)
                      (symbol-name orgx-capture-shell-current-template)
                    orgx-capture-shell-current-template))
        (hl orgx-capture-shell-current-headline))
    (format "%s [%s · %s]%s"
            orgx-capture-shell-buffer-name
            file-part
            tpl-part
            (if (and hl (not (string-empty-p hl)))
                (format " (%s)" hl)
              ""))))

(defun orgx-capture-shell--rename-buffer ()
  "Update the shell buffer name to show its current target and template."
  (when (derived-mode-p 'orgx-capture-shell-mode)
    (rename-buffer (orgx-capture-shell--buffer-display-name) t)))

;;; Popup window management

(declare-function popper-popup-p "popper" (buffer))

(defun orgx-capture-shell--display-below-other (buffer _alist)
  "Display BUFFER below the other window when it shows an agenda or popup.
Only split when the frame has exactly two side-by-side ordinary windows."
  (let* ((windows (window-list nil 'no-minibuffer))
         (selected (selected-window))
         (other (and (= (length windows) 2)
                     (seq-find (lambda (window) (not (eq window selected))) windows))))
    (when (and other
               (/= (car (window-edges other)) (car (window-edges selected)))
               (or (with-current-buffer (window-buffer other)
                     (derived-mode-p 'org-agenda-mode))
                   (and (fboundp 'popper-popup-p)
                        (popper-popup-p (window-buffer other))))
               (let ((split-height-threshold 0))
                 (window-splittable-p other)))
      (let ((window (split-window
                     other (- (min orgx-capture-shell-popup-height
                                   (- (window-total-height other) window-min-height)))
                     'below)))
        (set-window-buffer window buffer)
        window))))

(defun orgx-capture-shell--display-split (buffer _alist)
  "Display BUFFER in a new split or non-shell window."
  (let ((selected (selected-window))
        (split-height-threshold 12)
        (split-width-threshold 60))
    (or (and (not (window-parameter selected 'window-side))
             (when-let* ((win (or (split-window-sensibly selected)
                                  (and (window-splittable-p selected)
                                       (split-window selected)))))
               (set-window-buffer win buffer)
               win))
        (when-let* ((other (seq-find
                            (lambda (win)
                              (and (not (eq win selected))
                                   (with-current-buffer (window-buffer win)
                                     (not (derived-mode-p 'orgx-capture-shell-mode)))))
                            (window-list nil 'no-minibuffer))))
          (let ((win (or (and (not (window-parameter other 'window-side))
                              (or (split-window-sensibly other)
                                  (and (window-splittable-p other)
                                       (split-window other))))
                         other)))
            (set-window-buffer win buffer)
            win)))))

(defun orgx-capture-shell--display-buffer (buf &optional mode)
  "Display shell buffer BUF according to MODE.
MODE is `popup', `same-window', or `split'."
  (pcase mode
    ('same-window
     (let ((display-buffer-overriding-action
            '((display-buffer-same-window) (inhibit-same-window . nil))))
       (pop-to-buffer buf)))
    ('split
     (let ((display-buffer-overriding-action
            '((display-buffer-reuse-window
               orgx-capture-shell--display-split
               display-buffer-same-window)
              (inhibit-same-window . nil))))
       (pop-to-buffer buf)))
    (_ (pop-to-buffer buf))))

(defun orgx-capture-shell-register-window-rule ()
  "Register the 15-line bottom popup rule in `display-buffer-alist'."
  (interactive)
  (let ((rule `(,(regexp-quote orgx-capture-shell-buffer-name)
                (display-buffer-reuse-window orgx-capture-shell--display-below-other
                 display-buffer-at-bottom)
                (window-height . ,orgx-capture-shell-popup-height)
                (reusable-frames . visible))))
    (setq display-buffer-alist
          (cons rule (seq-remove (lambda (entry) (equal (car entry) (car rule)))
                                 display-buffer-alist)))))


;;; Core capture engine

(defconst orgx-capture-shell--heading-line-regexp "\\`\\(\\*+\\) "
  "Regexp matching an Org heading line, capturing the stars.")

(defun orgx-capture-shell--find-template (key-or-sym)
  "Return the `org-capture-templates' entry matching KEY-OR-SYM, or nil."
  (when (and key-or-sym (boundp 'org-capture-templates))
    (let ((key (if (symbolp key-or-sym) (symbol-name key-or-sym) key-or-sym)))
      (seq-find (lambda (entry)
                  (and (consp entry) (>= (length entry) 5)
                       (string-equal (car entry) key)))
                org-capture-templates))))

(defun orgx-capture-shell--template-keys ()
  "Return a list of all known template key strings and symbols."
  (let ((keys (mapcar #'symbol-name orgx-capture-shell-templates)))
    (when (boundp 'org-capture-templates)
      (dolist (tpl org-capture-templates)
        (when (and (consp tpl) (>= (length tpl) 5) (stringp (car tpl)))
          (push (car tpl) keys))))
    (nreverse (delete-dups keys))))

(defun orgx-capture-shell--available-templates ()
  "Return an alist of available templates for selection.
Each element is of the form: (LABEL VALUE ANNOTATION GROUP)."
  (let* ((prefix-map (and (boundp 'org-capture-templates)
                          (map-into
                           (seq-map (lambda (it) (cons (nth 0 it) (nth 1 it)))
                                    (seq-filter (lambda (it) (<= (length it) 4))
                                                org-capture-templates))
                           '(hash-table :test equal))))
         items)
    (dolist (sym orgx-capture-shell-templates)
      (let ((name (symbol-name sym)))
        (push (list name
                    sym
                    (format "[builtin] Generic %s template" name)
                    "Generic")
              items)))
    (when (boundp 'org-capture-templates)
      (dolist (tpl (seq-filter (lambda (it) (< 4 (length it))) org-capture-templates))
        (let* ((key-char (nth 0 tpl))
               (description (nth 1 tpl))
               (target (nth 3 tpl))
               (target-loc (and (consp target) (cadr target)))
               (target-file (if (stringp target-loc) (file-name-nondirectory target-loc) ""))
               (content (nth 4 tpl))
               (raw (if (stringp content) (string-replace "\n" " " content) ""))
               (preview (if (> (length raw) 32) (concat (substring raw 0 29) "...") raw))
               (group (cond
                       ((not (string-empty-p target-file)) target-file)
                       ((and prefix-map (map-elt prefix-map (substring key-char 0 1))))
                       (t "Other")))
               (label (format "%s (%s)" description key-char)))
          (push (list label
                      key-char
                      (format "[%s] <%s> '%s'" key-char target-file preview)
                      group)
                items))))
    (nreverse items)))

(defun orgx-capture-shell--escaped-percent-p (str pos)
  "Return non-nil if the `%' at POS in STR is escaped by an odd run of `%'."
  (let ((count 0)
        (idx (1- pos)))
    (while (and (>= idx 0) (eq (aref str idx) ?%))
      (setq count (1+ count))
      (setq idx (1- idx)))
    (cl-oddp count)))

(defun orgx-capture-shell--read-prompt-value (spec)
  "Read a value for interactive template prompt SPEC.
SPEC follows `org-capture' syntax: `Prompt' or
`Prompt|default|opt1|opt2...'."
  (let* ((items (split-string (or spec "") "|"))
         (raw-label (nth 0 items))
         (label (if (and raw-label (not (string-empty-p raw-label)))
                    raw-label
                  "Enter string"))
         (raw-def (nth 1 items))
         (default (and raw-def (not (string-empty-p raw-def)) raw-def))
         (rest (nthcdr 2 items))
         (prompt (format-prompt label default)))
    (if rest
        (let ((choices (if default
                           (delete-dups (cons default rest))
                         rest)))
          (completing-read prompt choices nil nil nil nil default))
      (read-string prompt nil nil default))))

(defun orgx-capture-shell--read-property (spec)
  "Read property value for SPEC and format as `:PROP: value'.
Returns `(RAW-VALUE . FORMATTED)'."
  (let* ((prop (string-trim (or (car (split-string (or spec "") "|")) "")))
         (val (orgx-capture-shell--read-prompt-value spec))
         (formatted (if (string-empty-p val)
                        (format ":%s:" prop)
                      (format ":%s: %s" prop val))))
    (cons val formatted)))

(defun orgx-capture-shell--read-tags (global-p &optional file prompt)
  "Prompt for Org tags and return `:tag1:tag2:' or empty string.
When GLOBAL-P is non-nil, include tags from `org-agenda-files'; otherwise
include tags from FILE when readable.  Optional PROMPT overrides `Tags'."
  (let* ((files (cond
                 (global-p (seq-filter #'file-exists-p (org-agenda-files)))
                 ((and file (file-exists-p file)) (list file))
                 (t nil)))
         (file-tags (when files
                      (mapcar #'car (org-global-tags-completion-table files))))
         (alist-tags (seq-filter #'stringp
                                 (mapcar #'car-safe
                                         (bound-and-true-p org-tag-alist))))
         (table (delete-dups (delq nil (append file-tags alist-tags))))
         (label (if (and prompt (not (string-empty-p prompt)))
                    (concat prompt ": ")
                  "Tags: "))
         (crm-separator "[ \t]*[:,][ \t]*")
         (chosen (completing-read-multiple
                  label table nil nil nil 'org-tags-history))
         (tags (seq-remove #'string-empty-p (mapcar #'string-trim chosen))))
    (if tags (format ":%s:" (string-join tags ":")) "")))

(defun orgx-capture-shell--read-timestamp (key &optional prompt)
  "Read an Org timestamp for KEY (\"t\", \"T\", \"u\", or \"U\").
Optional PROMPT is passed to `org-read-date'."
  (let* ((with-time (member key '("T" "U")))
         (inactive (member key '("u" "U")))
         (org-time-was-given nil)
         (org-end-time-was-given nil)
         (raw (org-read-date with-time t nil prompt))
         (time (if (stringp raw) (org-time-string-to-time raw) raw))
         (include-time (or with-time org-time-was-given
                           (and (stringp raw)
                                (string-match-p "[0-9]+:[0-9]+" raw)))))
    (format-time-string (org-time-stamp-format include-time inactive) time)))

(defun orgx-capture-shell--replace-backrefs (str answers &optional starred)
  "Replace `%\\N' (or `%\\*N' when STARRED) in STR from ANSWERS."
  (let ((re (if starred "%\\\\\\*\\([1-9][0-9]*\\)" "%\\\\\\([1-9][0-9]*\\)"))
        (pos 0)
        (res str))
    (while (string-match re res pos)
      (let ((beg (match-beginning 0))
            (end (match-end 0))
            (idx (1- (string-to-number (match-string 1 res)))))
        (if (orgx-capture-shell--escaped-percent-p res beg)
            (setq pos end)
          (let ((val (or (nth idx answers) "")))
            (setq res (replace-match val t t res))
            (setq pos (+ beg (length val)))))))
    res))

(defun orgx-capture-shell--expand-interactive-prompts
    (str &optional title consume-title file)
  "Expand interactive `%^...' escapes and `%\\N' backreferences in STR.
When CONSUME-TITLE is non-nil and TITLE is nonempty, the first plain
`%^{Prompt}' without options receives TITLE without prompting.  FILE is
used for local tag completion in `%^g'.
Returns `(EXPANDED . TITLE-CONSUMED-P)'."
  (let ((re "%\\^\\(?:{\\([^}]*\\)}\\)?\\([gGptTuU]\\)?")
        (pos 0)
        (res str)
        (title-consumed nil)
        (strings nil)
        (strings-all nil))
    (while (string-match re res pos)
      (let ((beg (match-beginning 0))
            (end (match-end 0))
            (spec (match-string 1 res))
            (key (match-string 2 res)))
        (if (orgx-capture-shell--escaped-percent-p res beg)
            (setq pos end)
          (let ((rep ""))
            (pcase key
              ((or "g" "G")
               (let ((tags (orgx-capture-shell--read-tags
                            (equal key "G") file spec))
                     (pre-colon (and (> beg 0) (eq (aref res (1- beg)) ?:)))
                     (post-colon (and (< end (length res))
                                      (eq (aref res end) ?:))))
                 (push tags strings-all)
                 (cond
                  ((not (string-empty-p tags))
                   (setq rep (substring tags
                                        (if pre-colon 1 0)
                                        (- (length tags) (if post-colon 1 0)))))
                  ((and pre-colon post-colon)
                   (setq beg (1- beg))
                   (setq end (1+ end))
                   (setq rep "")))))
              ("p"
               (let ((pair (orgx-capture-shell--read-property spec)))
                 (push (car pair) strings-all)
                 (setq rep (cdr pair))))
              ((or "t" "T" "u" "U")
               (setq rep (orgx-capture-shell--read-timestamp key spec))
               (push rep strings-all))
              (_
               (let ((val
                      (if (and consume-title (not title-consumed)
                               (stringp title) (not (string-empty-p title))
                               (not (and spec (string-search "|" spec))))
                          (progn
                            (setq title-consumed t)
                            title)
                        (orgx-capture-shell--read-prompt-value spec))))
                 (push val strings)
                 (push val strings-all)
                 (setq rep val))))
            (setq res (concat (substring res 0 beg) rep (substring res end)))
            (setq pos (+ beg (length rep)))))))
    (setq res (orgx-capture-shell--replace-backrefs res (nreverse strings)))
    (setq res (orgx-capture-shell--replace-backrefs res (nreverse strings-all) t))
    (cons res title-consumed)))

(defun orgx-capture-shell--interpolate-template (template-str text &optional file)
  "Interpolate TEXT into Org capture TEMPLATE-STR.
Optional FILE supplies tag completion context for `%^g' prompts."
  (let* ((res template-str)
         (trimmed (string-trim text))
         (parts (split-string trimmed "\n"))
         (title (car parts))
         (body (when (cdr parts)
                 (string-trim-right (string-join (cdr parts) "\n"))))
         (has-i (string-match-p "%i" res))
         (has-read-title (string-match-p "%(orgx-capture--read-title)" res))
         (has-cursor (string-match-p "%\\?" res))
         (title-inserted (or has-read-title has-cursor)))
    ;; 1. Expand %<FORMAT> and non-interactive timestamp macros
    (while (string-match "%<\\([^>]+\\)>" res)
      (let ((fmt (match-string 1 res)))
        (setq res (replace-match (format-time-string fmt) t t res))))
    (setq res (replace-regexp-in-string "%T" (lambda (_) (format-time-string "<%Y-%m-%d %a %H:%M>")) res t t))
    (setq res (replace-regexp-in-string "%t" (lambda (_) (format-time-string "<%Y-%m-%d %a>")) res t t))
    (setq res (replace-regexp-in-string "%U" (lambda (_) (format-time-string "[%Y-%m-%d %a %H:%M]")) res t t))
    (setq res (replace-regexp-in-string "%u" (lambda (_) (format-time-string "[%Y-%m-%d %a]")) res t t))
    ;; 2. Expand link and kill-ring placeholders
    (let ((link (if (bound-and-true-p org-stored-links)
                    (let ((latest (car org-stored-links)))
                      (if (cadr latest)
                          (format "[[%s][%s]]" (car latest) (cadr latest))
                        (format "[[%s]]" (car latest))))
                  "")))
      (setq res (replace-regexp-in-string "%(orgx-capture--get-link)" (lambda (_) link) res t t))
      (setq res (replace-regexp-in-string "%(orgx-capture--prompt-link)" (lambda (_) link) res t t))
      (setq res (replace-regexp-in-string "%a" (lambda (_) link) res t t)))
    (setq res (replace-regexp-in-string "%x" "" res t t))
    (setq res (replace-regexp-in-string "%c" (lambda (_) (or (and (fboundp 'current-kill) (ignore-errors (current-kill 0 t))) "")) res t t))
    ;; 3. Expand interactive %^... prompts and %\1..%\9 backreferences
    (let ((expanded (orgx-capture-shell--expand-interactive-prompts
                     res title (not title-inserted)
                     (or file orgx-capture-shell-current-file))))
      (setq res (car expanded))
      (when (cdr expanded)
        (setq title-inserted t)))
    ;; 4. Place title and body into explicit slots (or append)
    (when has-read-title
      (setq res (replace-regexp-in-string "%(orgx-capture--read-title)" (lambda (_) title) res t t)))
    (if has-cursor
        (setq res (replace-regexp-in-string
                   "%\\?" (if has-read-title "" (lambda (_) title)) res t t))
      (unless (or title-inserted (string-empty-p title))
        (setq res (concat res " " title))))
    (setq res (replace-regexp-in-string "%i" (lambda (_) (or body "")) res t t))
    ;; 5. Clean up and append body when template lacked %i
    (setq res (string-trim-right res))
    (if (and body (not has-i) (not (string-empty-p body)))
        (concat res "\n" body)
      res)))

(defun orgx-capture-shell--format-entry (text template &optional file)
  "Format capture TEXT according to TEMPLATE (symbol or key string).
When FILE is provided and TEMPLATE is not an explicit key, uses the
matching `org-capture-templates' entry targeting FILE when available."
  (let ((trimmed (string-trim text)))
    (if (string-match-p orgx-capture-shell--heading-line-regexp trimmed)
        trimmed
      (if-let* ((entry (or (orgx-capture-shell--find-template template)
                           (and file (not (eq template 'plain))
                                (orgx-capture-shell--find-template-for-file
                                 file template)))))
          (let ((template-body (nth 4 entry)))
            (cond
             ((stringp template-body)
              (orgx-capture-shell--interpolate-template
               template-body trimmed file))
             ((functionp template-body)
              (funcall template-body))
             (t
              (format "* %s" trimmed))))
        (pcase template
          ('task
           (format "* TODO %s" trimmed))
          ('journal
           (let* ((parts (split-string trimmed "\n"))
                  (title (car parts))
                  (body (cdr parts)))
             (concat (format "* %s <%s>" title
                             (format-time-string "%Y-%m-%d %H:%M"))
                     (if body (concat "\n" (string-join body "\n")) ""))))
          (_
           (format "* %s" trimmed)))))))

(defun orgx-capture-shell--relevel (text level)
  "Shift the headings in TEXT so the shallowest one is at LEVEL."
  (let* ((lines (split-string text "\n"))
         (shallowest (cl-loop for l in lines
                              when (string-match orgx-capture-shell--heading-line-regexp l)
                              minimize (length (match-string 1 l)))))
    (if (or (null shallowest) (= shallowest level))
        text
      (let ((delta (- level shallowest)))
        (mapconcat
         (lambda (l)
           (if (string-match orgx-capture-shell--heading-line-regexp l)
               (concat (make-string (max 1 (+ (length (match-string 1 l)) delta)) ?*)
                       (substring l (match-end 1)))
             l))
         lines "\n")))))

(defun orgx-capture-shell--headline-path (headline)
  "Split HEADLINE into a list of outline path segments."
  (and headline
       (split-string headline (regexp-quote orgx-capture-shell-headline-separator)
                     t "[ \t]+")))

(defconst orgx-capture-shell--template-kinds
  '((task . "tasks") (note . "notes") (journal . "journal"))
  "Map shell templates to the kind word starting capture template descriptions.")

(defconst orgx-capture-shell--builtin-prepend
  '((task . t) (note . t) (journal . nil) (plain . t))
  "Prepend defaults per shell template, mirroring `orgx-capture'.")

(defun orgx-capture-shell--template-file-p (tpl file)
  "Return non-nil if the capture template TPL targets FILE."
  (let ((target (nth 3 tpl))
        (org-dir (and (boundp 'org-directory) org-directory)))
    (and file (consp target) (stringp (nth 1 target))
         (let ((target-path (expand-file-name (nth 1 target) org-dir)))
           (or (string-equal target-path (expand-file-name file org-dir))
               (string-equal target-path (expand-file-name file)))))))

(defun orgx-capture-shell--target-headline (target)
  "Extract the headline path from an `org-capture' TARGET specification.
Returns nil for whole-file targets such as `(file \"foo.org\")'."
  (when (consp target)
    (pcase (car target)
      ('file nil)
      ('file+headline (nth 2 target))
      ('file+olp (string-join (nthcdr 2 target)
                              orgx-capture-shell-headline-separator))
      ('file+olp+datetree
       (when-let* ((olp (nthcdr 2 target)))
         (string-join olp orgx-capture-shell-headline-separator)))
      (_ nil))))

(defun orgx-capture-shell--find-template-for-file (file &optional template)
  "Find an `org-capture-templates' entry targeting FILE for TEMPLATE.
TEMPLATE defaults to `orgx-capture-shell-current-template' (or `task')."
  (when (and file (boundp 'org-capture-templates))
    (let* ((tpl (or template orgx-capture-shell-current-template 'task))
           (exact (orgx-capture-shell--find-template tpl)))
      (cond
       ((and exact (orgx-capture-shell--template-file-p exact file))
        exact)
       ((eq tpl 'plain)
        nil)
       (t
        (let* ((kind-sym
                (cond
                 ((symbolp tpl) tpl)
                 ((and (stringp tpl)
                       (memq (intern-soft tpl) orgx-capture-shell-templates))
                  (intern-soft tpl))
                 (exact
                  (let ((desc (downcase (or (nth 1 exact) ""))))
                    (cond
                     ((string-prefix-p "journal" desc) 'journal)
                     ((string-prefix-p "notes" desc) 'note)
                     (t 'task))))
                 (t 'task)))
               (kind-word (alist-get kind-sym orgx-capture-shell--template-kinds))
               (file-entries
                (seq-filter (lambda (c)
                              (and (consp c) (>= (length c) 5)
                                   (orgx-capture-shell--template-file-p c file)))
                            org-capture-templates))
               (prefixed
                (and kind-word
                     (seq-filter (lambda (c)
                                   (and (stringp (nth 1 c))
                                        (string-prefix-p kind-word (downcase (nth 1 c)))))
                                 file-entries)))
               (candidates
                (or prefixed
                    (pcase kind-sym
                      ('journal
                       (seq-filter (lambda (c)
                                     (or (eq (car-safe (nth 3 c)) 'file+olp+datetree)
                                         (string-match-p "journal" (downcase (or (nth 1 c) "")))))
                                   file-entries))
                      ('note
                       (seq-filter (lambda (c)
                                     (string-match-p "\\b\\(?:notes?\\|inbox\\)\\b"
                                                     (downcase (or (nth 1 c) ""))))
                                   file-entries))
                      ('task
                       (seq-filter (lambda (c)
                                     (let ((desc (downcase (or (nth 1 c) ""))))
                                       (and (eq (nth 2 c) 'entry)
                                            (not (eq (car-safe (nth 3 c)) 'file+olp+datetree))
                                            (not (string-prefix-p "journal" desc))
                                            (not (string-prefix-p "notes" desc)))))
                                   file-entries))
                      (_ nil))))
               (clean-p
                (lambda (c)
                  (and (stringp (nth 4 c))
                       (not (string-match-p
                             "%[cxa]\\|orgx-capture--\\(?:get\\|prompt\\)-link"
                             (nth 4 c)))))))
          (or (seq-find (lambda (c)
                          (and (funcall clean-p c)
                               (let ((desc (downcase (or (nth 1 c) ""))))
                                 (or (string-search "quick" desc)
                                     (string-search "<today>" desc)))))
                        candidates)
              (seq-find clean-p candidates)
              (car candidates))))))))

(defun orgx-capture-shell--resolve-prepend (template &optional file)
  "Return non-nil if entries for shell TEMPLATE should be prepended.
Follows `orgx-capture-shell-prepend'.  In `follow' mode the `:prepend' of
the `org-capture-templates' entry of the same kind is used, preferring one
whose target is FILE; absent one, the builtin default for TEMPLATE."
  (if (not (eq orgx-capture-shell-prepend 'follow))
      orgx-capture-shell-prepend
    (if-let* ((exact (orgx-capture-shell--find-template template)))
        (let ((plist (nthcdr 5 exact)))
          (if (plist-member plist :prepend)
              (and (plist-get plist :prepend) t)
            t))
      (if-let* ((file-tpl (and file
                               (orgx-capture-shell--find-template-for-file
                                file template))))
          (and (plist-get (nthcdr 5 file-tpl) :prepend) t)
        (let* ((kind (alist-get template orgx-capture-shell--template-kinds))
               (tpl (and kind (boundp 'org-capture-templates)
                         (seq-find (lambda (c)
                                     (and (consp c) (>= (length c) 5)
                                          (stringp (nth 1 c))
                                          (string-prefix-p kind (nth 1 c))))
                                   org-capture-templates))))
          (if tpl
              (and (plist-get (nthcdr 5 tpl) :prepend) t)
            (alist-get template orgx-capture-shell--builtin-prepend t)))))))

(defun orgx-capture-shell--insertion-point (parent level end &optional prepend)
  "Return where a new child of the section at LEVEL belongs.
PARENT is the position of the section's heading, or nil for the whole
buffer; END is the end of the section.  With PREPEND the position is before
the first child; otherwise at the end, skipping trailing children tagged
`org-archive-tag'."
  (save-excursion
    (let ((child-level (1+ level))
          (start (if parent
                     (progn (goto-char parent) (forward-line 1) (point))
                   (point-min)))
          children)
      (goto-char start)
      (if prepend
          (let ((continue (if (org-at-heading-p) t (outline-next-heading))))
            (if (and continue (< (point) end))
                (point)
              end))
        (let ((continue (if (org-at-heading-p) t (outline-next-heading))))
          (while (and continue (< (point) end))
            (when (= (org-current-level) child-level)
              (push (cons (point)
                          (and (member org-archive-tag (org-get-tags nil t)) t))
                    children))
            (setq continue (outline-next-heading))))
        (let ((pos end))
          (while (and children (cdar children))
            (setq pos (caar children))
            (pop children))
          pos)))))

(defun orgx-capture-shell--locate (headline &optional prepend datetree)
  "Find, creating as needed, the insertion point for entries under HEADLINE.
HEADLINE is an outline path; each segment is searched among the
descendants of the previous one.  Missing segments are created with the
correct nesting.  When DATETREE is non-nil, locate or create today's
date-tree entry under HEADLINE (or at top level when nil).  Returns
\(LEVEL . POSITION) where LEVEL is the level of the parent heading (0 at
top level) and POSITION is where the entry goes, per
`orgx-capture-shell--insertion-point' and PREPEND.
Must be called with the buffer widened."
  (let ((level 0)
        (beg (point-min))
        (end (point-max)))
    (seq-do
     (lambda (seg)
       (let ((found nil))
         (goto-char beg)
         (let ((continue (if (org-at-heading-p)
                             t
                           (outline-next-heading))))
           (while (and (not found) continue (< (point) end))
             (when (and (> (org-current-level) level)
                        (string-equal (org-get-heading t t t t) seg))
               (setq found (point)))
             (setq continue (outline-next-heading))))
         (if found
             (progn
               (goto-char found)
               (setq level (org-current-level))
               (setq beg found)
               (org-end-of-subtree t t)
               (setq end (point)))
           (goto-char end)
           (unless (bolp) (insert "\n"))
           (setq beg (point))
           (insert (make-string (1+ level) ?*) " " seg "\n")
           (setq level (1+ level))
           (setq end (point)))))
     (orgx-capture-shell--headline-path headline))
    (when datetree
      (require 'org-datetree)
      (require 'calendar)
      (if (> level 0)
          (progn
            (goto-char beg)
            (org-datetree-find-date-create (calendar-current-date) 'subtree-at-point))
        (org-datetree-find-date-create (calendar-current-date)))
      (setq beg (point))
      (setq level (org-current-level))
      (save-excursion
        (org-end-of-subtree t t)
        (setq end (point))))
    (cons level (orgx-capture-shell--insertion-point
                 (and (> level 0) beg) level end prepend))))

(defun orgx-capture-shell--insert-entry (file headline entry-text &optional prepend datetree)
  "Insert ENTRY-TEXT under HEADLINE in FILE, at the top if PREPEND.
HEADLINE may be a nested outline path.  When DATETREE is non-nil,
file into today's date tree under HEADLINE.  Headings in ENTRY-TEXT
are re-leveled to be children of the target.  Returns a record
\(FILE POS TEXT MARKER) for the calling buffer's undo ring."
  (let* ((origin (current-buffer))
         (expanded (expand-file-name file))
         (dir (file-name-directory expanded)))
    (when (and dir (not (file-directory-p dir)))
      (make-directory dir t))
    (let ((buf (or (get-file-buffer expanded)
                   (find-file-noselect expanded t))))
      (with-current-buffer buf
        (unless (derived-mode-p 'org-mode)
          (org-mode))
        (let ((rec (save-excursion
                     (org-with-wide-buffer
                      (let* ((ctx (orgx-capture-shell--locate headline prepend datetree))
                             (text (orgx-capture-shell--relevel entry-text (1+ (car ctx)))))
                        (goto-char (cdr ctx))
                        (unless (bolp) (insert "\n"))
                        (let ((pos (point)))
                          (insert text "\n")
                          (save-buffer)
                          (list expanded pos text (copy-marker pos t))))))))
          (with-current-buffer origin
            (push rec orgx-capture-shell-undo-ring)
            (when (> (length orgx-capture-shell-undo-ring) orgx-capture-shell-undo-ring-max)
              (setq orgx-capture-shell-undo-ring
                    (seq-take orgx-capture-shell-undo-ring orgx-capture-shell-undo-ring-max))))
          rec)))))

(defun orgx-capture-shell--buffer-headline-paths ()
  "Return outline paths of all headings in the current buffer."
  (org-with-wide-buffer
   (org-map-entries
    (lambda ()
      (mapconcat #'identity (org-get-outline-path t)
                 orgx-capture-shell-headline-separator)))))

(defun orgx-capture-shell--headline-paths (file)
  "Return outline paths of the headings in FILE, or nil if it doesn't exist."
  (when (and file (file-exists-p file))
    (if-let* ((buf (get-file-buffer (expand-file-name file))))
        (with-current-buffer buf (orgx-capture-shell--buffer-headline-paths))
      (with-temp-buffer
        (insert-file-contents file)
        (delay-mode-hooks (org-mode))
        (orgx-capture-shell--buffer-headline-paths)))))

(defvar orgx-capture-shell--status nil
  "Dynamically bound status of the current shell input, when processing one.")

(cl-defun orgx-capture-shell--capture (text &key (template orgx-capture-shell-current-template)
                                            (file orgx-capture-shell-current-file)
                                            (headline orgx-capture-shell-current-headline)
                                            body)
  "Capture TEXT (plus optional BODY) using TEMPLATE under HEADLINE in FILE.
Missing FILE falls back to the resolved default target.  Returns a
description string."
  (unless file
    (let ((res (orgx-capture-shell--resolve-target)))
      (setq file (car res))
      (when (or (null headline) (string-empty-p headline))
        (setq headline (cdr res)))))
  (let* ((matched-tpl (or (orgx-capture-shell--find-template template)
                          (and (not (eq template 'plain))
                               (orgx-capture-shell--find-template-for-file
                                file template))))
         (target (nth 3 matched-tpl))
         (datetree (and (consp target)
                        (eq (car target) 'file+olp+datetree)
                        (equal headline (orgx-capture-shell--target-headline target))))
         (entry (orgx-capture-shell--format-entry text template file))
         (entry (if (and body (not (string-empty-p (string-trim body))))
                    (concat entry "\n" (string-trim-right body))
                  entry)))
    (orgx-capture-shell--insert-entry
     file headline entry (orgx-capture-shell--resolve-prepend template file) datetree)
    (when orgx-capture-shell--status
      (setq orgx-capture-shell--status 'success))
    (let* ((trimmed (string-trim entry))
           (first-line (car (split-string trimmed "\n" t)))
           (preview (cond
                     ((> (length first-line) 60)
                      (concat (substring first-line 0 57) "..."))
                     ((string-match-p "\n" trimmed)
                      (concat first-line "..."))
                     (t first-line))))
      (format "Captured -> [%s%s] %s"
              (file-name-nondirectory file)
              (if (and headline (not (string-empty-p headline)))
                  (format ":%s" headline)
                "")
              preview))))

(defun orgx-capture-shell--undo-last ()
  "Undo the most recently captured entry from `orgx-capture-shell-undo-ring'."
  (interactive)
  (if-let* ((rec (pop orgx-capture-shell-undo-ring)))
      (let* ((file (nth 0 rec))
             (pos (nth 1 rec))
             (text (nth 2 rec))
             (buf (or (get-file-buffer file)
                      (find-file-noselect file t))))
        (with-current-buffer buf
          (save-excursion
            (org-with-wide-buffer
             (goto-char (min pos (point-max)))
             ;; Search forward/backward around pos for text
             (let ((len (+ (length text) 1)))
               (if (search-forward text (+ (point) (* len 2)) t)
                   (delete-region (match-beginning 0) (min (point-max) (+ (match-end 0) 1)))
                 (goto-char (max (point-min) (- pos (* len 2))))
                 (when (search-forward text (+ pos len) t)
                   (delete-region (match-beginning 0) (min (point-max) (+ (match-end 0) 1))))))
             (save-buffer))))
        (format "Undid capture: \"%s\" from %s" (string-trim text) (file-name-nondirectory file)))
    "Undo ring is empty."))

;;; Capture form

(defvar orgx-capture-shell--force-form nil
  "When non-nil, the input sender treats the current input as a form request.")

(defvar orgx-capture-shell--form-origin nil
  "Shell buffer that opened the current transient capture form, if any.")

(defvar orgx-capture-shell--form-prompt-marker nil
  "Marker at the end of the prompt associated with the transient form.")

(defvar orgx-capture-shell--form nil
  "Plist of values (:title :body :template :file :headline) for the transient form.")

(defun orgx-capture-shell--form-defaults ()
  "Return a plist (:file :headline :template) of defaults for a capture form.
Values come from the shell buffer when it exists, else from target resolution."
  (let ((read-defaults
         (lambda ()
           (if orgx-capture-shell-current-file
               (list :file orgx-capture-shell-current-file
                     :headline orgx-capture-shell-current-headline
                     :template orgx-capture-shell-current-template)
             (let ((res (orgx-capture-shell--resolve-target)))
               (list :file (car res)
                     :headline (cdr res)
                     :template orgx-capture-shell-current-template))))))
    (if-let* ((buf (orgx-capture-shell--find-buffer)))
        (with-current-buffer buf (funcall read-defaults))
      (funcall read-defaults))))

(defun orgx-capture-shell--read-template (default)
  "Prompt for a template, offering DEFAULT (a symbol or string)."
  (let* ((available (orgx-capture-shell--available-templates))
         (default-str (cond
                       ((symbolp default) (symbol-name default))
                       ((stringp default) default)
                       (t "task")))
         (choice-table (make-hash-table :test #'equal))
         (candidates nil)
         (group-table (make-hash-table :test #'equal)))
    (dolist (item available)
      (let ((label (nth 0 item))
            (val (nth 1 item))
            (ann (nth 2 item))
            (grp (nth 3 item)))
        (setf (map-elt choice-table label) val)
        (let ((raw (if (symbolp val) (symbol-name val) val)))
          (unless (map-elt choice-table raw)
            (setf (map-elt choice-table raw) val)))
        (push (cons label ann) candidates)
        (setf (map-elt group-table label) grp)))
    (setq candidates (nreverse candidates))
    (let ((chosen
           (if (fboundp 'annotated-completing-read)
               (annotated-completing-read
                candidates
                :prompt "Template: "
                :require-match nil
                :default default-str
                :group-name (lambda (cand) (map-elt group-table cand "")))
             (completing-read (format "Template (default %s): " default-str)
                              candidates
                              nil nil nil nil default-str))))
      (or (map-elt choice-table chosen)
          (map-elt choice-table (string-trim chosen))
          (intern-soft chosen)
          chosen))))

(defun orgx-capture-shell--read-file (default)
  "Prompt for a target file, offering DEFAULT."
  (expand-file-name
   (read-file-name "Target file: " nil default nil (and default (abbreviate-file-name default)))))

(defun orgx-capture-shell--read-headline (file default)
  "Prompt for a headline path in FILE, offering DEFAULT."
  (completing-read "Headline (path, empty for top): "
                   (orgx-capture-shell--headline-paths file)
                   nil nil default))

(defun orgx-capture-shell--form-read (initial defaults)
  "Prompt for each form field, starting with title INITIAL, using DEFAULTS.
Returns a form plist, or nil when the title is empty."
  (let ((title (string-trim (read-string "Title: " initial))))
    (unless (string-empty-p title)
      (let* ((template (orgx-capture-shell--read-template (plist-get defaults :template)))
             (file (orgx-capture-shell--read-file (plist-get defaults :file)))
             (headline (orgx-capture-shell--read-headline file (plist-get defaults :headline)))
             (body (read-string "Body (optional): ")))
        (list :title title :template template :file file
              :headline headline :body body)))))

(defun orgx-capture-shell--form-commit (form)
  "Capture the values in FORM and return a description string."
  (let ((title (string-trim (or (plist-get form :title) ""))))
    (if (string-empty-p title)
        "Capture cancelled (empty title)."
      (orgx-capture-shell--capture title
                                   :template (plist-get form :template)
                                   :file (plist-get form :file)
                                   :headline (plist-get form :headline)
                                   :body (plist-get form :body)))))

(defun orgx-capture-shell--run-form (&optional initial)
  "Collect a capture form seeded with title INITIAL.
Uses `orgx-capture-shell-form-style'.
Returns a message string."
  (let ((defaults (orgx-capture-shell--form-defaults)))
    (pcase orgx-capture-shell-form-style
      ('transient
       (setq orgx-capture-shell--form-origin
             (and (derived-mode-p 'orgx-capture-shell-mode) (current-buffer)))
       (setq orgx-capture-shell--form (plist-put (copy-sequence defaults) :title (or initial "")))
       (with-suppressed-warnings ((interactive-only orgx-capture-shell-form-transient))
         (orgx-capture-shell-form-transient))
       "Capture form opened.")
      (_
       (condition-case nil
           (if-let* ((form (orgx-capture-shell--form-read (or initial "") defaults)))
               (orgx-capture-shell--form-commit form)
             "Capture cancelled (empty title).")
         (quit "Capture cancelled."))))))

;;;###autoload
(defun orgx-capture-shell-form (&optional initial)
  "Capture a task via the form, seeded with title INITIAL."
  (interactive)
  (message "%s" (orgx-capture-shell--run-form initial)))

(defun orgx-capture-shell-form-set-title ()
  "Set the title in the transient capture form."
  (interactive)
  (setq orgx-capture-shell--form
        (plist-put orgx-capture-shell--form :title
                   (read-string "Title: " (plist-get orgx-capture-shell--form :title)))))

(defun orgx-capture-shell-form-set-body ()
  "Set the body in the transient capture form."
  (interactive)
  (setq orgx-capture-shell--form
        (plist-put orgx-capture-shell--form :body
                   (read-string "Body: " (plist-get orgx-capture-shell--form :body)))))

(defun orgx-capture-shell-form-set-template ()
  "Set the template in the transient capture form."
  (interactive)
  (setq orgx-capture-shell--form
        (plist-put orgx-capture-shell--form :template
                   (orgx-capture-shell--read-template
                    (plist-get orgx-capture-shell--form :template)))))

(defun orgx-capture-shell-form-set-file ()
  "Set the target file in the transient capture form."
  (interactive)
  (setq orgx-capture-shell--form
        (plist-put orgx-capture-shell--form :file
                   (orgx-capture-shell--read-file
                    (plist-get orgx-capture-shell--form :file)))))

(defun orgx-capture-shell-form-set-headline ()
  "Set the target headline in the transient capture form."
  (interactive)
  (setq orgx-capture-shell--form
        (plist-put orgx-capture-shell--form :headline
                   (orgx-capture-shell--read-headline
                    (plist-get orgx-capture-shell--form :file)
                    (plist-get orgx-capture-shell--form :headline)))))

(defun orgx-capture-shell-form-commit ()
  "Capture the transient form's values and update its shell prompt."
  (interactive)
  (let ((orgx-capture-shell--status 'ready)
        (origin orgx-capture-shell--form-origin))
    (unwind-protect
        (condition-case err
            (message "%s"
                     (with-current-buffer (if (buffer-live-p origin) origin (current-buffer))
                       (orgx-capture-shell--form-commit orgx-capture-shell--form)))
          (error
           (setq orgx-capture-shell--status 'error)
           (message "%s" (error-message-string err))))
      (when (and (buffer-live-p origin)
                 (markerp orgx-capture-shell--form-prompt-marker)
                 (eq (marker-buffer orgx-capture-shell--form-prompt-marker) origin))
        (with-current-buffer origin
          (save-excursion
            (goto-char orgx-capture-shell--form-prompt-marker)
            (let ((inhibit-field-text-motion t))
              (beginning-of-line))
            (when (and (looking-at orgx-capture-shell--prompt-regexp)
                       (= (match-end 0) orgx-capture-shell--form-prompt-marker))
              (let ((inhibit-read-only t))
                (delete-region (point) (1+ (point)))
                (insert (substring (orgx-capture-shell--prompt-string
                                    orgx-capture-shell--status) 0 1)))))))
      (setq orgx-capture-shell--form nil)
      (setq orgx-capture-shell--form-origin nil)
      (when (markerp orgx-capture-shell--form-prompt-marker)
        (set-marker orgx-capture-shell--form-prompt-marker nil))
      (setq orgx-capture-shell--form-prompt-marker nil))))

(defun orgx-capture-shell--form-field (key label)
  "Return a description function showing LABEL and the form value at KEY."
  (lambda ()
    (let ((v (plist-get orgx-capture-shell--form key)))
      (format "%s: %s" label
              (propertize (format "%s" (if (member v '(nil "")) "-" v))
                          'face 'transient-value)))))

(transient-define-prefix orgx-capture-shell-form-transient ()
  "Transient capture form."
  ["Capture form"
   ("t" orgx-capture-shell-form-set-title :transient t
    :description (lambda () (funcall (orgx-capture-shell--form-field :title "Title"))))
   ("b" orgx-capture-shell-form-set-body :transient t
    :description (lambda () (funcall (orgx-capture-shell--form-field :body "Body"))))
   ("m" orgx-capture-shell-form-set-template :transient t
    :description (lambda () (funcall (orgx-capture-shell--form-field :template "Template"))))
   ("f" orgx-capture-shell-form-set-file :transient t
    :description (lambda () (funcall (orgx-capture-shell--form-field :file "File"))))
   ("h" orgx-capture-shell-form-set-headline :transient t
    :description (lambda () (funcall (orgx-capture-shell--form-field :headline "Headline"))))]
  ["Finish"
   ("c" "Capture" orgx-capture-shell-form-commit)
   ("q" "Cancel" transient-quit-one)])

;;; Recent captures

(defun orgx-capture-shell--visit-recent (button)
  "Visit the captured entry described by BUTTON."
  (let* ((record (button-get button 'orgx-capture-record))
         (marker (nth 3 record))
         (text (nth 2 record))
         (buffer (find-file-noselect (nth 0 record)))
         (position
          (with-current-buffer buffer
            (save-restriction
              (widen)
              (save-excursion
                (cond
                 ((and (markerp marker) (eq (marker-buffer marker) buffer))
                  (goto-char marker)
                  (unless (looking-at-p (regexp-quote text))
                    (user-error "Capture no longer found in %s" (nth 0 record)))
                  (point))
                 ((progn (goto-char (point-min)) (search-forward text nil t))
                  (match-beginning 0))
                 (t (user-error "Capture no longer found in %s" (nth 0 record)))))))))
    (pop-to-buffer buffer)
    (unless (<= (point-min) position (point-max))
      (widen))
    (goto-char position)
    (when (derived-mode-p 'org-mode)
      (org-fold-show-context))))

(defun orgx-capture-shell--recent-list ()
  "Return the recent captures as clickable buttons.
Multi-line entries display only their first line with an ellipsis."
  (let ((ring orgx-capture-shell-undo-ring))
    (with-temp-buffer
      (seq-do
       (lambda (record)
         (let* ((raw-text (string-trim (nth 2 record)))
                (first-line (car (split-string raw-text "\n" t)))
                (display-text (if (string-match-p "\n" raw-text)
                                  (format "%s..." first-line)
                                first-line)))
           (insert "- ")
           (insert-text-button
            (format "[%s] %s" (file-name-nondirectory (nth 0 record))
                    display-text)
            'action #'orgx-capture-shell--visit-recent
            'follow-link t 'orgx-capture-record record)
           (insert "\n")))
       ring)
      (string-trim-right (buffer-string)))))

;;; Slash command dispatcher

(defun orgx-capture-shell--prompt-string (&optional status)
  "Return the target and template prompt for STATUS.
STATUS is `ready', `success', or `error'; it defaults to `ready'."
  (let* ((indicator (pcase status
                      ('success (propertize "✓" 'face 'success))
                      ('error (propertize "✗" 'face 'error))
                      (_ (propertize "●" 'face 'font-lock-keyword-face))))
         (file-name (if orgx-capture-shell-current-file
                        (file-name-nondirectory orgx-capture-shell-current-file)
                      "none"))
         (headline orgx-capture-shell-current-headline)
         (prompt (format "%s [%s%s · %s] ❯ " indicator file-name
                         (if (and headline (not (string-empty-p headline)))
                             (format " : %s" headline)
                           "")
                         (if (symbolp orgx-capture-shell-current-template)
                             (symbol-name orgx-capture-shell-current-template)
                           orgx-capture-shell-current-template))))
    (propertize prompt
                'read-only t
                'front-sticky '(read-only)
                'rear-nonsticky '(read-only face))))

(defun orgx-capture-shell--parse-target-spec (args)
  "Parse target spec ARGS of the form `FILE[:HEADLINE]'.
Returns a plist (:error MSG) or (:file EXP :has-headline BOOL :headline H)."
  (let* ((colon (string-search ":" args))
         (f (string-trim (if colon (substring args 0 colon) args)))
         (h (and colon (string-trim (substring args (1+ colon)))))
         (exp (and (not (string-empty-p f)) (expand-file-name f))))
    (cond
     ((string-empty-p f)
      '(:error "Error: Target file cannot be empty"))
     ((not (file-exists-p exp))
      `(:error ,(format "Error: Target file does not exist: %s" f)))
     ((file-directory-p exp)
      `(:error ,(format "Error: Target cannot be a directory: %s" f)))
     ((not (string-suffix-p ".org" exp))
      `(:error ,(format "Error: Target file must be an Org file (.org): %s" f)))
     (t
      (list :file exp :has-headline (and colon t)
            :headline (and h (not (string-empty-p h)) h))))))

(defun orgx-capture-shell--execute-slash-command (cmd-line)
  "Execute a slash command CMD-LINE (e.g. \"/target foo.org:Tasks\")."
  (if orgx-capture-shell-hide-slash-commands
      (progn
        (when orgx-capture-shell--status (setq orgx-capture-shell--status 'error))
        "Slash commands are disabled (use transient menu 'C-c m' or command menu 'C-c C-o').")
    (let* ((parts (split-string (string-remove-prefix "/" cmd-line) "[ \t]+" t))
           (verb (downcase (or (car parts) "")))
           (args (string-join (cdr parts) " ")))
      (pcase verb
      ((or "target" "t")
       (if (string-empty-p (string-trim args))
           (format "Current target: %s [%s]"
                   (or orgx-capture-shell-current-file "none")
                   (or orgx-capture-shell-current-headline "none"))
         (let ((spec (orgx-capture-shell--parse-target-spec args)))
           (if-let* ((err (plist-get spec :error)))
               (progn
                 (when orgx-capture-shell--status
                   (setq orgx-capture-shell--status 'error))
                 err)
             (let* ((exp (plist-get spec :file))
                    (headline
                     (if (plist-get spec :has-headline)
                         (plist-get spec :headline)
                       (if-let* ((tpl (orgx-capture-shell--find-template-for-file exp)))
                           (orgx-capture-shell--target-headline (nth 3 tpl))
                         orgx-capture-shell-current-headline))))
               (orgx-capture-shell--set-target exp headline)
               (format "Target set to %s [%s]"
                       (file-name-nondirectory orgx-capture-shell-current-file)
                       (or orgx-capture-shell-current-headline "none")))))))
      ("new"
       (if (string-empty-p (string-trim args))
           (let ((buf (orgx-capture-shell-new)))
             (format "Opened new capture shell: %s" (buffer-name buf)))
         (let ((spec (orgx-capture-shell--parse-target-spec args)))
           (if-let* ((err (plist-get spec :error)))
               (progn
                 (when orgx-capture-shell--status
                   (setq orgx-capture-shell--status 'error))
                 err)
             (let ((buf (orgx-capture-shell-new
                         :file (plist-get spec :file)
                         :headline (if (plist-get spec :has-headline)
                                       (or (plist-get spec :headline) "")
                                     nil))))
               (format "Opened new capture shell: %s" (buffer-name buf)))))))
      ((or "switch" "shells")
       (let ((trimmed (string-trim args)))
         (if (string-empty-p trimmed)
             (let ((buf (call-interactively #'orgx-capture-shell-switch)))
               (format "Switched to capture shell: %s" (buffer-name buf)))
           (if-let* ((target (seq-find
                              (lambda (buf)
                                (string-search trimmed (buffer-name buf)))
                              (orgx-capture-shell--buffers))))
               (progn
                 (orgx-capture-shell-switch target)
                 (format "Switched to capture shell: %s" (buffer-name target)))
             (when orgx-capture-shell--status
               (setq orgx-capture-shell--status 'error))
             (format "No capture shell matching: %s" trimmed)))))
      ((or "template" "tpl")
       (let ((trimmed (string-trim args)))
         (if (string-empty-p trimmed)
             (format "Current template: %s" orgx-capture-shell-current-template)
           (condition-case nil
               (progn
                 (orgx-capture-shell-set-template trimmed)
                 (format "Template switched to: %s" orgx-capture-shell-current-template))
             (user-error
              (when orgx-capture-shell--status
                (setq orgx-capture-shell--status 'error))
              (format "Unknown template: %s (choose %s)"
                      trimmed
                      (string-join (orgx-capture-shell--template-keys) ", ")))))))
      ("form"
       (orgx-capture-shell--run-form args))
      ((or "escape" "capture")
       (orgx-capture-shell--launch-org-capture (string-trim args))
       "[escaped to org-capture]")
      ("denote"
       (if (fboundp 'denote-directory-files)
           (let* ((files (denote-directory-files))
                  (choice (completing-read "Select denote note: "
                                           (mapcar #'file-name-nondirectory files)
                                           nil t)))
             (when-let* ((full (seq-find (lambda (f) (string-equal (file-name-nondirectory f) choice)) files)))
               (orgx-capture-shell--set-target full nil)
               (format "Target set to denote note: %s" choice)))
         (when orgx-capture-shell--status
           (setq orgx-capture-shell--status 'error))
         "Denote is not available."))
      ("undo"
       (unless orgx-capture-shell-undo-ring
         (when orgx-capture-shell--status
           (setq orgx-capture-shell--status 'error)))
       (orgx-capture-shell--undo-last))
      ((or "recent" "list")
       (if orgx-capture-shell-undo-ring
           (orgx-capture-shell--recent-list)
         "No recent captures."))
      ("clear"
       (comint-clear-buffer)
       "")
      ((or "help" "h" "?")
       (mapconcat #'identity
                  '("Available slash commands:"
                    "  /target [file[:headline]]  - Switch capture target file and headline"
                    "  /template [task|note|journal|plain] - Switch capture formatting template"
                    "  /new [file[:headline]]     - Open a new independent capture shell"
                    "  /switch [name], /shells   - Switch between open capture shells"
                    "  /escape [text], /capture  - Hand off input to standard org-capture"
                    "  /form [title]             - Capture via a form (also: end a line with the form trigger, or C-RET)"
                    "  /denote                   - Pick a denote note as capture target"
                    "  /undo                     - Undo the most recently captured item"
                    "  /recent, /list            - Display recently captured items"
                    "  /clear                    - Clear the shell buffer"
                    "  /help                     - Display this help message")
                  "\n"))
      (_
       (when orgx-capture-shell--status
         (setq orgx-capture-shell--status 'error))
       (format "Unknown command: /%s (type /help for available commands)" verb))))))

;;; Comint input filter and handler

(defun orgx-capture-shell--form-triggered-p (input)
  "Return non-nil when INPUT ends with a single `orgx-capture-shell-form-trigger'.
A doubled trigger is an escape: it captures INPUT with one trigger removed."
  (and orgx-capture-shell-form-trigger
       (not (string-empty-p orgx-capture-shell-form-trigger))
       (string-suffix-p orgx-capture-shell-form-trigger input)
       (not (string-suffix-p (concat orgx-capture-shell-form-trigger
                                     orgx-capture-shell-form-trigger)
                             input))))

(defun orgx-capture-shell--unescape-trigger (input)
  "Drop one trigger from INPUT if it ends with a doubled trigger."
  (let ((trigger orgx-capture-shell-form-trigger))
    (if (and trigger (not (string-empty-p trigger))
             (string-suffix-p (concat trigger trigger) input))
        (string-remove-suffix trigger input)
      input)))

(defun orgx-capture-shell--submitted-input-face ()
  "Return the face for submitted capture-shell input, or nil for plain."
  (pcase orgx-capture-shell-submitted-input-style
    ('bold 'bold)
    ('italic 'italic)
    ('dim 'shadow)))

(defun orgx-capture-shell-input-sender (proc input)
  "Send and process INPUT from the comint prompt via PROC.
A semicolon followed by body text separates the title from the body.
Use \\`C-j' to insert a literal newline before submitting with RET."
  (when (and (eq (marker-buffer comint-last-input-start) (current-buffer))
             (eq (marker-buffer comint-last-input-end) (current-buffer))
             (< comint-last-input-start comint-last-input-end))
    (with-silent-modifications
      (put-text-property
       comint-last-input-start
       (- comint-last-input-end (if comint-input-sender-no-newline 0 1))
       'font-lock-face
       (orgx-capture-shell--submitted-input-face))))
  (let* ((shell-buf (process-buffer proc))
         (trimmed (string-trim input))
         (force orgx-capture-shell--force-form)
         (orgx-capture-shell--status 'ready)
         (previous-form orgx-capture-shell--form)
         (msg
          (condition-case err
              (cond
               ((and (not orgx-capture-shell-hide-slash-commands)
                     (string-match
                      "\\`/\\(?:escape\\|capture\\)\\(?:[ \t]+\\(.*\\)\\)?\\'"
                      trimmed))
                (let ((text (string-trim (or (match-string 1 trimmed) "")))
                      (tpl orgx-capture-shell-current-template))
                  (when (buffer-live-p shell-buf)
                    (with-current-buffer shell-buf
                      (orgx-capture-shell--rename-buffer)
                      (comint-output-filter
                       proc
                       (concat "[escaped to org-capture]\n"
                               (orgx-capture-shell--prompt-string 'ready)))))
                  (orgx-capture-shell--launch-org-capture text tpl)
                  :escaped))
               ((string-prefix-p "/" trimmed)
                (if orgx-capture-shell-hide-slash-commands
                    (progn
                      (when orgx-capture-shell--status
                        (setq orgx-capture-shell--status 'error))
                      "Slash commands are disabled (use transient menu 'C-c m' or command menu 'C-c C-o').")
                  (orgx-capture-shell--execute-slash-command trimmed)))
               ((or force (and (not (string-empty-p trimmed))
                               (orgx-capture-shell--form-triggered-p trimmed)))
		(orgx-capture-shell--run-form
		 (string-trim (string-remove-suffix
                               (or orgx-capture-shell-form-trigger "") trimmed))))
               ((not (string-empty-p trimmed))
		(unless orgx-capture-shell-current-file
		  (let ((res (orgx-capture-shell--resolve-target)))
                    (orgx-capture-shell--set-target (car res) (cdr res))))
		(orgx-capture-shell--capture
		 (let ((text (orgx-capture-shell--unescape-trigger trimmed)))
		   (if (string-match ";[ \t]*\\([^\n]+\\)" text)
                       (concat (substring text 0 (match-beginning 0)) "\n"
                               (substring text (match-beginning 1)))
                     text)))))
            (quit
             (setq orgx-capture-shell--status 'ready)
             "Capture cancelled.")
            (error
             (setq orgx-capture-shell--status 'error)
             (error-message-string err)))))
    (when (and (not (eq msg :escaped)) (buffer-live-p shell-buf))
      (with-current-buffer shell-buf
        (orgx-capture-shell--rename-buffer)
        (when (and msg (not (string-empty-p msg)))
          (comint-output-filter proc (concat msg "\n")))
        (comint-output-filter proc (orgx-capture-shell--prompt-string orgx-capture-shell--status))
        (when (and (eq orgx-capture-shell--form-origin (current-buffer))
                   (not (eq previous-form orgx-capture-shell--form)))
          (setq orgx-capture-shell--form-prompt-marker (copy-marker (process-mark proc))))))))

(defun orgx-capture-shell-send-form ()
  "Send the current input to the capture form, regardless of the trigger."
  (interactive)
  (let ((orgx-capture-shell--force-form t))
    (comint-send-input)))

;;; Completion at point

(defconst orgx-capture-shell-commands
  '("/target" "/template" "/new" "/switch" "/shells"
    "/escape" "/capture" "/form" "/denote" "/undo" "/recent" "/list"
    "/clear" "/help")
  "List of recognized slash commands in `orgx-capture-shell'.")

(defun orgx-capture-shell--input-start ()
  "Return the buffer position where user input begins on the current line."
  (save-excursion
    (beginning-of-line)
    (if (looking-at orgx-capture-shell--prompt-regexp)
        (match-end 0)
      (point))))

(defun orgx-capture-shell-completion-at-point ()
  "Completion at point function for `orgx-capture-shell' slash commands.
Completes command names, `/template' names, `/switch' shells, and
`/target' or `/new' files and headlines."
  (unless orgx-capture-shell-hide-slash-commands
    (let* ((start (orgx-capture-shell--input-start))
           (line (buffer-substring-no-properties start (point))))
      (cond
       ((string-match "\\`/\\S-*\\'" line)
        (list start (point) orgx-capture-shell-commands :exclusive 'no))
       ((string-match "\\`/\\(?:template\\|tpl\\)[ \t]+\\(\\S-*\\)\\'" line)
        (list (+ start (match-beginning 1)) (point)
              (orgx-capture-shell--template-keys)
              :exclusive 'no))
       ((string-match "\\`/\\(?:switch\\|shells\\)[ \t]+\\(.*\\)\\'" line)
        (list (+ start (match-beginning 1)) (point)
              (mapcar #'buffer-name (orgx-capture-shell--buffers))
              :exclusive 'no))
       ((string-match "\\`/\\(?:target\\|t\\|new\\)[ \t]+\\(.*\\)\\'" line)
        (let* ((arg (match-string 1 line))
               (arg-start (+ start (match-beginning 1)))
               (colon (string-search ":" arg)))
          (if colon
              (list (+ arg-start colon 1) (point)
                    (orgx-capture-shell--headline-paths
                     (expand-file-name (substring arg 0 colon)))
                    :exclusive 'no)
            (list arg-start (point) #'completion-file-name-table
                  :exclusive 'no))))))))

(defvar-local orgx-capture-shell--completion-buffer nil
  "Private Org buffer used to provide Org completions.")

(defvar-local orgx-capture-shell--completion-context-cache nil
  "Cached target file context for Org completion.")

(defun orgx-capture-shell--completion-context (file source)
  "Return Org completion variables for FILE, optionally visited in SOURCE."
  (let* ((attributes (and file (not source) (file-attributes file)))
         (key (list file source (and source (buffer-chars-modified-tick source))
                    (and attributes (file-attribute-modification-time attributes))
                    (and attributes (file-attribute-size attributes)))))
    (unless (equal key (car orgx-capture-shell--completion-context-cache))
      (let ((vars '(org-todo-keywords-1 org-todo-regexp org-current-tag-alist
                    org-link-abbrev-alist-local org-file-tags)))
        (setq orgx-capture-shell--completion-context-cache
              (cons key
                    (if (and source (with-current-buffer source (derived-mode-p 'org-mode)))
                        (seq-map (lambda (var) (cons var (buffer-local-value var source))) vars)
                      (with-temp-buffer
                        (when file
                          (setq default-directory (file-name-directory file))
                          (if source
                              (insert-buffer-substring source)
                            (when (file-readable-p file) (insert-file-contents file))))
                        (delay-mode-hooks (org-mode))
                        (seq-map (lambda (var) (cons var (symbol-value var))) vars)))))))
    (cdr orgx-capture-shell--completion-context-cache)))

(defun orgx-capture-shell--kill-completion-buffer ()
  "Kill the private completion buffer along with its shell."
  (when (buffer-live-p orgx-capture-shell--completion-buffer)
    (kill-buffer orgx-capture-shell--completion-buffer)))

(defun orgx-capture-shell-org-completion-at-point ()
  "Complete Org syntax in the current input using Org's completion table."
  (when-let* ((process (get-buffer-process (current-buffer)))
              (start (marker-position (process-mark process)))
              ((>= (point) start)))
    (let ((input (buffer-substring-no-properties start (point-max)))
          (offset (- (point) start))
          (target orgx-capture-shell-current-file)
          (directory default-directory)
          (source (and orgx-capture-shell-current-file
                       (get-file-buffer orgx-capture-shell-current-file))))
      (unless (buffer-live-p orgx-capture-shell--completion-buffer)
        (setq orgx-capture-shell--completion-buffer
              (generate-new-buffer " *orgx-capture-completion*"))
        (with-current-buffer orgx-capture-shell--completion-buffer
          (delay-mode-hooks (org-mode))))
      (let ((shadow orgx-capture-shell--completion-buffer)
            (context (orgx-capture-shell--completion-context target source)))
        (with-current-buffer shadow
          (setq-local default-directory
                      (if target (file-name-directory target) directory))
          (seq-do (lambda (entry)
                    (set (make-local-variable (car entry)) (cdr entry)))
                  context)
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert input))
          (goto-char (+ (point-min) offset))
          (when-let* ((completion
                       (or (pcomplete-completions-at-point)
                           (save-excursion
                             (when (re-search-backward "\\[\\[file:\\([^]]*\\)\\="
                                                       (line-beginning-position) t)
                               (list (match-beginning 1) (match-end 1)
                                     #'completion-file-name-table))))))
            (let ((table (nth 2 completion))
                  (props (copy-sequence (nthcdr 3 completion)))
                  (generation (buffer-chars-modified-tick))
                  (termination pcomplete-termination-string))
              (seq-do
               (lambda (property)
                 (when-let* ((fn (plist-get props property)))
                   (setq props
                         (plist-put props property
                                    (lambda (&rest args)
                                      (with-current-buffer shadow
                                        (apply fn args)))))))
               '(:predicate :annotation-function :company-docsig :company-kind))
              (when-let* ((exit (plist-get props :exit-function)))
                (setq props
                      (plist-put props :exit-function
                                 (lambda (string status)
                                   (let ((pcomplete-termination-string termination))
                                     (funcall exit string status))))))
              (setq props (plist-put props :exclusive 'no))
              (append
               (list (+ start (1- (nth 0 completion)))
                     (+ start (1- (nth 1 completion)))
                     (lambda (string predicate action)
                       (when (and (buffer-live-p shadow)
                                  (= generation (buffer-chars-modified-tick shadow)))
                         (with-current-buffer shadow
                           (complete-with-action action table string predicate)))))
               props))))))))

;;; Major Mode Definition

(declare-function annotated-completing-read "annotated-completing-read")

(defvar orgx-capture-shell--escape-initial-text nil
  "In-progress shell text passed to `org-capture' on escape.")

(defun orgx-capture-shell--seed-org-capture ()
  "Insert escaped shell text into a new `org-capture' buffer if absent."
  (when (and orgx-capture-shell--escape-initial-text
             (not (string-empty-p orgx-capture-shell--escape-initial-text)))
    (let ((text orgx-capture-shell--escape-initial-text))
      (setq orgx-capture-shell--escape-initial-text nil)
      (unless (save-excursion
                (goto-char (point-min))
                (search-forward text nil t))
        (insert text)))))

(defun orgx-capture-shell--launch-org-capture (&optional initial-text template)
  "Invoke standard `org-capture' with optional INITIAL-TEXT and TEMPLATE.
If TEMPLATE matches a string key in `org-capture-templates', dispatch
directly to that key; otherwise open standard `org-capture' selection."
  (let* ((tpl (or template orgx-capture-shell-current-template))
         (key (and (stringp tpl)
                   (orgx-capture-shell--find-template tpl)
                   tpl))
         (text (and (stringp initial-text)
                    (not (string-empty-p (string-trim initial-text)))
                    (string-trim initial-text)))
         (org-capture-initial text)
         (orgx-capture-shell--escape-initial-text text))
    (when text
      (add-hook 'org-capture-mode-hook #'orgx-capture-shell--seed-org-capture))
    (unwind-protect
        (org-capture nil key)
      (remove-hook 'org-capture-mode-hook #'orgx-capture-shell--seed-org-capture))))

;;;###autoload
(defun orgx-capture-shell-escape-to-org-capture ()
  "Commit current shell input as escaped and launch standard `org-capture'.
Grabs any uncommitted text after the prompt, marks the shell turn
complete with a fresh prompt so it will not be re-captured, and
dispatches to `org-capture'."
  (interactive)
  (unless (derived-mode-p 'orgx-capture-shell-mode)
    (user-error "Not in an orgx capture shell"))
  (let* ((proc (get-buffer-process (current-buffer)))
         (pmark (and proc (process-mark proc)))
         (start (if (and pmark (eq (marker-buffer pmark) (current-buffer)))
                    (marker-position pmark)
                  (orgx-capture-shell--input-start)))
         (raw (buffer-substring-no-properties start (point-max)))
         (text (string-trim raw))
         (tpl orgx-capture-shell-current-template))
    (goto-char (point-max))
    (if (not (string-empty-p text))
        (progn
          (when-let* ((face (orgx-capture-shell--submitted-input-face)))
            (with-silent-modifications
              (put-text-property start (point-max) 'font-lock-face face)))
          (unless (bolp) (insert "\n")))
      (delete-region start (point-max))
      (unless (bolp) (insert "\n")))
    (when (and proc (process-live-p proc))
      (set-marker (process-mark proc) (point-max)))
    (let ((notice (concat "[escaped to org-capture]\n"
                          (orgx-capture-shell--prompt-string 'ready))))
      (if (and proc (process-live-p proc))
          (comint-output-filter proc notice)
        (insert notice)))
    (goto-char (point-max))
    (orgx-capture-shell--launch-org-capture text tpl)))

(defun orgx-capture-shell-command-menu ()
  "Prompt for an action using `annotated-completing-read' or transient."
  (interactive)
  (let* ((actions
          '(("Transient Menu"  . ("Open full interactive transient menu" . transient))
            ("New Shell"       . ("Open a new independent capture shell" . new))
            ("Switch Shell"    . ("Switch to another open capture shell" . switch))
            ("Escape to org-capture" . ("Hand off input to standard org-capture" . escape))
            ("Set Target File" . ("Select target Org file and headline" . target))
            ("Set Template"    . ("Select capture template type" . template))
            ("Set Denote"      . ("Pick a denote note as capture target" . denote))
            ("Capture Form"    . ("Open multi-field capture form" . form))
            ("Undo Capture"    . ("Undo last capture" . undo))
            ("Recent Captures" . ("Display recent captures" . recent))
            ("Clear Buffer"    . ("Clear shell buffer" . clear))))
         (table (mapcar (lambda (a) (cons (car a) (cadr a))) actions))
         (choice (if (fboundp 'annotated-completing-read)
                     (annotated-completing-read table :prompt "Shell command: " :require-match t)
                   (completing-read "Shell command: " (mapcar #'car actions) nil t)))
         (action (when choice (cddr (assoc choice actions)))))
    (pcase action
      ('transient
       (with-suppressed-warnings ((interactive-only orgx-capture-shell-transient))
         (orgx-capture-shell-transient)))
      ('new (call-interactively #'orgx-capture-shell-new))
      ('switch (call-interactively #'orgx-capture-shell-switch))
      ('escape (call-interactively #'orgx-capture-shell-escape-to-org-capture))
      ('target (call-interactively #'orgx-capture-shell-set-target-file))
      ('template (call-interactively #'orgx-capture-shell-set-template))
      ('denote (call-interactively #'orgx-capture-shell-set-denote-target))
      ('form (call-interactively #'orgx-capture-shell-form))
      ('undo (call-interactively #'orgx-capture-shell-undo-command))
      ('recent (message "%s" (orgx-capture-shell--recent-list)))
      ('clear (let ((inhibit-read-only t))
                (erase-buffer)
                (comint-output-filter (get-buffer-process (current-buffer))
                                      (orgx-capture-shell--prompt-string)))))))

(defun orgx-capture-shell-slash ()
  "Self-insert `/' or open command menu if slash commands are hidden.
Only triggers command menu when point is at prompt start."
  (interactive)
  (if (and orgx-capture-shell-hide-slash-commands
           (= (point) (orgx-capture-shell--input-start)))
      (orgx-capture-shell-command-menu)
    (self-insert-command 1 ?/)))

(defvar-keymap orgx-capture-shell-mode-map
  :doc "Keymap for `orgx-capture-shell-mode'."
  :parent comint-mode-map
  "C-c C-u" #'orgx-capture-shell--undo-last
  "C-c C-k" #'comint-kill-input
  "C-c C-c" #'comint-send-input
  "C-c C-o" #'orgx-capture-shell-command-menu
  "C-c C-e" #'orgx-capture-shell-escape-to-org-capture
  "C-c C-r" #'orgx-capture-shell-restart
  "C-c C-b" #'orgx-capture-shell-switch
  "C-c b"   #'orgx-capture-shell-switch
  "C-c n"   #'orgx-capture-shell-new
  "C-c m"   #'orgx-capture-shell-transient
  "C-j" #'newline
  "C-<return>" #'orgx-capture-shell-send-form
  "/" #'orgx-capture-shell-slash)

(defun orgx-capture-shell--flyspell-verify ()
  "Verification predicate for `flyspell-mode' in `orgx-capture-shell-mode'.
Returns non-nil if the word at point should be spellchecked.
Ignores prompts, slash commands, and short syntax."
  (save-excursion
    (let* ((proc (get-buffer-process (current-buffer)))
           (pmark (and proc (process-mark proc)))
           (word-beg (progn (backward-word 1) (point))))
      (and
       (or (not pmark) (>= word-beg (marker-position pmark)))
       (not (eq (char-before word-beg) ?/))
       (not (looking-at-p "/[a-zA-Z0-9_-]+"))
       (save-excursion
         (skip-chars-backward "^ \t\n\r")
         (not (eq (char-after (point)) ?/)))))))

(put 'orgx-capture-shell-mode 'flyspell-mode-predicate #'orgx-capture-shell--flyspell-verify)

(define-derived-mode orgx-capture-shell-mode comint-mode "orgx-shell"
  "Major mode for the interactive `orgx-capture-shell' REPL.
\\{orgx-capture-shell-mode-map}"
  (setq-local comint-prompt-regexp orgx-capture-shell--prompt-regexp)
  (setq-local comint-use-prompt-regexp t)
  (setq-local comint-highlight-input nil)
  (setq-local comint-prompt-read-only t)
  (setq-local comint-input-sender #'orgx-capture-shell-input-sender)
  (setq-local fill-column 80)
  (setq-local orgx-capture-shell-undo-ring nil)
  (visual-line-mode 1)
  (add-hook 'completion-at-point-functions #'orgx-capture-shell-org-completion-at-point nil t)
  (add-hook 'completion-at-point-functions #'orgx-capture-shell-completion-at-point nil t)
  (when (fboundp 'cape-dabbrev)
    (add-hook 'completion-at-point-functions #'cape-dabbrev 80 t))
  (let ((dict-fn (or (and (fboundp 'cape-dict) #'cape-dict)
                     (and (fboundp 'cape-dictionary) #'cape-dictionary))))
    (when dict-fn
      (add-hook 'completion-at-point-functions dict-fn 85 t)))
  (when (fboundp 'tempel-complete)
    (add-hook 'completion-at-point-functions #'tempel-complete 90 t))
  (when (fboundp 'cape-file)
    (add-hook 'completion-at-point-functions #'cape-file 95 t))
  (add-hook 'kill-buffer-hook #'orgx-capture-shell--kill-completion-buffer nil t)
  (add-hook 'change-major-mode-hook #'orgx-capture-shell--kill-completion-buffer nil t)

  ;; Autocomplete, spellcheck, and abbrevs
  (when (and orgx-capture-shell-enable-abbrev (fboundp 'abbrev-mode))
    (abbrev-mode 1))
  (when (and orgx-capture-shell-enable-corfu (fboundp 'corfu-mode))
    (setq-local corfu-auto t)
    (setq-local corfu-auto-prefix 1)
    (corfu-mode 1))
  (when (and orgx-capture-shell-enable-flyspell (fboundp 'flyspell-mode))
    (setq-local flyspell-generic-check-word-predicate
                #'orgx-capture-shell--flyspell-verify)
    (flyspell-mode 1))

  ;; Resolve initial target
  (let ((target (orgx-capture-shell--resolve-target)))
    (orgx-capture-shell--set-target (car target) (cdr target))))

;;; Interactive Entrypoints

(defvar-local orgx-capture-shell--saved-input-marker nil
  "Input boundary retained when the shell helper exits.")

(defun orgx-capture-shell--process-sentinel (process _event)
  "Save PROCESS input boundary when the helper exits."
  (when (and (not (process-live-p process)) (buffer-live-p (process-buffer process)))
    (with-current-buffer (process-buffer process)
      (setq orgx-capture-shell--saved-input-marker
            (copy-marker (process-mark process))))))

(defun orgx-capture-shell--ensure-process (&optional buf)
  "Ensure a running dummy comint process exists in BUF."
  (let ((b (or buf (current-buffer))))
    (unless (comint-check-proc b)
      (let ((proc (start-process "orgx-capture-shell" b "cat")))
        (set-process-query-on-exit-flag proc nil)
        (set-process-sentinel proc #'orgx-capture-shell--process-sentinel)
        proc))))

(defun orgx-capture-shell-restart ()
  "Restart the shell helper, preserving the current input."
  (interactive)
  (unless (derived-mode-p 'orgx-capture-shell-mode)
    (user-error "Not in an orgx capture shell"))
  (let* ((old-process (get-buffer-process (current-buffer)))
         (input-start (or (and old-process (marker-position (process-mark old-process)))
                          (and (markerp orgx-capture-shell--saved-input-marker)
                               (marker-position orgx-capture-shell--saved-input-marker)))))
    (when old-process
      (delete-process old-process))
    (let ((process (orgx-capture-shell--ensure-process)))
      (if (and input-start (> (point-max) (point-min)))
          (set-marker (process-mark process) input-start)
        (set-marker (process-mark process) (point-max))
        (comint-output-filter process (orgx-capture-shell--prompt-string))))))

(cl-defun orgx-capture-shell--init-buffer (buf &key file headline template)
  "Initialize capture shell buffer BUF with optional FILE, HEADLINE, TEMPLATE."
  (with-current-buffer buf
    (unless (derived-mode-p 'orgx-capture-shell-mode)
      (orgx-capture-shell-mode))
    (when template
      (let ((orgx-capture-shell-sync-target-on-template
             (and orgx-capture-shell-sync-target-on-template
                  (not file) (not headline))))
        (orgx-capture-shell-set-template template)))
    (when (or file headline)
      (let ((resolved-hl
             (or headline
                 (when file
                   (when-let* ((tpl (orgx-capture-shell--find-template-for-file
                                     (expand-file-name file))))
                     (orgx-capture-shell--target-headline (nth 3 tpl))))
                 orgx-capture-shell-current-headline)))
        (orgx-capture-shell--set-target
         (or file orgx-capture-shell-current-file) resolved-hl)))
    (if (and (not (comint-check-proc buf))
             orgx-capture-shell--saved-input-marker)
        (orgx-capture-shell-restart)
      (orgx-capture-shell--ensure-process buf))
    (orgx-capture-shell--rename-buffer)
    (goto-char (point-max))
    (when (= (point-min) (point-max))
      (comint-output-filter
       (get-buffer-process buf)
       (concat (when orgx-capture-shell-show-welcome
                 "Orgx Capture Shell (type /help for commands)\n")
               (orgx-capture-shell--prompt-string))))))

;;;###autoload
(defun orgx-capture-shell (&optional buffer)
  "Start or switch to an `orgx-capture-shell' REPL.
When BUFFER is non-nil, initialize and display that buffer; otherwise
reuse the active capture shell or create one."
  (interactive)
  (when orgx-capture-shell-window-rule
    (orgx-capture-shell-register-window-rule))
  (let ((buf (or buffer
                 (orgx-capture-shell--find-buffer)
                 (generate-new-buffer orgx-capture-shell-buffer-name))))
    (orgx-capture-shell--init-buffer buf)
    (pop-to-buffer buf)
    buf))

;;;###autoload
(cl-defun orgx-capture-shell-new (&key file headline template display)
  "Create and display a new independent capture shell buffer.
Optional FILE, HEADLINE, and TEMPLATE set the new shell's initial
context.  DISPLAY may be `same-window', `split', or `popup'; when nil,
uses `split' if already in a capture shell and `same-window' otherwise."
  (interactive
   (when current-prefix-arg
     (let* ((defaults (orgx-capture-shell--resolve-target))
            (f (orgx-capture-shell--read-file (car defaults)))
            (h (orgx-capture-shell--read-headline f (cdr defaults)))
            (tpl (orgx-capture-shell--read-template 'task)))
       (list :file f :headline h :template tpl))))
  (let ((mode (or display
                  (if (derived-mode-p 'orgx-capture-shell-mode)
                      'split
                    'same-window)))
        (buf (generate-new-buffer orgx-capture-shell-buffer-name)))
    (orgx-capture-shell--init-buffer
     buf :file file :headline headline :template template)
    (orgx-capture-shell--display-buffer buf mode)
    buf))

(defun orgx-capture-shell--buffer-annotation (buf)
  "Return an ACR annotation string describing capture shell BUF."
  (with-current-buffer buf
    (let ((file-part (if orgx-capture-shell-current-file
                         (file-name-nondirectory orgx-capture-shell-current-file)
                       "none"))
          (tpl-part (if (symbolp orgx-capture-shell-current-template)
                        (symbol-name orgx-capture-shell-current-template)
                      orgx-capture-shell-current-template))
          (hl orgx-capture-shell-current-headline))
      (format "%s%s [%s]"
              file-part
              (if (and hl (not (string-empty-p hl)))
                  (format " / %s" hl)
                "")
              tpl-part))))

;;;###autoload
(defun orgx-capture-shell-switch (&optional buffer)
  "Switch to a live `orgx-capture-shell-mode' BUFFER.
When called interactively, select from live shells via
`annotated-completing-read'."
  (interactive
   (let ((shells (orgx-capture-shell--buffers)))
     (unless shells
       (user-error "No active capture shell buffers"))
     (let* ((table (seq-map (lambda (buf)
                              (cons (buffer-name buf)
                                    (orgx-capture-shell--buffer-annotation buf)))
                            shells))
            (choice (annotated-completing-read
                     table
                     :prompt "Capture shell: "
                     :category 'buffer
                     :require-match t)))
       (list (get-buffer choice)))))
  (unless (and (buffer-live-p buffer)
               (with-current-buffer buffer
                 (derived-mode-p 'orgx-capture-shell-mode)))
    (user-error "Not a live capture shell buffer: %S" buffer))
  (if (get-buffer-window buffer t)
      (pop-to-buffer buffer)
    (orgx-capture-shell--display-buffer buffer 'same-window))
  buffer)

;;;###autoload
(defun orgx-capture-shell-toggle ()
  "Toggle visibility of the `orgx-capture-shell' popup window.
If the current buffer is a capture shell, hide its window (or bury it
if it is the sole window).  Otherwise display the visible or most
recent shell, or start a new one."
  (interactive)
  (if (derived-mode-p 'orgx-capture-shell-mode)
      (let ((win (get-buffer-window (current-buffer))))
        (if (and win (window-deletable-p win))
            (delete-window win)
          (bury-buffer)))
    (let* ((buf (orgx-capture-shell--find-buffer))
           (win (and buf (get-buffer-window buf))))
      (if (and win (eq win (selected-window)))
          (if (window-deletable-p win)
              (delete-window win)
            (bury-buffer))
        (orgx-capture-shell)))))


;;; Interactive Modality Commands & Transient Menu

(defun orgx-capture-shell-set-target-file (file &optional headline)
  "Set the capture target to FILE and optional HEADLINE."
  (interactive
   (let* ((files (delete-dups
                  (delq nil
                        (cons orgx-capture-shell-current-file
                              (seq-map (lambda (buffer)
                                         (with-current-buffer buffer
                                           (when (and buffer-file-name
                                                      (derived-mode-p 'org-mode))
                                             buffer-file-name)))
                                       (buffer-list))))))
          (choice (annotated-completing-read
                   (cons '("Browse..." . "Choose another file")
                         (seq-map (lambda (file) (cons file "Open Org file")) files))
                   :prompt "Org file: " :require-match t))
          (f (if (equal choice "Browse...")
                 (read-file-name "Org file: " nil nil t nil
                                 (lambda (name)
                                   (or (file-directory-p name)
                                       (string-suffix-p ".org" name))))
               choice))
          (h (completing-read "Headline (optional): "
                              (when (and f (file-regular-p f))
                                (orgx-capture-shell--headline-paths f))
                              nil nil
                              (when-let* ((tpl (and f (orgx-capture-shell--find-template-for-file f))))
                                (orgx-capture-shell--target-headline (nth 3 tpl))))))
     (list f h)))
  (unless (and file (stringp file) (not (string-empty-p (string-trim file))))
    (user-error "Target file must be specified"))
  (let ((exp (expand-file-name file)))
    (unless (file-exists-p exp)
      (user-error "Target file does not exist: %s" exp))
    (when (file-directory-p exp)
      (user-error "Target file cannot be a directory: %s" exp))
    (unless (string-suffix-p ".org" exp)
      (user-error "Target file must be an Org file (.org): %s" exp))
    (let ((target-h
           (cond
            ((and headline (not (string-empty-p (string-trim headline))))
             headline)
            ((null headline)
             (when-let* ((tpl (orgx-capture-shell--find-template-for-file exp)))
               (orgx-capture-shell--target-headline (nth 3 tpl))))
            (t nil))))
      (orgx-capture-shell--set-target exp target-h))
    (orgx-capture-shell--rename-buffer)
    (message "Target set to %s%s"
             (file-name-nondirectory orgx-capture-shell-current-file)
             (if orgx-capture-shell-current-headline
                 (format ":%s" orgx-capture-shell-current-headline)
               ""))))

(defun orgx-capture-shell-set-template (template)
  "Set the active capture TEMPLATE (symbol or key string).
When TEMPLATE specifies a target file in `org-capture-templates' and
`orgx-capture-shell-sync-target-on-template' is non-nil, update
`orgx-capture-shell-current-file' and `orgx-capture-shell-current-headline'."
  (interactive
   (list (orgx-capture-shell--read-template orgx-capture-shell-current-template)))
  (let* ((str (if (symbolp template) (symbol-name template) (string-trim template)))
         (sym (intern-soft str))
         (canonical (cond
                     ((memq sym orgx-capture-shell-templates) sym)
                     ((orgx-capture-shell--find-template str) str)
                     ((orgx-capture-shell--find-template sym) (symbol-name sym))
                     (t (user-error "Invalid template: %s (choose from %s)"
                                    template
                                    (string-join (orgx-capture-shell--template-keys) ", "))))))
    (setq orgx-capture-shell-current-template canonical)
    (when orgx-capture-shell-sync-target-on-template
      (if-let* ((entry (orgx-capture-shell--find-template canonical))
                (target (nth 3 entry)))
          (when (consp target)
            (let* ((raw-file (cadr target))
                   (file (and (stringp raw-file)
                              (expand-file-name raw-file (or (bound-and-true-p org-directory)
                                                             default-directory))))
                   (headline (orgx-capture-shell--target-headline target)))
              (when file
                (orgx-capture-shell--set-target file headline))))
        (when (and orgx-capture-shell-current-file
                   (not (eq canonical 'plain)))
          (when-let* ((entry (orgx-capture-shell--find-template-for-file
                              orgx-capture-shell-current-file canonical))
                      (target (nth 3 entry)))
            (orgx-capture-shell--set-target
             orgx-capture-shell-current-file
             (orgx-capture-shell--target-headline target))))))
    (orgx-capture-shell--rename-buffer)
    (message "Template set to %s%s"
             canonical
             (if orgx-capture-shell-current-file
                 (format " [target: %s%s]"
                         (file-name-nondirectory orgx-capture-shell-current-file)
                         (if orgx-capture-shell-current-headline
                             (format ":%s" orgx-capture-shell-current-headline)
                           ""))
               ""))))

(defun orgx-capture-shell-set-denote-target ()
  "Prompt for a denote note and set it as capture target."
  (interactive)
  (if (fboundp 'denote-directory-files)
      (let* ((files (denote-directory-files))
             (choice (completing-read "Select denote note: "
                                      (mapcar #'file-name-nondirectory files)
                                      nil t)))
        (when-let* ((full (seq-find (lambda (f) (string-equal (file-name-nondirectory f) choice)) files)))
          (orgx-capture-shell--set-target full nil)
          (orgx-capture-shell--rename-buffer)
          (message "Target set to denote note: %s" choice)))
    (user-error "Denote is not available")))

;;;###autoload (autoload 'orgx-capture-shell-transient "orgx-capture-shell" nil t)
(defun orgx-capture-shell-undo-command ()
  "Undo the last capture performed in the active shell."
  (interactive)
  (let ((buf (orgx-capture-shell--find-buffer)))
    (message "%s" (if buf
                      (with-current-buffer buf (orgx-capture-shell--undo-last))
                    (orgx-capture-shell--undo-last)))))

(defun orgx-capture-shell-visit-target-command ()
  "Visit the current capture target file in a buffer."
  (interactive)
  (when-let* ((file (or orgx-capture-shell-current-file
                        (when-let* ((buf (orgx-capture-shell--find-buffer)))
                          (buffer-local-value 'orgx-capture-shell-current-file buf)))))
    (find-file file)))

;;;###autoload
(defun orgx-capture-shell-execute-command ()
  "Run `execute-extended-command' filtered to `orgx-capture-shell' commands."
  (interactive)
  (let ((read-extended-command-predicate
         (lambda (sym _)
           (string-prefix-p "orgx-capture-shell" (symbol-name sym)))))
    (with-suppressed-warnings ((interactive-only execute-extended-command))
      (execute-extended-command nil))))

;;;###autoload (autoload 'orgx-capture-shell-transient "orgx-capture-shell" nil t)
(transient-define-prefix orgx-capture-shell-transient ()
  "Transient menu for orgx capture shell operations."
  ["Orgx Capture Shell"
   ["Actions"
    ("s" "Launch / Focus Shell" orgx-capture-shell)
    ("t" "Toggle Popup Window" orgx-capture-shell-toggle)
    ("n" "New Capture Shell" orgx-capture-shell-new)
    ("b" "Switch Capture Shell" orgx-capture-shell-switch)
    ("F" "Capture Form" orgx-capture-shell-form)
    ("e" "Escape to org-capture" orgx-capture-shell-escape-to-org-capture)
    ("u" "Undo Last Capture" orgx-capture-shell-undo-command)
    ("r" "Restart Helper" orgx-capture-shell-restart)
    ("o" "Visit Current Target" orgx-capture-shell-visit-target-command)
    ("x" "Execute Shell Command" orgx-capture-shell-execute-command)]
   ["Switch Modality"
    ("f" "Set Target File" orgx-capture-shell-set-target-file)
    ("m" "Set Template" orgx-capture-shell-set-template)
    ("d" "Set Denote Note" orgx-capture-shell-set-denote-target)]])

(provide 'orgx-capture-shell)
;;; orgx-capture-shell.el ends here
