;;; hitl-plan-ui.el --- Review buffer and resume picker for hitl-plan -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, convenience, agent, ai

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This file provides the interactive review buffer (`hitl-plan-mode') and
;; the `hitl-plan-resume' picker for `hitl-plan' plans.  The picker uses
;; `annotated-completing-read' when available and falls back to
;; `completing-read'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'hitl-plan)
(require 'hitl-plan-decide)
(require 'transient)

(declare-function annotated-completing-read "annotated-completing-read")
(declare-function hitl--update-indicator "hitl-ui")
(defvar hitl-indicator-mode)

(defvar-local hitl-plan-ui--open-decisions nil
  "IDs of expanded decision steps in this buffer.")

(defface hitl-plan-pending-face
  '((t :inherit default))
  "Face for pending steps in `hitl-plan-mode' buffers."
  :group 'hitl-plan)

(defface hitl-plan-done-face
  '((t :inherit shadow :strike-through t))
  "Face for completed steps in `hitl-plan-mode' buffers."
  :group 'hitl-plan)

(defface hitl-plan-failed-face
  '((t :inherit error))
  "Face for failed steps in `hitl-plan-mode' buffers."
  :group 'hitl-plan)

(defface hitl-plan-skipped-face
  '((t :inherit shadow))
  "Face for skipped steps in `hitl-plan-mode' buffers."
  :group 'hitl-plan)

(defface hitl-plan-missing-face
  '((t :inherit error))
  "Face for steps with status `missing' (target gone) in review buffers."
  :group 'hitl-plan)

(defface hitl-plan-active-face
  '((t :inherit highlight :weight bold))
  "Face for currently executing `active' steps in review buffers."
  :group 'hitl-plan)

(defface hitl-plan-waiting-face
  '((t :inherit warning :weight bold))
  "Face for halted `waiting' steps awaiting human input."
  :group 'hitl-plan)

;;; Untrusted Text

(defface hitl-plan-ui-title-face
  '((t :inherit header-line :weight bold :extend t))
  "Face for the review buffer's title line; `:extend' paints the full width."
  :group 'hitl-plan)

(defcustom hitl-plan-ui-follow nil
  "When non-nil, move point to the active or next halted step on refresh.
Prefers the first `active', `waiting', `failed', `ready', or `pending'
step so approving a sequence of halted gates advances automatically.
By default the plan buffer never moves point or scrolls on refresh."
  :type 'boolean
  :group 'hitl-plan)

(defcustom hitl-plan-ui-show-operations nil
  "When non-nil, show the Operations list section in review buffers."
  :type 'boolean
  :group 'hitl-plan)

(defcustom hitl-plan-ui-max-description-lines 40
  "Maximum number of lines rendered for a multi-line plan description."
  :type 'natnum
  :group 'hitl-plan)

(defvar-local hitl-plan-ui--plan nil
  "The `hitl-plan' displayed in this review buffer.")

(defvar-local hitl-plan-ui--default-directory nil
  "Fallback working directory for the review buffer.")

(defvar-local hitl-plan-ui--last-active-id nil
  "Step ID most recently auto-scrolled to in this review buffer.")

(defun hitl-plan-ui-toggle-follow ()
  "Toggle `hitl-plan-ui-follow' and refresh the current plan buffer."
  (interactive)
  (setq hitl-plan-ui-follow (not hitl-plan-ui-follow))
  (when (and (derived-mode-p 'hitl-plan-mode) hitl-plan-ui--plan)
    (when hitl-plan-ui-follow
      (setq hitl-plan-ui--last-active-id nil))
    (hitl-plan-ui--render hitl-plan-ui--plan))
  (message "hitl plan follow mode %s" (if hitl-plan-ui-follow "on" "off")))

(defcustom hitl-plan-ui-key-column-gap 3
  "Number of spaces between columns of the review buffer's key block."
  :type 'natnum
  :group 'hitl-plan)

(defcustom hitl-plan-ui-max-field-width 200
  "Maximum display width of any single untrusted string in review buffers.
Longer descriptions, notes, labels and messages are truncated with an
ellipsis."
  :type 'integer
  :group 'hitl-plan)

(defcustom hitl-plan-ui-file-width 40
  "Display width of the file column in review buffers.
A longer path is shortened from the left so the file name stays visible."
  :type 'integer
  :group 'hitl-plan)

(defconst hitl-plan-ui--unsafe-char-regexp
  (concat "[\u0000-\u001f\u007f-\u009f\u061c\u200b-\u200f\u2028-\u202e"
          "\u2060-\u2069\ufeff\U000E0000-\U000E007F]")
  "Control, invisible and bidirectional-formatting characters to escape.")

(defun hitl-plan-ui-clean-string (value &optional max)
  "Return VALUE as a single safe line of at most MAX columns.
VALUE (any object; nil is empty) is formatted with `%s'.  Newlines, control
characters and invisible or bidirectional-override characters are replaced
by visible escapes such as \\n and \\u202E, so untrusted text can neither
start a new line in a review buffer nor reorder the text around it.  MAX
defaults to `hitl-plan-ui-max-field-width'; longer text ends in an ellipsis."
  (let* ((str (cond ((null value) "") ((stringp value) value) (t (format "%s" value))))
         (clean (replace-regexp-in-string
                 hitl-plan-ui--unsafe-char-regexp
                 (lambda (m)
                   (let ((c (string-to-char m)))
                     (pcase c
                       (?\n "\\n") (?\r "\\r") (?\t "\\t")
                       (_ (if (< c #x100)
                              (format "\\x%02x" c)
                            (format "\\u%04X" c))))))
                 str t t))
         (max (or max hitl-plan-ui-max-field-width)))
    (truncate-string-to-width clean max nil nil "…")))

(defun hitl-plan-ui--clean-left (value width)
  "Return VALUE cleaned and, when wider than WIDTH, shortened from the left."
  (let* ((clean (hitl-plan-ui-clean-string value (max 1 (* 4 (string-width (format "%s" value))))))
         (w (string-width clean)))
    (if (<= w width)
        clean
      (concat "…" (truncate-string-to-width clean w (- w (1- width)))))))

(defvar hitl-plan-resume-history nil
  "Minibuffer history for `hitl-plan-resume'.")

(defvar hitl-plan-op-history nil
  "Minibuffer history for adding operations in `hitl-plan-mode'.")

;;; Rendering

(defun hitl-plan-ui-buffer-name (plan)
  "Return the review buffer name for PLAN."
  (format "*hitl-plan: %s*" (hitl-plan-id plan)))

(defun hitl-plan-ui--step-face (status)
  "Return the face for step STATUS."
  (pcase status
    ('done 'hitl-plan-done-face)
    ('active 'hitl-plan-active-face)
    ('waiting 'hitl-plan-waiting-face)
    ('ready 'hitl-plan-pending-face)
    ('failed 'hitl-plan-failed-face)
    ('skipped 'hitl-plan-skipped-face)
    ('missing 'hitl-plan-missing-face)
    ('pending 'hitl-plan-pending-face)
    ;; Any other domain-chosen terminal status renders like failed.
    ((pred symbolp) 'hitl-plan-failed-face)
    (_ 'hitl-plan-pending-face)))

(defun hitl-plan-ui--format-duration (seconds)
  "Format SECONDS as a compact human-readable duration string."
  (let ((secs (max 0.0 (float (or seconds 0.0)))))
    (cond
     ((< secs 60.0) (format "%.1fs" secs))
     ((< secs 3600.0)
      (let* ((mins (floor (/ secs 60.0)))
             (rem (- secs (* mins 60.0))))
        (format "%dm %.0fs" mins rem)))
     (t
      (let* ((hrs (floor (/ secs 3600.0)))
             (mins (floor (/ (- secs (* hrs 3600.0)) 60.0))))
        (format "%dh %dm" hrs mins))))))

(defun hitl-plan-ui--count (plan status)
  "Return the number of PLAN steps with STATUS."
  (seq-count (lambda (s) (eq (hitl-plan-step-status s) status))
             (hitl-plan-steps plan)))

(defun hitl-plan-ui--wrap-line (line width)
  "Wrap cleaned LINE to WIDTH columns at word boundaries, returning a list."
  (if (<= (string-width line) width)
      (list line)
    (with-temp-buffer
      (insert line)
      (let ((fill-column width)
            (adaptive-fill-mode nil))
        (fill-region (point-min) (point-max) nil nil))
      (split-string (string-trim-right (buffer-string) "\n") "\n"))))

(defun hitl-plan-ui--insert-description (desc)
  "Insert DESC safely, wrapping to window width as indented lines.
Every line is passed through `hitl-plan-ui-clean-string' without field
truncation and indented past column 0 so untrusted text cannot spoof
review-buffer headers."
  (let* ((prefix "Description: ")
         (indent (make-string (length prefix) ?\s))
         (wrap-width
          (max 40 (- (or (when-let* ((win (get-buffer-window (current-buffer))))
                           (window-body-width win))
                         fill-column
                         80)
                     (length prefix))))
         (raw-lines (split-string (format "%s" desc) "\r?\n"))
         (wrapped-lines
          (seq-mapcat (lambda (line)
                        (hitl-plan-ui--wrap-line
                         (hitl-plan-ui-clean-string line most-positive-fixnum)
                         wrap-width))
                      raw-lines))
         (max-lines (max 1 hitl-plan-ui-max-description-lines))
         (shown (seq-take wrapped-lines max-lines))
         (truncated (> (length wrapped-lines) max-lines)))
    (insert prefix (car shown) "\n")
    (seq-do (lambda (line)
              (insert indent line "\n"))
            (cdr shown))
    (when truncated
      (insert indent "…\n"))))

(defun hitl-plan-ui--format-target (plan step)
  "Return (FILE . LABEL) strings for STEP of PLAN."
  (let* ((domain (hitl-plan-get-domain (hitl-plan-domain plan)))
         (fmt (and domain (hitl-plan-domain-format-target domain)))
         (target (hitl-plan-step-target step))
         (meta (hitl-plan-step-meta step))
         (cols (if (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
                   (let* ((status (hitl-plan-step-status step))
                          (answered (and (memq status '(done ready))
                                         (plist-get meta :answered-by)))
                          (open (memq (hitl-plan-step-id step)
                                      hitl-plan-ui--open-decisions))
                          (file-col (if fmt
                                        (or (car (ignore-errors (funcall fmt target))) "")
                                      ""))
                          (id-or-prompt
                           (or (plist-get target :id)
                               (when-let* ((p (plist-get target :prompt)))
                                 (hitl-plan-ui-clean-string p 40))
                               (when-let* ((f (plist-get target :file)))
                                 (file-name-nondirectory f))
                               "decision"))
                          (default-label
                           (or (cdr (assoc (plist-get target :default)
                                           (plist-get target :options)))
                               (format "%s" (plist-get target :default))))
                          (choice-label
                           (when answered
                             (or (cdr (assoc (hitl-plan-step-response step)
                                             (plist-get target :options)))
                                 (format "%S" (hitl-plan-step-response step))))))
                     (cons file-col
                           (format "%sdecide: %s [default: %s | policy: %s]%s%s%s"
                                   (if open "▾ " "▸ ")
                                   id-or-prompt
                                   default-label
                                   (hitl-plan-decide-policy step)
                                   (if (and (plist-get target :risky) (not answered))
                                       " [RISKY]"
                                     "")
                                   (if answered
                                       (format " -> %s (answered by %s%s)"
                                               choice-label
                                               answered
                                               (if-let* ((at (plist-get meta :answered-at)))
                                                   (concat " @ " at)
                                                 ""))
                                     "")
                                   (if (eq status 'waiting)
                                       (concat " " (plist-get target :prompt))
                                     ""))))
                 (and fmt (ignore-errors (funcall fmt target)))))
         (file (and (consp target) (plistp target) (plist-get target :file))))
    ;; Show the full (abbreviated) path, not just the name, so look-alike
    ;; files in different directories can be told apart.  Both columns are
    ;; single-line, bounded strings.
    (cons (hitl-plan-ui--clean-left
           (if (stringp file) (abbreviate-file-name file) (car cols))
           hitl-plan-ui-file-width)
          (hitl-plan-ui-clean-string (cdr cols)))))

(defun hitl-plan-ui--step-widths (plan multi-op)
  "Compute dynamic column widths plist for steps in PLAN.
MULTI-OP includes the operation column width."
  (let ((id-w 2)
        (status-w 7)
        (op-w 0)
        (file-w 0))
    (dolist (step (hitl-plan-steps plan))
      (setq id-w (max id-w (min 6 (string-width
                                   (hitl-plan-ui-clean-string
                                    (hitl-plan-step-id step) 6)))))
      (setq status-w (max status-w (min 7 (string-width
                                           (hitl-plan-ui-clean-string
                                            (hitl-plan-step-status step) 7)))))
      (when multi-op
        (let* ((op (hitl-plan-step-op step))
               (desc (if op (hitl-plan-describe-op (hitl-plan-domain plan) op) "?")))
          (setq op-w (max op-w (min 24 (string-width
                                        (hitl-plan-ui-clean-string desc 24)))))))
      (let ((file (car (hitl-plan-ui--format-target plan step))))
        (setq file-w (max file-w (string-width file)))))
    (list :id id-w :status status-w :op op-w :file file-w)))

(defun hitl-plan-ui--format-step (plan step multi-op &optional widths)
  "Format STEP of PLAN as a propertized line.
MULTI-OP adds an op column.  Optional WIDTHS is a plist from
`hitl-plan-ui--step-widths'."
  (let* ((status (hitl-plan-step-status step))
         (face (hitl-plan-ui--step-face status))
         (cols (hitl-plan-ui--format-target plan step))
         (msg (hitl-plan-step-message step))
         (note (hitl-plan-step-note step))
         (op (hitl-plan-step-op step))
         (id-w (or (plist-get widths :id) 3))
         (status-w (or (plist-get widths :status) 7))
         (op-w (or (plist-get widths :op) 14))
         (file-w (or (plist-get widths :file) hitl-plan-ui-file-width))
         (id-fmt (format "%%%ds [%%-%ds] %%s%%s%%s%%s" id-w status-w))
         (op-col (if multi-op
                     (format (format "%%-%ds%s" op-w (if widths "  " " "))
                             (hitl-plan-ui-clean-string
                              (if op (hitl-plan-describe-op
                                      (hitl-plan-domain plan) op)
                                "?")
                              op-w))
                   ""))
         (file (car cols))
         (file-col (if (> file-w 0)
                       (concat file (make-string (max 0 (- file-w (string-width file))) ?\s))
                     ""))
         (sep (if (> file-w 0) (if widths "  " " ") ""))
         (body (format id-fmt
                       (hitl-plan-ui-clean-string (hitl-plan-step-id step) 6)
                       (hitl-plan-ui-clean-string status 7)
                       op-col
                       file-col
                       sep
                       (cdr cols))))
    (propertize
     (concat (propertize (pcase status
                           ('pending "[ ] ")
                           ('ready "[>] ")
                           ('skipped "[-] ")
                           ('done "[✓] ")
                           ('active "[…] ")
                           ('waiting "[?] ")
                           (_ "[!] "))
                         'face face)
             (propertize body 'face face)
             (if-let* ((dur (hitl-plan-step-duration step)))
                 (propertize (format " (%s)" (hitl-plan-ui--format-duration dur))
                             'face 'shadow)
               "")
             (if msg (concat " — " (propertize (hitl-plan-ui-clean-string msg) 'face (if (memq status '(failed missing))
                                                             'hitl-plan-failed-face
                                                           'shadow)))
               "")
             (if (and note (not (string-empty-p note)))
                 (propertize (format "  {%s}" (hitl-plan-ui-clean-string note)) 'face 'shadow)
               "")
             "\n")
     'hitl-plan-step step
     'hitl-plan-directory (hitl-plan-step-directory plan step))))

;;; Key Table

(defconst hitl-plan-ui--key-groups
  '(("Run" ("c/x" "execute" hitl-plan-ui-execute)
     ("o" "one step" hitl-plan-ui-execute-one)
     ("p" "pause" hitl-plan-ui-toggle-pause)
     ("b x" "cancel" hitl-plan-ui-cancel))
    ("Recover" ("r" "retry" hitl-plan-ui-retry)
     ("b c" "reset" hitl-plan-ui-reset)
     ("b r" "rebuild" hitl-plan-ui-regenerate)
     ("f" "fix" hitl-plan-ui-recover-step))
    ("Select" ("m/u" "toggle" hitl-plan-ui-toggle-skip)
     ("b s" "skip all" hitl-plan-ui-skip-all)
     ("b a" "select all" hitl-plan-ui-select-all)
     ("e" "edit" hitl-plan-ui-edit-step))
    ("Plan" ("a" "add op" hitl-plan-ui-add-op)
     ("n" "note" hitl-plan-ui-edit-note)
     ("b l" "log-notes" hitl-plan-ui-cycle-log-notes)
     ("k" "discard" hitl-plan-ui-discard))
    ("Decide" ("d" "choose" hitl-plan-ui-decision)
     ("TAB" "fold" hitl-plan-ui-toggle-decision)
     ("b p" "policy" hitl-plan-ui-set-decision-policies)
     ("i" "confirm" hitl-plan-ui-toggle-confirm))
    ("Other" ("RET" "visit" hitl-plan-ui-visit-target)
     ("g" "refresh" hitl-plan-ui-refresh)
     ("q" "quit" quit-window)
     ("," "commands" hitl-plan-ui-command))
    ("View" ("t" "follow" hitl-plan-ui-toggle-follow)
     ("b v" "review" hitl-plan-ui-review-decisions)
     ("b t" "fold all" hitl-plan-ui-toggle-all-decisions)))
  "Review-buffer commands as (GROUP (KEYS LABEL COMMAND)...).
Drives both the keys legend and the `hitl-plan-ui-command' picker; each
group renders as one short line.")

(defconst hitl-plan-ui--async-key-groups
  '(("Async" ("+" "slower" hitl-plan-ui-slow-down)
     ("-" "faster" hitl-plan-ui-speed-up)
     ("b d" "set delay" hitl-plan-ui-set-delay)
     ("w" "workers" hitl-plan-ui-set-concurrency)))
  "Additional review-buffer commands shown for asynchronous plans.")

(defun hitl-plan-ui-command ()
  "Pick one of the review-buffer commands with completion and run it."
  (interactive)
  (let* ((entries (append (seq-mapcat #'cdr hitl-plan-ui--key-groups)
                          (seq-mapcat #'cdr hitl-plan-ui--async-key-groups)))
         (table (seq-map (lambda (e) (cons (nth 1 e) e)) entries))
         (choice (completing-read
                  "Plan command: "
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        `(metadata
                          (display-sort-function . identity)
                          (annotation-function
                           . ,(lambda (cand)
                                (when-let* ((e (map-elt table cand)))
                                  (format "  [%s]  %s"
                                          (replace-regexp-in-string " " "" (nth 0 e))
                                          (or (car (split-string
                                                    (or (documentation (nth 2 e)) "")
                                                    "\n"))
                                              ""))))))
                      (complete-with-action action table string pred)))
                  nil t)))
    (call-interactively (nth 2 (map-elt table choice)))))

(defun hitl-plan-ui--render (plan)
  "Render PLAN into the current buffer, keeping point on the same step.
When opening a partially-complete plan or refreshing after a `collect'
step finishes, lands on the first actionable step instead of a done one."
  (let* ((inhibit-read-only t)
         (prev (get-text-property (line-beginning-position) 'hitl-plan-step))
         (prev-id (and prev (hitl-plan-step-id prev)))
         (prev-collected-p (and prev
                                (plist-get (hitl-plan-step-target prev) :collect)
                                (eq (hitl-plan-step-status prev) 'done)))
         (dom-name (hitl-plan-domain plan))
         (dom (hitl-plan-get-domain dom-name))
         (ops (hitl-plan-ops plan))
         (multi (> (length ops) 1))
         (stats (hitl-plan-async-stats plan))
         (async-ui (or (hitl-plan-async-plan-p plan)
                       (hitl-plan-async-running-p plan)
                       stats))
         (win (get-buffer-window (current-buffer) t))
         (fresh (= (buffer-size) 0))
         (prev-line (line-number-at-pos))
         (prev-col (current-column))
         (wins (seq-map (lambda (w)
                          (let* ((wstart (window-start w))
                                 (wstart-step (get-text-property
                                               (save-excursion
                                                 (goto-char wstart)
                                                 (line-beginning-position))
                                               'hitl-plan-step))
                                 (wpt (window-point w))
                                 (wpt-step (get-text-property
                                            (save-excursion
                                              (goto-char wpt)
                                              (line-beginning-position))
                                            'hitl-plan-step))
                                 (wpt-col (save-excursion
                                            (goto-char wpt)
                                            (current-column))))
                            (list w
                                  (and wstart-step (hitl-plan-step-id wstart-step))
                                  (line-number-at-pos wstart)
                                  (and wpt-step (hitl-plan-step-id wpt-step))
                                  (line-number-at-pos wpt)
                                  wpt-col)))
                        (get-buffer-window-list (current-buffer) nil t)))
         (step-starts (make-hash-table :test #'eql))
         (first-by-status (make-hash-table :test #'eq))
         restore)
    (erase-buffer)
    (insert (propertize (format "HITL plan %s  [%s]%s%s%s\n"
                                (hitl-plan-ui-clean-string (hitl-plan-id plan) 80)
                                (hitl-plan-ui-clean-string (hitl-plan-status plan) 20)
                                (if (hitl-plan-async-paused-p plan) " (paused)" "")
                                (if hitl-plan-ui-follow " (follow)" "")
                                (if (hitl-plan-origin-mcp-p plan) "  (created over MCP)" ""))
                        'face 'hitl-plan-ui-title-face)
            "\n")
    (when-let* ((d (hitl-plan-description plan)))
      (hitl-plan-ui--insert-description d))
    (insert (format "Domain:      %s\n" (hitl-plan-ui-clean-string dom-name 80)))
    (insert (format "Created:     %s\n" (hitl-plan-ui-clean-string (or (hitl-plan-created plan) "-") 40)))
    (insert (format "Updated:     %s\n" (hitl-plan-ui-clean-string (or (hitl-plan-updated plan) "-") 40)))
    (insert (format "Log-notes:   %s\n" (hitl-plan-ui-clean-string (hitl-plan-log-notes plan) 20)))
    (when-let* ((n (hitl-plan-note plan)))
      (insert (format "Plan note:   %s\n" (hitl-plan-ui-clean-string n))))
    (insert (format "Progress:    %d/%d done, %d pending, %d failed, %d skipped%s\n"
                    (hitl-plan-ui--count plan 'done) (length (hitl-plan-steps plan))
                    (hitl-plan-ui--count plan 'pending)
                    (hitl-plan-ui--count plan 'failed)
                    (hitl-plan-ui--count plan 'skipped)
                    (concat
                     (let ((n (hitl-plan-ui--count plan 'missing)))
                       (if (> n 0) (format ", %d missing" n) ""))
                     (mapconcat (lambda (c) (format ", %d %s" (cdr c)
                                                    (hitl-plan-ui-clean-string (car c) 40)))
                                (hitl-plan-other-counts plan) ""))))
    (when-let* ((ds (hitl-plan-ui--decision-summary plan)))
      (insert ds "\n"))
    (when stats
      (insert (format "Duration:    %s wall (%s active, %s waiting)\n"
                      (hitl-plan-ui--format-duration (plist-get stats :wall-time))
                      (hitl-plan-ui--format-duration (plist-get stats :active-time))
                      (hitl-plan-ui--format-duration (plist-get stats :wait-time))))
      (insert (format "Settings:    delay: %ss | confirm: %s | workers: %d%s\n"
                      (or (plist-get stats :delay) 0.005)
                      (if (plist-get stats :confirm) "on" "off")
                      (or (plist-get stats :concurrency) 1)
                      (let ((ac (or (plist-get stats :active-count) 0)))
                        (if (> ac 0) (format " (%d active)" ac) "")))))
    (when-let* ((fmt-sum (and dom (hitl-plan-domain-format-summary dom)))
                (extra (ignore-errors (funcall fmt-sum plan))))
      (dolist (item (if (listp extra) extra (list extra)))
        (cond
         ((and (consp item) (listp (cdr item)) (cdr item))
          (insert (hitl-plan-ui-clean-string (car item) 40) ":\n")
          (dolist (line (cdr item))
            (insert "      " (hitl-plan-ui-clean-string line) "\n")))
         ((and (consp item) (not (listp (cdr item))))
          (insert (format "%-13s%s\n"
                          (concat (hitl-plan-ui-clean-string (car item) 11) ":")
                          (hitl-plan-ui-clean-string (cdr item)))))
         ((stringp item)
          (insert (hitl-plan-ui-clean-string item) "\n")))))
    (when (and hitl-plan-ui-show-operations
               ops
               (or (not multi)
                   (seq-some
                (lambda (op)
                  (let ((spec (hitl-plan-get-op dom-name (hitl-plan-op-name op))))
                    (or (hitl-plan-op-args op)
                        (> (string-width (hitl-plan-ui-clean-string
                                          (hitl-plan-describe-op dom-name op))) 24)
                        (and spec (hitl-plan-op-spec-order-last spec))
                        (not (seq-some (lambda (step)
                                         (equal op (hitl-plan-step-op step)))
                                       (hitl-plan-steps plan))))))
                    ops)))
      (insert "\nOperations:\n      "
              (string-join
               (seq-map-indexed
                (lambda (op i)
                  (let ((spec (hitl-plan-get-op dom-name (hitl-plan-op-name op))))
                    (format "%d. %s%s" (1+ i)
                            (hitl-plan-ui-clean-string (hitl-plan-describe-op dom-name op))
                            (if (and spec (hitl-plan-op-spec-order-last spec))
                                " (order-last)" ""))))
                ops)
               "\n      ")
              "\n"))
    (insert "\n")
    (let* ((groups (if async-ui
                       (append hitl-plan-ui--key-groups hitl-plan-ui--async-key-groups)
                     hitl-plan-ui--key-groups))
           (display-key (lambda (e) (replace-regexp-in-string " " "" (nth 0 e))))
           (heading-w (+ 2 (apply #'max 6 (seq-map (lambda (g) (length (car g))) groups))))
           (columns (number-sequence 0 (1- (apply #'max (seq-map (lambda (g) (length (cdr g))) groups)))))
           (widest (lambda (extract)
                     (seq-map (lambda (i)
                                (apply #'max 0 (seq-keep (lambda (g)
                                                           (when-let* ((e (nth i (cdr g))))
                                                             (length (funcall extract e))))
                                                         groups)))
                              columns)))
           (key-widths (funcall widest (lambda (e) (format "[%s]" (funcall display-key e)))))
           (label-widths (funcall widest (lambda (e) (nth 1 e))))
           (gap (make-string hitl-plan-ui-key-column-gap ?\s)))
      (seq-do (lambda (group)
                (insert (propertize (string-pad (concat (car group) ":") heading-w) 'face 'bold))
                (seq-do-indexed
                 (lambda (entry i)
                   (let* ((kstr (format "[%s]" (funcall display-key entry)))
                          (kpad (make-string (max 0 (- (nth i key-widths) (length kstr))) ?\s))
                          (lstr (if (= i (1- (length (cdr group))))
                                    (nth 1 entry)
                                  (string-pad (nth 1 entry) (nth i label-widths)))))
                     (insert (propertize kstr 'face '(bold help-key-binding))
                             kpad
                             "  "
                             lstr
                             (if (= i (1- (length (cdr group)))) "" gap))))
                 (cdr group))
                (insert "\n"))
              groups))
    (insert "\n")
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[[:alpha:]-]+:" nil t)
        (add-face-text-property (match-beginning 0) (match-end 0) 'bold)))
    (let ((first-step (point))
          (widths (hitl-plan-ui--step-widths plan multi)))
      (dolist (step (hitl-plan-steps plan))
        (let ((start (point)))
          (setf (map-elt step-starts (hitl-plan-step-id step)) start)
          (insert (hitl-plan-ui--format-step plan step multi widths))
          (when (memq (hitl-plan-step-id step) hitl-plan-ui--open-decisions)
            (hitl-plan-ui--insert-decision-details step))
          (let ((status (hitl-plan-step-status step))
                (step-id (hitl-plan-step-id step)))
            (unless (map-elt first-by-status status)
              (setf (map-elt first-by-status status) (cons start step-id)))
            (when (and prev-id (not prev-collected-p) (eql prev-id step-id))
              (setq restore start)))))
      (let* ((follow-entry (seq-some (lambda (st) (map-elt first-by-status st))
                                     '(active waiting failed ready pending)))
             (follow-pos (car follow-entry))
             (follow-id (cdr follow-entry))
             (first-actionable (or follow-pos
                                   (car (map-elt first-by-status 'skipped))
                                   first-step)))
        (cond
         ((or fresh (and prev-collected-p (not restore)))
          (goto-char first-actionable))
         ((and hitl-plan-ui-follow follow-pos)
          (goto-char follow-pos)
          (when (and win (window-live-p win)
                     (not (equal follow-id hitl-plan-ui--last-active-id)))
            (set-window-point win follow-pos)
            (set-window-start
             win
             (save-excursion
               (goto-char follow-pos)
               (forward-line (- (round (* 0.4 (window-body-height win)))))
               (point))
             t)))
         (restore
          (goto-char restore)
          (move-to-column prev-col))
         (t
          (goto-char (point-min))
          (forward-line (1- prev-line))
          (move-to-column prev-col)))
        ;; Without follow mode, keep every window where it was.
        (unless (or fresh hitl-plan-ui-follow)
          (seq-do (lambda (entry)
                    (pcase-let ((`(,w ,start-id ,start-line ,pt-id ,pt-line ,pt-col) entry))
                      (when (window-live-p w)
                        (let ((start-pos (and start-id (map-elt step-starts start-id))))
                          (if start-pos
                              (set-window-start w start-pos t)
                            (save-excursion
                              (goto-char (point-min))
                              (forward-line (1- start-line))
                              (set-window-start w (point) t))))
                        (if (eq w (selected-window))
                            (set-window-point w (point))
                          (let ((pt-pos (and pt-id (map-elt step-starts pt-id))))
                            (save-excursion
                              (if pt-pos
                                  (goto-char pt-pos)
                                (goto-char (point-min))
                                (forward-line (1- pt-line)))
                              (move-to-column pt-col)
                              (set-window-point w (point))))))))
                  wins))
        (setq hitl-plan-ui--last-active-id follow-id))
      (hitl-plan-ui--update-directory))))

;;; Entry Points

(defun hitl-plan-ui--resolve-plan (plan-or-id &optional directory)
  "Return the `hitl-plan' for PLAN-OR-ID or signal `user-error'.
A plan ID is looked up in DIRECTORY when given; a plan struct is returned
as is (its own `directory' slot stays authoritative)."
  (cond ((hitl-plan-p plan-or-id) plan-or-id)
        ((stringp plan-or-id)
         (or (hitl-plan-get plan-or-id directory)
             (user-error "No such plan: %s" plan-or-id)))
        (t (user-error "Invalid plan: %S" plan-or-id))))

;;;###autoload
(cl-defun hitl-plan-review (plan-or-id &optional (display t))
  "Create or update the review buffer for PLAN-OR-ID and return it.
DISPLAY (default t) pops the buffer up and selects it; pass nil to only
build the buffer without touching windows or the selected buffer."
  (interactive (list (hitl-plan-ui-read-plan nil "Review plan: ")))
  (let* ((plan (hitl-plan-ui--resolve-plan plan-or-id))
         (buf (get-buffer-create (hitl-plan-ui-buffer-name plan))))
    (with-current-buffer buf
      (unless (derived-mode-p 'hitl-plan-mode)
        (hitl-plan-mode))
      (setq hitl-plan-ui--plan plan)
      (hitl-plan-ui--render plan))
    (when display (pop-to-buffer buf))
    buf))

(defun hitl-plan-ui--age (created)
  "Return a concise age string for the ISO-8601 time string CREATED."
  (let ((unknown "unknown age"))
    (condition-case nil
        (let ((secs (float-time (time-subtract (current-time) (date-to-time created)))))
          (cond ((< secs 60) (format "%ds ago" (max 0 (truncate secs))))
                ((< secs 3600) (format "%dm ago" (truncate (/ secs 60))))
                ((< secs 86400) (format "%dh ago" (truncate (/ secs 3600))))
                (t (format "%dd ago" (truncate (/ secs 86400))))))
      (error unknown))))

(defun hitl-plan-ui--annotate (plan)
  "Return the picker annotation for PLAN."
  (format "[%s] %d/%d steps (%s) — %s"
          (hitl-plan-status plan)
          (hitl-plan-ui--count plan 'done) (length (hitl-plan-steps plan))
          (hitl-plan-ui--age (hitl-plan-created plan))
          (hitl-plan-ui-clean-string
           (or (hitl-plan-description plan)
               (mapconcat (lambda (o) (hitl-plan-describe-op (hitl-plan-domain plan) o))
                          (hitl-plan-ops plan) ", ")))))

(defun hitl-plan-ui--complete (prompt candidates category history)
  "Read one of CANDIDATES, an alist of (NAME . ANNOTATION), and return NAME.
PROMPT is the minibuffer prompt.  CATEGORY and HISTORY are the completion
category symbol and the history variable.  Uses `annotated-completing-read'
when available, else `completing-read' with an annotation function.  A
match is required."
  (if (fboundp 'annotated-completing-read)
      (annotated-completing-read candidates :prompt prompt :category category
                                 :history history :require-match t)
    (completing-read prompt
                     (lambda (str pred action)
                       (if (eq action 'metadata)
                           `(metadata
                             (annotation-function
                              . ,(lambda (c) (when-let* ((a (cdr (assoc c candidates))))
                                               (concat "  " a)))))
                         (complete-with-action action candidates str pred)))
                     nil t nil history)))

(defun hitl-plan-ui-read-from (plans prompt)
  "Prompt with PROMPT for one of PLANS, a non-empty list; return its ID.
Candidates are annotated with status, progress, age and description."
  (hitl-plan-ui--complete
   prompt
   (mapcar (lambda (p) (cons (hitl-plan-id p) (hitl-plan-ui--annotate p))) plans)
   'hitl-plan 'hitl-plan-resume-history))

(defun hitl-plan-ui-read-plan (statuses prompt &optional directory domain)
  "Prompt with PROMPT for a plan in STATUSES (nil for all); return its ID.
DIRECTORY and DOMAIN restrict the candidates as in `hitl-plan-list'."
  (let ((plans (hitl-plan-list statuses directory domain)))
    (unless plans (user-error "No matching plans"))
    (hitl-plan-ui-read-from plans prompt)))

;;;###autoload
(defun hitl-plan-resume (&optional plan-id directory domain)
  "Resume an unfinished plan PLAN-ID (prompting if nil) in its review buffer.
The picker lists plans that are draft, paused, or running; DIRECTORY and
DOMAIN restrict both the picker and the lookup of PLAN-ID."
  (interactive)
  (let ((id (or plan-id
                (hitl-plan-ui-read-plan '(draft paused running) "Resume plan: "
                                        directory domain))))
    (hitl-plan-review (or (hitl-plan-get id directory domain)
                          (user-error "No such plan: %s" id)))))

;;; Commands

(defun hitl-plan-ui--decision-steps (plan &optional statuses)
  "Return decision steps of PLAN in order, optionally filtered by STATUSES."
  (seq-filter
   (lambda (step)
     (and (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
          (or (null statuses)
              (memq (hitl-plan-step-status step) statuses))))
   (hitl-plan-steps plan)))

(defun hitl-plan-ui--decision-summary (plan)
  "Return a header summary line for decision steps in PLAN, or nil."
  (when-let* ((steps (hitl-plan-ui--decision-steps plan)))
    (let* ((total (length steps))
           (decided (seq-count (lambda (s) (memq (hitl-plan-step-status s) '(ready done)))
                               steps))
           (pending (seq-count (lambda (s) (eq (hitl-plan-step-status s) 'pending))
                               steps))
           (waiting (seq-count (lambda (s) (eq (hitl-plan-step-status s) 'waiting))
                               steps))
           (risky (seq-count (lambda (s)
                               (and (memq (hitl-plan-step-status s) '(pending waiting))
                                    (plist-get (hitl-plan-step-target s) :risky)))
                             steps))
           (parts (delq nil
                        (list (when (> pending 0) (format "%d pending" pending))
                              (when (> waiting 0) (format "%d waiting" waiting))
                              (when (> risky 0) (format "%d risky awaiting answer" risky))))))
      (format "Decisions:   %d/%d decided%s (TAB fold)"
              decided total
              (if parts (concat " (" (string-join parts ", ") ")") "")))))

(defun hitl-plan-ui--insert-decision-details (step)
  "Insert readable, sanitized details for decision STEP."
  (let* ((target (hitl-plan-step-target step))
         (status (hitl-plan-step-status step))
         (meta (hitl-plan-step-meta step))
         (default (plist-get target :default))
         (answered (memq status '(ready done)))
         (response (hitl-plan-step-response step))
         (detail-start (point)))
    (when-let* ((prompt (plist-get target :prompt)))
      (insert "    Prompt:   " (hitl-plan-ui-clean-string prompt 1000) "\n"))
    (when-let* ((ctx (plist-get target :context)))
      (insert "    Context:  " (hitl-plan-ui-clean-string ctx 1000) "\n"))
    (insert "    Policy:   "
            (hitl-plan-ui-clean-string (hitl-plan-decide-policy step) 100)
            (if (plist-get target :risky) " [RISKY]" "")
            "\n")
    (when-let* ((options (plist-get target :options)))
      (insert "    Options:\n")
      (dolist (opt options)
        (insert "      - "
                (hitl-plan-ui-clean-string (cdr opt) 200)
                (if (equal (car opt) default) " [default]" "")
                (if (and answered (equal (car opt) response)) " [chosen]" "")
                "\n")))
    (when answered
      (insert "    Response: "
              (hitl-plan-ui-clean-string (hitl-plan-ui--option-label step response) 200)
              (if-let* ((who (plist-get meta :answered-by)))
                  (format " (answered by %s%s)"
                          (hitl-plan-ui-clean-string who 60)
                          (if-let* ((at (plist-get meta :answered-at)))
                              (concat " @ " (hitl-plan-ui-clean-string at 40))
                            ""))
                "")
              "\n"))
    (when-let* ((history (hitl-plan-step-history step)))
      (insert "    History:  " (hitl-plan-ui-clean-string history 1000) "\n"))
    (add-text-properties detail-start (point) (list 'hitl-plan-step step))))

(defun hitl-plan-ui-toggle-decision ()
  "Toggle details for the decision at point."
  (interactive)
  (let* ((step (hitl-plan-ui--step))
         (step-id (hitl-plan-step-id step)))
    (unless (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
      (user-error "No decision at point"))
    (setq hitl-plan-ui--open-decisions
          (if (memq step-id hitl-plan-ui--open-decisions)
              (remq step-id hitl-plan-ui--open-decisions)
            (cons step-id hitl-plan-ui--open-decisions)))
    (hitl-plan-ui--render (hitl-plan-ui--plan))))

(defun hitl-plan-ui-toggle-all-decisions ()
  "Expand all decision details if any are collapsed, otherwise collapse all."
  (interactive)
  (let* ((plan (hitl-plan-ui--plan))
         (ids (mapcar #'hitl-plan-step-id (hitl-plan-ui--decision-steps plan))))
    (unless ids
      (user-error "No decisions in this plan"))
    (setq hitl-plan-ui--open-decisions
          (if (seq-every-p (lambda (id) (memq id hitl-plan-ui--open-decisions)) ids)
              nil
            ids))
    (hitl-plan-ui--render plan)))

(defun hitl-plan-ui--goto-step-id (step-id)
  "Move point to the first line belonging to STEP-ID in the current buffer."
  (let ((found nil))
    (save-excursion
      (goto-char (point-min))
      (while (and (not found) (not (eobp)))
        (let ((step (get-text-property (point) 'hitl-plan-step)))
          (when (and step (eql (hitl-plan-step-id step) step-id))
            (setq found (point))))
        (unless found (forward-line 1))))
    (when found
      (goto-char found)
      (when-let* ((win (get-buffer-window (current-buffer) t)))
        (set-window-point win found)))))

(defun hitl-plan-ui--review-decision-choices (step)
  "Build completion entries (DISPLAY ANNOTATION ACTION . VALUE) for STEP."
  (let* ((target (hitl-plan-step-target step))
         (options (plist-get target :options))
         (default (plist-get target :default))
         (risky (plist-get target :risky))
         (answered (eq (hitl-plan-step-status step) 'ready))
         (current (hitl-plan-step-response step))
         (raw-labels (mapcar (lambda (opt) (hitl-plan-ui-clean-string (cdr opt) 100))
                             options))
         (has-dups (/= (length raw-labels) (length (seq-uniq raw-labels #'equal))))
         (entries nil))
    (cl-mapc
     (lambda (opt label)
       (let* ((val (car opt))
              (display (if has-dups
                           (format "%s (%s)" label (hitl-plan-ui-clean-string val 40))
                         label))
              (tags (delq nil
                          (list (when (equal val default) "[default]")
                                (when (and answered (equal val current)) "[current]")))))
         (push (cons display
                     (cons (string-join tags " ")
                           (cons 'answer val)))
               entries)))
     options raw-labels)
    (setq entries (nreverse entries))
    (unless risky
      (setq entries
            (append entries
                    (list (cons (format "Policy: assume default (%s)"
                                        (hitl-plan-ui-clean-string
                                         (hitl-plan-ui--option-label step default) 60))
                                (cons "use default at execution"
                                      '(policy . assume-default)))))))
    (append entries
            (list (cons "Policy: must stop"
                        (cons "pause for input at execution" '(policy . must-stop)))
                  (cons "Skip (leave unchanged)"
                        (cons "keep current decision state" '(skip . nil)))))))

(defun hitl-plan-ui-review-decisions ()
  "Review and decide all unfinished decision points ahead of time.
Walks every `pending', `waiting', and `ready' decision step in plan order,
expanding details in the review buffer and saving each choice immediately.
Never executes the plan; press \\[hitl-plan-ui-execute] once review is done."
  (interactive)
  (when (hitl-plan-restricted-p)
    (user-error "Decision review requires human interaction"))
  (let* ((plan (hitl-plan-ui--plan))
         (steps (hitl-plan-ui--decision-steps plan '(pending waiting ready)))
         (total (length steps))
         (answered 0)
         (policy-set 0)
         (unchanged 0)
         (index 0))
    (unless steps
      (user-error "No unfinished decisions in this plan"))
    (setq hitl-plan-ui--open-decisions
          (seq-uniq (append (mapcar #'hitl-plan-step-id steps)
                            hitl-plan-ui--open-decisions)
                    #'eql))
    (unwind-protect
        (dolist (step steps)
          (cl-incf index)
          (when (buffer-live-p (current-buffer))
            (hitl-plan-ui--render plan)
            (hitl-plan-ui--goto-step-id (hitl-plan-step-id step)))
          (let* ((target (hitl-plan-step-target step))
                 (risky (plist-get target :risky))
                 (prompt (format "[%d/%d%s] %s: "
                                 index total
                                 (if risky " RISKY" "")
                                 (hitl-plan-ui-clean-string
                                  (or (plist-get target :prompt) "Decision") 80)))
                 (table (hitl-plan-ui--review-decision-choices step))
                 (cands (mapcar (lambda (e) (cons (car e) (cadr e))) table))
                 (picked (hitl-plan-ui--complete
                          prompt cands 'hitl-plan-decision nil))
                 (action (cddr (assoc picked table))))
            (pcase action
              (`(answer . ,val)
               (hitl-plan-decide-answer-step plan step val)
               (cl-incf answered))
              (`(policy . ,pol)
               (hitl-plan-decide-check-policy plan step pol)
               (setf (hitl-plan-step-meta step)
                     (plist-put (copy-sequence (hitl-plan-step-meta step)) :policy pol))
               (cond
                ((and (eq (hitl-plan-step-status step) 'waiting)
                      (eq pol 'assume-default))
                 (hitl-plan-decide-answer-step plan step (plist-get target :default))
                 (cl-incf answered))
                (t
                 (when (eq (hitl-plan-step-status step) 'ready)
                   (hitl-plan-ui--update-ready-decision plan step pol))
                 (hitl-plan-save plan)
                 (cl-incf policy-set))))
              (_
               (cl-incf unchanged)))))
      (when (buffer-live-p (current-buffer))
        (hitl-plan-ui--render plan))
      (hitl-plan-ui--update-indicator))
    (message "Reviewed %d decision(s): %d answered, %d policy set, %d unchanged%s"
             total answered policy-set unchanged
             (if (> answered 0) " (run c/x to execute)" ""))))

(defun hitl-plan-ui--option-label (step value)
  "Return the display label for VALUE in decision STEP, or formatted VALUE."
  (or (cdr (assoc value (plist-get (hitl-plan-step-target step) :options)))
      (format "%S" value)))

(defun hitl-plan-ui--common-decision-options (steps)
  "Return option alist shared by every decision step in STEPS, or nil."
  (when steps
    (let ((first (plist-get (hitl-plan-step-target (car steps)) :options))
          (rest (cdr steps)))
      (seq-filter
       (lambda (opt)
         (seq-every-p
          (lambda (step)
            (assoc (car opt)
                   (plist-get (hitl-plan-step-target step) :options)))
          rest))
       first))))

(defun hitl-plan-ui--read-decision-policy (steps)
  "Interactively choose a decision policy for unfinished decision STEPS."
  (unless steps
    (user-error "No unfinished decisions in this plan"))
  (let* ((common (hitl-plan-ui--common-decision-options steps))
         (choices (append
                   '(("assume-default" . assume-default)
                     ("must-stop" . must-stop))
                   (if common
                       (mapcar (lambda (opt)
                                 (cons (format "set: %s"
                                               (hitl-plan-ui-clean-string
                                                (cdr opt) 60))
                                       (cons 'set (car opt))))
                               common)
                     '(("set" . __read__)))))
         (picked (completing-read "Decision policy: "
                                  (mapcar #'car choices) nil t))
         (val (cdr (assoc picked choices))))
    (if (eq val '__read__)
        (cons 'set (read (read-string "Preset value (Lisp data): ")))
      val)))

(defun hitl-plan-ui--update-ready-decision (plan step policy)
  "Replace the human answer on ready STEP or let PLAN reevaluate POLICY."
  (if (and (eq (car-safe policy) 'set) (not (hitl-plan-restricted-p)))
      (hitl-plan-decide-answer-step plan step (cdr policy))
    (setf (hitl-plan-step-status step) 'pending
          (hitl-plan-step-response step) nil
          (hitl-plan-step-meta step)
          (thread-first (copy-sequence (hitl-plan-step-meta step))
                        (plist-put :answered-by nil)
                        (plist-put :answered-at nil)))))

(defun hitl-plan-ui-set-decision-policy (plan step policy)
  "Set POLICY on decision STEP of PLAN; answer and resume a waiting step.
For risky decisions, an explicit `(set . VALUE)' from an unrestricted
human records a human answer while keeping policy `must-stop'."
  (let ((status (hitl-plan-step-status step))
        (risky (plist-get (hitl-plan-step-target step) :risky))
        (set-p (eq (car-safe policy) 'set)))
    (unless (memq status '(pending waiting ready))
      (user-error "Only pending, waiting, or ready decisions can be edited"))
    (cond
     ((and risky set-p (not (hitl-plan-restricted-p)))
      (hitl-plan-decide-answer-step plan step (cdr policy))
      (when (eq status 'waiting)
        (if (hitl-plan-async-plan-p plan)
            (hitl-plan-execute-async plan)
          (hitl-plan-execute plan))))
     (t
      (if (and (eq status 'waiting) set-p (not (hitl-plan-restricted-p)))
          (hitl-plan-decide-resolve (hitl-plan-step-target step) policy)
        (hitl-plan-decide-check-policy plan step policy))
      (setf (hitl-plan-step-meta step)
            (plist-put (hitl-plan-step-meta step) :policy policy))
      (let ((result (hitl-plan-decide-resolve (hitl-plan-step-target step) policy)))
        (cond
         ((and (eq status 'waiting) (plist-member result :value))
          (progn
              (hitl-plan-resolve-step plan (hitl-plan-step-id step)
                                      (plist-get result :value))
              (if (hitl-plan-async-plan-p plan)
                  (hitl-plan-execute-async plan)
                (hitl-plan-execute plan))))
         ((eq status 'ready)
          (hitl-plan-ui--update-ready-decision plan step policy)
          (hitl-plan-save plan))
         (t (hitl-plan-save plan))))))
    (hitl-plan-ui-refresh-plan plan)))

(defun hitl-plan-ui-set-decision-policies (policy &optional confirm)
  "Set POLICY on unfinished decisions, validating all before changing any.
For risky decisions, an explicit `(set . VALUE)' from an unrestricted
human records human answers while keeping policy `must-stop'.  When
CONFIRM is non-nil, confirm once before answering risky decisions in
bulk.  Resolve waiting decisions when POLICY supplies a value, then
resume once."
  (interactive
   (let* ((plan (hitl-plan-ui--plan))
          (steps (hitl-plan-ui--decision-steps plan '(pending waiting ready))))
     (list (hitl-plan-ui--read-decision-policy steps) t)))
  (let* ((plan (hitl-plan-ui--plan))
         (steps (hitl-plan-ui--decision-steps plan '(pending waiting ready)))
         (set-p (eq (car-safe policy) 'set))
         (human-set-p (and set-p (not (hitl-plan-restricted-p))))
         (risky-steps (seq-filter
                       (lambda (step)
                         (plist-get (hitl-plan-step-target step) :risky))
                       steps))
         (answered nil))
    (dolist (step steps)
      (let ((status (hitl-plan-step-status step))
            (risky (plist-get (hitl-plan-step-target step) :risky)))
        (if (and human-set-p (or (eq status 'waiting) risky))
            (hitl-plan-decide-resolve (hitl-plan-step-target step) policy)
          (hitl-plan-decide-check-policy plan step policy))))
    (when (and confirm human-set-p risky-steps
               (not (yes-or-no-p
                     (format "Apply %S to %d risky decision(s)? "
                             (hitl-plan-ui--option-label (car risky-steps)
                                                         (cdr policy))
                             (length risky-steps)))))
      (user-error "Aborted"))
    (dolist (step steps)
      (let ((status (hitl-plan-step-status step))
            (risky (plist-get (hitl-plan-step-target step) :risky)))
        (if (and risky human-set-p)
            (progn
              (hitl-plan-decide-answer-step plan step (cdr policy))
              (when (eq status 'waiting)
                (setq answered t)))
          (setf (hitl-plan-step-meta step)
                (plist-put (hitl-plan-step-meta step) :policy policy))
          (if (eq status 'waiting)
              (let ((result (hitl-plan-decide-resolve
                             (hitl-plan-step-target step) policy)))
                (when (plist-member result :value)
                  (hitl-plan-resolve-step plan (hitl-plan-step-id step)
                                          (plist-get result :value))
                  (setq answered t)))
            (when (eq status 'ready)
              (hitl-plan-ui--update-ready-decision plan step policy))))))
    (hitl-plan-save plan)
    (when answered
      (if (hitl-plan-async-plan-p plan)
          (hitl-plan-execute-async plan)
        (hitl-plan-execute plan)))
    (hitl-plan-ui--render plan)))

(defun hitl-plan-ui--decision-suffixes (plan step)
  "Build unique option and policy suffixes for STEP in PLAN."
  (let* ((options (plist-get (hitl-plan-step-target step) :options))
         (buffer (current-buffer))
         (index 0)
         (suffixes
          (mapcar
           (lambda (option)
             (when (>= index 26)
               (user-error "Decision menus support at most 26 options"))
             (prog1
                 (list (char-to-string (+ ?a index))
                       (hitl-plan-ui-clean-string (cdr option))
                       (lambda ()
                         (interactive)
                         (with-current-buffer buffer
                           (hitl-plan-ui-set-decision-policy
                            plan step (cons 'set (car option))))))
               (setq index (1+ index))))
           options)))
    (dolist (entry '(("A" "Assume default" assume-default)
                     ("M" "Must stop" must-stop)
                     ("S" "Set value" set)))
      (let ((policy (nth 2 entry)))
        (setq suffixes
              (append suffixes
                      (list (list (car entry) (cadr entry)
                                  (lambda ()
                                    (interactive)
                                    (with-current-buffer buffer
                                      (hitl-plan-ui-set-decision-policy
                                       plan step
                                       (if (eq policy 'set)
                                           (cons 'set
                                                 (car (nth
                                                       (string-to-number
                                                        (completing-read
                                                         "Option index: "
                                                         (mapcar
                                                          #'number-to-string
                                                          (number-sequence
                                                           0 (1- (length options))))
                                                         nil t))
                                                       options)))
                                         policy))))))))))
    (let ((keys (mapcar #'car suffixes)))
      (unless (= (length keys) (length (seq-uniq keys #'equal)))
        (user-error "Decision menu key collision")))
    suffixes))

(transient-define-prefix hitl-plan-ui--decision-menu ()
  "Choose a decision policy or answer."
  [:class transient-column
   :setup-children
   (lambda (_children)
     (pcase-let ((`(,plan ,step ,buffer) (oref transient--prefix scope)))
       (with-current-buffer buffer
         (transient-parse-suffixes
          'hitl-plan-ui--decision-menu
          (hitl-plan-ui--decision-suffixes plan step)))))])

(defun hitl-plan-ui-decision ()
  "Open an option transient for the decision at point."
  (interactive)
  (let ((step (hitl-plan-ui--step)))
    (unless (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
      (user-error "No decision at point"))
    (transient-setup 'hitl-plan-ui--decision-menu nil nil
                     :scope (list (hitl-plan-ui--plan) step (current-buffer)))))

(defun hitl-plan-ui--plan ()
  "Return the buffer's plan or signal `user-error'."
  (or hitl-plan-ui--plan (user-error "No plan in this buffer")))

(defun hitl-plan-ui--step ()
  "Return the step on the current line or signal `user-error'."
  (or (get-text-property (line-beginning-position) 'hitl-plan-step)
      (user-error "No step on this line")))

(defun hitl-plan-ui--update-indicator ()
  "Refresh the HITL mode line indicator when active."
  (when (and (bound-and-true-p hitl-indicator-mode) (fboundp 'hitl--update-indicator))
    (hitl--update-indicator)))

(defun hitl-plan-ui--confirm-mcp-plan (plan)
  "Ask the user to approve running PLAN when it was created over MCP.
The prompt names the plan, its operations and the number of pending steps.
Signal `user-error' unless the answer is yes.  Plans of other origins are
not asked."
  (when (hitl-plan-origin-mcp-p plan)
    (unless (yes-or-no-p
             (format "Plan %s was created by an agent over MCP.  Run %d step(s) of [%s]? "
                     (hitl-plan-ui-clean-string (hitl-plan-id plan) 60)
                     (hitl-plan-ui--count plan 'pending)
                     (hitl-plan-ui-clean-string
                      (mapconcat (lambda (o) (symbol-name (hitl-plan-op-name o)))
                                 (hitl-plan-ops plan) ", ")
                      80)))
      (user-error "Plan %s not executed" (hitl-plan-id plan)))))

(defun hitl-plan-ui-execute ()
  "Execute the pending steps of the current plan and refresh.
A plan created over MCP first needs an explicit `yes-or-no-p' approval."
  (interactive)
  (let ((plan (hitl-plan-ui--plan)))
    (cond
     ((hitl-plan-async-running-p plan)
      (if (hitl-plan-async-paused-p plan)
          (progn
            (hitl-plan-async-resume plan)
            (message "Resumed plan %s" (hitl-plan-ui-clean-string (hitl-plan-id plan) 60)))
        (message "Plan %s is already running" (hitl-plan-ui-clean-string (hitl-plan-id plan) 60))))
     ((hitl-plan-async-plan-p plan)
      (hitl-plan-ui--confirm-mcp-plan plan)
      (when (eq (hitl-plan-log-notes plan) 'each)
        (hitl-plan-ui--prompt-step-notes plan))
      (hitl-plan-execute-async plan)
      (when (buffer-live-p (current-buffer))
        (hitl-plan-ui--render plan))
      (hitl-plan-ui--update-indicator)
      (message "Started plan %s asynchronously" (hitl-plan-ui-clean-string (hitl-plan-id plan) 60)))
     (t
      (hitl-plan-ui--confirm-mcp-plan plan)
      (when (eq (hitl-plan-log-notes plan) 'each)
        (hitl-plan-ui--prompt-step-notes plan))
      (unwind-protect (hitl-plan-execute plan)
        (when (buffer-live-p (current-buffer))
          (hitl-plan-ui--render plan))
        (hitl-plan-ui--update-indicator))
      (let ((skipped (hitl-plan-ui--count plan 'skipped)))
        (message "Plan %s [%s]: %d done, %d failed%s"
                 (hitl-plan-ui-clean-string (hitl-plan-id plan) 60)
                 (hitl-plan-status plan)
                 (hitl-plan-ui--count plan 'done)
                 (hitl-plan-ui--count plan 'failed)
                 (if (> skipped 0)
                     (format ", %d skipped" skipped)
                   "")))))))

(defun hitl-plan-ui-execute-one ()
  "Execute exactly one pending step of the current plan, then stay paused.
Same MCP approval as `hitl-plan-ui-execute'; per-step notes are not
prompted for (set them beforehand with \\[hitl-plan-ui-edit-note])."
  (interactive)
  (let ((plan (hitl-plan-ui--plan)))
    (hitl-plan-ui--confirm-mcp-plan plan)
    (unwind-protect (hitl-plan-execute-one plan)
      (when (buffer-live-p (current-buffer))
        (hitl-plan-ui--render plan))
      (hitl-plan-ui--update-indicator))
    (message "Plan %s [%s]: %d done, %d pending"
             (hitl-plan-ui-clean-string (hitl-plan-id plan) 60) (hitl-plan-status plan)
             (hitl-plan-ui--count plan 'done) (hitl-plan-ui--count plan 'pending))))

(defun hitl-plan-ui-toggle-pause ()
  "Pause or resume an active asynchronous plan execution."
  (interactive)
  (let ((plan (hitl-plan-ui--plan)))
    (unless (hitl-plan-async-running-p plan)
      (user-error "Plan %s has no active async execution" (hitl-plan-id plan)))
    (if (hitl-plan-async-paused-p plan)
        (progn
          (hitl-plan-async-resume plan)
          (message "Resumed plan %s" (hitl-plan-ui-clean-string (hitl-plan-id plan) 60)))
      (hitl-plan-async-pause plan)
      (message "Paused plan %s" (hitl-plan-ui-clean-string (hitl-plan-id plan) 60)))))

(defun hitl-plan-ui-cancel ()
  "Cancel active asynchronous execution for the current plan."
  (interactive)
  (let ((plan (hitl-plan-ui--plan)))
    (unless (hitl-plan-async-running-p plan)
      (user-error "Plan %s has no active async execution" (hitl-plan-id plan)))
    (when (yes-or-no-p (format "Cancel active execution of plan %s? " (hitl-plan-id plan)))
      (hitl-plan-async-cancel plan)
      (hitl-plan-ui--update-indicator)
      (message "Cancelled plan %s" (hitl-plan-ui-clean-string (hitl-plan-id plan) 60)))))

(defun hitl-plan-ui-set-delay (delay)
  "Set inter-step yield DELAY in seconds for the current plan."
  (interactive
   (let* ((plan (hitl-plan-ui--plan))
          (stats (hitl-plan-async-stats plan))
          (cur (or (plist-get stats :delay) 0.005)))
     (list (read-number "Yield delay between steps (seconds): " cur))))
  (let* ((plan (hitl-plan-ui--plan))
         (new-delay (hitl-plan-async-set-yield-delay plan delay)))
    (message "Plan %s yield delay set to %.3fs"
             (hitl-plan-ui-clean-string (hitl-plan-id plan) 60) new-delay)))

(defun hitl-plan-ui-slow-down (&optional factor)
  "Increase inter-step yield delay for the current plan by FACTOR (default 2.0)."
  (interactive)
  (let* ((plan (hitl-plan-ui--plan))
         (cur (or (plist-get (hitl-plan-async-stats plan) :delay) 0.005))
         (mult (if (numberp factor) (max 1.1 (float factor)) 2.0)))
    (hitl-plan-ui-set-delay (max 0.1 (* cur mult)))))

(defun hitl-plan-ui-speed-up (&optional factor)
  "Decrease inter-step yield delay for the current plan by FACTOR (default 2.0)."
  (interactive)
  (let* ((plan (hitl-plan-ui--plan))
         (cur (or (plist-get (hitl-plan-async-stats plan) :delay) 0.005))
         (div (if (numberp factor) (max 1.1 (float factor)) 2.0)))
    (hitl-plan-ui-set-delay (max 0.005 (/ (float cur) div)))))

(defun hitl-plan-ui-toggle-confirm ()
  "Toggle per-step intermediate confirmation for the current plan."
  (interactive)
  (let* ((plan (hitl-plan-ui--plan))
         (cur (plist-get (hitl-plan-async-stats plan) :confirm))
         (new-val (hitl-plan-async-set-confirm plan (not cur))))
    (message "Plan %s intermediate confirmation %s"
             (hitl-plan-ui-clean-string (hitl-plan-id plan) 60)
             (if new-val "enabled" "disabled"))))

(defun hitl-plan-ui-set-concurrency (workers)
  "Set max concurrent async WORKERS for the current plan."
  (interactive
   (let* ((plan (hitl-plan-ui--plan))
          (cur (or (plist-get (hitl-plan-async-stats plan) :concurrency) 1)))
     (list (read-number "Concurrent workers (1+): " cur))))
  (let* ((plan (hitl-plan-ui--plan))
         (new-conc (hitl-plan-async-set-concurrency plan workers)))
    (message "Plan %s worker concurrency set to %d"
             (hitl-plan-ui-clean-string (hitl-plan-id plan) 60) new-conc)))

(defun hitl-plan-ui--reopen-if-pending (plan)
  "Reopen a complete PLAN when it has pending steps."
  (when (and (eq (hitl-plan-status plan) 'complete)
             (seq-some (lambda (step) (eq (hitl-plan-step-status step) 'pending))
                       (hitl-plan-steps plan)))
    (setf (hitl-plan-status plan) 'paused)))

(defun hitl-plan-ui-toggle-skip ()
  "Toggle the step at point between pending and skipped."
  (interactive)
  (let ((plan (hitl-plan-ui--plan))
        (step (hitl-plan-ui--step)))
    (pcase (hitl-plan-step-status step)
      ('pending (setf (hitl-plan-step-status step) 'skipped
                      (hitl-plan-step-message step) "skipped by user"))
      ('skipped (setf (hitl-plan-step-status step) 'pending
                      (hitl-plan-step-message step) nil))
      (st (user-error "Cannot toggle step with status `%s'" st)))
    (hitl-plan-ui--reopen-if-pending plan)
    (hitl-plan-save plan)
    (hitl-plan-ui--render plan)
    (unless (and hitl-plan-ui-follow
                 (not (eq (hitl-plan-step-status step) 'pending)))
      (forward-line 1))))

(defun hitl-plan-ui--set-all-selection (selected)
  "Set all pending or skipped steps to SELECTED and save the plan."
  (let ((plan (hitl-plan-ui--plan)))
    (seq-do (lambda (step)
              (when (eq (hitl-plan-step-status step)
                        (if selected 'skipped 'pending))
                (setf (hitl-plan-step-status step) (if selected 'pending 'skipped)
                      (hitl-plan-step-message step) (unless selected "skipped by user"))))
            (hitl-plan-steps plan))
    (hitl-plan-ui--reopen-if-pending plan)
    (hitl-plan-save plan)
    (hitl-plan-ui--render plan)))

(defun hitl-plan-ui-skip-all ()
  "Skip all pending steps in the current plan."
  (interactive)
  (hitl-plan-ui--set-all-selection nil))

(defun hitl-plan-ui-select-all ()
  "Select all skipped steps in the current plan."
  (interactive)
  (hitl-plan-ui--set-all-selection t))

(defun hitl-plan-ui--read-registered-op (domain &optional prompt)
  "Prompt with PROMPT for a registered op in DOMAIN and read its args.
Returns a `hitl-plan-op' struct."
  (let* ((cands (mapcar (lambda (spec)
                          (cons (symbol-name (hitl-plan-op-spec-name spec))
                                (format "[%c] %s"
                                        (or (hitl-plan-op-spec-key spec) ?\s)
                                        (or (hitl-plan-op-spec-label spec) ""))))
                        (hitl-plan-registered-ops domain)))
         (_ (unless cands (user-error "No operations registered")))
         (choice (hitl-plan-ui--complete (or prompt "Operation: ") cands
                                         'hitl-plan-op 'hitl-plan-op-history))
         (spec (or (hitl-plan-get-op domain choice)
                   (user-error "Unknown operation: %s" choice)))
         (args (when-let* ((reader (hitl-plan-op-spec-read-args spec)))
                 (funcall reader))))
    (hitl-plan-op--make :name (hitl-plan-op-spec-name spec) :args args)))

(defun hitl-plan-ui-add-op ()
  "Prompt for a registered operation and add it to the current plan."
  (interactive)
  (let* ((plan (hitl-plan-ui--plan))
         (op (hitl-plan-ui--read-registered-op (hitl-plan-domain plan)
                                               "Add operation: ")))
    (hitl-plan-add-op plan op)
    (hitl-plan-ui--render plan)))

(defun hitl-plan-ui-edit-step (&optional all-matching)
  "Edit the operation for the step at point from offered alternatives.
Offers domain/operation alternatives for the step (plus \"Other
operation...\" to choose any registered operation).  With prefix arg
ALL-MATCHING, apply the choice to all pending/failed steps sharing the
same current operation."
  (interactive "P")
  (let* ((plan (hitl-plan-ui--plan))
         (step (hitl-plan-ui--step))
         (_ (when (memq (hitl-plan-status plan) '(running discarded))
              (user-error "Cannot edit a %s plan" (hitl-plan-status plan))))
         (_ (when (eq (hitl-plan-step-status step) 'done)
              (user-error "Cannot edit a completed step")))
         (domain (hitl-plan-domain plan))
         (orig-op (hitl-plan-step-op step))
         (alts (hitl-plan-step-alternatives plan step))
         (new-op
          (if (null alts)
              (hitl-plan-ui--read-registered-op domain "Step operation: ")
            (let* ((other-label "Other operation...")
                   (table (append
                           (mapcar (lambda (alt)
                                     (cons (plist-get alt :label)
                                           (cons (or (plist-get alt :annotation) "")
                                                 (plist-get alt :op))))
                                   alts)
                           (list (cons other-label
                                       (cons "Pick any registered operation" nil)))))
                   (cands (mapcar (lambda (entry) (cons (car entry) (cadr entry)))
                                  table))
                   (choice (hitl-plan-ui--complete
                            (format "Edit step %s: "
                                    (hitl-plan-ui-clean-string (hitl-plan-step-id step) 6))
                            cands 'hitl-plan-op 'hitl-plan-op-history)))
              (if (equal choice other-label)
                  (hitl-plan-ui--read-registered-op domain "Step operation: ")
                (cddr (assoc choice table)))))))
    (hitl-plan-set-step-op
     plan step new-op
     (when all-matching
       (lambda (candidate)
         (let ((cop (hitl-plan-step-op candidate)))
           (and cop orig-op
                (eq (hitl-plan-op-name cop) (hitl-plan-op-name orig-op))
                (equal (hitl-plan-op-args cop) (hitl-plan-op-args orig-op)))))))
    (hitl-plan-ui--render plan)
    (hitl-plan-ui--update-indicator)))

(defun hitl-plan-ui--prompt-step-notes (plan)
  "Prompt for a note for each pending step of PLAN, then save PLAN.
An empty answer clears the step's note; the current note is the default."
  (dolist (step (hitl-plan-steps plan))
    (when (eq (hitl-plan-step-status step) 'pending)
      (let* ((cols (hitl-plan-ui--format-target plan step))
             (n (read-string (format "Note for step %s (%s %s): "
                                     (hitl-plan-ui-clean-string (hitl-plan-step-id step) 6)
                                     (car cols) (cdr cols))
                             (hitl-plan-step-note step))))
        (setf (hitl-plan-step-note step) (unless (string-empty-p n) n)))))
  (hitl-plan-save plan))

(defun hitl-plan-ui-edit-note ()
  "Edit the step note (in `each' mode, on a step line) or the plan note."
  (interactive)
  (let* ((plan (hitl-plan-ui--plan))
         (step (and (eq (hitl-plan-log-notes plan) 'each)
                    (get-text-property (line-beginning-position) 'hitl-plan-step))))
    (if step
        (let ((n (read-string (format "Step %d note: " (hitl-plan-step-id step))
                              (hitl-plan-step-note step))))
          (setf (hitl-plan-step-note step) (unless (string-empty-p n) n)))
      (let ((n (read-string "Plan log note: " (hitl-plan-note plan))))
        (setf (hitl-plan-note plan) (unless (string-empty-p n) n))
        (when (and (not (string-empty-p n)) (eq (hitl-plan-log-notes plan) 'ignore))
          (setf (hitl-plan-log-notes plan) 'one))))
    (hitl-plan-save plan)
    (hitl-plan-ui--render plan)))

(defun hitl-plan-ui-cycle-log-notes ()
  "Cycle the plan's log-notes mode: ignore, one, each.
Entering `one' prompts for the plan note when empty; entering `each'
prompts for a note on every pending step."
  (interactive)
  (let* ((plan (hitl-plan-ui--plan))
         (next (pcase (hitl-plan-log-notes plan)
                 ('ignore 'one) ('one 'each) (_ 'ignore))))
    (setf (hitl-plan-log-notes plan) next)
    (pcase next
      ('one (when (string-empty-p (or (hitl-plan-note plan) ""))
              (let ((n (read-string "Plan log note: ")))
                (setf (hitl-plan-note plan) (unless (string-empty-p n) n)))))
      ('each (hitl-plan-ui--prompt-step-notes plan)))
    (hitl-plan-save plan)
    (hitl-plan-ui--render plan)))

(defun hitl-plan-ui-visit-target ()
  "Visit the target of the step at point in another window."
  (interactive)
  (let* ((plan (hitl-plan-ui--plan))
         (step (hitl-plan-ui--step))
         (domain (hitl-plan-get-domain (hitl-plan-domain plan)))
         (visit (and domain (hitl-plan-domain-visit-target domain))))
    (unless visit (user-error "Domain %s cannot visit targets" (hitl-plan-domain plan)))
    (unless (funcall visit (hitl-plan-step-target step) t)
      (user-error "Target no longer resolves"))))

(defun hitl-plan-ui-refresh-plan (plan)
  "Re-render PLAN's review buffer if it is live; return the buffer or nil.
For callers (such as the MCP tools) that change PLAN outside the buffer."
  (when-let* ((buf (get-buffer (hitl-plan-ui-buffer-name plan)))
              ((buffer-live-p buf)))
    (with-current-buffer buf
      (setq hitl-plan-ui--plan plan)
      (hitl-plan-ui--render plan))
    buf))

(defun hitl-plan-ui-refresh ()
  "Reload the current plan from disk and re-render."
  (interactive)
  (let* ((plan (hitl-plan-ui--plan))
         (fresh (or (hitl-plan-load (hitl-plan-id plan) (hitl-plan-directory plan))
                    plan)))
    (setq hitl-plan-ui--plan fresh)
    (hitl-plan-ui--render fresh)))

(defun hitl-plan-ui--update-directory ()
  "Set the working directory from the step at point or the buffer fallback."
  (setq default-directory
        (or (get-text-property (line-beginning-position) 'hitl-plan-directory)
            hitl-plan-ui--default-directory default-directory)))

(defun hitl-plan-ui-retry ()
  "Reset failed steps of the current plan for another execution."
  (interactive)
  (let ((plan (hitl-plan-ui--plan)))
    (hitl-plan-reset plan '(failed))
    (hitl-plan-ui--render plan)
    (hitl-plan-ui--update-indicator)))

(defun hitl-plan-ui-reset ()
  "Reset all steps after confirming the risk of repeating side effects."
  (interactive)
  (let ((plan (hitl-plan-ui--plan)))
    (when (yes-or-no-p "Reset ALL steps, potentially repeating side effects? ")
      (hitl-plan-reset plan)
      (hitl-plan-ui--render plan)
      (hitl-plan-ui--update-indicator))))

(defun hitl-plan-ui-regenerate ()
  "Regenerate the plan's targets after confirming loss of step progress."
  (interactive)
  (let ((plan (hitl-plan-ui--plan)))
    (when (yes-or-no-p "Regenerate targets, losing progress and risking repeated side effects? ")
      (hitl-plan-regenerate plan)
      (hitl-plan-ui--render plan)
      (hitl-plan-ui--update-indicator))))

(defun hitl-plan-ui-recover-step ()
  "Dispatch the domain's recovery action for the failed step at point."
  (interactive)
  (let* ((plan (hitl-plan-ui--plan))
         (step (hitl-plan-ui--step))
         (domain (hitl-plan-get-domain (hitl-plan-domain plan)))
         (callback (and domain (hitl-plan-domain-recover-step domain)))
         (default-directory (or (hitl-plan-step-directory plan step)
                                default-directory)))
    (unless (eq (hitl-plan-step-status step) 'failed)
      (user-error "Only failed steps have recovery actions"))
    (unless callback
      (user-error "Domain %s has no recovery action" (hitl-plan-domain plan)))
    (funcall callback plan step)))

(defun hitl-plan-ui-discard ()
  "Discard the current plan after confirmation and close its buffer."
  (interactive)
  (let ((plan (hitl-plan-ui--plan)))
    (when (yes-or-no-p (format "Discard plan %s? " (hitl-plan-id plan)))
      (when (hitl-plan-async-running-p plan)
        (hitl-plan-async-cancel plan "discarded"))
      (hitl-plan-discard plan)
      (hitl-plan-ui--update-indicator)
      (if (get-buffer-window (current-buffer))
          (quit-window t)
        (kill-buffer (current-buffer))))))

(defun hitl-plan-ui--kill-query ()
  "Confirm before killing a buffer whose plan has active async execution."
  (if (and hitl-plan-ui--plan
           (hitl-plan-async-running-p hitl-plan-ui--plan))
      (when (yes-or-no-p (format "Plan %s has active async work; cancel and close? "
                                 (hitl-plan-id hitl-plan-ui--plan)))
        (hitl-plan-async-cancel hitl-plan-ui--plan "buffer killed")
        t)
    t))

(defvar-keymap hitl-plan-mode-map
  :doc "Keymap for `hitl-plan-mode'."
  :parent special-mode-map
  "C-c C-c" #'hitl-plan-ui-execute
  "c"       #'hitl-plan-ui-execute
  "x"       #'hitl-plan-ui-execute
  "o"       #'hitl-plan-ui-execute-one
  "p"       #'hitl-plan-ui-toggle-pause
  "SPC"     #'hitl-plan-ui-toggle-pause
  "b x"     #'hitl-plan-ui-cancel
  "C-c C-k" #'hitl-plan-ui-cancel
  "+"       #'hitl-plan-ui-slow-down
  "="       #'hitl-plan-ui-slow-down
  "-"       #'hitl-plan-ui-speed-up
  "b d"     #'hitl-plan-ui-set-delay
  "i"       #'hitl-plan-ui-toggle-confirm
  "w"       #'hitl-plan-ui-set-concurrency
  "m"       #'hitl-plan-ui-toggle-skip
  "u"       #'hitl-plan-ui-toggle-skip
  "b s"     #'hitl-plan-ui-skip-all
  "b a"     #'hitl-plan-ui-select-all
  "e"       #'hitl-plan-ui-edit-step
  "a"       #'hitl-plan-ui-add-op
  "n"       #'hitl-plan-ui-edit-note
  "b l"     #'hitl-plan-ui-cycle-log-notes
  "RET"     #'hitl-plan-ui-visit-target
  "g"       #'hitl-plan-ui-refresh
  "t"       #'hitl-plan-ui-toggle-follow
  "r"       #'hitl-plan-ui-retry
  "b c"     #'hitl-plan-ui-reset
  "b r"     #'hitl-plan-ui-regenerate
  "f"       #'hitl-plan-ui-recover-step
  "d"       #'hitl-plan-ui-decision
  "TAB"     #'hitl-plan-ui-toggle-decision
  "b t"     #'hitl-plan-ui-toggle-all-decisions
  "S-TAB"   #'hitl-plan-ui-toggle-all-decisions
  "<backtab>" #'hitl-plan-ui-toggle-all-decisions
  "b p"     #'hitl-plan-ui-set-decision-policies
  "b v"     #'hitl-plan-ui-review-decisions
  "k"       #'hitl-plan-ui-discard
  ","       #'hitl-plan-ui-command
  "q"       #'quit-window)

(define-derived-mode hitl-plan-mode special-mode "HITL-Plan"
  "Major mode for reviewing and executing a `hitl-plan'."
  :group 'hitl-plan
  (setq truncate-lines t)
  (setq hitl-plan-ui--default-directory default-directory)
  (add-hook 'post-command-hook #'hitl-plan-ui--update-directory nil t)
  (add-hook 'kill-buffer-query-functions #'hitl-plan-ui--kill-query nil t))

(provide 'hitl-plan-ui)
;;; hitl-plan-ui.el ends here
