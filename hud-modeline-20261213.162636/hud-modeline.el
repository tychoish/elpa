;;; hud-modeline.el --- Modular and lightweight HUD modeline engine -*- lexical-binding: t; -*-

;; Author: Tycho Garen <tycho@tychoish.com>
;; Maintainer: Tycho Garen <tycho@tychoish.com>
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1") (nerd-icons "0.1.0") (annotated-completing-read "0.1.0"))
;; Keywords: convenience, faces, mode-line
;; URL: https://github.com/tychoish/hud-modeline

;;; Commentary:
;; Lightweight modeline replacing doom-modeline.
;; Uses nerd-icons (terminal and GUI), integrates flycheck, eglot, vc, projectile.
;;
;; Segments are stored as alists: ((KEY . hud-modeline-segment) ...).  Each value
;; is a `hud-modeline-segment' struct carrying the rendering function, display
;; name, description, and an enabled flag.  Only enabled segments with non-nil
;; function returns contribute to the rendered mode line.
;;
;; Public segment management API:
;;   `hud-modeline-add-segment'        — register a segment; :fn SYMBOL or :body FORM
;;   `hud-modeline-remove-segment'     — remove a segment entirely
;;   `hud-modeline-override-segment'   — replace an existing segment's function
;;   `hud-modeline-disable-segment'    — suppress a segment without removing it
;;   `hud-modeline-enable-segment'     — re-enable a suppressed segment
;;   `hud-modeline-toggle-segment'     — interactively toggle visibility via ACR
;;   `hud-modeline-move-segment'        — move a segment between left and right blocks
;;   `hud-modeline-set-segment-action'  — attach a mouse-1 command to any segment
;;
;; Public lighter management API:
;;   `hud-modeline-set-lighter'        — configure custom lighter or major-mode rename
;;   `hud-modeline-remove-lighter'     — restore default lighter/name for a mode
;;
;; External packages and use-package blocks should use these functions rather
;; than modifying `hud-modeline-left-segments' / `hud-modeline-right-segments'
;; directly.

;;; Code:

(require 'subr-x)
(require 'map)
(require 'seq)
(require 'cl-lib)

(defvar anzu--current-position)
(defvar anzu--total-matched)
(defvar anzu--state)
(defvar anzu-cons-mode-line-p)
(defvar hud-modeline-mode)
(defvar flycheck-current-errors)

(declare-function anzu--reset-status "anzu")
(declare-function flycheck-count-errors "flycheck")
(declare-function org-collect-keywords "org")
(declare-function nerd-icons-codicon "nerd-icons")
(declare-function nerd-icons-octicon "nerd-icons")
(declare-function nerd-icons-icon-for-buffer "nerd-icons")
(declare-function nerd-icons-icon-for-mode "nerd-icons" (mode &rest arg-overrides))
(declare-function projectile-project-name "projectile")
(declare-function projectile-project-root "projectile")
(declare-function mouse-menu-major-mode-map "mouse")
(declare-function mouse-major-mode-menu "mouse")

(unless (fboundp 'mouse-major-mode-menu)
  (defalias 'mouse-major-mode-menu #'mouse-menu-major-mode-map))

(declare-function mouse-buffer-menu "mouse")
(declare-function annotated-completing-read "annotated-completing-read")
(declare-function agent-shell-quota "agent-shell-quota" ())
(declare-function agent-shell-quota-dispatch "agent-shell-quota" ())
(declare-function agent-shell-quota--mode-line-segment "agent-shell-quota" ())
(declare-function agent-shell-quota-buffer-segment "agent-shell-quota" ())
(declare-function agent-shell-queue-buffer-open "agent-shell-queue-ui" ())
(declare-function agent-shell-menu-dispatch "agent-shell-menu" ())
(declare-function agent-shell-help-menu "agent-shell" ())
(declare-function denote-dash "denote-dash" ())
(declare-function denote-dash-dispatch "denote-dash" ())
(declare-function magit-dash-open "magit-dash" ())
(declare-function magit-dash-open-registered-repo "magit-dash" ())
(declare-function orgx-agenda-view "orgx" ())
(declare-function org-agenda "org-agenda" (&optional arg org-keys restriction))
(declare-function orgx-capture "orgx-capture" (&optional goto keys))
(declare-function orgx-capture-shell-toggle "orgx-capture-shell" ())
(declare-function orgx-capture-shell-transient "orgx-capture-shell" ())
(declare-function logx-view-popup "logx-view" (&optional buffer-name))
(declare-function logx-show-logs "logx-view" (&optional buffer-name))

;;;; Customization

(defgroup hud-modeline nil
  "Lightweight custom modeline."
  :group 'mode-line)

(defcustom hud-modeline-icons t
  "Show nerd-icons in the mode line."
  :type 'boolean
  :group 'hud-modeline)

;;;###autoload
(defun turn-on-hud-modeline-icons ()
  "Enable `hud-modeline-icons'."
  (interactive)
  (setq hud-modeline-icons t))

;;;###autoload
(defun turn-off-hud-modeline-icons ()
  "Disable `hud-modeline-icons'."
  (interactive)
  (setq hud-modeline-icons nil))

;;;###autoload
(defun toggle-hud-modeline-icons ()
  "Toggle `hud-modeline-icons'."
  (interactive)
  (setq hud-modeline-icons (not hud-modeline-icons)))

(defcustom hud-modeline-mode-max-length 12
  "Maximum characters for major mode name before truncation."
  :type 'integer
  :group 'hud-modeline)

(defcustom hud-modeline-show-buffer-size t
  "Show total buffer size (chars) in the mode line."
  :type 'boolean
  :group 'hud-modeline)

(defcustom hud-modeline-lighter-specs
  '((fundamental-mode "fun" :major)
    (abbrev-mode " abb" abbrev)
    (emacs-lisp-mode ("el" (lexical-binding ":l" ":d")) :major)
    (lisp-interaction-mode "lisp" :major)
    (sh-mode "sh" :major)
    (org-mode "org" :major)
    (org-agenda-mode "agenda" :major)
    (rst-mode "rst" :major)
    (markdown-mode "mdwn" :major)
    (emojify-mode nil emojify)
    (nerd-icons-dired-mode nil nerd-icons-dired)
    (nerd-icons-xref-mode nil nerd-icons-xref)
    (nerd-icons-completion-mode nil nerd-icons-completion)
    (builder-mode "")
    (projectile-mode nil projectile)
    (eglot--managed-mode nil eglot)
    (eldoc-mode nil eldoc)
    (telega-chat-auto-fill-mode nil telega-chat)
    (anzu-mode " az" anzu)
    (flyspell-mode " fs" flyspell)
    (flycheck-mode " fc" flycheck)
    (visual-line-mode " wr" simple)
    (auto-fill-function " afm" simple)
    (overwrite-mode " ovm" simple)
    (refill-mode " rf" refill)
    (auto-revert-mode nil autorevert)
    (async-bytecomp-package-mode "" async-bytecomp)
    (dired-async-mode "" dired-async)
    (agent-shell-completion-mode nil agent-shell-completion)
    (agent-shell-ui-mode nil agent-shell-ui)
    (agent-shell-queue-ask-steering-mode nil agent-shell-queue-overload)
    ("Antigravity" "agy" :major)
    (go-ts-mode "go.ts" :major)
    (go-mod-ts-mode "go.mod.ts" :major)
    (go-mode "go" :major)
    (rust-mode "rs" :major)
    (rustic-mode "rs(x)" :major)
    (python-ts-mode "py.ts" :major)
    (python-mode "py" :major)
    (lisp-mode "lisp" :major)
    (slime-mode "sl" slime)
    (slime-autodoc-mode nil slime-autodoc)
    (minaid-mode nil minaid)
    (overmark-global-mode nil overmark)
    (overmark-mode nil overmark)
    (denote-sequence-hierarchy-mode "Hierarchy" denote-sequence)
    (outline-minor-mode nil outline)
    (cursor-sensor-mode nil cursor-sensor)
    (agent-shell-notifications-mode nil agent-shell-notifications)
    (diff-review-file-mode nil diff-review)
    (terraform-mode "tf" :major))
  "List of specifications for mode names and lighters in `hud-modeline-mode'.
Each element has the form (MODE VALUE [FILE-OR-TYPE]).
For major modes, FILE-OR-TYPE is `:major' and MODE is either a major-mode
symbol or a `mode-name' string (useful when multiple backends share a
single major-mode symbol).
For minor modes, FILE-OR-TYPE is the feature or file symbol defining the mode,
or `t' if already loaded.  If omitted, it defaults to MODE.
VALUE is the replacement lighter (or nil to hide)."
  :type '(repeat sexp)
  :group 'hud-modeline)

;;;###autoload
(defun turn-on-hud-modeline-show-buffer-size ()
  "Enable `hud-modeline-show-buffer-size'."
  (interactive)
  (setq hud-modeline-show-buffer-size t))

;;;###autoload
(defun turn-off-hud-modeline-show-buffer-size ()
  "Disable `hud-modeline-show-buffer-size'."
  (interactive)
  (setq hud-modeline-show-buffer-size nil))

;;;###autoload
(defun toggle-hud-modeline-show-buffer-size ()
  "Toggle `hud-modeline-show-buffer-size'."
  (interactive)
  (setq hud-modeline-show-buffer-size (not hud-modeline-show-buffer-size)))

(defcustom hud-modeline-box-style nil
  "Mode-line box style as a list of features to enable (or nil for no box).
Any combination of:
  `raised'   — beveled raised-button appearance
  `padded'   — extra pixel padding inside the mode-line border
  `bordered' — thin flat border line around the mode-line"
  :type '(set (const :tag "Raised" raised)
              (const :tag "Padded" padded)
              (const :tag "Bordered" bordered))
  :group 'hud-modeline)

(defcustom hud-modeline-show-org-title nil
  "Show an Org title in misc when it differs from the buffer name."
  :type 'boolean
  :group 'hud-modeline)

(defcustom hud-modeline-misc-max-width nil
  "Maximum display-column width for the misc segment, or nil for no cap."
  :type '(choice integer (const :tag "Unlimited" nil))
  :group 'hud-modeline)

(defcustom hud-modeline-position-excluded-modes
  '(comint-mode compilation-mode)
  "Major modes where the `position' segment is hidden.
Matched with `derived-mode-p', so derived modes are also hidden."
  :type '(repeat symbol)
  :group 'hud-modeline)

(defcustom hud-modeline-modes-excluded-minor-modes
  '((comint-mode . (visual-line-mode)))
  "Alist mapping major modes to minor modes hidden in `modes'.
Each entry has the form `(MAJOR-MODE . MINOR-MODES)', where MAJOR-MODE
is matched with `derived-mode-p' and MINOR-MODES is a list of minor
mode symbols omitted from `minor-mode-alist'."
  :type '(alist :key-type symbol :value-type (repeat symbol))
  :group 'hud-modeline)

;;;; Faces

;; Entries removed from the misc segment, so they can be shown (and toggled)
;; as their own segments.
(defcustom hud-modeline-misc-excluded-entries
  '((:eval (sprite-desktop--indicator-string))
    agent-shell-quota--mode-line)
  "Entries of `global-mode-string' omitted from the misc segment.
Matched with `equal'; use this to hide an item or give it its own segment."
  :type '(repeat sexp)
  :group 'hud-modeline)

(defun hud-modeline--misc-entries ()
  "Return `mode-line-misc-info' with `global-mode-string' filtered."
  (seq-map (lambda (entry)
             (if (and (consp entry) (eq (car entry) 'global-mode-string))
                 (list 'global-mode-string
                       (cons "" (seq-remove
                                 (lambda (e) (member e hud-modeline-misc-excluded-entries))
                                 (ensure-list global-mode-string))))
               entry))
           mode-line-misc-info))

(defvar-local hud-modeline--org-title-cache nil
  "Cached Org document title and buffer modification tick.")

(defun hud-modeline--org-title ()
  "Return the current Org document title, caching it until the buffer changes."
  (when (derived-mode-p 'org-mode)
    (let ((tick (buffer-chars-modified-tick)))
      (unless (eq tick (car-safe hud-modeline--org-title-cache))
        (setq hud-modeline--org-title-cache
              (cons tick (car (cdr (assoc "TITLE" (org-collect-keywords '("TITLE"))))))))
      (cdr hud-modeline--org-title-cache))))

(defface hud-modeline-modified
  '((t :inherit warning :weight bold :underline nil))
  "Face for modified buffer indicator."
  :group 'hud-modeline)

(defface hud-modeline-read-only
  '((t :inherit mode-line-emphasis :underline nil))
  "Face for read-only buffer indicator."
  :group 'hud-modeline)

(defface hud-modeline-vc
  '((t :inherit success :underline nil))
  "Face for vc branch name."
  :group 'hud-modeline)

(defface hud-modeline-error
  '((t :inherit error :weight bold :underline nil))
  "Face for flycheck error count."
  :group 'hud-modeline)

(defface hud-modeline-warning
  '((t :inherit warning :weight bold :underline nil))
  "Face for flycheck warning count."
  :group 'hud-modeline)

(defface hud-modeline-buffer-name
  '((t :inherit mode-line-buffer-id :underline nil))
  "Face for the buffer name in the mode line."
  :group 'hud-modeline)

(defface hud-modeline-position
  '((t :underline nil))
  "Face for line/column position."
  :group 'hud-modeline)

;;;; Segment struct

(cl-defstruct (hud-modeline-segment
               (:copier nil)
               (:constructor hud-modeline--make-segment
                 (&key fn name description (enabled t))))
  "A hud-modeline segment: rendering function, display metadata, and visibility state."
  fn          ; () → string|nil — called each mode-line render
  name        ; string or nil  — display name for the ACR picker
  description ; string or nil  — annotation for the ACR picker
  enabled)    ; non-nil = visible; nil = suppressed without removal

;;;; Icon cache

(defvar-local hud-modeline--icon-cache nil
  "Cached nerd-icon for the current buffer's major mode.
The symbol `none' means icon lookup was attempted and failed or returned nil;
any other non-nil value is the cached icon string.")

(defun hud-modeline--invalidate-icon ()
  "Invalidate the icon cache when the major mode changes."
  (setq hud-modeline--icon-cache nil))

(defvar hud-modeline-inhibit-major-mode nil
  "When non-nil, the original `mode-name' is displayed instead of the lighter.")

(defun hud-modeline--original-major-mode-name ()
  "Return the underlying `mode-name' before `hud-modeline' wrapping."
  (if (and (consp mode-name)
           (symbolp (car mode-name))
           (eq (car mode-name) 'hud-modeline-inhibit-major-mode))
      (cadr mode-name)
    mode-name))

(defun hud-modeline--major-mode-spec ()
  "Return the `:major' spec in `hud-modeline-lighter-specs' for this buffer."
  (let ((orig (hud-modeline--original-major-mode-name)))
    (or (let ((spec (assq major-mode hud-modeline-lighter-specs)))
          (when (eq (nth 2 spec) :major)
            spec))
        (when (stringp orig)
          (let ((spec (assoc orig hud-modeline-lighter-specs)))
            (when (eq (nth 2 spec) :major)
              spec))))))

(defun hud-modeline--major-mode ()
  "Return the major mode name as a string or mode-line construct.
Handles configured names in `hud-modeline-lighter-specs' when
`hud-modeline-mode' is active, as well as legacy 3-element
(INHIBIT-VAR ORIGINAL LIGHTER) forms."
  (let* ((spec (when (and (bound-and-true-p hud-modeline-mode)
                          (not hud-modeline-inhibit-major-mode))
                 (hud-modeline--major-mode-spec)))
         (raw (if spec
                  (let ((val (nth 1 spec)))
                    (if (functionp val) (funcall val) val))
                mode-name))
         (name (cond
                ((stringp raw) raw)
                ((and (listp raw) (= (length raw) 3))
                 (let ((val (if (and (symbolp (car raw))
                                     (boundp (car raw))
                                     (symbol-value (car raw)))
                                (nth 1 raw)
                              (nth 2 raw))))
                   (if (functionp val) (funcall val) val)))
                (t raw))))
    (if (and (stringp name) (> (length name) hud-modeline-mode-max-length))
        (concat (substring name 0 (1- hud-modeline-mode-max-length)) "…")
      (or name ""))))


;;;; Compilation progress

(defvar hud-modeline--compilation-finished nil
  "Non-nil after at least one compilation has completed this session.")
(defvar hud-modeline--compilation-exit-ok nil
  "Non-nil when the last compilation exited cleanly.")
(defvar hud-modeline--compilation-errors 0
  "Error count from the last finished compilation.")
(defvar hud-modeline--compilation-warnings 0
  "Warning count from the last finished compilation.")

(defun hud-modeline--on-compilation-start (_proc)
  "Force a mode-line redraw when a compilation process starts."
  (force-mode-line-update t))

(defun hud-modeline--on-compilation-finish (buf status)
  "Record compilation result from BUF and STATUS for mode-line display."
  (setq hud-modeline--compilation-finished t
        hud-modeline--compilation-exit-ok (string-prefix-p "finished" status)
        hud-modeline--compilation-errors
        (with-current-buffer buf
          (or (bound-and-true-p compilation-num-errors-found) 0))
        hud-modeline--compilation-warnings
        (with-current-buffer buf
          (or (bound-and-true-p compilation-num-warnings-found) 0)))
  (force-mode-line-update t))

;;;###autoload
(defun hud-modeline-clear-compilation-status ()
  "Clear the compilation status indicator in the mode-line."
  (interactive)
  (setq hud-modeline--compilation-finished nil
        hud-modeline--compilation-errors 0
        hud-modeline--compilation-warnings 0)
  (force-mode-line-update t))

;;;; Segment registries

(defvar hud-modeline-left-segments nil
  "Left mode-line segments alist: ((KEY . hud-modeline-segment) ...).
Keys are symbols for lookup.  Each value is a `hud-modeline-segment' struct;
only segments with non-nil enabled field contribute to rendering.
Modify via `hud-modeline-override-segment', `hud-modeline-disable-segment',
`hud-modeline-enable-segment', or `hud-modeline-remove-segment'.")

(defvar hud-modeline-right-segments nil
  "Right mode-line segments alist.  See `hud-modeline-left-segments'.")

;;;; Segment management API

(defun hud-modeline-override-segment (var key fn)
  "In segments alist VAR, replace the rendering function for segment KEY with FN."
  (when-let* ((seg (map-elt (symbol-value var) key)))
    (setf (hud-modeline-segment-fn seg) fn)))

(defun hud-modeline-disable-segment (var key)
  "Disable segment KEY in VAR; it contributes nothing to the mode-line.
Use `hud-modeline-enable-segment' to re-enable."
  (when-let* ((seg (map-elt (symbol-value var) key)))
    (setf (hud-modeline-segment-enabled seg) nil)))

(defun hud-modeline-enable-segment (var key)
  "Enable segment KEY in VAR."
  (when-let* ((seg (map-elt (symbol-value var) key)))
    (setf (hud-modeline-segment-enabled seg) t)))

;;;; Lighter management API

(defvar hud-modeline--saved-minor-lighters (make-hash-table :test #'eq)
  "Hash table mapping minor mode symbols to their original lighters.")

(defvar hud-modeline--pending-lighters nil
  "Minor mode lighter specifications awaiting their mode definitions.")

(defun hud-modeline--apply-major-mode-name (&optional buffer)
  "Apply configured major mode name to `mode-name' in BUFFER (default current)."
  (with-current-buffer (or buffer (current-buffer))
    (when (bound-and-true-p hud-modeline-mode)
      (when-let* ((spec (hud-modeline--major-mode-spec)))
        (let ((lighter (nth 1 spec)))
          (if (and (consp mode-name)
                   (symbolp (car mode-name))
                   (eq (car mode-name) 'hud-modeline-inhibit-major-mode))
              (setcar (cddr mode-name) lighter)
            (setq-local mode-name `(hud-modeline-inhibit-major-mode ,mode-name ,lighter))))))))

(defun hud-modeline--apply-minor-lighter (mode value)
  "Apply VALUE as the lighter for minor MODE in `minor-mode-alist'."
  (when-let* ((cell (assq mode minor-mode-alist)))
    (unless (map-contains-key hud-modeline--saved-minor-lighters mode)
      (setf (map-elt hud-modeline--saved-minor-lighters mode) (cadr cell)))
    (setcar (cdr cell) value)))

(defun hud-modeline--sync-minor-lighters ()
  "Apply pending lighters from mode hooks and remove completed hooks."
  (when (bound-and-true-p hud-modeline-mode)
    (seq-do (lambda (spec)
              (when (assq (car spec) minor-mode-alist)
                (hud-modeline--apply-minor-lighter (car spec) (cadr spec))
                (remove-hook (intern (format "%s-hook" (car spec)))
                             #'hud-modeline--sync-minor-lighters)
                (setq hud-modeline--pending-lighters
                      (delq spec hud-modeline--pending-lighters))))
            (copy-sequence hud-modeline--pending-lighters))))

(defun hud-modeline--watch-minor-lighter (spec)
  "Apply minor lighter SPEC or wait for its mode hook."
  (if (assq (car spec) minor-mode-alist)
      (hud-modeline--apply-minor-lighter (car spec) (cadr spec))
    (add-to-list 'hud-modeline--pending-lighters spec)
    (add-hook (intern (format "%s-hook" (car spec)))
              #'hud-modeline--sync-minor-lighters)))

(defun hud-modeline--register-lighter (mode value &optional file)
  "Register and apply a lighter specification for MODE.
MODE is a mode symbol or (for `:major') a `mode-name' string.  VALUE is the
replacement lighter (or nil to hide).  FILE is `:major' for major modes, or
the feature symbol/file string for minor modes (or `t' if already loaded).
If omitted, FILE defaults to MODE."
  (setq hud-modeline-lighter-specs
        (cons (list mode value file)
              (seq-remove (lambda (s) (equal (car s) mode))
                          hud-modeline-lighter-specs)))
  (if (eq file :major)
      (when (bound-and-true-p hud-modeline-mode)
        (seq-do #'hud-modeline--apply-major-mode-name (buffer-list)))
    (if (bound-and-true-p hud-modeline-mode)
        (progn
          (setq hud-modeline--pending-lighters
                (assq-delete-all mode hud-modeline--pending-lighters))
          (remove-hook (intern (format "%s-hook" mode))
                       #'hud-modeline--sync-minor-lighters)
          (hud-modeline--watch-minor-lighter (list mode value file)))
      (hud-modeline--apply-minor-lighter mode value)))
  (when (bound-and-true-p hud-modeline-mode)
    (force-mode-line-update t)))

;;;###autoload
(defun hud-modeline-set-lighter (spec &optional value file)
  "Set the mode line lighter or display name for a mode.
SPEC can be:
- A mode symbol or major `mode-name' string:
  (hud-modeline-set-lighter \\='abbrev-mode \" abb\" \\='abbrev)
  (hud-modeline-set-lighter \"Antigravity\" \"agy\" :major)
- A single specification list:
  (hud-modeline-set-lighter \\='(abbrev-mode \" abb\" abbrev))
- A list of specifications:
  (hud-modeline-set-lighter \\='((abbrev-mode \" abb\" abbrev) ...))

When SPEC is a mode symbol or string:
VALUE is the replacement string or mode-line construct, or nil to hide.
FILE is `:major' for major modes, or the feature symbol/file string for
minor modes (or `t' if already loaded).  If omitted, FILE defaults to SPEC.

When SPEC is a list of specifications, VALUE and FILE are ignored."
  (let ((specs (cond
                ((null spec) nil)
                ((and (consp spec) (consp (car spec)))
                 spec)
                ((consp spec)
                 (list spec))
                (t
                 (list (list spec value file))))))
    (seq-do (lambda (s)
              (hud-modeline--register-lighter (nth 0 s) (nth 1 s) (nth 2 s)))
            specs)))

;;;###autoload
(defun hud-modeline-remove-lighter (mode)
  "Remove any custom lighter or major-mode rename for MODE."
  (interactive
   (let* ((candidates (seq-map (lambda (s) (cons (format "%s" (car s)) (car s)))
                               hud-modeline-lighter-specs))
          (choice (completing-read "Remove lighter for mode: " candidates nil t)))
     (list (cdr (assoc choice candidates)))))
  (let ((spec (seq-find (lambda (s) (equal (car s) mode))
                        hud-modeline-lighter-specs)))
    (setq hud-modeline-lighter-specs
          (seq-remove (lambda (s) (equal (car s) mode))
                      hud-modeline-lighter-specs))
    (when (eq (nth 2 spec) :major)
      (seq-do (lambda (buf)
                (with-current-buffer buf
                  (when (and (consp mode-name)
                             (symbolp (car mode-name))
                             (eq (car mode-name) 'hud-modeline-inhibit-major-mode)
                             (or (eq major-mode mode)
                                 (equal (cadr mode-name) mode)))
                    (setq-local mode-name (cadr mode-name)))))
              (buffer-list))))
  (when (map-contains-key hud-modeline--saved-minor-lighters mode)
    (when-let* ((cell (assq mode minor-mode-alist)))
      (setcar (cdr cell) (map-elt hud-modeline--saved-minor-lighters mode)))
    (remhash mode hud-modeline--saved-minor-lighters))
  (when (symbolp mode)
    (remove-hook (intern (format "%s-hook" mode))
                 #'hud-modeline--sync-minor-lighters)
    (setq hud-modeline--pending-lighters
          (assq-delete-all mode hud-modeline--pending-lighters)))
  (force-mode-line-update t))

(defun hud-modeline--init-lighters ()
  "Apply all `hud-modeline-lighter-specs' when `hud-modeline-mode' is active."
  (when (and (bound-and-true-p hud-modeline-mode) hud-modeline-lighter-specs)
    (seq-do (lambda (spec)
              (unless (eq (nth 2 spec) :major)
                (hud-modeline--watch-minor-lighter spec)))
            hud-modeline-lighter-specs)
    (seq-do #'hud-modeline--apply-major-mode-name (buffer-list))))

(defun hud-modeline--restore-lighters ()
  "Restore original minor mode lighters and `mode-name'.
Called when `hud-modeline-mode' is disabled."
  (seq-do (lambda (spec)
            (remove-hook (intern (format "%s-hook" (car spec)))
                         #'hud-modeline--sync-minor-lighters))
          hud-modeline--pending-lighters)
  (setq hud-modeline--pending-lighters nil)
  (map-do (lambda (mode orig-val)
            (when-let* ((cell (assq mode minor-mode-alist)))
              (setcar (cdr cell) orig-val)))
          hud-modeline--saved-minor-lighters)
  (clrhash hud-modeline--saved-minor-lighters)
  (seq-do (lambda (buf)
            (with-current-buffer buf
              (when (and (consp mode-name)
                         (symbolp (car mode-name))
                         (eq (car mode-name) 'hud-modeline-inhibit-major-mode))
                (setq-local mode-name (cadr mode-name)))))
          (buffer-list)))

;;;; Segment actions

(defvar hud-modeline--action-keymaps nil
  "Alist mapping segment key symbol to its mouse-1 keymap.")

(defvar hud-modeline--action-help-echos nil
  "Alist mapping segment key symbol to its custom help-echo tooltip.")

;;;###autoload
(defun hud-modeline-set-segment-action (key command &optional help-echo)
  "Attach COMMAND to mouse-1 clicks on segment KEY.
Creates and caches a sparse keymap; segment bodies that call
`hud-modeline--action-map' pick it up automatically.
Optional HELP-ECHO sets the tooltip string or function for KEY.
Replaces any previously registered action for KEY."
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] command)
    (setf (map-elt hud-modeline--action-keymaps key) map)
    (when help-echo
      (setf (map-elt hud-modeline--action-help-echos key) help-echo))
    map))

(defun hud-modeline--action-help-echo (key &optional default)
  "Return the registered help-echo for segment KEY, or DEFAULT."
  (or (map-elt hud-modeline--action-help-echos key)
      default))

(defcustom hud-modeline-icon-mode-menus
  '((agent-shell-mode
     (agent-shell-menu-dispatch agent-shell-help-menu)
     "Agent-shell menu")
    (orgx-capture-shell-mode
     (orgx-capture-shell-transient)
     "Capture-shell menu"))
  "Alist mapping major-mode symbols to mode-line icon menu actions.
Each entry has the form `(MODE COMMANDS TOOLTIP)', where MODE is a
major-mode symbol tested with `derived-mode-p', COMMANDS is a symbol or
list of candidate command symbols (the first `fboundp' symbol is called
interactively), and TOOLTIP is the hover string."
  :type '(repeat (list (symbol :tag "Major mode")
                       (choice symbol (repeat symbol))
                       (string :tag "Tooltip")))
  :group 'hud-modeline)

(defun hud-modeline--icon-mode-menu-entry ()
  "Return `(COMMAND . TOOLTIP)' for the current buffer's mode, or nil."
  (seq-some
   (lambda (entry)
     (when (derived-mode-p (car entry))
       (when-let* ((cmd (seq-find #'fboundp (ensure-list (nth 1 entry)))))
         (cons cmd (nth 2 entry)))))
   hud-modeline-icon-mode-menus))

;;;###autoload
(defun hud-modeline-icon-dispatch ()
  "Raise the context-sensitive menu for the current buffer's mode."
  (interactive)
  (if-let* ((entry (hud-modeline--icon-mode-menu-entry)))
      (call-interactively (car entry))
    (message "No modeline menu for %s" major-mode)))

(defun hud-modeline-icon-help-echo (&rest _args)
  "Return the tooltip string for the current buffer's mode-line icon."
  (cdr (hud-modeline--icon-mode-menu-entry)))

(defun hud-modeline--action-map (key)
  "Return the cached mouse-1 keymap for segment KEY, or a default map."
  (or (map-elt hud-modeline--action-keymaps key)
      (let ((cmd (pcase key
                   ('instance (when (fboundp 'sprite-list-menu) 'sprite-list-menu))
                   ('projectile (when (fboundp 'projectile-dispatch) 'projectile-dispatch))
                   ('review (when (fboundp 'diff-review-overview) 'diff-review-overview))
                   ('vc (when (fboundp 'magit-dispatch) 'magit-dispatch)))))
        (when cmd
          (hud-modeline-set-segment-action key cmd)))))

(defun hud-modeline--register-segment (var key segment place-after place-before)
  "Insert KEY/SEGMENT into VAR at PLACE-AFTER or PLACE-BEFORE.
SEGMENT must be a `hud-modeline-segment' struct.  On reload (key
already present and value is already a struct), fn/name/description
are updated in-place so the enabled state is preserved across file
reloads.  If the existing value is not a struct (stale format from a
prior session), it is replaced in-place with SEGMENT."
  (if-let* ((existing (map-elt (symbol-value var) key)))
      (if (hud-modeline-segment-p existing)
          (setf (hud-modeline-segment-fn          existing) (hud-modeline-segment-fn          segment)
                (hud-modeline-segment-name        existing) (hud-modeline-segment-name        segment)
                (hud-modeline-segment-description existing) (hud-modeline-segment-description segment))
        (setf (map-elt (symbol-value var) key) segment))
    (let* ((new-pair (cons key segment))
           (segments (symbol-value var))
           (ref (or place-after place-before)))
      (cond
       ((and ref (assq ref segments))
        (set var (seq-mapcat (lambda (pair)
                               (if (eq (car pair) ref)
                                   (if place-before
                                       (list new-pair pair)
                                     (list pair new-pair))
                                 (list pair)))
                             segments)))
       (place-before
        (set var (cons new-pair segments)))
       (t
        (set var (append segments (list new-pair))))))))

;;;###autoload
(cl-defmacro hud-modeline-add-segment (&key segment-block key fn body name description
                                            place-after place-before)
  "Register segment KEY in SEGMENT-BLOCK with optional positional placement.
Supply :fn SYMBOL for a pre-defined function, or :body FORM to generate
a named function `hud-modeline--KEY-segment' inline.  :name and
:description are shown in `hud-modeline-toggle-segment'.  Use
:place-after or :place-before (mutually exclusive) to control insertion
order.  Re-evaluation updates fn/name/description without changing
position or resetting the enabled flag."
  (declare (debug t))
  (cond
   ((and place-after place-before)
    (error "hud-modeline-add-segment: :place-after and :place-before are mutually exclusive"))
   ((and fn body)
    (error "hud-modeline-add-segment: supply :fn or :body, not both"))
   ((not (or fn body))
    (error "hud-modeline-add-segment: :fn or :body is required"))
   (body
    (let* ((key-sym (if (and (consp key) (eq (car key) 'quote))
                        (cadr key)
                      (error "hud-modeline-add-segment: key must be a quoted symbol")))
           (fn-sym (intern (format "hud-modeline--%s-segment"
                                   (symbol-name key-sym)))))
      `(progn
         (defun ,fn-sym () ,body)
         (hud-modeline--register-segment ,segment-block ,key
           (hud-modeline--make-segment :fn #',fn-sym :name ,name :description ,description)
           ,place-after ,place-before))))
   (fn
    `(hud-modeline--register-segment ,segment-block ,key
       (hud-modeline--make-segment :fn ,fn :name ,name :description ,description)
       ,place-after ,place-before))))

(defun hud-modeline-remove-segment (var key)
  "Remove segment KEY from segments alist VAR entirely.
Use `hud-modeline-disable-segment' to keep the slot but suppress output."
  (set var (assq-delete-all key (symbol-value var))))

(defun hud-modeline-move-segment (from-var to-var key &optional place-after place-before)
  "Move segment KEY from FROM-VAR to TO-VAR.
Preserves its struct (including enabled state).  Optional PLACE-AFTER
or PLACE-BEFORE (quoted symbols) control insertion order in TO-VAR;
they are mutually exclusive.  Signals `user-error' if KEY is not
present in FROM-VAR."
  (when (and place-after place-before)
    (user-error "hud-modeline-move-segment: place-after and place-before are mutually exclusive"))
  (if-let* ((pair (assq key (symbol-value from-var))))
      (progn
        (set from-var (assq-delete-all key (symbol-value from-var)))
        (hud-modeline--register-segment to-var key (cdr pair) place-after place-before))
    (user-error "hud-modeline-move-segment: segment %S not found in %S" key from-var)))

;;;; Core segment registration

(hud-modeline-add-segment
 :segment-block 'hud-modeline-left-segments
 :key 'buffer-size
 :name "Buffer Size"
 :description "Character count of the current buffer"
 :body (when hud-modeline-show-buffer-size
         (concat (file-size-human-readable (buffer-size)) " ")))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-left-segments
 :key 'state
 :name "State"
 :description "Modified/read-only indicator"
 :body (cond
        (buffer-read-only
         (if (and hud-modeline-icons (fboundp 'nerd-icons-octicon))
             (nerd-icons-octicon "nf-oct-lock" :face 'hud-modeline-read-only)
           (propertize "RO" 'face 'hud-modeline-read-only)))
        ((buffer-modified-p)
         (if (and hud-modeline-icons (fboundp 'nerd-icons-octicon))
             (nerd-icons-octicon "nf-oct-pencil" :face 'hud-modeline-modified)
           (propertize "!" 'face 'hud-modeline-modified)))
        (t nil)))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-left-segments
 :key 'agent-quota
 :name "Agent Quota"
 :description "Remaining quota for the current agent-shell provider"
 :place-after 'state
 :body (when (fboundp 'agent-shell-quota-buffer-segment)
         (agent-shell-quota-buffer-segment)))

;; hud-modeline--icon-cache: nil=not yet checked, 'none=failed/absent, STRING=cached icon
(hud-modeline-add-segment
 :segment-block 'hud-modeline-left-segments
 :key 'icon
 :name "Icon"
 :description "File-type icon (nerd-icons)"
 :body (when (and hud-modeline-icons
                  (fboundp 'nerd-icons-icon-for-buffer))
         (let ((raw (cond
                     ((eq hud-modeline--icon-cache 'none) nil)
                     (hud-modeline--icon-cache hud-modeline--icon-cache)
                     (t
                      (let ((icon (condition-case nil
                                      (nerd-icons-icon-for-buffer)
                                    (error nil))))
                        (setq hud-modeline--icon-cache (or icon 'none))
                        icon)))))
           (when (stringp raw)
             (if-let* ((km (hud-modeline--action-map 'icon)))
                 (propertize raw
                             'local-map km
                             'mouse-face 'mode-line-highlight
                             'help-echo (hud-modeline--action-help-echo
                                         'icon "Buffer action"))
               (if-let* ((entry (hud-modeline--icon-mode-menu-entry))
                         (map (make-sparse-keymap)))
                   (progn
                     (define-key map [mode-line mouse-1] #'hud-modeline-icon-dispatch)
                     (propertize raw
                                 'local-map map
                                 'mouse-face 'mode-line-highlight
                                 'help-echo (cdr entry)))
                 raw))))))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-left-segments
 :key 'buffer-name
 :name "Buffer Name"
 :description "Buffer name or project-relative path"
 :body (propertize
        (if-let* ((fname (buffer-file-name))
                  ((string= (buffer-name) (file-name-nondirectory fname)))
                  (root (and (bound-and-true-p projectile-mode)
                             (fboundp 'projectile-project-root)
                             (projectile-project-root))))
            (file-relative-name fname root)
          (buffer-name))
        'face 'hud-modeline-buffer-name
        'local-map (let ((map (make-sparse-keymap)))
		     (define-key map [mode-line mouse-1] #'next-buffer)
		     (define-key map [mode-line mouse-3] #'mouse-buffer-menu)
		     map)
        'mouse-face 'mode-line-highlight
        'help-echo "Next buffer\n[buffer menu]"))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-left-segments
 :key 'separator
 :name "Separator"
 :description "Visual spacer between buffer name and modes"
 :body " ")

(defun hud-modeline--minor-mode-alist ()
  "Return `minor-mode-alist' construct filtered for the current major mode."
  (if-let* ((excluded (seq-mapcat (lambda (entry)
                                    (when (derived-mode-p (car entry))
                                      (cdr entry)))
                                  hud-modeline-modes-excluded-minor-modes)))
      (cons "" (seq-remove (lambda (entry)
                             (and (consp entry) (memq (car entry) excluded)))
                           minor-mode-alist))
    '("" minor-mode-alist)))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-left-segments
 :key 'modes
 :name "Modes"
 :description "Major and minor mode indicators"
 :body (let* ((major (hud-modeline--major-mode))
              (major-display
               (if (stringp major)
                   (propertize major
                               'local-map (let ((map (make-sparse-keymap)))
					    (define-key map [mode-line mouse-1] (if (fboundp 'mouse-menu-major-mode-map)
									   #'mouse-menu-major-mode-map
									 #'mouse-major-mode-menu))
					    (define-key map [mode-line mouse-2] #'describe-mode)
					    (define-key map [mode-line mouse-3] (if (fboundp 'mouse-menu-major-mode-map)
									   #'mouse-menu-major-mode-map
									 #'mouse-major-mode-menu))
					    map)
                               'mouse-face 'mode-line-highlight
                               'help-echo "Major mode menu\n[describe mode]")
                 major)))
         (format-mode-line
          `("%[" "(" ,major-display
            ("" mode-line-process) ,(hud-modeline--minor-mode-alist) "%n" ")" "%]")
          nil nil (current-buffer))))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-left-segments
 :key 'position
 :name "Position"
 :description "Line and column number"
 :body (unless (and hud-modeline-position-excluded-modes
                    (apply #'derived-mode-p hud-modeline-position-excluded-modes))
         (concat (format-mode-line
                  '(:propertize "%l:%c" face hud-modeline-position)
                  nil nil (current-buffer))
                 " ")))

;; per-registration :max-width override no longer supported; use hud-modeline-misc-max-width
(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'misc
 :name "Misc Info"
 :description "Miscellaneous mode-line info (battery, flyspell, etc.); excludes eglot, which has its own segment"
 :body (let* ((title (when hud-modeline-show-org-title
                       (hud-modeline--org-title)))
              ;; TODO: Make the title a button for a future orgx-dispatch transient.
              (misc (concat (if (and title (not (string-empty-p title))
                                     (not (equal title (buffer-name))))
                                (concat title "  ") "")
                            (format-mode-line
                    (seq-remove (lambda (entry)
                                  (and (consp entry)
                                       (eq (car entry) 'eglot--managed-mode)))
                                (hud-modeline--misc-entries))))))
         (unless (string-empty-p (string-trim misc))
           (if (and hud-modeline-misc-max-width
                    (> (string-width misc) hud-modeline-misc-max-width))
               (truncate-string-to-width misc hud-modeline-misc-max-width nil nil "…")
             misc))))

;;;; Integration segment registration

(defun hud-modeline--icon-button (icon-name fallback mouse-1 &optional mouse-3 help-echo icon-fn)
  "Return a clickable mode-line button using ICON-NAME or FALLBACK string.
MOUSE-1 and optional MOUSE-3 are bound on the mode line; HELP-ECHO sets
the tooltip; ICON-FN defaults to `nerd-icons-codicon'."
  (let* ((fn (or icon-fn #'nerd-icons-codicon))
         (label (or (when (and hud-modeline-icons (fboundp fn))
                      (ignore-errors (funcall fn icon-name)))
                    fallback))
         (map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] mouse-1)
    (when mouse-3
      (define-key map [mode-line mouse-3] mouse-3))
    (propertize label
                'local-map map
                'mouse-face 'mode-line-highlight
                'help-echo help-echo)))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'magit-dash
 :name "Magit Dash"
 :description "Clickable magit-dash button (icon or MD fallback)"
 :place-after 'misc
 :body (when (fboundp 'magit-dash-open)
         (hud-modeline--icon-button
          "nf-cod-source_control" "MD"
          #'magit-dash-open
          (when (fboundp 'magit-dash-open-registered-repo)
            #'magit-dash-open-registered-repo)
          "Magit dashboard\n[open registered repo]")))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'denote-dash
 :name "Denote Dash"
 :description "Clickable denote-dash button (icon or DD fallback)"
 :place-after 'magit-dash
 :body (when (fboundp 'denote-dash)
         (hud-modeline--icon-button
          "nf-cod-notebook" "DD"
          #'denote-dash
          (when (fboundp 'denote-dash-dispatch)
            #'denote-dash-dispatch)
          "Denote dashboard\n[dispatch menu]")))

(defun hud-modeline--switch-recent-agenda-buffer ()
  "Switch to the most recently used `org-agenda-mode' buffer, or open agenda ACR."
  (interactive)
  (if-let* ((buf (seq-find (lambda (b)
                             (with-current-buffer b
                               (derived-mode-p 'org-agenda-mode)))
                           (buffer-list))))
      (pop-to-buffer buf)
    (if (fboundp 'orgx-agenda-view)
        (call-interactively #'orgx-agenda-view)
      (call-interactively #'org-agenda))))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'org-agenda
 :name "Org Agenda"
 :description "Clickable org-agenda button in Org buffers (org-mode icon or OA fallback)"
 :place-after 'denote-dash
 :body (when (and (derived-mode-p 'org-mode 'org-agenda-mode)
                  (or (fboundp 'orgx-agenda-view)
                      (fboundp 'org-agenda)))
         (hud-modeline--icon-button
          'org-mode "OA"
          (if (fboundp 'orgx-agenda-view)
              #'orgx-agenda-view
            #'org-agenda)
          #'hud-modeline--switch-recent-agenda-buffer
          "Org agenda views\n[recent agenda]"
          #'nerd-icons-icon-for-mode)))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'org-capture
 :name "Org Capture"
 :description "Clickable org-capture selector button (icon or OC fallback)"
 :place-after 'org-agenda
 :body (when (or (fboundp 'orgx-capture-shell-toggle)
                 (fboundp 'orgx-capture)
                 (fboundp 'org-capture))
         (let ((capture-fn (if (fboundp 'orgx-capture)
                               #'orgx-capture
                             #'org-capture)))
           (if (fboundp 'orgx-capture-shell-toggle)
               (hud-modeline--icon-button
                "nf-cod-edit" "OC"
                #'orgx-capture-shell-toggle
                capture-fn
                "Capture shell\n[capture ACR]")
             (hud-modeline--icon-button
              "nf-cod-edit" "OC"
              capture-fn
              nil
              "Org capture")))))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'quota
 :name "Quota"
 :description "Clickable subscription quota report indicator (icon or AQ fallback)"
 :place-after 'org-capture
 :body (when (fboundp 'agent-shell-quota)
         (hud-modeline--icon-button
          "nf-cod-dashboard" "AQ"
          #'agent-shell-quota #'agent-shell-quota-dispatch
          (or (when-let* (((fboundp 'agent-shell-quota--mode-line-segment))
                          (seg (agent-shell-quota--mode-line-segment))
                          ((stringp seg))
                          ((not (string-empty-p seg))))
                (get-text-property 0 'help-echo seg))
              "Agent quota report\n[quota menu]"))))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'agent-queue
 :name "Agent Queue"
 :description "Clickable agent-shell-queue indicator (icon or ASQ fallback)"
 :place-after 'quota
 :body (when (fboundp 'agent-shell-queue-buffer-open)
         (hud-modeline--icon-button
          "nf-cod-list_ordered" "ASQ"
          #'agent-shell-queue-buffer-open
          (when (fboundp 'agent-shell-menu-dispatch)
            #'agent-shell-menu-dispatch)
          "Agent-shell queue\n[menu]")))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'logx
 :name "Logx"
 :description "Clickable indicator to pop up the logx event viewer"
 :place-after 'agent-queue
 :body (when (fboundp 'logx-view-popup)
         (hud-modeline--icon-button
          "nf-cod-gear" "LGX"
          #'logx-view-popup #'logx-show-logs
          "Logx event popup\n[*logs* buffer]")))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'anzu
 :name "Anzu"
 :description "Search match index"
 :place-after 'logx
 :body (when (and (bound-and-true-p anzu--state)
                  (not (bound-and-true-p iedit-mode)))
         (let ((here anzu--current-position)
               (total anzu--total-matched))
           (propertize
            (cond
             ((eq anzu--state 'replace-query)
              (format "%d replace" (bound-and-true-p anzu--cached-count)))
             ((eq anzu--state 'replace)
              (format "%d/%d" here total))
             ((bound-and-true-p anzu--overflow-p)
              (format "%s+" total))
             (t
              (format "%s/%d" here total)))
            'face 'hud-modeline-warning))))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'instance
 :name "Instance"
 :description "Sprite instance identifier"
 :place-after 'projectile
 :body (when (and (featurep 'sprite)
		  (boundp 'sprite-instance-id)
		  sprite-instance-id)
         (concat (propertize (concat "[" sprite-instance-id "]")
                             'local-map (hud-modeline--action-map 'instance)
                             'mouse-face 'mode-line-highlight
                             'help-echo (hud-modeline--action-help-echo
                                         'instance "Sprite instances"))
                 " ")))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :place-after 'anzu
 :key 'compilation
 :name "Compilation"
 :description "Build status indicator"
 :body (cond
        ((bound-and-true-p compilation-in-progress)
         (let ((n (length compilation-in-progress)))
           (propertize (if (> n 1) (format "⟳%d " n) "⟳ ")
                       'face 'hud-modeline-warning
                       'help-echo "Compilation in progress")))
        (hud-modeline--compilation-finished
         (cond
          ((> hud-modeline--compilation-errors 0)
           (propertize (format "✖%d " hud-modeline--compilation-errors)
                       'face 'hud-modeline-error
                       'help-echo "Last compilation: errors"))
          ((> hud-modeline--compilation-warnings 0)
           (propertize (format "▲%d " hud-modeline--compilation-warnings)
                       'face 'hud-modeline-warning
                       'help-echo "Last compilation: warnings"))
          (hud-modeline--compilation-exit-ok
           (propertize "✓ " 'face 'hud-modeline-vc
                       'help-echo "Last compilation succeeded"))))))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :place-after 'compilation
 :key 'flycheck
 :name "Flycheck"
 :description "Error and warning counts"
 :body (when (and (bound-and-true-p flycheck-mode)
                  flycheck-current-errors)
         (let* ((counts (flycheck-count-errors flycheck-current-errors))
                (errs (or (alist-get 'error counts) 0))
                (warns (or (alist-get 'warning counts) 0)))
           (when (or (> errs 0) (> warns 0))
             (concat
              (when (> errs 0)
                (concat
                 (if (and hud-modeline-icons (fboundp 'nerd-icons-codicon))
                     (nerd-icons-codicon "nf-cod-error" :face 'hud-modeline-error)
                   (propertize "✖" 'face 'hud-modeline-error))
                 (propertize (number-to-string errs) 'face 'hud-modeline-error)
                 " "))
              (when (> warns 0)
                (concat
                 (if (and hud-modeline-icons (fboundp 'nerd-icons-codicon))
                     (nerd-icons-codicon "nf-cod-warning" :face 'hud-modeline-warning)
                   (propertize "▲" 'face 'hud-modeline-warning))
                 (propertize (number-to-string warns) 'face 'hud-modeline-warning)
                 " ")))))))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :place-after 'flycheck
 :key 'vc
 :name "VC"
 :description "Version-control branch"
 :body (when-let* ((raw vc-mode)
                   (bare (string-trim
                          (replace-regexp-in-string
                           "\\`[[:space:]]*[A-Za-z]+[-:]" "" raw)))
                   ((not (string-empty-p bare))))
         (let* ((icon (when (and hud-modeline-icons (fboundp 'nerd-icons-octicon))
                        (nerd-icons-octicon "nf-oct-git_branch" :face 'hud-modeline-vc)))
                (branch (if icon
                            (concat icon " " (propertize bare 'face 'hud-modeline-vc))
                          (propertize bare 'face 'hud-modeline-vc))))
           (concat
            (if-let* ((km (hud-modeline--action-map 'vc)))
                (propertize branch
                            'local-map km
                            'mouse-face 'mode-line-highlight
                            'help-echo (hud-modeline--action-help-echo
                                        'vc "Magit dispatch"))
              branch)
            " "))))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'projectile
 :name "Project"
 :description "Current project name"
 :place-after 'vc
 :body (when-let* (((and (bound-and-true-p projectile-mode)
                          (fboundp 'projectile-project-name)))
                   (name (projectile-project-name))
                   ((not (equal name "-"))))
         (concat (when vc-mode "| ")
                 (propertize name
                             'face 'mode-line-buffer-id
                             'local-map (hud-modeline--action-map 'projectile)
                             'mouse-face 'mode-line-highlight
                             'help-echo (hud-modeline--action-help-echo
                                         'projectile "Projectile dispatch"))
                 " ")))

(declare-function sprite-desktop--indicator-string "sprite-desktop")

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'desktop
 :name "Desktop"
 :description "Staged desktop restore progress (n/m)"
 :place-before 'misc
 :body (when (fboundp 'sprite-desktop--indicator-string)
         (let ((s (sprite-desktop--indicator-string)))
           (unless (string-empty-p s)
             (subst-char-in-string ?⧗ ?* s)))))

(defvar diff-review--files)
(defvar diff-review--viewed)
(defvar diff-review--comments)
(declare-function diff-review--review-buffer "diff-review" ())
(declare-function diff-review-overview "diff-review" ())

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'review
 :name "Review"
 :description "Active diff-review viewed progress and open thread count"
 :place-before 'misc
 :body (when-let* (((fboundp 'diff-review--review-buffer))
                   (rev-buf (diff-review--review-buffer))
                   ((buffer-live-p rev-buf)))
         (with-current-buffer rev-buf
           (let* ((files (or (bound-and-true-p diff-review--files) []))
                  (total-files (length files))
                  (viewed-ht (bound-and-true-p diff-review--viewed))
                  (viewed-count (if (hash-table-p viewed-ht)
                                    (seq-count
                                     (lambda (f)
                                       (equal (map-elt viewed-ht (plist-get f :path))
                                              (plist-get f :hash)))
                                     files)
                                  0))
                  (comments (or (bound-and-true-p diff-review--comments) []))
                  (open-count (seq-count
                               (lambda (c)
                                 (not (eq (map-elt c "resolved") t)))
                               comments))
                  (label (concat
                          (format "Rev %d/%d" viewed-count total-files)
                          (if (> open-count 0)
                              (format " ◆%d" open-count)
                            "")))
                  (rendered (propertize label
                                        'face (if (> open-count 0)
                                                  'hud-modeline-warning
                                                'hud-modeline-vc))))
             (concat
              (if-let* ((km (hud-modeline--action-map 'review)))
                  (propertize rendered
                              'local-map km
                              'mouse-face 'mode-line-highlight
                              'help-echo (hud-modeline--action-help-echo
                                          'review "Diff-review overview"))
                rendered)
              " ")))))

;; Enable only when eglot's misc-info entry is suppressed to avoid duplication
(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'eglot
 :name "Eglot"
 :description "LSP status (disable eglot misc-info entry to avoid duplication)"
 :place-after 'flycheck
 :body (when-let* (((and (bound-and-true-p eglot--managed-mode)
			  (fboundp 'eglot--mode-line-format)))
		   (s (format-mode-line '(eglot--managed-mode eglot--mode-line-format)))
                   ((not (string-empty-p (string-trim s)))))
         (concat s " ")))

(defun hud-modeline--raise-backtrace ()
  "Display the *Backtrace* buffer if one is currently active."
  (interactive)
  (if-let* ((buf (get-buffer "*Backtrace*")))
      (pop-to-buffer buf)
    (message "No *Backtrace* buffer is currently active")))

(defun hud-modeline--debug-flag-icon (icon-name fallback face help-echo)
  "Return a propertized mode-line indicator for an active debug flag.
ICON-NAME is a nerd-icons codicon name, FALLBACK the plain-text substitute
when icons are disabled, FACE the icon/text face, and HELP-ECHO the
tooltip text.  Clicking with mouse-1 raises the *Backtrace* buffer via
`hud-modeline--raise-backtrace'."
  (let ((icon (if (and hud-modeline-icons (fboundp 'nerd-icons-codicon))
                  (nerd-icons-codicon icon-name :face face)
                (propertize fallback 'face face))))
    (propertize icon
                'local-map (let ((map (make-sparse-keymap)))
                            (define-key map [mode-line mouse-1] #'hud-modeline--raise-backtrace)
                            map)
                'mouse-face 'mode-line-highlight
                'help-echo help-echo)))

(hud-modeline-add-segment
 :segment-block 'hud-modeline-right-segments
 :key 'debug
 :name "Debug"
 :description "Active when debug-on-error or debug-on-quit is set"
 :place-before 'misc
 :body (when-let* ((parts (delq nil
                                (list
                                 (when debug-on-error
                                   (hud-modeline--debug-flag-icon
                                    "nf-cod-bug" "bug" 'hud-modeline-error
                                    "debug-on-error active\n[raise *Backtrace*]"))
                                 (when debug-on-quit
                                   (hud-modeline--debug-flag-icon
                                    "nf-cod-debug_pause" "quit" 'hud-modeline-warning
                                    "debug-on-quit active\n[raise *Backtrace*]"))))))
         (concat (string-join parts " ") " ")))

;;;; Rendering

(defun hud-modeline--render-segments (segments)
  "Concatenate enabled segment results with exactly one space between each.
Iterates SEGMENTS alist order; keys are ignored.  Segments with enabled=nil
are skipped; nil/non-string function returns are silently skipped.
Each string is trimmed before joining to prevent double spaces."
  (string-join
   (thread-last segments
     (seq-map    #'cdr)
     (seq-filter #'hud-modeline-segment-p)
     (seq-filter #'hud-modeline-segment-enabled)
     (seq-map    #'hud-modeline-segment-fn)
     (seq-filter #'identity)
     (seq-map    #'funcall)
     (seq-filter #'stringp)
     (seq-map    #'string-trim)
     (seq-remove #'string-empty-p))
   " "))

(defun hud-modeline--escape-percent (str)
  "Escape literal `%' as `%%' in STR while preserving text properties."
  (if (not (string-search "%" str))
      str
    (let ((parts nil)
          (start 0)
          (pos nil))
      (while (setq pos (string-search "%" str start))
        (when (> pos start)
          (push (substring str start pos) parts))
        (push (apply #'propertize "%%" (text-properties-at pos str)) parts)
        (setq start (1+ pos)))
      (when (< start (length str))
        (push (substring str start) parts))
      (apply #'concat (nreverse parts)))))

(defun hud-modeline--pad (s prefix)
  "Escape `%' in S and ensure a single space at PREFIX end (t=left, nil=right)."
  (let ((escaped (hud-modeline--escape-percent s)))
    (if prefix
        (if (string-prefix-p " " escaped) escaped (concat " " escaped))
      (if (string-suffix-p " " escaped) escaped (concat escaped " ")))))

(defun hud-modeline--left ()
  "Render the left side of the mode-line with a leading space."
  (hud-modeline--pad (hud-modeline--render-segments hud-modeline-left-segments) t))

(defun hud-modeline--right ()
  "Render the right side of the mode-line with a trailing space."
  (hud-modeline--pad (hud-modeline--render-segments hud-modeline-right-segments) nil))

;;;; Mode

(defconst hud-modeline-format
  '((:eval (hud-modeline--left))
    mode-line-format-right-align
    (:eval (hud-modeline--right)))
  "Mode-line format for `hud-modeline-mode'.
A list of constructs so packages like anzu that prepend to `mode-line-format'
via `cons' get a proper list rather than tearing apart the first element.
Right-alignment is provided by `mode-line-format-right-align'.")

(defun hud-modeline--sprite-instance-id ()
  "Return Sprite's instance identity when it is available."
  (when (boundp 'sprite-instance-id)
    (symbol-value 'sprite-instance-id)))

(defcustom hud-modeline-instance-identity-function
  #'hud-modeline--sprite-instance-id
  "Function returning a frame title identity, or nil to use Emacs.
The default consults Sprite if its instance ID is bound; Sprite is optional."
  :type '(choice (const :tag "Use Emacs" nil) function)
  :group 'hud-modeline)

(defun hud-modeline--frame-title ()
  "Return the frame title for the current buffer."
  (format "%s:%s"
          (or (and hud-modeline-instance-identity-function
                   (funcall hud-modeline-instance-identity-function))
              "emacs")
          (buffer-name)))

(defcustom hud-modeline-frame-title-format
  '(:eval (hud-modeline--frame-title))
  "Default frame title while HUD is active.  Frame-specific titles take precedence."
  :type 'sexp :group 'hud-modeline)

(defcustom hud-modeline-settings
  `((anzu-cons-mode-line-p . nil)
    (frame-title-format . ,hud-modeline-frame-title-format)
    (mode-line-default-help-echo . nil))
  "Alist of `(SYMBOL . VALUE)' settings managed by `hud-modeline-mode'."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'hud-modeline)

(defvar hud-modeline--saved-settings nil
  "Saved prior settings recorded by `hud-modeline--apply-settings'.")

(defun hud-modeline--apply-settings ()
  "Apply `hud-modeline-settings' and record prior default values."
  (unless hud-modeline--saved-settings
    (seq-do (lambda (entry)
              (let ((symbol (car entry))
                    (value (cdr entry)))
                (push (cons symbol
                            (cons (default-boundp symbol)
                                  (and (default-boundp symbol)
                                       (default-value symbol))))
                      hud-modeline--saved-settings)
                (set-default symbol value)))
            hud-modeline-settings)))

(defun hud-modeline--restore-settings ()
  "Restore settings saved by `hud-modeline--apply-settings'."
  (seq-do (lambda (entry)
            (let ((symbol (car entry))
                  (bound (cadr entry))
                  (value (cddr entry)))
              (if bound
                  (set-default symbol value)
                (makunbound symbol))))
          hud-modeline--saved-settings)
  (setq hud-modeline--saved-settings nil))

(defvar hud-modeline--saved-format nil
  "Saved `mode-line-format' before `hud-modeline-mode' activation.")

(defconst hud-modeline--mode-line-faces
  '(mode-line mode-line-active mode-line-inactive mode-line-highlight)
  "Standard mode-line faces whose underline hud-modeline suppresses.")

(defvar hud-modeline--saved-underlines nil
  "Alist of (FACE . underline-value) saved before hud-modeline-mode activation.")

(defun hud-modeline--suppress-underlines (&optional frame)
  "Save and clear :underline on standard mode-line faces.
When FRAME is non-nil, apply suppression to FRAME only."
  (unless frame
    (setq hud-modeline--saved-underlines
          (seq-map (lambda (face)
                     (cons face (face-attribute face :underline nil t)))
                   hud-modeline--mode-line-faces)))
  (seq-do (lambda (face)
            (set-face-attribute face frame :underline nil))
          hud-modeline--mode-line-faces))

(defun hud-modeline--restore-underlines ()
  "Restore saved :underline values on standard mode-line faces."
  (seq-do (lambda (pair)
            (set-face-attribute (car pair) nil :underline (cdr pair)))
          hud-modeline--saved-underlines)
  (setq hud-modeline--saved-underlines nil))

(defvar hud-modeline--saved-boxes nil
  "Alist of (FACE . box-value) saved before box style activation.")

(defun hud-modeline--box-spec ()
  "Return a :box attribute value computed from `hud-modeline-box-style', or nil."
  (when hud-modeline-box-style
    (let* ((padded (memq 'padded hud-modeline-box-style))
           (bordered (memq 'bordered hud-modeline-box-style))
           (raised (memq 'raised hud-modeline-box-style))
           (line-width (cond (padded 4) (bordered 1) (t -2)))
           (style (when raised 'released-button)))
      (if style
          (list :line-width line-width :style style)
        (list :line-width line-width)))))

(defun hud-modeline--apply-box (&optional frame)
  "Save and apply the box spec from `hud-modeline-box-style' to mode-line faces.
When FRAME is non-nil, apply box spec to FRAME only."
  (when-let* ((spec (hud-modeline--box-spec)))
    (unless frame
      (setq hud-modeline--saved-boxes
            (seq-map (lambda (face)
                       (cons face (face-attribute face :box nil t)))
                     hud-modeline--mode-line-faces)))
    (seq-do (lambda (face)
              (set-face-attribute face frame :box spec))
            hud-modeline--mode-line-faces)))

(defun hud-modeline--on-theme-enable (&rest _theme)
  "Re-apply underline suppression and box style after a theme is enabled."
  (when (bound-and-true-p hud-modeline-mode)
    (hud-modeline--suppress-underlines)
    (when hud-modeline-box-style
      (hud-modeline--apply-box))))

(defun hud-modeline--on-make-frame (frame)
  "Apply underline suppression and box style to newly created FRAME."
  (when (and (bound-and-true-p hud-modeline-mode) (frame-live-p frame))
    (hud-modeline--suppress-underlines frame)
    (when hud-modeline-box-style
      (hud-modeline--apply-box frame))))

(defun hud-modeline--restore-boxes ()
  "Restore saved :box values on mode-line faces."
  (seq-do (lambda (pair)
            (set-face-attribute (car pair) nil :box (cdr pair)))
          hud-modeline--saved-boxes)
  (setq hud-modeline--saved-boxes nil))

;;;###autoload
(defun hud-modeline-toggle-segment ()
  "Interactively toggle a segment's visibility.
Uses `annotated-completing-read'.  Candidates are the segment keys;
annotations show [on]/[off], name, and description."
  (interactive)
  (let* ((all (append
               (seq-map (lambda (p) (list (car p) 'hud-modeline-left-segments  (cdr p)))
                        hud-modeline-left-segments)
               (seq-map (lambda (p) (list (car p) 'hud-modeline-right-segments (cdr p)))
                        hud-modeline-right-segments)))
         (table (seq-map
                 (lambda (entry)
                   (let* ((key (car entry))
                          (seg (nth 2 entry)))
                     (cons (symbol-name key)
                           (format "[%s] %s%s"
                                   (if (hud-modeline-segment-enabled seg) "on " "off")
                                   (if (hud-modeline-segment-name seg)
                                       (concat (hud-modeline-segment-name seg) " — ")
                                     "")
                                   (or (hud-modeline-segment-description seg) "")))))
                 all))
         (choice (annotated-completing-read
                  table
                  :prompt "Toggle segment: "
                  :require-match t
                  :category 'hud-modeline))
         (entry (seq-find (lambda (e) (string= (symbol-name (car e)) choice)) all))
         (var (nth 1 entry))
         (key (car entry))
         (seg (nth 2 entry)))
    (if (hud-modeline-segment-enabled seg)
        (hud-modeline-disable-segment var key)
      (hud-modeline-enable-segment var key))
    (force-mode-line-update t)))

(defconst hud-modeline--box-style-options
  '(("none" nil "No box styling")
    ("raised" (raised) "Beveled raised-button appearance")
    ("bordered" (bordered) "Thin flat border line")
    ("padded" (padded) "Extra pixel padding")
    ("raised + padded" (raised padded) "Raised button with extra padding")
    ("raised + bordered" (raised bordered) "Raised button with border line")
    ("bordered + padded" (bordered padded) "Border with extra padding")
    ("raised + bordered + padded" (raised bordered padded) "All features"))
  "Preset combinations for `hud-modeline-set-box-style'.")

;;;###autoload
(defun hud-modeline-set-box-style ()
  "Interactively set `hud-modeline-box-style' and apply it immediately."
  (interactive)
  (let* ((table (seq-map (lambda (entry)
                           (cons (car entry) (nth 2 entry)))
                         hud-modeline--box-style-options))
         (choice (annotated-completing-read
                  table
                  :prompt "Mode-line box style: "
                  :require-match t
                  :category 'hud-modeline))
         (value (nth 1 (assoc choice hud-modeline--box-style-options))))
    (setq hud-modeline-box-style value)
    (when (bound-and-true-p hud-modeline-mode)
      (when hud-modeline--saved-boxes
        (hud-modeline--restore-boxes))
      (when hud-modeline-box-style
        (hud-modeline--apply-box)))))

;;;###autoload
(define-minor-mode hud-modeline-mode
  "Lightweight global modeline."
  :global t
  :group 'hud-modeline
  (if hud-modeline-mode
      (progn
        (hud-modeline--apply-settings)
        (unless hud-modeline--saved-format
          (setq hud-modeline--saved-format (default-value 'mode-line-format))
          (setq-default mode-line-format hud-modeline-format))
        (hud-modeline--suppress-underlines)
        (hud-modeline--init-lighters)
        (when hud-modeline-box-style
          (hud-modeline--apply-box))
        (add-hook 'enable-theme-functions #'hud-modeline--on-theme-enable)
        (add-hook 'after-make-frame-functions #'hud-modeline--on-make-frame)
        (add-hook 'after-change-major-mode-hook #'hud-modeline--invalidate-icon)
        (add-hook 'after-change-major-mode-hook #'hud-modeline--apply-major-mode-name)
        (add-hook 'compilation-start-hook #'hud-modeline--on-compilation-start)
        (add-hook 'compilation-finish-functions #'hud-modeline--on-compilation-finish))
    (remove-hook 'enable-theme-functions #'hud-modeline--on-theme-enable)
    (remove-hook 'after-make-frame-functions #'hud-modeline--on-make-frame)
    (remove-hook 'after-change-major-mode-hook #'hud-modeline--invalidate-icon)
    (remove-hook 'after-change-major-mode-hook #'hud-modeline--apply-major-mode-name)
    (remove-hook 'compilation-start-hook #'hud-modeline--on-compilation-start)
    (remove-hook 'compilation-finish-functions #'hud-modeline--on-compilation-finish)
    (hud-modeline--restore-lighters)
    (when hud-modeline--saved-boxes
      (hud-modeline--restore-boxes))
    (hud-modeline--restore-underlines)
    (hud-modeline--restore-settings)
    (when hud-modeline--saved-format
      (setq-default mode-line-format hud-modeline--saved-format)
      (setq hud-modeline--saved-format nil))))

(provide 'hud-modeline)
;;; hud-modeline.el ends here
