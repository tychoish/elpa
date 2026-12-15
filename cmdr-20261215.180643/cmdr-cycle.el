;;; cmdr-cycle.el --- Context-scoped buffer cycling -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: convenience, tools
;; URL: https://github.com/tychoish/cmdr.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Generic, context-scoped buffer cycling for groups of related modes.
;; Each cycle group defines which buffers belong together (by major modes or
;; a buffer-list function) and optionally customizes sorting, current-buffer
;; resolution, display, and frame-duplicate detection.  Consecutive cycling
;; commands keep a stable snapshot until another command runs.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defgroup cmdr-cycle nil
  "Context-scoped buffer cycling."
  :group 'convenience)

(defcustom cmdr-cycle-avoid-frame-duplicates t
  "When non-nil, cycling avoids buffers displayed elsewhere on the frame."
  :type 'boolean
  :group 'cmdr-cycle)

(cl-defstruct (cmdr-cycle-group
               (:copier nil)
               (:constructor cmdr-cycle--make-group))
  "Configuration for one context-scoped buffer cycle group."
  (name nil :type symbol)
  (label nil :type string)
  (modes nil :type list)
  (buffers-fn nil)
  (sort-fn nil)
  (current-fn nil)
  (display-fn nil)
  (displayed-p-fn nil)
  (commands nil :type list))

(defvar cmdr-cycle-groups nil
  "List of registered `cmdr-cycle-group' structs in registration order.")

(defvar cmdr-cycle--buffers nil
  "Snapshot of buffers for consecutive cycle commands.")

(defvar cmdr-cycle--group nil
  "Name of the cycle group owning `cmdr-cycle--buffers'.")

(defun cmdr-cycle-group-get (name)
  "Return the registered `cmdr-cycle-group' named NAME, or nil."
  (seq-find (lambda (g) (eq (cmdr-cycle-group-name g) name)) cmdr-cycle-groups))

;;;###autoload
(cl-defun cmdr-register-cycle-group (&key name label modes buffers sort current display displayed-p commands)
  "Register or replace cycle group NAME in `cmdr-cycle-groups'.
NAME is a required symbol identifying the group.  LABEL is used in
status and error messages and defaults to NAME's symbol name.
MODES is a list of major mode symbols matched via `derived-mode-p' to
select the active group from the current buffer and, when BUFFERS is nil,
to collect live buffers from `buffer-list'.

BUFFERS, when non-nil, is a zero-argument function returning candidate
buffers.  SORT is an optional comparator taking two buffers.  CURRENT is
a zero-argument function returning the canonical current buffer (default
`current-buffer').  DISPLAY is a one-argument function displaying the
chosen buffer (default `switch-to-buffer').  DISPLAYED-P is a predicate
taking (BUFFER &optional FRAME) returning non-nil when BUFFER is shown
in another window on FRAME.  COMMANDS lists additional command symbols
that preserve the active snapshot across consecutive calls."
  (unless (and name (symbolp name))
    (user-error "Cycle group requires a symbol :name, got %S" name))
  (let* ((mode-list (ensure-list modes))
         (cmd-list (ensure-list commands))
         (group (cmdr-cycle--make-group
                 :name name
                 :label (or label (symbol-name name))
                 :modes mode-list
                 :buffers-fn buffers
                 :sort-fn sort
                 :current-fn current
                 :display-fn display
                 :displayed-p-fn displayed-p
                 :commands cmd-list)))
    (setq cmdr-cycle-groups
          (if (cmdr-cycle-group-get name)
              (seq-map (lambda (g)
                         (if (eq (cmdr-cycle-group-name g) name) group g))
                       cmdr-cycle-groups)
            (append cmdr-cycle-groups (list group))))
    group))

(defun cmdr-cycle--group-for-buffer (&optional buffer)
  "Return the cycle group matching BUFFER's major mode, or nil."
  (with-current-buffer (or buffer (current-buffer))
    (seq-find (lambda (g)
                (when-let* ((modes (cmdr-cycle-group-modes g)))
                  (apply #'derived-mode-p modes)))
              cmdr-cycle-groups)))

(defun cmdr-cycle-buffer-displayed-elsewhere-p (buffer &optional extra-match-fn frame)
  "Return non-nil if BUFFER is shown in another window on FRAME.
FRAME defaults to the selected frame.  The selected window is excluded.
When EXTRA-MATCH-FN is non-nil, it is called with each other window's
buffer and non-nil counts as a match."
  (let ((target-frame (or frame (selected-frame)))
        (cur-win (selected-window)))
    (seq-some
     (lambda (win)
       (unless (eq win cur-win)
         (let ((wbuf (window-buffer win)))
           (or (eq wbuf buffer)
               (and extra-match-fn (funcall extra-match-fn wbuf))))))
     (window-list target-frame 'no-minibuf))))

(defun cmdr-cycle--collect-buffers (group)
  "Collect and optionally sort initial candidate buffers for GROUP."
  (let* ((modes (cmdr-cycle-group-modes group))
         (raw (if-let* ((fn (cmdr-cycle-group-buffers-fn group)))
                  (funcall fn)
                (seq-filter (lambda (buf)
                              (and (buffer-live-p buf)
                                   (with-current-buffer buf
                                     (apply #'derived-mode-p modes))))
                            (buffer-list))))
         (live (seq-filter #'buffer-live-p raw)))
    (if-let* ((sort-fn (cmdr-cycle-group-sort-fn group)))
        (seq-sort sort-fn live)
      live)))

(defun cmdr-cycle--candidate-buffers (group)
  "Return live candidate buffers for GROUP, respecting duplicate avoidance."
  (let ((live (seq-filter #'buffer-live-p cmdr-cycle--buffers))
        (displayed-p (or (cmdr-cycle-group-displayed-p-fn group)
                         #'cmdr-cycle-buffer-displayed-elsewhere-p)))
    (if cmdr-cycle-avoid-frame-duplicates
        (seq-filter (lambda (buf) (not (funcall displayed-p buf))) live)
      live)))

(defun cmdr-cycle--continuing-p (group)
  "Return non-nil when the previous command cycled within GROUP."
  (and (eq cmdr-cycle--group (cmdr-cycle-group-name group))
       (or (memq last-command '(cmdr-cycle-next-buffer cmdr-cycle-previous-buffer))
           (memq last-command (cmdr-cycle-group-commands group)))))

;;;###autoload
(defun cmdr-cycle-next-buffer (&optional backward group-name)
  "Switch to the next buffer in the current buffer's cycle group.
With prefix arg BACKWARD non-nil, move in the opposite direction.
GROUP-NAME overrides group detection from the current buffer's major mode.
Consecutive cycling commands keep a stable snapshot until another command
runs."
  (interactive "P")
  (let ((group (if group-name
                   (or (cmdr-cycle-group-get group-name)
                       (user-error "Unknown buffer cycle group: %s" group-name))
                 (or (cmdr-cycle--group-for-buffer (current-buffer))
                     (user-error "No buffer cycle group for %s" major-mode)))))
    (unless (cmdr-cycle--continuing-p group)
      (setq cmdr-cycle--group (cmdr-cycle-group-name group)
            cmdr-cycle--buffers (cmdr-cycle--collect-buffers group)))
    (setq cmdr-cycle--buffers (seq-filter #'buffer-live-p cmdr-cycle--buffers))
    (let ((label (cmdr-cycle-group-label group)))
      (unless cmdr-cycle--buffers
        (user-error "No live %s buffers" label))
      (let* ((candidates (cmdr-cycle--candidate-buffers group))
             (current (funcall (or (cmdr-cycle-group-current-fn group) #'current-buffer))))
        (unless candidates
          (user-error "All other %s buffers are displayed in other windows" label))
        (when (and (= (length candidates) 1)
                   (eq (car candidates) current)
                   (> (length cmdr-cycle--buffers) 1))
          (user-error "All other %s buffers are displayed in other windows" label))
        (let* ((position (seq-position candidates current))
               (index (if position
                          (mod (+ position (if backward -1 1)) (length candidates))
                        (if backward (1- (length candidates)) 0))))
          (funcall (or (cmdr-cycle-group-display-fn group) #'switch-to-buffer)
                   (nth index candidates)))))))

;;;###autoload
(defun cmdr-cycle-previous-buffer (&optional group-name)
  "Switch to the previous buffer in the current buffer's cycle group.
GROUP-NAME overrides group detection from the current buffer's major mode."
  (interactive)
  (cmdr-cycle-next-buffer t group-name))

(provide 'cmdr-cycle)
;;; cmdr-cycle.el ends here
