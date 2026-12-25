;;; sprite-list.el --- Tabulated overview buffer for sprite.el -*- lexical-binding: t; -*-

;; Author: Sam Kleinman
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (seq "2.24") (transient "0.4"))
;; URL: https://github.com/tychoish/sprite
;; Keywords: tools, daemon, processes

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This package is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; The tabulated overview buffer for sprite.el -- split out of sprite.el so
;; that the core instance-id/state-path machinery (needed early and often)
;; doesn't drag in `tabulated-list' and `transient' just to support this one
;; interactive management screen.
;;
;; Refreshes and bulk operations run asynchronously without blocking Emacs.
;; Mark, tag, filter, and DWIM bulk keymaps follow `magit-dash' conventions.
;;
;; Entry point: `sprite-list'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'help-mode)
(require 'sprite)
(require 'sprite-daemon)

(declare-function annotated-completing-read "annotated-completing-read")
(declare-function sprite-hitl-clean-plan "sprite-hitl" (&optional directory))
(declare-function sprite-future-eval "sprite-future" (name form &rest args))
(declare-function sprite-future-on-complete "sprite-future" (future callback))

(defgroup sprite-list nil
  "Tabulated overview buffer for sprite and Emacs instances."
  :group 'sprite)

(defface sprite-list-self
  '((t :weight bold))
  "Face for the current Emacs instance row in `sprite-list-mode'."
  :group 'sprite-list)

(defface sprite-list-external
  '((t :inherit font-lock-type-face :slant italic))
  "Face for externally managed Emacs instances in `sprite-list-mode'."
  :group 'sprite-list)

(defface sprite-list-other-daemon
  '((t :inherit font-lock-doc-face))
  "Face for sprites belonging to other daemons in `sprite-list-mode'."
  :group 'sprite-list)

;;;; Buffer-local state

(defvar-local sprite-list--show-decommissioned nil
  "When non-nil, include decommissioned sprites in the overview buffer.")

(defvar-local sprite-list--filter-role nil
  "Role filter: nil (all), `managed', `daemons', `sprites', or `external'.")

(defvar-local sprite-list--filter-daemon nil
  "Daemon/root name filter in `sprite-list-mode', or nil for all.")

(defvar-local sprite-list--filter-status nil
  "Status filter: nil (all), `running', or `stopped'.")

(defvar-local sprite-list--filter-tag nil
  "Tag filter in `sprite-list-mode', or nil for all.")

(defvar-local sprite-list--filter-lifecycle nil
  "Lifecycle filter: nil (all), `ephemeral', `pool', or `bespoke'.")

(defvar-local sprite-list--filter-marked nil
  "When non-nil, show only marked sprites in `sprite-list-mode'.")

(defvar-local sprite-list--marked nil
  "Hash table mapping marked sprite full names to t in `sprite-list-mode'.")

(defvar-local sprite-list--buffer-count-cache nil
  "Hash table caching last known buffer counts keyed by sprite full name.")

(defvar-local sprite-list--refresh-gen 0
  "Monotonic generation counter for cancelling superseded async refreshes.")

(defvar-local sprite-list--pending-probes nil
  "List of live timers or processes owned by the active async refresh.")

(defvar-local sprite-list--progress-text nil
  "Optional mode-line progress indicator for in-flight bulk operations.")

(defconst sprite-list--buffer-name "*sprite-list*"
  "Name of the sprite overview buffer.")

;;;; Classification and formatting helpers

(defun sprite-list--query-buffer-count (full-name)
  "Try to get the buffer count from sprite FULL-NAME synchronously.
Kept for callers/tests; `sprite-list-refresh' uses async probes instead."
  (when-let* ((n (with-sprite full-name (length (buffer-list))))
              ((numberp n)))
    n))

(defun sprite-list--query-buffer-count-async (full-name callback)
  "Query buffer count for FULL-NAME asynchronously and pass integer or nil."
  (if (fboundp 'sprite-future-eval)
      (condition-case nil
          (let ((fut (sprite-future-eval full-name '(length (buffer-list)))))
            (if (and fut (fboundp 'sprite-future-on-complete))
                (sprite-future-on-complete
                 fut
                 (lambda (val)
                   (funcall callback (and (numberp val) val))))
              (sprite-list--query-buffer-count-proc full-name callback)))
        (error (sprite-list--query-buffer-count-proc full-name callback)))
    (sprite-list--query-buffer-count-proc full-name callback)))

(defun sprite-list--query-buffer-count-proc (full-name callback)
  "Query buffer count for FULL-NAME via non-blocking `emacsclient' process."
  (let* ((buf (generate-new-buffer " *sprite-list-bufcount*"))
         (settled nil)
         (timer nil)
         (proc nil)
         (finish (lambda (val)
                   (unless settled
                     (setq settled t)
                     (when (timerp timer) (cancel-timer timer) (setq timer nil))
                     (when (and proc (process-live-p proc)) (delete-process proc))
                     (when (buffer-live-p buf) (kill-buffer buf))
                     (funcall callback (and (numberp val) val))))))
    (condition-case nil
        (progn
          (setq proc
                (make-process
                 :name (format "sprite-bufcount-%s" full-name)
                 :buffer buf
                 :noquery t
                 :command (append (list "emacsclient")
                                  (sprite--emacsclient-address-args full-name)
                                  (list "-w" "2" "--eval" "(length (buffer-list))"))
                 :sentinel (lambda (p _event)
                             (when (not (process-live-p p))
                               (funcall finish
                                        (and (= 0 (process-exit-status p))
                                             (buffer-live-p buf)
                                             (condition-case nil
                                                 (read (with-current-buffer buf
                                                         (buffer-string)))
                                               (error nil))))))))
          (setq timer (run-at-time 2 nil (lambda () (funcall finish nil))))
          (when (buffer-live-p (current-buffer))
            (push timer sprite-list--pending-probes)
            (push proc sprite-list--pending-probes)))
      (error (funcall finish nil)))))

(defun sprite-list--for-current-parent-p (s)
  "Return t if sprite S belongs to the current parent instance."
  (equal (sprite-parent s) (sprite-instance-name)))

(defun sprite-list--decommissioned-entry-p (s)
  "Return non-nil if entry S represents a decommissioned sprite."
  (or (eq (sprite-running-status s) 'decommissioned)
      (and (null (sprite-origin s))
           (not (sprite--provisional-p s))
           (sprite--decommissioned-p (sprite-name s)))))

(defun sprite-list--entry-kind (s)
  "Return display kind string for sprite struct S."
  (pcase (sprite-origin s)
    ('self "self")
    ('external-daemon "ext")
    ('external-process "proc")
    ('other-sprite
     (let ((lc (sprite-effective-lifecycle s)))
       (if lc (symbol-name lc) "oth")))
    (_
     (let ((lc (sprite-effective-lifecycle s)))
       (cond
        (lc (symbol-name lc))
        ((eq (sprite-startup s) 'sync) "def:S")
        ((eq (sprite-startup s) 'idle) "def:I")
        (t "worker"))))))

(defun sprite-list--matches-filters-p (s)
  "Return non-nil when entry S passes active filters in the overview buffer."
  (let ((origin (sprite-origin s))
        (decomm (sprite-list--decommissioned-entry-p s))
        (lc (sprite-effective-lifecycle s)))
    (and (or (not decomm) sprite-list--show-decommissioned)
         (or (not sprite-list--filter-marked)
             (and (hash-table-p sprite-list--marked)
                  (map-elt sprite-list--marked (sprite-name s))))
         (pcase sprite-list--filter-role
           ('managed (memq origin '(nil self)))
           ('daemons (memq origin '(self external-daemon external-process)))
           ('sprites (memq origin '(nil other-sprite)))
           ('external (memq origin '(external-daemon external-process other-sprite)))
           (_ t))
         (or (null sprite-list--filter-daemon)
             (equal (sprite-parent s) sprite-list--filter-daemon)
             (equal (sprite-name s) sprite-list--filter-daemon))
         (pcase sprite-list--filter-status
           ('running (eq (sprite-running-status s) 'running))
           ('stopped (not (eq (sprite-running-status s) 'running)))
           (_ t))
         (or (null sprite-list--filter-lifecycle)
             (eq lc sprite-list--filter-lifecycle))
         (or (null sprite-list--filter-tag)
             (pcase sprite-list--filter-tag
               ('pool-eligible (sprite-pool-eligible-p s))
               (tag (memq tag (sprite-tags s))))))))

(defun sprite-list--update-mode-name ()
  "Update `mode-name' to reflect active filters and async progress."
  (let (parts)
    (when sprite-list--filter-role
      (push (format "role:%s" sprite-list--filter-role) parts))
    (when sprite-list--filter-daemon
      (push (format "daemon:%s" sprite-list--filter-daemon) parts))
    (when sprite-list--filter-status
      (push (format "status:%s" sprite-list--filter-status) parts))
    (when sprite-list--filter-lifecycle
      (push (format "lc:%s" sprite-list--filter-lifecycle) parts))
    (when sprite-list--filter-tag
      (push (format "tag:%s" sprite-list--filter-tag) parts))
    (when sprite-list--filter-marked
      (push "marked" parts))
    (when sprite-list--show-decommissioned
      (push "+decomm" parts))
    (when sprite-list--progress-text
      (push sprite-list--progress-text parts))
    (setq mode-name
          (if parts
              (format "sprite[%s]" (string-join (nreverse parts) " "))
            "sprite"))
    (force-mode-line-update)))

(defun sprite-list--format-tags (s)
  "Format tag list on sprite struct S for display."
  (if-let* ((tags (sprite-tags s)))
      (mapconcat #'symbol-name tags ",")
    ""))

(defun sprite-list--cached-buffers (name)
  "Return cached buffer count for NAME, or nil."
  (when (hash-table-p sprite-list--buffer-count-cache)
    (map-elt sprite-list--buffer-count-cache name)))

(defun sprite-list--build-list-entry (s)
  "Build a `tabulated-list' entry for sprite struct S without blocking."
  (let ((origin (sprite-origin s)))
    (pcase origin
      ('self (sprite-list--build-parent-entry s))
      ((or 'external-daemon 'external-process 'other-sprite)
       (sprite-list--build-external-entry s))
      (_
       (let* ((provisional (sprite--provisional-p s))
              (name (sprite-name s))
              (decommissioned (and (not provisional) (sprite--decommissioned-p name)))
              (uptime (when (sprite-start-time s)
                        (float-time (time-since (sprite-start-time s)))))
              (last-seen (when (sprite-last-contact s)
                           (float-time (time-since (sprite-last-contact s)))))
              (cached (sprite-list--cached-buffers name))
              (buffers (cond
                        ((or provisional decommissioned) "—")
                        ((numberp cached) (number-to-string cached))
                        (t "?")))
              (spawned-by (or (sprite-spawned-by s) ""))
              (status-col (cond
                           (provisional (format "(pending %s)" (sprite-startup s)))
                           (decommissioned (propertize "(decommissioned)" 'face 'shadow))
                           ((sprite-suspended s) (propertize "(suspended)" 'face 'shadow))
                           ((eq (sprite-running-status s) 'starting) "(starting)")
                           ((eq (sprite-running-status s) 'failed) "(failed)")
                           ((eq (sprite-running-status s) 'dead)
                            (propertize "(stopped)" 'face 'shadow))
                           (t (sprite--format-uptime uptime)))))
         (list s
               (vector
                (if (sprite-idx s) (number-to-string (sprite-idx s)) "?")
                (sprite-list--entry-kind s)
                (if provisional
                    (sprite-unique-name s)
                  (if decommissioned (propertize name 'face 'shadow) name))
                status-col
                buffers
                (sprite--format-uptime last-seen)
                (sprite-list--format-tags s)
                spawned-by)))))))

(defun sprite-list--build-external-entry (s)
  "Build a `tabulated-list' entry for external or other-daemon entry S."
  (let* ((origin (sprite-origin s))
         (name (sprite-name s))
         (decomm (sprite-list--decommissioned-entry-p s))
         (dead (eq (sprite-running-status s) 'dead))
         (uptime (when (sprite-start-time s)
                   (float-time (time-since (sprite-start-time s)))))
         (face (cond (decomm 'shadow)
                     ((eq origin 'other-sprite) 'sprite-list-other-daemon)
                     (t 'sprite-list-external)))
         (idx-col (if (sprite-idx s) (number-to-string (sprite-idx s)) "-"))
         (kind-col (propertize (sprite-list--entry-kind s) 'face face))
         (status-col (cond
                      (decomm (propertize "(decommissioned)" 'face 'shadow))
                      (dead (propertize "(stopped)" 'face 'shadow))
                      (t (sprite--format-uptime uptime))))
         (seen-col (propertize (if (eq origin 'other-sprite) "(other)" "(external)")
                               'face face))
         (by-col (propertize (if (eq origin 'other-sprite)
                                 (format "daemon:%s" (or (sprite-parent s) "?"))
                               "external")
                             'face face)))
    (list s
          (vector
           idx-col
           kind-col
           (propertize name 'face face)
           status-col
           "—"
           seen-col
           (sprite-list--format-tags s)
           by-col))))

(defun sprite-list--build-parent-entry (&optional self-struct)
  "Build a `tabulated-list' entry representing the current parent instance.
Optional SELF-STRUCT supplies pre-populated metadata."
  (let* ((name (if self-struct (sprite-name self-struct) (sprite-instance-name)))
         (uptime (if (and self-struct (sprite-start-time self-struct))
                     (float-time (time-since (sprite-start-time self-struct)))
                   (when (boundp 'before-init-time)
                     (float-time (time-since before-init-time)))))
         (buffers (length (buffer-list))))
    (list (or self-struct
              (sprite--make :name name
                            :idx nil
                            :parent nil
                            :unique-name name
                            :pid (emacs-pid)
                            :running-status 'running
                            :origin 'self))
          (vector
           "-"
           "self"
           (propertize name 'face 'sprite-list-self)
           (sprite--format-uptime uptime)
           (number-to-string buffers)
           "(self)"
           ""
           "system"))))

(defun sprite-list--idx-sort-predicate (a b)
  "Numeric comparator for the `#' generation index column in `sprite-list-mode'."
  (let ((ia (sprite-idx (car a)))
        (ib (sprite-idx (car b))))
    (< (or ia -1) (or ib -1))))

;;;; Keymaps and mode definition

(defvar sprite-list-mark-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "a") #'sprite-list-mark-all)
    (define-key map (kbd "t") #'sprite-list-mark-by-tag)
    (define-key map (kbd "s") #'sprite-list-mark-by-status)
    (define-key map (kbd "l") #'sprite-list-mark-by-lifecycle)
    (define-key map (kbd "u") #'sprite-list-mark-unused)
    (define-key map (kbd "c") #'sprite-list-unmark-all)
    (define-key map (kbd "m") #'sprite-list-mark)
    map)
  "Prefix keymap for marking sprites in `sprite-list-mode'.")

(defvar sprite-list-tag-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "a") #'sprite-list-tag)
    (define-key map (kbd "r") #'sprite-list-untag)
    (define-key map (kbd "d") #'sprite-list-clear-tags)
    (define-key map (kbd "m") #'sprite-list-filter-marked)
    (define-key map (kbd "t") #'sprite-list-filter-tag)
    (define-key map (kbd "l") #'sprite-list-filter-lifecycle)
    (define-key map (kbd "c") #'sprite-list-clear-filters)
    map)
  "Prefix keymap for tagging and filtering in `sprite-list-mode'.")

(defvar sprite-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "c") #'sprite-list-create)
    (define-key map (kbd "S") #'sprite-list-start-sprites)
    (define-key map (kbd "d") #'sprite-list-decommission)
    (define-key map (kbd "x") #'sprite-list-decommission-marked)
    (define-key map (kbd "SPC") #'sprite-list-toggle-mark)
    (define-key map (kbd "m") sprite-list-mark-map)
    (define-key map (kbd "M") #'sprite-list-mark)
    (define-key map (kbd "DEL") #'sprite-list-unmark)
    (define-key map (kbd "*") #'sprite-list-unmark-all)
    (define-key map (kbd "U") #'sprite-list-unmark-all)
    (define-key map (kbd "t") sprite-list-tag-map)
    (define-key map (kbd "+") #'sprite-list-tag)
    (define-key map (kbd "-") #'sprite-list-untag)
    (define-key map (kbd "l d") #'sprite-list-toggle-decommissioned)
    (define-key map (kbd "l u") #'sprite-list-mark-unused)
    (define-key map (kbd "l x") #'sprite-list-decommission-unused)
    (define-key map (kbd "l k") #'sprite-list-cleanup-unused)
    (define-key map (kbd "l r") #'sprite-list-filter-role)
    (define-key map (kbd "l p") #'sprite-list-filter-daemon)
    (define-key map (kbd "l s") #'sprite-list-filter-status)
    (define-key map (kbd "l l") #'sprite-list-filter-lifecycle)
    (define-key map (kbd "l t") #'sprite-list-filter-tag)
    (define-key map (kbd "l c") #'sprite-list-clear-filters)
    (define-key map (kbd "u") #'sprite-list-reset)
    (define-key map (kbd "w") #'sprite-list-wipe)
    (define-key map (kbd "l w") #'sprite-list-wipe-decommissioned)
    (define-key map (kbd "C") #'sprite-list-clean-plan)
    (define-key map (kbd "r") #'sprite-list-restart)
    (define-key map (kbd "R") #'sprite-list-restart-all)
    (define-key map (kbd "s") #'sprite-list-stop)
    (define-key map (kbd "p") #'sprite-list-check)
    (define-key map (kbd "o") #'sprite-list-open-log)
    (define-key map (kbd "f") #'sprite-list-open-frame)
    (define-key map (kbd "T") #'sprite-list-open-terminal-frame)
    (define-key map (kbd "F") #'sprite-list-open-terminal-frame-choose)
    (define-key map (kbd "g") #'sprite-list-refresh)
    (define-key map (kbd "i") #'sprite-list-info)
    (define-key map (kbd "?") #'sprite-list-menu)
    map)
  "Keymap for `sprite-list-mode'.")

(define-derived-mode sprite-list-mode tabulated-list-mode "sprite"
  "Major mode for viewing and managing sprite daemons.

\\{sprite-list-mode-map}"
  (setq tabulated-list-format
        (vector
         (list "#"          4  #'sprite-list--idx-sort-predicate)
         '("Kind"      10  t)
         '("Name"      30  t)
         '("Uptime"    16  nil)
         '("Buffers"    7  nil)
         '("Last Seen" 12  nil)
         '("Tags"      16  nil)
         '("Spawned By" 20 nil)))
  (setq tabulated-list-padding 2)
  (setq sprite-list--marked (make-hash-table :test #'equal))
  (setq sprite-list--buffer-count-cache (make-hash-table :test #'equal))
  (setq sprite-list--refresh-gen 0)
  (setq sprite-list--pending-probes nil)
  (setq tabulated-list-sort-key '("Name" . nil))
  (add-hook 'kill-buffer-hook #'sprite-list--cancel-pending-probes nil t)
  (tabulated-list-init-header))

;;;; Row helpers and async refresh

(defun sprite-list--cancel-pending-probes ()
  "Cancel all in-flight timers and processes for this buffer's refresh."
  (cl-incf sprite-list--refresh-gen)
  (dolist (obj sprite-list--pending-probes)
    (cond
     ((timerp obj) (ignore-errors (cancel-timer obj)))
     ((and (processp obj) (process-live-p obj))
      (ignore-errors (delete-process obj)))))
  (setq sprite-list--pending-probes nil))

(defun sprite-list--find-row-by-name (name)
  "Return line-beginning position for row matching NAME, or nil."
  (when name
    (save-excursion
      (goto-char (point-min))
      (let (found)
        (while (and (not found) (not (eobp)))
          (when-let* ((s (sprite-list--entry-at-point))
                      ((equal (sprite-name s) name)))
            (setq found (line-beginning-position)))
          (forward-line 1))
        found))))

(defun sprite-list--apply-marks ()
  "Render `*' tags for every marked sprite in the overview buffer."
  (when (hash-table-p sprite-list--marked)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (when-let* ((s (sprite-list--entry-at-point)))
          (tabulated-list-put-tag
           (if (map-elt sprite-list--marked (sprite-name s)) "*" " ")
           nil))
        (forward-line 1)))))

(defun sprite-list--move-to-line (line &optional col)
  "Move point to LINE (clamped to buffer bounds) and optional COL."
  (goto-char (point-min))
  (forward-line (max 0 (1- line)))
  (when (and (eobp) (not (bobp)))
    (forward-line -1))
  (when col
    (move-to-column (min col (- (line-end-position) (line-beginning-position))))))

(defun sprite-list--render-entries (entries &optional fresh)
  "Render ENTRIES preserving point, scroll position, and marks."
  (let* ((cur-s (unless fresh (sprite-list--entry-at-point)))
         (cur-name (and cur-s (sprite-name cur-s)))
         (cur-col (current-column))
         (cur-line (line-number-at-pos))
         (next-name (unless fresh
                      (save-excursion
                        (when (zerop (forward-line 1))
                          (when-let* ((s (sprite-list--entry-at-point)))
                            (sprite-name s))))))
         (prev-name (unless fresh
                      (save-excursion
                        (when (zerop (forward-line -1))
                          (when-let* ((s (sprite-list--entry-at-point)))
                            (sprite-name s))))))
         (wins (unless fresh
                 (seq-map
                  (lambda (w)
                    (let* ((ws (window-start w))
                           (ws-entry (save-excursion
                                       (goto-char ws)
                                       (sprite-list--entry-at-point)))
                           (wp (window-point w))
                           (wp-entry (save-excursion
                                       (goto-char wp)
                                       (sprite-list--entry-at-point)))
                           (wp-col (save-excursion
                                     (goto-char wp)
                                     (current-column))))
                      (list w
                            (and ws-entry (sprite-name ws-entry))
                            (line-number-at-pos ws)
                            (and wp-entry (sprite-name wp-entry))
                            (line-number-at-pos wp)
                            wp-col)))
                  (get-buffer-window-list (current-buffer) nil t)))))
    (setq tabulated-list-entries entries)
    (sprite-list--update-mode-name)
    (tabulated-list-print nil)
    (sprite-list--apply-marks)
    (if fresh
        (goto-char (point-min))
      (let ((target (or (sprite-list--find-row-by-name cur-name)
                        (sprite-list--find-row-by-name next-name)
                        (sprite-list--find-row-by-name prev-name))))
        (if target
            (progn
              (goto-char target)
              (move-to-column (min cur-col
                                   (- (line-end-position) (line-beginning-position)))))
          (sprite-list--move-to-line cur-line cur-col)))
      (dolist (entry wins)
        (pcase-let ((`(,w ,ws-name ,ws-line ,wp-name ,wp-line ,wp-col) entry))
          (when (window-live-p w)
            (let ((ws-pos (or (sprite-list--find-row-by-name ws-name)
                              (save-excursion
                                (sprite-list--move-to-line ws-line)
                                (line-beginning-position)))))
              (set-window-start w ws-pos t))
            (if (eq w (selected-window))
                (set-window-point w (point))
              (save-excursion
                (if-let* ((wp-pos (sprite-list--find-row-by-name wp-name)))
                    (progn
                      (goto-char wp-pos)
                      (move-to-column (min wp-col
                                           (- (line-end-position) (line-beginning-position)))))
                  (sprite-list--move-to-line wp-line wp-col))
                (set-window-point w (point))))))))))

(defun sprite-list--update-row-struct (name fn)
  "Update entry matching NAME in place via (FN STRUCT) and re-render."
  (let (changed)
    (setq tabulated-list-entries
          (seq-map (lambda (entry)
                     (let ((s (car entry)))
                       (if (equal (sprite-name s) name)
                           (progn
                             (funcall fn s)
                             (setq changed t)
                             (sprite-list--build-list-entry s))
                         entry)))
                   tabulated-list-entries))
    (when changed
      (sprite-list--render-entries tabulated-list-entries))))

(defun sprite-list--hydrate-async (buf gen structs)
  "Probe liveness, TCP endpoints, and buffer counts asynchronously for STRUCTS."
  (dolist (s structs)
    (let ((name (sprite-name s))
          (origin (sprite-origin s)))
      (cond
       ((or (eq origin 'self)
            (sprite--provisional-p s)
            (sprite-list--decommissioned-entry-p s))
        nil)
       ((and (eq (sprite-server-type s) 'tcp)
             (sprite-server-file s)
             (null (sprite-pid s)))
        (sprite--server-file-refused-p-async
         (sprite-server-file s)
         (lambda (refused)
           (when (and (buffer-live-p buf)
                      (with-current-buffer buf (= gen sprite-list--refresh-gen)))
             (with-current-buffer buf
               (sprite-list--update-row-struct
                name
                (lambda (cur)
                  (setf (sprite-running-status cur) (if refused 'dead 'running)))))))))
       ((null origin)
        (sprite--running-p-async
         name
         (lambda (alive)
           (when (and (buffer-live-p buf)
                      (with-current-buffer buf (= gen sprite-list--refresh-gen)))
             (with-current-buffer buf
               (when-let* ((reg (sprite--registry-get name)))
                 (setf (sprite-running-status reg) (if alive 'running 'dead)))
               (sprite-list--update-row-struct
                name
                (lambda (cur)
                  (setf (sprite-running-status cur) (if alive 'running 'dead))))
               (when alive
                 (sprite-list--query-buffer-count-async
                  name
                  (lambda (count)
                    (when (and (numberp count)
                               (buffer-live-p buf)
                               (with-current-buffer buf (= gen sprite-list--refresh-gen)))
                      (with-current-buffer buf
                        (when (hash-table-p sprite-list--buffer-count-cache)
                          (setf (map-elt sprite-list--buffer-count-cache name) count))
                        (sprite-list--update-row-struct name #'ignore)))))))))))))))

(defun sprite-list-refresh ()
  "Refresh the overview buffer immediately, then hydrate status asynchronously."
  (interactive)
  (sprite-list--cancel-pending-probes)
  (let* ((buf (current-buffer))
         (gen sprite-list--refresh-gen)
         (fresh (= (buffer-size) 0))
         (structs (thread-last (sprite-discover-all-instances-fast
                                sprite-list--show-decommissioned)
                    (seq-filter #'sprite-list--matches-filters-p)))
         (entries (seq-map #'sprite-list--build-list-entry structs)))
    (sprite-list--render-entries entries fresh)
    (sprite-list--hydrate-async buf gen structs)))

;;;; Info buffer

(defvar sprite-list-info-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map help-mode-map)
    map)
  "Keymap for sprite info help buffers.")

(defun sprite-list--entry-at-point ()
  "Return the tabulated-list entry ID at point, or nil."
  (tabulated-list-get-id))

(defun sprite-list--origin-label (s)
  "Return human-readable origin description for struct S."
  (pcase (sprite-origin s)
    ('self "current instance")
    ('external-daemon "external Emacs daemon")
    ('external-process "external Emacs process (no server)")
    ('other-sprite (format "sprite of daemon %s" (or (sprite-parent s) "?")))
    (_ "managed sprite")))

(defun sprite-list-info ()
  "Show a help-window detail buffer for the Emacs/sprite entry at point."
  (interactive)
  (when-let* ((s (sprite-list--entry-at-point))
              (buf-name (format "*Sprite Info: %s*" (sprite-name s))))
    (let ((lc (sprite-effective-lifecycle s)))
      (with-help-window buf-name
        (princ (format "Sprite: %s\n\n" (sprite-name s)))
        (princ (format "  Origin:       %s\n" (sprite-list--origin-label s)))
        (princ (format "  Lifecycle:    %s\n" (or lc "(untyped)")))
        (princ (format "  Parent:       %s\n" (or (sprite-parent s) "(root)")))
        (princ (format "  Unique name:  %s\n" (or (sprite-unique-name s) "")))
        (princ (format "  Generation #: %s (scoped to parent + unique-name)\n"
                       (if (sprite-idx s) (number-to-string (sprite-idx s)) "(unspawned)")))
        (princ (format "  Startup:      %s\n" (or (sprite-startup s) "(none)")))
        (princ (format "  PID:          %s\n" (or (sprite-pid s) "—")))
        (princ (format "  State dir:    %s\n" (or (sprite-state-dir s) "—")))
        (when (sprite-root-dir s)
          (princ (format "  Root dir:     %s\n" (sprite-root-dir s))))
        (when (sprite-server-type s)
          (princ (format "  Server:       %s (%s)\n"
                         (sprite-server-type s)
                         (or (sprite-server-file s) ""))))
        (when (sprite-command-line s)
          (princ (format "  Command:      %s\n" (sprite-command-line s))))
        (princ (format "  Start time:   %s\n"
                       (if (sprite-start-time s)
                           (format-time-string "%F %T" (sprite-start-time s))
                         "—")))
        (princ (format "  Last contact: %s\n"
                       (if (sprite-last-contact s)
                           (format-time-string "%F %T" (sprite-last-contact s))
                         "—")))
        (princ (format "  Status:       %s\n" (or (sprite-running-status s) "unknown")))
        (princ (format "  Tags:         %s\n" (if (sprite-tags s)
                                                 (mapconcat #'symbol-name (sprite-tags s) ", ")
                                               "(none)")))
        (princ (format "  Suspended:    %s\n" (if (sprite-suspended s) "yes" "no")))
        (princ (format "  Spawned by:   %s\n" (or (sprite-spawned-by s) "—")))
        (princ (format "  Backend:      %s\n" sprite-communication-backend)))
      (when-let* ((buf (get-buffer buf-name)))
        (with-current-buffer buf
          (use-local-map sprite-list-info-map))))))

;;;###autoload
(defun sprite-list ()
  "Open the sprite overview buffer."
  (interactive)
  (with-current-buffer (get-buffer-create sprite-list--buffer-name)
    (unless (derived-mode-p 'sprite-list-mode)
      (sprite-list-mode))
    (sprite-list-refresh)
    (pop-to-buffer (current-buffer))))

;;;; Predicates and DWIM target selection

(defun sprite-list--managed-sprite-p (s)
  "Return non-nil when S is a sprite directly managed by this instance."
  (and s (sprite-idx s) (null (sprite-origin s))))

(defun sprite-list--sprite-at-point-p ()
  "Return non-nil if there is a managed sprite at point (not parent/external)."
  (sprite-list--managed-sprite-p (sprite-list--entry-at-point)))

(defun sprite-list--log-exists-at-point-p ()
  "Return non-nil if a log buffer exists for the sprite at point."
  (when-let* ((s (sprite-list--entry-at-point)))
    (get-buffer (sprite--log-buffer-name (sprite-name s)))))

(defun sprite-list--known-dead-p ()
  "Return non-nil if the sprite at point has been checked and is not running."
  (when-let* ((s (sprite-list--entry-at-point))
              ((or (sprite-idx s) (sprite-origin s))))
    (memq (sprite-running-status s) '(dead decommissioned))))

(defun sprite-list--frame-target-at-point ()
  "Return the entry at point if a frame can be opened against it, else nil."
  (when-let* ((s (sprite-list--entry-at-point)))
    (when (and (or (sprite-idx s) (sprite-origin s))
               (not (eq (sprite-origin s) 'external-process))
               (not (sprite--provisional-p s))
               (not (memq (sprite-running-status s) '(dead decommissioned))))
      s)))

(defun sprite-list--can-open-frame-p ()
  "Return non-nil if a frame can be opened for the entry at point."
  (not (null (sprite-list--frame-target-at-point))))

(defun sprite-list--sprite-at-point ()
  "Return the managed sprite struct at point, or signal `user-error'."
  (let ((s (sprite-list--entry-at-point)))
    (cond
     ((sprite-list--managed-sprite-p s) s)
     ((and s (sprite-origin s))
      (user-error "Instance %s is managed externally (%s)"
                  (sprite-name s) (sprite-list--origin-label s)))
     (t (user-error "No sprite at point")))))

(defun sprite-list--marked-names ()
  "Return sorted list of marked sprite names in the overview buffer."
  (and (hash-table-p sprite-list--marked)
       (seq-sort #'string< (map-keys sprite-list--marked))))

(defun sprite-list--action-targets (&optional allow-external)
  "Return DWIM target structs: marked sprites when any exist, else point.
When ALLOW-EXTERNAL is nil, restricts to managed sprites."
  (let ((marked (sprite-list--marked-names)))
    (if marked
        (delq nil
              (seq-map (lambda (name)
                         (let ((entry (seq-find (lambda (e)
                                                  (equal (sprite-name (car e)) name))
                                                tabulated-list-entries)))
                           (if entry
                               (car entry)
                             (sprite--registry-get name))))
                       marked))
      (list (if allow-external
                (or (sprite-list--entry-at-point)
                    (user-error "No instance at point"))
              (sprite-list--sprite-at-point))))))

(defun sprite-list--run-bulk-async (label targets fn)
  "Run async (FN NAME CB) across TARGETS with mode-line progress indicator.
Returns the succeeded count when all callbacks settle synchronously, else nil."
  (let* ((buf (current-buffer))
         (total (length targets))
         (done-count 0)
         (ok-count nil)
         (names (seq-map (lambda (t-item) (if (stringp t-item) t-item (sprite-name t-item)))
                         targets)))
    (if (zerop total)
        (progn (message "%s: no targets" label) 0)
      (setq sprite-list--progress-text (format "%s 0/%d" label total))
      (sprite-list--update-mode-name)
      (sprite--fan-out-async
       names
       (lambda (name cb)
         (funcall fn name
                  (lambda (res)
                    (cl-incf done-count)
                    (when (buffer-live-p buf)
                      (with-current-buffer buf
                        (setq sprite-list--progress-text
                              (format "%s %d/%d" label done-count total))
                        (sprite-list--update-mode-name)))
                    (funcall cb res))))
       (lambda (results)
         (when (buffer-live-p buf)
           (with-current-buffer buf
             (setq sprite-list--progress-text nil)
             (sprite-list--update-mode-name)
             (sprite-list-refresh)))
         (let ((ok (seq-count (lambda (r)
                                (not (memq (plist-get r :status) '(error partial))))
                              results)))
           (setq ok-count ok)
           (message "%s: %d/%d succeeded" label ok total))))
      ok-count)))

;;;; Marking commands

(defun sprite-list--ensure-marked-table ()
  "Ensure `sprite-list--marked' is a hash table and return it."
  (unless (hash-table-p sprite-list--marked)
    (setq sprite-list--marked (make-hash-table :test #'equal)))
  sprite-list--marked)

(defun sprite-list-toggle-mark ()
  "Toggle the selection mark on the managed sprite at point."
  (interactive)
  (let* ((s (sprite-list--sprite-at-point))
         (name (sprite-name s))
         (tbl (sprite-list--ensure-marked-table)))
    (if (map-elt tbl name)
        (progn
          (map-delete tbl name)
          (tabulated-list-put-tag " " nil))
      (setf (map-elt tbl name) t)
      (tabulated-list-put-tag "*" nil))))

(defun sprite-list-mark ()
  "Mark the managed sprite at point and move to the next line."
  (interactive)
  (let ((s (sprite-list--sprite-at-point))
        (tbl (sprite-list--ensure-marked-table)))
    (setf (map-elt tbl (sprite-name s)) t)
    (tabulated-list-put-tag "*" t)))

(defun sprite-list-unmark ()
  "Unmark the sprite at point and move to the previous line."
  (interactive)
  (when-let* ((s (sprite-list--entry-at-point)))
    (when (hash-table-p sprite-list--marked)
      (map-delete sprite-list--marked (sprite-name s)))
    (tabulated-list-put-tag " " nil))
  (forward-line -1))

(defun sprite-list-unmark-all ()
  "Clear all marks in the overview buffer."
  (interactive)
  (when (hash-table-p sprite-list--marked)
    (clrhash sprite-list--marked))
  (sprite-list--apply-marks)
  (message "Cleared all sprite marks"))

(defun sprite-list-mark-all ()
  "Mark all visible managed sprites in the overview buffer."
  (interactive)
  (let ((tbl (sprite-list--ensure-marked-table))
        (count 0))
    (dolist (entry tabulated-list-entries)
      (let ((s (car entry)))
        (when (sprite-list--managed-sprite-p s)
          (setf (map-elt tbl (sprite-name s)) t)
          (cl-incf count))))
    (sprite-list--apply-marks)
    (message "Marked %d sprite(s)" count)
    count))

(defun sprite-list-mark-by-tag (&optional tag)
  "Mark all visible managed sprites carrying TAG."
  (interactive
   (list (intern
          (sprite--annotated-or-plain-read
           "Mark by tag: "
           '(("pool-eligible" . "Sprites usable for pool/fleet/future")
             ("ephemeral"     . "Tagged ephemeral")
             ("pool"          . "Tagged pool")
             ("fleet"         . "Tagged fleet")
             ("future"        . "Tagged future")
             ("dedicated"     . "Tagged dedicated")
             ("interactive"   . "Tagged interactive")
             ("agentic"       . "Tagged agentic"))))))
  (let ((tbl (sprite-list--ensure-marked-table))
        (count 0))
    (dolist (entry tabulated-list-entries)
      (let ((s (car entry)))
        (when (and (sprite-list--managed-sprite-p s)
                   (if (eq tag 'pool-eligible)
                       (sprite-pool-eligible-p s)
                     (memq tag (sprite-tags s))))
          (setf (map-elt tbl (sprite-name s)) t)
          (cl-incf count))))
    (sprite-list--apply-marks)
    (message "Marked %d sprite(s) matching tag %s" count tag)
    count))

(defun sprite-list-mark-by-status (&optional status)
  "Mark all visible managed sprites matching STATUS (`running' or `stopped')."
  (interactive
   (list (intern
          (sprite--annotated-or-plain-read
           "Mark by status: "
           '(("running" . "Running sprites")
             ("stopped" . "Stopped, dead, suspended, or failed sprites"))))))
  (let ((tbl (sprite-list--ensure-marked-table))
        (count 0))
    (dolist (entry tabulated-list-entries)
      (let* ((s (car entry))
             (is-running (eq (sprite-running-status s) 'running)))
        (when (and (sprite-list--managed-sprite-p s)
                   (if (eq status 'running) is-running (not is-running)))
          (setf (map-elt tbl (sprite-name s)) t)
          (cl-incf count))))
    (sprite-list--apply-marks)
    (message "Marked %d %s sprite(s)" count status)
    count))

(defun sprite-list-mark-by-lifecycle (&optional lifecycle)
  "Mark all visible managed sprites matching LIFECYCLE."
  (interactive
   (list (intern
          (sprite--annotated-or-plain-read
           "Mark by lifecycle: "
           '(("ephemeral" . "Disposable ephemeral workers")
             ("pool"      . "Recreatable pool workers")
             ("bespoke"   . "Persistent bespoke instances"))))))
  (let ((tbl (sprite-list--ensure-marked-table))
        (count 0))
    (dolist (entry tabulated-list-entries)
      (let ((s (car entry)))
        (when (and (sprite-list--managed-sprite-p s)
                   (eq (sprite-effective-lifecycle s) lifecycle))
          (setf (map-elt tbl (sprite-name s)) t)
          (cl-incf count))))
    (sprite-list--apply-marks)
    (message "Marked %d %s sprite(s)" count lifecycle)
    count))

(defun sprite-list--entry-running-p (s)
  "Return non-nil when managed sprite S appears to be running."
  (pcase (sprite-running-status s)
    ('running t)
    ((or 'dead 'failed 'decommissioned 'suspended) nil)
    (_ nil)))

(defun sprite-list--unused-entry-p (s &optional include-protected)
  "Return non-nil when S is an unused managed sprite eligible for cleanup.
Unless INCLUDE-PROTECTED is non-nil, `bespoke' sprites and sprites
tagged `dedicated' or `interactive' are excluded."
  (and (sprite-list--managed-sprite-p s)
       (not (sprite--provisional-p s))
       (not (sprite-list--decommissioned-entry-p s))
       (not (sprite-list--entry-running-p s))
       (or include-protected
           (and (not (sprite-bespoke-p s))
                (not (seq-some (lambda (tag) (memq tag '(dedicated interactive)))
                               (sprite-tags s)))))))

(defun sprite-list--unused-candidates (&optional include-protected)
  "Return managed unused sprites currently listed in the overview buffer."
  (delq nil
        (seq-map (lambda (entry)
                   (let ((s (car entry)))
                     (when (sprite-list--unused-entry-p s include-protected)
                       s)))
                 tabulated-list-entries)))

(defun sprite-list-mark-unused (&optional include-protected)
  "Mark all unused (stopped/dead/failed) managed sprites in the list.
With prefix argument INCLUDE-PROTECTED, also mark stopped `bespoke' or
`dedicated'/`interactive' sprites."
  (interactive "P")
  (let ((tbl (sprite-list--ensure-marked-table))
        (targets (sprite-list--unused-candidates include-protected)))
    (dolist (s targets)
      (setf (map-elt tbl (sprite-name s)) t))
    (sprite-list--apply-marks)
    (message "Marked %d unused sprite(s)" (length targets))
    (length targets)))

;;;; Tagging and filtering commands

(defun sprite-list-tag (&optional tags)
  "Add TAGS to marked sprites (DWIM), or the managed sprite at point."
  (interactive)
  (let* ((targets (sprite-list--action-targets))
         (chosen (if tags
                     (sprite--normalize-tags tags)
                   (sprite--read-tag-list "Add tags: "))))
    (dolist (s targets)
      (apply #'sprite-tag (sprite-name s) chosen))
    (sprite-list-refresh)))

(defun sprite-list-untag (&optional tags)
  "Remove TAGS from marked sprites (DWIM), or the managed sprite at point."
  (interactive)
  (let* ((targets (sprite-list--action-targets))
         (all-tags (seq-uniq (seq-mapcat #'sprite-tags targets))))
    (unless all-tags
      (user-error "Selected sprite(s) have no tags"))
    (let ((drop (if tags
                    (sprite--normalize-tags tags)
                  (sprite--normalize-tags
                   (completing-read-multiple "Remove tags: "
                                             (seq-map #'symbol-name all-tags))))))
      (dolist (s targets)
        (apply #'sprite-untag (sprite-name s) drop))
      (sprite-list-refresh))))

(defun sprite-list-clear-tags ()
  "Clear all tags from marked sprites (DWIM), or the managed sprite at point."
  (interactive)
  (let ((targets (sprite-list--action-targets)))
    (dolist (s targets)
      (sprite-set-tags (sprite-name s) nil))
    (sprite-list-refresh)
    (message "Cleared tags on %d sprite(s)" (length targets))))

(defun sprite-list-filter-marked ()
  "Toggle filtering the overview buffer to marked sprites only."
  (interactive)
  (setq sprite-list--filter-marked (not sprite-list--filter-marked))
  (sprite-list-refresh)
  (message "Marked filter: %s" (if sprite-list--filter-marked "on" "off")))

(defun sprite-list-filter-role (&optional role)
  "Filter the overview buffer by instance ROLE."
  (interactive
   (list (intern
          (sprite--annotated-or-plain-read
           "Filter role: "
           '(("all"      . "All Emacs instances and sprites")
             ("managed"  . "Current instance and its managed sprites")
             ("daemons"  . "Top-level daemons and standalone Emacses")
             ("sprites"  . "All sprites (managed and other daemons')")
             ("external" . "External Emacses and other daemons' sprites"))))))
  (setq sprite-list--filter-role (if (memq role '(nil all)) nil role))
  (sprite-list-refresh)
  (message "Role filter: %s" (or sprite-list--filter-role "all")))

(defun sprite-list-filter-daemon (&optional daemon)
  "Filter the overview buffer to DAEMON and its sprites."
  (interactive
   (let* ((instances (sprite-discover-all-instances-fast sprite-list--show-decommissioned))
          (roots (thread-last instances
                   (seq-map (lambda (s)
                              (or (sprite-parent s)
                                  (unless (eq (sprite-origin s) 'external-process)
                                    (sprite-name s)))))
                   (delq nil)
                   (seq-uniq)))
          (candidates (cons (cons "*all*" "Show all daemons")
                            (seq-map (lambda (r) (cons r "Daemon and its sprites"))
                                     (seq-sort #'string< roots))))
          (choice (sprite--annotated-or-plain-read "Filter daemon: " candidates)))
     (list (unless (equal choice "*all*") choice))))
  (setq sprite-list--filter-daemon (if (or (null daemon) (equal daemon "*all*"))
                                       nil
                                     daemon))
  (sprite-list-refresh)
  (message "Daemon filter: %s" (or sprite-list--filter-daemon "all")))

(defun sprite-list-filter-status (&optional status)
  "Filter the overview buffer by STATUS (`all', `running', or `stopped')."
  (interactive
   (list (intern
          (sprite--annotated-or-plain-read
           "Filter status: "
           '(("all"     . "All statuses")
             ("running" . "Live / running instances only")
             ("stopped" . "Stopped, dead, pending, or decommissioned"))))))
  (setq sprite-list--filter-status (if (memq status '(nil all)) nil status))
  (sprite-list-refresh)
  (message "Status filter: %s" (or sprite-list--filter-status "all")))

(defun sprite-list-filter-lifecycle (&optional lifecycle)
  "Filter the overview buffer by LIFECYCLE (`all', `ephemeral', `pool', `bespoke')."
  (interactive
   (list (intern
          (sprite--annotated-or-plain-read
           "Filter lifecycle: "
           '(("all"       . "All lifecycle classes")
             ("ephemeral" . "Disposable ephemeral workers")
             ("pool"      . "Recreatable pool workers")
             ("bespoke"   . "Persistent bespoke instances"))))))
  (setq sprite-list--filter-lifecycle (if (memq lifecycle '(nil all)) nil lifecycle))
  (sprite-list-refresh)
  (message "Lifecycle filter: %s" (or sprite-list--filter-lifecycle "all")))

(defun sprite-list-filter-tag (&optional tag)
  "Filter the overview buffer by TAG symbol (or `all', `pool-eligible')."
  (interactive
   (list (intern
          (sprite--annotated-or-plain-read
           "Filter tag: "
           '(("all"           . "All sprites")
             ("pool-eligible" . "Sprites usable for pool/fleet/future")
             ("ephemeral"     . "Tagged ephemeral")
             ("pool"          . "Tagged pool")
             ("fleet"         . "Tagged fleet")
             ("future"        . "Tagged future")
             ("dedicated"     . "Tagged dedicated")
             ("interactive"   . "Tagged interactive")
             ("agentic"       . "Tagged agentic"))))))
  (setq sprite-list--filter-tag (if (memq tag '(nil all)) nil tag))
  (sprite-list-refresh)
  (message "Tag filter: %s" (or sprite-list--filter-tag "all")))

(defun sprite-list-clear-filters ()
  "Clear all active filters in the overview buffer."
  (interactive)
  (setq sprite-list--filter-role nil
        sprite-list--filter-daemon nil
        sprite-list--filter-status nil
        sprite-list--filter-lifecycle nil
        sprite-list--filter-tag nil
        sprite-list--filter-marked nil)
  (sprite-list-refresh)
  (message "Cleared sprite-list filters"))

(defun sprite-list-toggle-decommissioned ()
  "Toggle display of decommissioned sprites in the overview buffer."
  (interactive)
  (setq sprite-list--show-decommissioned (not sprite-list--show-decommissioned))
  (sprite-list-refresh)
  (message "Decommissioned sprites: %s"
           (if sprite-list--show-decommissioned "shown" "hidden")))

;;;; Async DWIM lifecycle & bulk commands

(defun sprite-list-create ()
  "Create a new sprite from the overview buffer."
  (interactive)
  (call-interactively #'sprite-create)
  (sprite-list-refresh))

(defun sprite-list-start-sprites ()
  "Start N worker sprites and refresh the overview buffer."
  (interactive)
  (call-interactively #'sprite-start-sprites)
  (sprite-list-refresh))

(defun sprite-list-stop ()
  "Stop marked sprites (DWIM) or the sprite at point asynchronously."
  (interactive)
  (let ((targets (sprite-list--action-targets)))
    (sprite-list--run-bulk-async "stop" targets #'sprite-stop-async)))

(defun sprite-list-restart ()
  "Restart marked sprites (DWIM) or the sprite at point asynchronously."
  (interactive)
  (let ((targets (sprite-list--action-targets)))
    (sprite-list--run-bulk-async "restart" targets #'sprite-restart-async)))

(defun sprite-list-restart-all ()
  "Restart all currently running managed sprites asynchronously."
  (interactive)
  (let ((targets (seq-filter (lambda (entry)
                               (let ((s (car entry)))
                                 (and (sprite-list--managed-sprite-p s)
                                      (eq (sprite-running-status s) 'running))))
                             tabulated-list-entries)))
    (if (null targets)
        (message "No running sprites to restart")
      (sprite-list--run-bulk-async "restart" (seq-map #'car targets)
                                   #'sprite-restart-async))))

(defun sprite-list-decommission ()
  "Decommission marked sprites (DWIM) or the sprite at point asynchronously."
  (interactive)
  (let ((targets (sprite-list--action-targets)))
    (when (yes-or-no-p (format "Decommission %d sprite(s)? " (length targets)))
      (sprite-list--run-bulk-async
       "decomm" targets
       (lambda (name cb)
         (sprite-decommission-async
          name
          (lambda (res)
            (when (and (eq (plist-get res :status) 'ok)
                       (hash-table-p sprite-list--marked))
              (map-delete sprite-list--marked name))
            (funcall cb res))))))))

(defun sprite-list-decommission-marked ()
  "Decommission all marked sprites asynchronously."
  (interactive)
  (let ((names (sprite-list--marked-names)))
    (unless names
      (user-error "No sprites marked"))
    (when (yes-or-no-p (format "Decommission %d marked sprite(s)? " (length names)))
      (sprite-list--run-bulk-async
       "decomm" names
       (lambda (name cb)
         (sprite-decommission-async
          name
          (lambda (res)
            (when (and (eq (plist-get res :status) 'ok)
                       (hash-table-p sprite-list--marked))
              (map-delete sprite-list--marked name))
            (funcall cb res))))))))

(defun sprite-list-decommission-unused (&optional include-protected)
  "Decommission all unused managed sprites asynchronously."
  (interactive "P")
  (let ((names (seq-map #'sprite-name (sprite-list--unused-candidates include-protected))))
    (unless names
      (user-error "No unused sprites found"))
    (when (yes-or-no-p (format "Decommission %d unused sprite(s)? " (length names)))
      (sprite-list--run-bulk-async
       "decomm" names
       (lambda (name cb)
         (sprite-decommission-async
          name
          (lambda (res)
            (when (and (eq (plist-get res :status) 'ok)
                       (hash-table-p sprite-list--marked))
              (map-delete sprite-list--marked name))
            (funcall cb res))))))))

(defun sprite-list-reset ()
  "Reset the decommissioned sprite at point, or prompt for one."
  (interactive)
  (let ((s (sprite-list--entry-at-point)))
    (if (and (sprite-list--managed-sprite-p s)
             (sprite--decommissioned-p (sprite-name s)))
        (sprite-reset (sprite-name s))
      (call-interactively #'sprite-reset)))
  (sprite-list-refresh))

(defun sprite-list-wipe ()
  "Wipe marked sprites (DWIM) or the decommissioned sprite at point asynchronously."
  (interactive)
  (let* ((targets (sprite-list--action-targets))
         (names (seq-map #'sprite-name targets)))
    (when (yes-or-no-p (format "Wipe %d sprite(s)? " (length names)))
      (sprite-list--run-bulk-async
       "wipe" names
       (lambda (name cb)
         (sprite-wipe-owned-async
          name
          (lambda (res)
            (when (and (eq (plist-get res :status) 'ok)
                       (hash-table-p sprite-list--marked))
              (map-delete sprite-list--marked name))
            (funcall cb res))
          :report t))))))

(defun sprite-list-wipe-decommissioned (&optional all-parents)
  "Wipe all decommissioned sprites asynchronously."
  (interactive "P")
  (let ((targets (sprite--decommissioned-list (unless all-parents (sprite-instance-name)))))
    (if (null targets)
        (message "No decommissioned sprites to wipe")
      (when (or (not (called-interactively-p 'interactive))
                (yes-or-no-p (format "Wipe %d decommissioned sprite(s)? "
                                     (length targets))))
        (sprite-list--run-bulk-async
         "wipe" targets
         (lambda (name cb)
           (sprite-wipe-owned-async name cb :report t)))))))

(defun sprite-list-cleanup-unused (&optional action)
  "Clean up unused and stale sprites asynchronously according to ACTION."
  (interactive
   (list (intern
          (sprite--annotated-or-plain-read
           "Cleanup sprites: "
           '(("decommission-stopped"  . "Decommission stopped/dead/failed managed sprites")
             ("decommission-and-wipe" . "Decommission stopped sprites, then wipe all decommissioned")
             ("wipe-decommissioned"   . "Wipe all decommissioned sprites")
             ("cleanup-stale"         . "Remove stale state dirs and refused server files")
             ("full-cleanup"          . "Decommission stopped, wipe decommissioned, and clean stale"))))))
  (let ((act (or action 'full-cleanup))
        (buf (current-buffer)))
    (cl-labels
        ((finish ()
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (setq sprite-list--progress-text nil)
               (sprite-list--update-mode-name)
               (sprite-list-refresh))))
         (run-stale ()
           (if (memq act '(cleanup-stale full-cleanup))
               (sprite-cleanup-stale-async
                nil
                (lambda (res)
                  (finish)
                  (message "Sprite cleanup: %d stale dir(s), %d stale server file(s)"
                           (length (plist-get res :removed))
                           (length (plist-get res :stale-server-files)))))
             (finish)))
         (run-wipe ()
           (if (memq act '(decommission-and-wipe wipe-decommissioned full-cleanup))
               (let ((targets (sprite--decommissioned-list (sprite-instance-name))))
                 (if targets
                     (sprite--fan-out-async
                      targets
                      (lambda (full cb)
                        (sprite-wipe-owned-async full cb :report t))
                      (lambda (_) (run-stale)))
                   (run-stale)))
             (run-stale))))
      (if (memq act '(decommission-stopped decommission-and-wipe full-cleanup))
          (let ((names (seq-map #'sprite-name (sprite-list--unused-candidates))))
            (if (and names
                     (or (not (called-interactively-p 'any))
                         (yes-or-no-p (format "Decommission %d unused sprite(s)? "
                                              (length names)))))
                (sprite--fan-out-async
                 names
                 #'sprite-decommission-async
                 (lambda (_) (run-wipe)))
              (run-wipe)))
        (run-wipe)))))

(defun sprite-list-check ()
  "Verify asynchronously whether marked entries (DWIM) or point are running."
  (interactive)
  (let ((targets (sprite-list--action-targets t))
        (buf (current-buffer)))
    (sprite-list--run-bulk-async
     "check" targets
     (lambda (name cb)
       (let ((s (seq-find (lambda (item) (equal (sprite-name item) name)) targets)))
         (pcase (and s (sprite-origin s))
           ('self
            (funcall cb (list :name name :status 'ok)))
           ('external-process
            (let ((alive (and (sprite-pid s)
                              (not (null (process-attributes (sprite-pid s)))))))
              (setf (sprite-running-status s) (if alive 'running 'dead))
              (funcall cb (list :name name :status 'ok))))
           (_
            (sprite--running-p-async
             name
             (lambda (alive)
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (when (and s (null (sprite-origin s)) (sprite--registry-get name))
                     (setf (sprite-running-status (sprite--registry-get name))
                           (if alive 'running 'dead)))
                   (sprite-list--update-row-struct
                    name
                    (lambda (cur)
                      (setf (sprite-running-status cur) (if alive 'running 'dead))))))
               (funcall cb (list :name name :status 'ok)))))))))))

(defun sprite-list-clean-plan ()
  "Launch `sprite-hitl-clean-plan' to review existing sprite metadata."
  (interactive)
  (require 'sprite-hitl)
  (call-interactively #'sprite-hitl-clean-plan))

(defun sprite-list-open-log ()
  "Open the communication log for the sprite at point."
  (interactive)
  (if-let* ((s (sprite-list--entry-at-point))
            ((get-buffer (sprite--log-buffer-name (sprite-name s)))))
      (sprite-open-log (sprite-name s))
    (sprite-open-log (sprite-name (sprite-list--sprite-at-point)))))

(defun sprite-list-open-frame ()
  "Open a new Emacs frame connected to the instance at point."
  (interactive)
  (let ((target (or (sprite-list--frame-target-at-point)
                    (user-error "Cannot open frame for instance at point"))))
    (sprite-open-frame target)))

(defun sprite-list-open-terminal-frame (&optional choose)
  "Open a terminal frame connected to the instance at point."
  (interactive "P")
  (let ((target (or (sprite-list--frame-target-at-point)
                    (user-error "Cannot open terminal frame for instance at point")))
        (cfg (if (or choose (null sprite-terminal-default-config))
                 (sprite--read-terminal-config)
               sprite-terminal-default-config)))
    (sprite-open-terminal-frame target cfg)))

(defun sprite-list-open-terminal-frame-choose ()
  "Choose a terminal config and open a terminal frame for the entry at point."
  (interactive)
  (sprite-list-open-terminal-frame t))

;;;; Transient menu (every key unique across all groups)

;;;###autoload
(transient-define-prefix sprite-list-menu ()
  "Actions for the sprite overview buffer."
  [["Sprite"
    ("c" "Create"       sprite-list-create)
    ("S" "Start N..."   sprite-list-start-sprites)
    ("+" "Add tag"      sprite-list-tag)
    ("-" "Remove tag"   sprite-list-untag)
    ("td" "Clear tags"  sprite-list-clear-tags)
    ("d" "Decommission" sprite-list-decommission)
    ("x" "Decomm marked" sprite-list-decommission-marked)
    ("r" "Restart"      sprite-list-restart)
    ("R" "Restart all"  sprite-list-restart-all)
    ("s" "Stop"         sprite-list-stop)
    ("p" "Check/ping"   sprite-list-check)]
   ["Mark & Cleanup"
    ("SPC" "Toggle mark"  sprite-list-toggle-mark)
    ("ma" "Mark all"      sprite-list-mark-all)
    ("mt" "Mark by tag"   sprite-list-mark-by-tag)
    ("ms" "Mark status"   sprite-list-mark-by-status)
    ("ml" "Mark lifecycle" sprite-list-mark-by-lifecycle)
    ("mu" "Mark unused"   sprite-list-mark-unused)
    ("mc" "Unmark all"    sprite-list-unmark-all)
    ("C"  "HITL clean"    sprite-list-clean-plan)
    ("lk" "Cleanup..."    sprite-list-cleanup-unused)
    ("u"  "Reset"         sprite-list-reset)
    ("w"  "Wipe"          sprite-list-wipe)
    ("lw" "Wipe all"      sprite-list-wipe-decommissioned)]
   ["Filter & View"
    ("tm" "Filter marked"    sprite-list-filter-marked)
    ("tt" "Filter tag"       sprite-list-filter-tag)
    ("tl" "Filter lifecycle" sprite-list-filter-lifecycle)
    ("tc" "Clear filters"    sprite-list-clear-filters)
    ("lr" "Role filter"      sprite-list-filter-role)
    ("lp" "Daemon filter"    sprite-list-filter-daemon)
    ("ls" "Status filter"    sprite-list-filter-status)
    ("ld" "Toggle decomm"    sprite-list-toggle-decommissioned)]
   ["Navigate"
    ("o" "Open log"        sprite-list-open-log
     :inapt-if-not sprite-list--log-exists-at-point-p)
    ("f" "New frame"       sprite-list-open-frame
     :inapt-if-not sprite-list--can-open-frame-p)
    ("T" "Terminal frame"  sprite-list-open-terminal-frame
     :inapt-if-not sprite-list--can-open-frame-p)
    ("F" "Terminal (pick)" sprite-list-open-terminal-frame-choose
     :inapt-if-not sprite-list--can-open-frame-p)
    ("i" "Info"            sprite-list-info
     :inapt-if-not sprite-list--entry-at-point)
    ("g" "Refresh"         sprite-list-refresh)
    ("q" "Quit"            quit-window)]])

(provide 'sprite-list)
;;; sprite-list.el ends here
