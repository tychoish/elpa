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
;; Entry point: `sprite-list'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'sprite)
(require 'sprite-daemon)

(declare-function annotated-completing-read "annotated-completing-read")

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

(defun sprite-list--query-buffer-count (full-name)
  "Try to get the buffer count from sprite FULL-NAME.  Returns integer or nil."
  (when-let* ((n (with-sprite full-name (length (buffer-list))))
              ((numberp n)))
    n))

(defun sprite-list--for-current-parent-p (s)
  "Return t if sprite S belongs to the current parent instance."
  (equal (sprite-parent s) (sprite-instance-name)))

(defvar-local sprite-list--show-decommissioned nil
  "When non-nil, include decommissioned sprites in the overview buffer.")

(defvar-local sprite-list--filter-role nil
  "Role filter in `sprite-list-mode'.
One of nil (all), `managed', `daemons', `sprites', or `external'.")

(defvar-local sprite-list--filter-daemon nil
  "Daemon/root name filter in `sprite-list-mode', or nil for all.")

(defvar-local sprite-list--filter-status nil
  "Status filter in `sprite-list-mode': nil (all), `running', or `stopped'.")

(defvar-local sprite-list--filter-tag nil
  "Tag filter in `sprite-list-mode', or nil for all.")

(defvar-local sprite-list--marked nil
  "Hash table mapping marked sprite full names to t in `sprite-list-mode'.")

(defun sprite-list--decommissioned-entry-p (s)
  "Return non-nil if entry S represents a decommissioned sprite."
  (or (eq (sprite-running-status s) 'decommissioned)
      (and (null (sprite-origin s))
           (not (sprite--provisional-p s))
           (sprite--decommissioned-p (sprite-name s)))))

(defun sprite-list--matches-filters-p (s)
  "Return non-nil when entry S passes active filters in the overview buffer."
  (let ((origin (sprite-origin s))
        (decomm (sprite-list--decommissioned-entry-p s)))
    (and (or (not decomm) sprite-list--show-decommissioned)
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
         (or (null sprite-list--filter-tag)
             (pcase sprite-list--filter-tag
               ('pool-eligible (sprite-pool-eligible-p s))
               (tag (memq tag (sprite-tags s))))))))

(defun sprite-list--update-mode-name ()
  "Update `mode-name' to reflect any active overview filters."
  (let (parts)
    (when sprite-list--filter-role
      (push (format "role:%s" sprite-list--filter-role) parts))
    (when sprite-list--filter-daemon
      (push (format "daemon:%s" sprite-list--filter-daemon) parts))
    (when sprite-list--filter-status
      (push (format "status:%s" sprite-list--filter-status) parts))
    (when sprite-list--filter-tag
      (push (format "tag:%s" sprite-list--filter-tag) parts))
    (when sprite-list--show-decommissioned
      (push "+decomm" parts))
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

(defun sprite-list--build-list-entry (s)
  "Build a `tabulated-list' entry for sprite struct S."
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
              (buffers (if (or provisional decommissioned)
                           "—"
                         (or (sprite-list--query-buffer-count name) "?")))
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
                (cond ((eq (sprite-startup s) 'sync) "S")
                      ((eq (sprite-startup s) 'idle) "I")
                      (t " "))
                (if provisional
                    (sprite-unique-name s)
                  (if decommissioned (propertize name 'face 'shadow) name))
                status-col
                (if (stringp buffers) buffers
                  (number-to-string buffers))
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
         (kind-col (propertize (pcase origin
                                 ('external-daemon "ext")
                                 ('external-process "proc")
                                 ('other-sprite "oth")
                                 (_ "ext"))
                               'face face))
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

(defconst sprite-list--buffer-name "*sprite-list*"
  "Name of the sprite overview buffer.")

(defvar sprite-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "c") #'sprite-list-create)
    (define-key map (kbd "S") #'sprite-list-start-sprites)
    (define-key map (kbd "d") #'sprite-list-decommission)
    (define-key map (kbd "x") #'sprite-list-decommission-marked)
    (define-key map (kbd "SPC") #'sprite-list-toggle-mark)
    (define-key map (kbd "M") #'sprite-list-mark)
    (define-key map (kbd "DEL") #'sprite-list-unmark)
    (define-key map (kbd "U") #'sprite-list-unmark-all)
    (define-key map (kbd "l d") #'sprite-list-toggle-decommissioned)
    (define-key map (kbd "l u") #'sprite-list-mark-unused)
    (define-key map (kbd "l x") #'sprite-list-decommission-unused)
    (define-key map (kbd "l k") #'sprite-list-cleanup-unused)
    (define-key map (kbd "l r") #'sprite-list-filter-role)
    (define-key map (kbd "l p") #'sprite-list-filter-daemon)
    (define-key map (kbd "l s") #'sprite-list-filter-status)
    (define-key map (kbd "l t") #'sprite-list-filter-tag)
    (define-key map (kbd "l c") #'sprite-list-clear-filters)
    (define-key map (kbd "+") #'sprite-list-tag)
    (define-key map (kbd "-") #'sprite-list-untag)
    (define-key map (kbd "u") #'sprite-list-reset)
    (define-key map (kbd "w") #'sprite-list-wipe)
    (define-key map (kbd "l w") #'sprite-list-wipe-decommissioned)
    (define-key map (kbd "r") #'sprite-list-restart)
    (define-key map (kbd "R") #'sprite-list-restart-all)
    (define-key map (kbd "s") #'sprite-list-stop)
    (define-key map (kbd "p") #'sprite-list-check)
    (define-key map (kbd "o") #'sprite-list-open-log)
    (define-key map (kbd "f") #'sprite-list-open-frame)
    (define-key map (kbd "t") #'sprite-list-open-terminal-frame)
    (define-key map (kbd "T") #'sprite-list-open-terminal-frame-choose)
    (define-key map (kbd "g") #'sprite-list-refresh)
    (define-key map (kbd "i") #'sprite-list-info)
    (define-key map (kbd "?") #'sprite-list-menu)
    (define-key map (kbd "m") #'sprite-list-menu)
    map)
  "Keymap for `sprite-list-mode'.")

(define-derived-mode sprite-list-mode tabulated-list-mode "sprite"
  "Major mode for viewing and managing sprite daemons.

\\{sprite-list-mode-map}"
  (setq tabulated-list-format
        (vector
         '("#"          4  t)
         '("Def"        4  nil)
         '("Name"      30  t)
         '("Uptime"    16  nil)
         '("Buffers"    7  nil)
         '("Last Seen" 12  nil)
         '("Tags"      16  nil)
         '("Spawned By" 20 nil)))
  (setq tabulated-list-padding 2)
  (setq sprite-list--marked (make-hash-table :test #'equal))
  (setq tabulated-list-sort-key '("Name" . nil))
  (tabulated-list-init-header))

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

(defun sprite-list-refresh ()
  "Refresh the sprite and Emacs overview buffer, preserving point and scroll."
  (interactive)
  (let* ((fresh (= (buffer-size) 0))
         (cur-s (unless fresh (sprite-list--entry-at-point)))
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
    (setq tabulated-list-entries
          (thread-last (sprite-discover-all-instances sprite-list--show-decommissioned)
            (seq-filter #'sprite-list--matches-filters-p)
            (seq-map #'sprite-list--build-list-entry)))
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

(require 'help-mode)

(defvar sprite-list-info-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map help-mode-map)
    map)
  "Keymap for sprite info help buffers.
Add context-specific bindings here.")

(defun sprite-list--entry-at-point ()
  "Return the tabulated-list entry ID at point, or nil.
A thin, non-inlined wrapper around `tabulated-list-get-id' (a `defsubst'
whose calls get inlined when this file is byte-compiled, which would
otherwise make it impossible for tests to mock via `cl-letf')."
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
    (with-help-window buf-name
      (princ (format "Sprite: %s\n\n" (sprite-name s)))
      (princ (format "  Origin:       %s\n" (sprite-list--origin-label s)))
      (princ (format "  Parent:       %s\n" (or (sprite-parent s) "(root)")))
      (princ (format "  Unique name:  %s\n" (or (sprite-unique-name s) "")))
      (princ (format "  Index:        %s\n"
                     (if (sprite-idx s) (number-to-string (sprite-idx s)) "(unspawned)")))
      (princ (format "  Startup:      %s\n" (or (sprite-startup s) "(none)")))
      (princ (format "  PID:          %s\n" (or (sprite-pid s) "—")))
      (princ (format "  State dir:    %s\n" (or (sprite-state-dir s) "—")))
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
        (use-local-map sprite-list-info-map)))))

;;;###autoload
(defun sprite-list ()
  "Open the sprite overview buffer."
  (interactive)
  (with-current-buffer (get-buffer-create sprite-list--buffer-name)
    (unless (derived-mode-p 'sprite-list-mode)
      (sprite-list-mode))
    (sprite-list-refresh)
    (pop-to-buffer (current-buffer))))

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
  "Return the managed sprite struct at point, or signal `user-error'.
Signals an error if point is on the parent-instance or external row."
  (let ((s (sprite-list--entry-at-point)))
    (cond
     ((sprite-list--managed-sprite-p s) s)
     ((and s (sprite-origin s))
      (user-error "Instance %s is managed externally (%s)"
                  (sprite-name s) (sprite-list--origin-label s)))
     (t (user-error "No sprite at point")))))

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

(defun sprite-list-decommission ()
  "Decommission the sprite at point."
  (interactive)
  (when-let* ((name (sprite-name (sprite-list--sprite-at-point)))
              ((yes-or-no-p (format "Decommission sprite %s? " name))))
    (sprite-decommission name)
    (when (hash-table-p sprite-list--marked)
      (map-delete sprite-list--marked name))
    (sprite-list-refresh)))

(defun sprite-list--entry-running-p (s)
  "Return non-nil when managed sprite S appears to be running."
  (pcase (sprite-running-status s)
    ('running t)
    ((or 'dead 'failed 'decommissioned) nil)
    (_ (and (not (sprite--provisional-p s))
            (sprite--running-p (sprite-name s))))))

(defun sprite-list--unused-entry-p (s &optional include-protected)
  "Return non-nil when S is an unused managed sprite eligible for cleanup.
Unless INCLUDE-PROTECTED is non-nil, sprites tagged `dedicated' or
`interactive' are excluded."
  (and (sprite-list--managed-sprite-p s)
       (not (sprite--provisional-p s))
       (not (sprite-list--decommissioned-entry-p s))
       (not (sprite-list--entry-running-p s))
       (or include-protected
           (not (seq-some (lambda (tag) (memq tag '(dedicated interactive)))
                          (sprite-tags s))))))

(defun sprite-list--unused-candidates (&optional include-protected)
  "Return managed unused sprites currently listed in the overview buffer.
INCLUDE-PROTECTED has the same meaning as in `sprite-list--unused-entry-p'."
  (delq nil
        (seq-map (lambda (entry)
                   (let ((s (car entry)))
                     (when (sprite-list--unused-entry-p s include-protected)
                       s)))
                 tabulated-list-entries)))

(defun sprite-list-toggle-mark ()
  "Toggle the selection mark on the managed sprite at point."
  (interactive)
  (let* ((s (sprite-list--sprite-at-point))
         (name (sprite-name s)))
    (unless (hash-table-p sprite-list--marked)
      (setq sprite-list--marked (make-hash-table :test #'equal)))
    (if (map-elt sprite-list--marked name)
        (progn
          (map-delete sprite-list--marked name)
          (tabulated-list-put-tag " " nil))
      (setf (map-elt sprite-list--marked name) t)
      (tabulated-list-put-tag "*" nil))))

(defun sprite-list-mark ()
  "Mark the managed sprite at point and move to the next line."
  (interactive)
  (let ((s (sprite-list--sprite-at-point)))
    (unless (hash-table-p sprite-list--marked)
      (setq sprite-list--marked (make-hash-table :test #'equal)))
    (setf (map-elt sprite-list--marked (sprite-name s)) t)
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

(defun sprite-list-mark-unused (&optional include-protected)
  "Mark all unused (stopped/dead/failed) managed sprites in the list.
With prefix argument INCLUDE-PROTECTED, also mark stopped sprites tagged
`dedicated' or `interactive'."
  (interactive "P")
  (unless (hash-table-p sprite-list--marked)
    (setq sprite-list--marked (make-hash-table :test #'equal)))
  (let ((targets (sprite-list--unused-candidates include-protected)))
    (dolist (s targets)
      (setf (map-elt sprite-list--marked (sprite-name s)) t))
    (sprite-list--apply-marks)
    (message "Marked %d unused sprite(s)" (length targets))
    (length targets)))

(defun sprite-list--decommission-many (names)
  "Decommission each sprite in NAMES, returning count of succeeded ones."
  (let ((count 0))
    (dolist (name names)
      (condition-case nil
          (progn
            (sprite-decommission name)
            (when (hash-table-p sprite-list--marked)
              (map-delete sprite-list--marked name))
            (cl-incf count))
        (error nil)))
    count))

(defun sprite-list-decommission-marked ()
  "Decommission all marked sprites in the overview buffer."
  (interactive)
  (let ((names (and (hash-table-p sprite-list--marked)
                    (seq-sort #'string< (map-keys sprite-list--marked)))))
    (unless names
      (user-error "No sprites marked"))
    (when (yes-or-no-p (format "Decommission %d marked sprite(s)? " (length names)))
      (let ((done (sprite-list--decommission-many names)))
        (sprite-list-refresh)
        (message "Decommissioned %d of %d marked sprite(s)" done (length names))
        done))))

(defun sprite-list-decommission-unused (&optional include-protected)
  "Decommission all unused (stopped/dead/failed) managed sprites in the list.
With prefix argument INCLUDE-PROTECTED, include stopped sprites tagged
`dedicated' or `interactive'."
  (interactive "P")
  (let ((names (seq-map #'sprite-name (sprite-list--unused-candidates include-protected))))
    (unless names
      (user-error "No unused sprites found"))
    (when (yes-or-no-p (format "Decommission %d unused sprite(s)? " (length names)))
      (let ((done (sprite-list--decommission-many names)))
        (sprite-list-refresh)
        (message "Decommissioned %d unused sprite(s)" done)
        done))))

(defun sprite-list-cleanup-unused (&optional action)
  "Clean up unused and stale sprites according to ACTION.
ACTION is one of `decommission-stopped', `decommission-and-wipe',
`wipe-decommissioned', `cleanup-stale', or `full-cleanup'."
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
        (decommissioned 0)
        (wiped 0)
        (stale-dirs 0)
        (stale-files 0))
    (when (memq act '(decommission-stopped decommission-and-wipe full-cleanup))
      (let ((names (seq-map #'sprite-name (sprite-list--unused-candidates))))
        (when (and names
                   (or (not (called-interactively-p 'any))
                       (yes-or-no-p (format "Decommission %d unused sprite(s)? "
                                            (length names)))))
          (setq decommissioned (sprite-list--decommission-many names)))))
    (when (memq act '(decommission-and-wipe wipe-decommissioned full-cleanup))
      (let ((targets (sprite--decommissioned-list (sprite-instance-name))))
        (when (and targets
                   (or (not (called-interactively-p 'any))
                       (memq act '(decommission-and-wipe full-cleanup))
                       (yes-or-no-p (format "Wipe %d decommissioned sprite(s)? "
                                            (length targets)))))
          (dolist (full targets)
            (when (condition-case nil (sprite-wipe full) (error nil))
              (cl-incf wiped))))))
    (when (memq act '(cleanup-stale full-cleanup))
      (let ((res (sprite-cleanup-stale nil)))
        (setq stale-dirs (length (plist-get res :removed))
              stale-files (length (plist-get res :stale-server-files)))))
    (sprite-list-refresh)
    (message "Sprite cleanup: %d decommissioned, %d wiped, %d stale dir(s), %d stale server file(s)"
             decommissioned wiped stale-dirs stale-files)))

(defun sprite-list-toggle-decommissioned ()
  "Toggle display of decommissioned sprites in the overview buffer."
  (interactive)
  (setq sprite-list--show-decommissioned (not sprite-list--show-decommissioned))
  (sprite-list-refresh)
  (message "Decommissioned sprites: %s"
           (if sprite-list--show-decommissioned "shown" "hidden")))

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
  "Wipe the decommissioned sprite at point, or prompt for one."
  (interactive)
  (let ((s (sprite-list--entry-at-point)))
    (if (and (sprite-list--managed-sprite-p s)
             (sprite--decommissioned-p (sprite-name s)))
        (when (yes-or-no-p (format "Wipe decommissioned sprite %s? " (sprite-name s)))
          (sprite-wipe (sprite-name s)))
      (call-interactively #'sprite-wipe)))
  (sprite-list-refresh))

(defun sprite-list-wipe-decommissioned ()
  "Wipe all decommissioned sprites and refresh the overview buffer."
  (interactive)
  (call-interactively #'sprite-wipe-decommissioned)
  (sprite-list-refresh))

(defun sprite-list-restart ()
  "Restart the sprite at point."
  (interactive)
  (sprite-restart (sprite-name (sprite-list--sprite-at-point)))
  (sprite-list-refresh))

(defun sprite-list-restart-all ()
  "Restart all running sprites and refresh the overview buffer."
  (interactive)
  (sprite-restart-all)
  (sprite-list-refresh))

(defun sprite-list-stop ()
  "Stop the sprite at point."
  (interactive)
  (sprite-stop (sprite-name (sprite-list--sprite-at-point)))
  (sprite-list-refresh))

(defun sprite-list-open-log ()
  "Open the communication log for the sprite at point."
  (interactive)
  (if-let* ((s (sprite-list--entry-at-point))
            ((get-buffer (sprite--log-buffer-name (sprite-name s)))))
      (sprite-open-log (sprite-name s))
    (sprite-open-log (sprite-name (sprite-list--sprite-at-point)))))

(defun sprite-list-check ()
  "Verify whether the instance at point is running and reachable.
Updates the entry's running status and refreshes the list."
  (interactive)
  (let ((s (or (sprite-list--entry-at-point)
               (user-error "No instance at point"))))
    (let* ((name (sprite-name s))
           (running
            (pcase (sprite-origin s)
              ('self t)
              ('external-process
               (and (sprite-pid s)
                    (not (null (process-attributes (sprite-pid s))))))
              ((or 'external-daemon 'other-sprite)
               (or (and (sprite-pid s)
                        (not (null (process-attributes (sprite-pid s)))))
                   (= 0 (apply #'call-process "emacsclient" nil nil nil
                               (append (sprite--emacsclient-address-args s)
                                       (list "--eval" "t"))))))
              (_ (sprite--running-p name)))))
      (setf (sprite-running-status s) (if running 'running 'dead))
      (when (and (null (sprite-origin s))
                 (sprite--registry-get name))
        (setf (sprite-running-status (sprite--registry-get name))
              (if running 'running 'dead)))
      (sprite-list-refresh)
      (message "Instance %s: %s" name (if running "running" "not running")))))

(defun sprite-list-open-frame ()
  "Open a new Emacs frame connected to the instance at point."
  (interactive)
  (let ((target (or (sprite-list--frame-target-at-point)
                    (user-error "Cannot open frame for instance at point"))))
    (sprite-open-frame target)))

(defun sprite-list-open-terminal-frame (&optional choose)
  "Open a terminal frame connected to the instance at point.
With prefix argument CHOOSE (or when `sprite-terminal-default-config' is
nil), prompt for a configuration from `sprite-terminal-configs'."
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

(defun sprite-list-filter-role (&optional role)
  "Filter the overview buffer by instance ROLE.
ROLE is one of `all' (or nil), `managed', `daemons', `sprites', or
`external'."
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
  "Filter the overview buffer to DAEMON and its sprites.
With nil or \"*all*\", clear the daemon filter."
  (interactive
   (let* ((instances (sprite-discover-all-instances sprite-list--show-decommissioned))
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

(defun sprite-list-filter-tag (&optional tag)
  "Filter the overview buffer by TAG symbol (or `all', `pool-eligible')."
  (interactive
   (list (intern
          (sprite--annotated-or-plain-read
           "Filter tag: "
           '(("all"           . "All sprites")
             ("pool-eligible" . "Sprites usable for pool/fleet/future")
             ("pool"          . "Tagged pool")
             ("fleet"         . "Tagged fleet")
             ("future"        . "Tagged future")
             ("dedicated"     . "Tagged dedicated")
             ("interactive"   . "Tagged interactive")
             ("agentic"       . "Tagged agentic"))))))
  (setq sprite-list--filter-tag (if (memq tag '(nil all)) nil tag))
  (sprite-list-refresh)
  (message "Tag filter: %s" (or sprite-list--filter-tag "all")))

(defun sprite-list-tag ()
  "Add tags to the managed sprite at point."
  (interactive)
  (let* ((s (sprite-list--sprite-at-point))
         (tags (sprite--read-tag-list "Add tags: ")))
    (apply #'sprite-tag (sprite-name s) tags)
    (sprite-list-refresh)))

(defun sprite-list-untag ()
  "Remove tags from the managed sprite at point."
  (interactive)
  (let* ((s (sprite-list--sprite-at-point))
         (cur (sprite-tags s)))
    (unless cur
      (user-error "Sprite %s has no tags" (sprite-name s)))
    (let ((drop (sprite--normalize-tags
                 (completing-read-multiple "Remove tags: "
                                           (seq-map #'symbol-name cur)))))
      (apply #'sprite-untag (sprite-name s) drop)
      (sprite-list-refresh))))

(defun sprite-list-clear-filters ()
  "Clear all role, daemon, status, and tag filters in the overview buffer."
  (interactive)
  (setq sprite-list--filter-role nil
        sprite-list--filter-daemon nil
        sprite-list--filter-status nil
        sprite-list--filter-tag nil)
  (sprite-list-refresh)
  (message "Cleared sprite-list filters"))

;;;###autoload
(transient-define-prefix sprite-list-menu ()
  "Actions for the sprite overview buffer."
  [["Sprite"
    ("c" "Create"       sprite-list-create)
    ("S" "Start N..."   sprite-list-start-sprites)
    ("+" "Add tag"      sprite-list-tag
     :inapt-if-not sprite-list--sprite-at-point-p)
    ("-" "Remove tag"   sprite-list-untag
     :inapt-if-not sprite-list--sprite-at-point-p)
    ("d" "Decommission" sprite-list-decommission
     :inapt-if-not sprite-list--sprite-at-point-p)
    ("x" "Decomm marked" sprite-list-decommission-marked)
    ("r" "Restart"      sprite-list-restart
     :inapt-if-not sprite-list--sprite-at-point-p)
    ("R" "Restart all"  sprite-list-restart-all)
    ("s" "Stop"         sprite-list-stop
     :inapt-if-not sprite-list--sprite-at-point-p)
    ("p" "Check/ping"   sprite-list-check
     :inapt-if-not sprite-list--entry-at-point)]
   ["Mark & Cleanup"
    ("SPC" "Toggle mark"  sprite-list-toggle-mark
     :inapt-if-not sprite-list--sprite-at-point-p)
    ("M" "Mark"           sprite-list-mark
     :inapt-if-not sprite-list--sprite-at-point-p)
    ("DEL" "Unmark"       sprite-list-unmark)
    ("U" "Unmark all"     sprite-list-unmark-all)
    ("lu" "Mark unused"   sprite-list-mark-unused)
    ("lx" "Decomm unused" sprite-list-decommission-unused)
    ("lk" "Cleanup..."    sprite-list-cleanup-unused)
    ("u"  "Reset"         sprite-list-reset)
    ("w"  "Wipe one"      sprite-list-wipe)
    ("lw" "Wipe all"      sprite-list-wipe-decommissioned)]
   ["Filter & View"
    ("lr" "Role filter"     sprite-list-filter-role)
    ("lp" "Daemon filter"   sprite-list-filter-daemon)
    ("ls" "Status filter"   sprite-list-filter-status)
    ("lt" "Tag filter"      sprite-list-filter-tag)
    ("lc" "Clear filters"   sprite-list-clear-filters)
    ("ld" "Toggle decomm"   sprite-list-toggle-decommissioned)]
   ["Navigate"
    ("o" "Open log"       sprite-list-open-log
     :inapt-if-not sprite-list--log-exists-at-point-p)
    ("f" "New frame"      sprite-list-open-frame
     :inapt-if-not sprite-list--can-open-frame-p)
    ("t" "Terminal frame" sprite-list-open-terminal-frame
     :inapt-if-not sprite-list--can-open-frame-p)
    ("T" "Terminal (pick)" sprite-list-open-terminal-frame-choose
     :inapt-if-not sprite-list--can-open-frame-p)
    ("i" "Info"           sprite-list-info
     :inapt-if-not sprite-list--entry-at-point)
    ("g" "Refresh"        sprite-list-refresh)
    ("q" "Quit"           quit-window)]])

(provide 'sprite-list)
;;; sprite-list.el ends here
