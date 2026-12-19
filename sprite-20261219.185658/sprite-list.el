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
           (_ t)))))

(defun sprite-list--update-mode-name ()
  "Update `mode-name' to reflect any active overview filters."
  (let (parts)
    (when sprite-list--filter-role
      (push (format "role:%s" sprite-list--filter-role) parts))
    (when sprite-list--filter-daemon
      (push (format "daemon:%s" sprite-list--filter-daemon) parts))
    (when sprite-list--filter-status
      (push (format "status:%s" sprite-list--filter-status) parts))
    (when sprite-list--show-decommissioned
      (push "+decomm" parts))
    (setq mode-name
          (if parts
              (format "sprite[%s]" (string-join (nreverse parts) " "))
            "sprite"))
    (force-mode-line-update)))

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
           "system"))))

(defconst sprite-list--buffer-name "*sprite-list*"
  "Name of the sprite overview buffer.")

(defvar sprite-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "c") #'sprite-list-create)
    (define-key map (kbd "S") #'sprite-list-start-sprites)
    (define-key map (kbd "d") #'sprite-list-decommission)
    (define-key map (kbd "l d") #'sprite-list-toggle-decommissioned)
    (define-key map (kbd "l r") #'sprite-list-filter-role)
    (define-key map (kbd "l p") #'sprite-list-filter-daemon)
    (define-key map (kbd "l s") #'sprite-list-filter-status)
    (define-key map (kbd "l c") #'sprite-list-clear-filters)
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
         '("Spawned By" 20 nil)))
  (setq tabulated-list-sort-key '("Name" . nil))
  (tabulated-list-init-header))

(defun sprite-list-refresh ()
  "Refresh the sprite and Emacs overview buffer."
  (interactive)
  (setq tabulated-list-entries
        (thread-last (sprite-discover-all-instances sprite-list--show-decommissioned)
          (seq-filter #'sprite-list--matches-filters-p)
          (seq-map #'sprite-list--build-list-entry)))
  (sprite-list--update-mode-name)
  (tabulated-list-print t))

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
    (sprite-list-refresh)))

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

(defun sprite-list-clear-filters ()
  "Clear all role, daemon, and status filters in the overview buffer."
  (interactive)
  (setq sprite-list--filter-role nil
        sprite-list--filter-daemon nil
        sprite-list--filter-status nil)
  (sprite-list-refresh)
  (message "Cleared sprite-list filters"))

;;;###autoload
(transient-define-prefix sprite-list-menu ()
  "Actions for the sprite overview buffer."
  [["Sprite"
    ("c" "Create"       sprite-list-create)
    ("S" "Start N..."   sprite-list-start-sprites)
    ("d" "Decommission" sprite-list-decommission
     :inapt-if-not sprite-list--sprite-at-point-p)
    ("r" "Restart"      sprite-list-restart
     :inapt-if-not sprite-list--sprite-at-point-p)
    ("R" "Restart all"  sprite-list-restart-all)
    ("s" "Stop"         sprite-list-stop
     :inapt-if-not sprite-list--sprite-at-point-p)
    ("p" "Check/ping"   sprite-list-check
     :inapt-if-not sprite-list--entry-at-point)]
   ["Filter & View"
    ("lr" "Role filter"     sprite-list-filter-role)
    ("lp" "Daemon filter"   sprite-list-filter-daemon)
    ("ls" "Status filter"   sprite-list-filter-status)
    ("lc" "Clear filters"   sprite-list-clear-filters)
    ("ld" "Toggle decomm"   sprite-list-toggle-decommissioned)
    ("u"  "Reset"           sprite-list-reset)
    ("w"  "Wipe one"        sprite-list-wipe)
    ("lw" "Wipe all"        sprite-list-wipe-decommissioned)]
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
