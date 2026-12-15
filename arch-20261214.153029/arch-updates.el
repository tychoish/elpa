;;; arch-updates.el --- Asynchronous pending system updates staging UI -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, package, arch
;; URL: https://github.com/tychoish/arch.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Asynchronous pending system-package updates discovery, per-host caching,
;; and an interactive staging/hold review buffer (`*arch-updates*`).
;; Staged updates are dispatched into an `arch' `hitl-plan' without touching
;; held or unstaged packages.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'arch)
(require 'arch-daemons)
(require 'arch-upgrade)
(require 'hitl-plan)
(require 'hitl-plan-ui)

(declare-function arch-debian--parse-dist-upgrade "arch-debian" (output &optional packages held-names))
(declare-function arch-debian--list "arch-debian" ())
(declare-function arch-elpa-upgrade-packages "arch-elpa-bootstrap" (&rest args))

(cl-defstruct (arch-update-item (:constructor arch-update-item--make) (:copier nil))
  "Pending system package update record."
  name
  (repo "sync")
  (current "-")
  (available "-")
  held-p
  (state 'staged)
  aur-p)

(defvar arch-updates--cache (make-hash-table :test #'equal)
  "Per-host pending updates cache keyed by `arch-host' (or `local').
Values are plists (:items LIST :updated-at TIME :backend BACKEND :error ERR).")

(defvar-local arch-updates--loading-p nil
  "Non-nil while an asynchronous update check is in flight for this buffer.")

(defun arch-updates--host-key (&optional host)
  "Return canonical cache key for HOST (default `arch-host')."
  (or host arch-host 'local))

(defun arch-updates-cached (&optional host)
  "Return cached update entry plist for HOST (default `arch-host'), or nil."
  (map-elt arch-updates--cache (arch-updates--host-key host)))

(defun arch-updates--target-executable-p (program)
  "Return non-nil if PROGRAM exists on the current `arch-host'."
  (let ((default-directory (arch--target-directory)))
    (if arch-host
        (executable-find program t)
      (executable-find program))))

(defun arch-updates--repo-for-name (name)
  "Return cached repository name for NAME if known, else \"sync\"."
  (or (plist-get (arch--cache-get name) 'repository)
      "sync"))

(defun arch-updates--merge-state (new-items previous-items)
  "Preserve user staging/hold selections from PREVIOUS-ITEMS onto NEW-ITEMS."
  (let ((prev-table (map-into (seq-map (lambda (it) (cons (arch-update-item-name it) it))
                                       previous-items)
                              '(hash-table :test equal))))
    (dolist (item new-items)
      (when-let* ((prev (map-elt prev-table (arch-update-item-name item))))
        (pcase (arch-update-item-state prev)
          ('held (setf (arch-update-item-held-p item) t
                       (arch-update-item-state item) 'held))
          ('unstaged (unless (arch-update-item-held-p item)
                       (setf (arch-update-item-state item) 'unstaged)))
          ('staged (unless (arch-update-item-held-p item)
                     (setf (arch-update-item-state item) 'staged))))))
    new-items))

(defun arch-updates--build-pacman-items (sync-output aur-output ignored-names)
  "Build `arch-update-item' list from SYNC-OUTPUT, AUR-OUTPUT, and IGNORED-NAMES."
  (let ((seen (make-hash-table :test #'equal))
        (items nil))
    (dolist (rec (arch--parse-upgrade-lines sync-output))
      (let* ((name (plist-get rec :name))
             (held (or (plist-get rec :ignored)
                       (and (member name ignored-names) t))))
        (unless (map-elt seen name)
          (setf (map-elt seen name) t)
          (push (arch-update-item--make
                 :name name
                 :repo (arch-updates--repo-for-name name)
                 :current (plist-get rec :current)
                 :available (plist-get rec :available)
                 :held-p held
                 :state (if held 'held 'staged)
                 :aur-p nil)
                items))))
    (dolist (rec (arch--parse-upgrade-lines aur-output))
      (let* ((name (plist-get rec :name))
             (held (or (plist-get rec :ignored)
                       (and (member name ignored-names) t))))
        (unless (map-elt seen name)
          (setf (map-elt seen name) t)
          (push (arch-update-item--make
                 :name name
                 :repo "aur"
                 :current (plist-get rec :current)
                 :available (plist-get rec :available)
                 :held-p held
                 :state (if held 'held 'staged)
                 :aur-p t)
                items))))
    (nreverse items)))

(defun arch-updates--build-apt-items (apt-output held-names)
  "Build `arch-update-item' list from APT-OUTPUT and HELD-NAMES."
  (require 'arch-debian)
  (let ((installed (ignore-errors (arch-debian--list))))
    (seq-map
     (lambda (rec)
       (let* ((name (plist-get rec :name))
              (held (or (plist-get rec :ignored)
                        (and (member name held-names) t))))
         (arch-update-item--make
          :name name
          :repo (or (plist-get rec :repo) "apt")
          :current (or (plist-get rec :current) "-")
          :available (or (plist-get rec :available) "-")
          :held-p held
          :state (if held 'held 'staged)
          :aur-p nil)))
     (arch-debian--parse-dist-upgrade apt-output installed held-names))))

(defun arch-updates--store-and-refresh (host backend items err)
  "Store ITEMS (with ERR) in `arch-updates--cache' for HOST/BACKEND and refresh UI."
  (let* ((key (arch-updates--host-key host))
         (prev-items (plist-get (map-elt arch-updates--cache key) :items))
         (merged (if err prev-items (arch-updates--merge-state items prev-items))))
    (setf (map-elt arch-updates--cache key)
          (list :items merged
                :updated-at (float-time)
                :backend backend
                :error err))
    (let* ((arch-host host)
           (buf (get-buffer (arch--buffer-name "*arch-updates*"))))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (setq arch-updates--loading-p nil)
          (arch-updates--render))))
    merged))

(defun arch-updates--finish-pacman (host backend sync-code sync-out aur-out ignore-out callback)
  "Finalize async pacman/yay query for HOST and BACKEND.
SYNC-CODE, SYNC-OUT, AUR-OUT, IGNORE-OUT, and CALLBACK handle the
parsed command outputs and completion notification."
  (let ((arch-host host)
        (arch-default-backend backend))
    (if (and sync-code (not (memq sync-code '(0 1 2))))
        (let ((err (format "Update check failed with exit code %s" sync-code)))
          (arch-updates--store-and-refresh host backend nil err)
          (when callback (funcall callback nil err)))
      (let* ((ignored (split-string (or ignore-out "") "[ \t\n]+" t))
             (items (arch-updates--build-pacman-items sync-out aur-out ignored))
             (merged (arch-updates--store-and-refresh host backend items nil)))
        (when callback (funcall callback merged nil))))))

;;;###autoload
(defun arch-updates-refresh-async (&optional callback)
  "Discover pending system package updates asynchronously on `arch-host'.
Updates `arch-updates--cache' and any open `*arch-updates*' buffer, then
calls CALLBACK with (ITEMS ERROR)."
  (let* ((host arch-host)
         (backend arch-default-backend)
         (aur-cmd (or arch-aur-backend "yay"))
         (buf (get-buffer (arch--buffer-name "*arch-updates*"))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq arch-updates--loading-p t)
        (arch-updates--render)))
    (if (equal backend "apt")
        (arch--run-async
         (list "apt-mark" "showhold")
         (lambda (_hold-code hold-out)
           (let ((arch-host host)
                 (arch-default-backend backend)
                 (held (split-string (or hold-out "") "\n" t)))
             (arch--run-async
              (list "apt-get" "--simulate" "dist-upgrade")
              (lambda (apt-code apt-out)
                (let ((arch-host host)
                      (arch-default-backend backend))
                  (if (and apt-code (not (zerop apt-code)))
                      (let ((err (format "apt-get simulate failed (exit %s)" apt-code)))
                        (arch-updates--store-and-refresh host backend nil err)
                        (when callback (funcall callback nil err)))
                    (let* ((items (arch-updates--build-apt-items apt-out held))
                           (merged (arch-updates--store-and-refresh host backend items nil)))
                      (when callback (funcall callback merged nil))))))))))
      (let* ((has-checkupdates (arch-updates--target-executable-p "checkupdates"))
             (has-pacman-conf (arch-updates--target-executable-p "pacman-conf"))
             (has-aur (arch-updates--target-executable-p aur-cmd))
             (sync-cmd (if has-checkupdates
                           (list "checkupdates")
                         (list "pacman" "--query" "--upgrades"))))
        (arch--run-async
         sync-cmd
         (lambda (sync-code sync-out)
           (let ((arch-host host)
                 (arch-default-backend backend)
                 (step-aur
                  (lambda (ignore-out)
                    (if has-aur
                        (arch--run-async
                         (list aur-cmd "--query" "--upgrades" "--aur")
                         (lambda (_aur-code aur-out)
                           (arch-updates--finish-pacman
                            host backend sync-code sync-out aur-out ignore-out callback)))
                      (arch-updates--finish-pacman
                       host backend sync-code sync-out "" ignore-out callback)))))
             (if has-pacman-conf
                 (arch--run-async
                  (list "pacman-conf" "IgnorePkg")
                  (lambda (_ic ignore-out)
                    (funcall step-aur ignore-out)))
               (funcall step-aur "")))))))))

;;; Staging Buffer & Mode

(defun arch-updates--format-state (state)
  "Return propertized string for update item STATE."
  (pcase state
    ('staged (propertize "staged" 'face 'arch-face-installed))
    ('held (propertize "held" 'face 'arch-face-version-old))
    (_ (propertize "unstaged" 'face 'shadow))))

(defun arch-updates--build-entry (item)
  "Build a `tabulated-list-entries' row for `arch-update-item' ITEM."
  (list item
        (vector
         (propertize (arch-update-item-name item)
                     'face (if (eq (arch-update-item-state item) 'staged)
                               'arch-face-pkg-link-marked
                             'arch-face-pkg-link))
         (arch-update-item-repo item)
         (arch-update-item-current item)
         (propertize (arch-update-item-available item) 'face 'arch-face-upgradeable)
         (arch-updates--format-state (arch-update-item-state item)))))

(defun arch-updates--render ()
  "Render cached updates for the current buffer's host."
  (let* ((cached (arch-updates-cached arch-host))
         (items (plist-get cached :items))
         (err (plist-get cached :error))
         (staged (seq-count (lambda (it) (eq (arch-update-item-state it) 'staged)) items))
         (held (seq-count (lambda (it) (eq (arch-update-item-state it) 'held)) items)))
    (setq tabulated-list-entries (seq-map #'arch-updates--build-entry items))
    (setq header-line-format
          (format "%s (%s) | %d update(s): %d staged, %d held | %s"
                  (or arch-host "local")
                  arch-default-backend
                  (length items) staged held
                  (cond
                   (arch-updates--loading-p "Refreshing...")
                   (err (format "Error: %s" err))
                   ((null cached) "Not loaded (g to refresh)")
                   (t "s stage, u unstage, h hold, x execute"))))
    (tabulated-list-print t)))

(defun arch-updates--item-at-point ()
  "Return `arch-update-item' at point or signal `user-error'."
  (or (tabulated-list-get-id)
      (user-error "No update item at point")))

(defun arch-updates-refresh ()
  "Refresh pending system updates asynchronously."
  (interactive)
  (arch-updates-refresh-async))

(defun arch-updates-stage ()
  "Stage the package at point for upgrade and advance."
  (interactive)
  (let ((item (arch-updates--item-at-point)))
    (when (eq (arch-update-item-state item) 'held)
      (user-error "%s is held; unhold it with `h' before staging"
                  (arch-update-item-name item)))
    (setf (arch-update-item-state item) 'staged)
    (arch-updates--render)
    (forward-line 1)))

(defun arch-updates-unstage ()
  "Unstage the package at point and advance."
  (interactive)
  (let ((item (arch-updates--item-at-point)))
    (unless (eq (arch-update-item-state item) 'held)
      (setf (arch-update-item-state item) 'unstaged))
    (arch-updates--render)
    (forward-line 1)))

(defun arch-updates-toggle-stage ()
  "Toggle staging on the package at point."
  (interactive)
  (let ((item (arch-updates--item-at-point)))
    (pcase (arch-update-item-state item)
      ('held (user-error "%s is held; unhold it with `h' first"
                         (arch-update-item-name item)))
      ('staged (setf (arch-update-item-state item) 'unstaged))
      (_ (setf (arch-update-item-state item) 'staged)))
    (arch-updates--render)))

(defun arch-updates-stage-all ()
  "Stage all non-held pending updates."
  (interactive)
  (dolist (item (plist-get (arch-updates-cached arch-host) :items))
    (unless (eq (arch-update-item-state item) 'held)
      (setf (arch-update-item-state item) 'staged)))
  (arch-updates--render))

(defun arch-updates-unstage-all ()
  "Unstage all non-held pending updates."
  (interactive)
  (dolist (item (plist-get (arch-updates-cached arch-host) :items))
    (unless (eq (arch-update-item-state item) 'held)
      (setf (arch-update-item-state item) 'unstaged)))
  (arch-updates--render))

(defun arch-updates-toggle-hold ()
  "Toggle held state for the package at point."
  (interactive)
  (let ((item (arch-updates--item-at-point)))
    (if (eq (arch-update-item-state item) 'held)
        (setf (arch-update-item-held-p item) nil
              (arch-update-item-state item) 'unstaged)
      (setf (arch-update-item-held-p item) t
            (arch-update-item-state item) 'held))
    (arch-updates--render)))

(defun arch-updates-show-info ()
  "Show package details for the update item at point."
  (interactive)
  (arch-show-info (arch-update-item-name (arch-updates--item-at-point))))

(defun arch-updates-create-plan (&optional items)
  "Create an `arch' `hitl-plan' for staged ITEMS (default current host cache)."
  (let* ((all (or items (plist-get (arch-updates-cached arch-host) :items)))
         (staged (seq-filter (lambda (it) (eq (arch-update-item-state it) 'staged))
                             all)))
    (unless staged
      (user-error "No staged updates on %s" (or arch-host "local")))
    (let ((targets
           (seq-map (lambda (it)
                      (list :name (arch-update-item-name it)
                            :host arch-host
                            :backend arch-default-backend
                            :aur (arch-update-item-aur-p it)))
                    staged)))
      (hitl-plan-create
       :domain 'arch
       :description (format "System updates on %s (%d staged)"
                            (or arch-host "local") (length staged))
       :targets targets
       :ops '(upgrade)
       :metadata (list :host arch-host
                       :backend arch-default-backend
                       :aur-backend arch-aur-backend
                       :aur-method arch-aur-install-method
                       :async t
                       :pause-on-error t)))))

(defun arch-updates-execute ()
  "Dispatch staged system updates into a `hitl-plan' buffer."
  (interactive)
  (let* ((plan (arch-updates-create-plan))
         (count (length (hitl-plan-steps plan))))
    (when (yes-or-no-p (format "Upgrade %d staged package(s) on %s? "
                               count (or arch-host "local")))
      (let ((buf (hitl-plan-review plan)))
        (hitl-plan-execute-async plan :pause-on-error t)
        buf))))

(transient-define-prefix arch-updates-menu ()
  "Actions for the `arch-updates-mode' staging buffer."
  [["Stage & Hold"
    ("s"   "Stage"        arch-updates-stage)
    ("u"   "Unstage"      arch-updates-unstage)
    ("SPC" "Toggle stage" arch-updates-toggle-stage)
    ("S"   "Stage all"    arch-updates-stage-all)
    ("U"   "Unstage all"  arch-updates-unstage-all)
    ("h"   "Toggle hold"  arch-updates-toggle-hold)]
   ["Inspect & Run"
    ("RET" "Package info" arch-updates-show-info)
    ("g"   "Refresh"      arch-updates-refresh)
    ("x"   "Execute plan" arch-updates-execute)
    ("q"   "Quit"         quit-window)]])

(defvar-keymap arch-updates-mode-map
  :doc "Keymap for `arch-updates-mode'."
  :parent tabulated-list-mode-map
  "g"   #'arch-updates-refresh
  "s"   #'arch-updates-stage
  "m"   #'arch-updates-stage
  "u"   #'arch-updates-unstage
  "DEL" #'arch-updates-unstage
  "SPC" #'arch-updates-toggle-stage
  "S"   #'arch-updates-stage-all
  "U"   #'arch-updates-unstage-all
  "h"   #'arch-updates-toggle-hold
  "RET" #'arch-updates-show-info
  "i"   #'arch-updates-show-info
  "x"   #'arch-updates-execute
  "?"   #'arch-updates-menu
  "q"   #'quit-window)

(define-derived-mode arch-updates-mode tabulated-list-mode "Arch-Updates"
  "Major mode for staging and reviewing pending system package updates.

\\{arch-updates-mode-map}"
  (setq tabulated-list-format
        (vector
         '("Package"   28 t)
         '("Repo"      12 t)
         '("Current"   18 t)
         '("Available" 18 t)
         '("State"     10 t)))
  (setq tabulated-list-sort-key '("Package" . nil))
  (tabulated-list-init-header))

;;;###autoload
(defun arch-updates ()
  "Open the pending system updates review buffer for the active host."
  (interactive)
  (let* ((host arch-host)
         (backend arch-default-backend)
         (buf (get-buffer-create (arch--buffer-name "*arch-updates*"))))
    (with-current-buffer buf
      (arch-updates-mode)
      (arch--set-buffer-context host backend)
      (arch-updates--render))
    (pop-to-buffer buf)
    (unless (arch-updates-cached host)
      (let ((arch-host host)
            (arch-default-backend backend))
        (arch-updates-refresh-async)))
    buf))

;;; Unified System Maintenance Workflow (`arch-maintain-system')

(defcustom arch-maintain-before-phase-functions nil
  "Normal hook run before each `arch-maintain' phase starts.
Each function receives (PHASE PLAN STEP)."
  :type 'hook
  :group 'arch)

(defcustom arch-maintain-after-phase-functions nil
  "Normal hook run after each `arch-maintain' phase finishes.
Each function receives (PHASE PLAN STEP STATUS)."
  :type 'hook
  :group 'arch)

(defvar arch-maintain--sessions (make-hash-table :test #'equal)
  "Active `arch-maintain' async session state keyed by `hitl-plan-id'.")

(defun arch-maintain--format-target (target)
  "Format TARGET plist for display in the `arch-maintain' plan UI."
  (pcase (plist-get target :phase)
    ('system-upgrade
     (let ((pkgs (plist-get target :packages))
           (host (or (plist-get target :host) "local")))
       (if pkgs
           (format "Upgrade %d package(s) on %s" (length pkgs) host)
         (format "Full system upgrade on %s" host))))
    ('daemon-restart-check
     (format "Check daemons needing restart on %s"
             (or (plist-get target :host) "local")))
    ('elpa-upgrade
     (let ((pkgs (plist-get target :packages)))
       (if pkgs
           (format "Upgrade %d ELPA package(s)" (length pkgs))
         "Upgrade configured ELPA packages")))
    (_
     (or (plist-get target :id)
         (plist-get target :unit)
         (format "%s" target)))))

(defun arch-maintain--set-meta-upgraded (plan pkgs)
  "Record upgraded PKGS list into PLAN metadata."
  (when pkgs
    (let ((meta (copy-sequence (hitl-plan-metadata plan))))
      (setf (hitl-plan-metadata plan)
            (plist-put meta :upgraded-pkgs
                       (delete-dups
                        (append (plist-get meta :upgraded-pkgs) pkgs)))))))

(defun arch-maintain--complete-deferred (plan step-id phase step status message &optional meta)
  "Schedule step completion for STEP-ID on PLAN under PHASE."
  (run-at-time
   0 nil
   (lambda ()
     (run-hook-with-args 'arch-maintain-after-phase-functions
                         phase plan step status)
     (hitl-plan-complete-step plan step-id status message meta))))

(defun arch-maintain--run-pkg-queue (remaining host backend-name done-pkgs plan step-id step)
  "Upgrade REMAINING packages serially on HOST under BACKEND-NAME.
DONE-PKGS accumulates upgraded names for PLAN, STEP-ID, and STEP."
  (if (null remaining)
      (progn
        (arch-maintain--set-meta-upgraded plan (nreverse done-pkgs))
        (arch-maintain--complete-deferred
         plan step-id 'system-upgrade step 'done
         (format "upgraded %d system package(s)" (length done-pkgs))))
    (let* ((pkg (car remaining))
           (arch-host host)
           (arch-default-backend backend-name)
           (backend (arch--default-backend))
           (upgrade-fn (and backend (arch-backend-upgrade-fn backend)))
           (arch--operation-callback
            (lambda (process)
              (if (and process (eq (process-status process) 'exit)
                       (zerop (process-exit-status process)))
                  (arch-maintain--run-pkg-queue
                   (cdr remaining) host backend-name
                   (cons pkg done-pkgs) plan step-id step)
                (arch-maintain--complete-deferred
                 plan step-id 'system-upgrade step 'failed
                 (if process
                     (format "%s upgrade failed (%s: %d)"
                             pkg (process-status process) (process-exit-status process))
                   (format "Could not start upgrade worker for %s" pkg)))))))
      (unless upgrade-fn
        (error "Backend %s does not support package upgrades" backend-name))
      (setf (map-elt arch-maintain--sessions (hitl-plan-id plan))
            (list :worker (arch--worker-buffer) :step-id step-id))
      (funcall upgrade-fn pkg))))

(defun arch-maintain--apply-system-upgrade ()
  "Apply the `system-upgrade' step in an `arch-maintain' plan."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (step-id (hitl-plan-step-id step))
         (target hitl-plan-current-target)
         (meta (hitl-plan-metadata plan))
         (host (or (plist-get target :host) (plist-get meta :host)))
         (backend-name (or (plist-get target :backend)
                           (plist-get meta :backend)
                           arch-default-backend))
         (packages (plist-get target :packages))
         (upgrade-all (plist-get target :upgrade-all)))
    (run-hook-with-args 'arch-maintain-before-phase-functions
                        'system-upgrade plan step)
    (if (and (null packages) (not upgrade-all))
        (progn
          (run-hook-with-args 'arch-maintain-after-phase-functions
                              'system-upgrade plan step 'skipped)
          (hitl-plan-skip "no staged system updates"))
      (let ((arch-host host)
            (arch-default-backend backend-name))
        (if packages
            (arch-maintain--run-pkg-queue
             packages host backend-name nil plan step-id step)
          (let* ((backend (arch--default-backend))
                 (upgrade-all-fn (and backend (arch-backend-upgrade-all-fn backend)))
                 (arch--operation-callback
                  (lambda (process)
                    (if (and process (eq (process-status process) 'exit)
                             (zerop (process-exit-status process)))
                        (arch-maintain--complete-deferred
                         plan step-id 'system-upgrade step 'done
                         "full system upgrade complete")
                      (arch-maintain--complete-deferred
                       plan step-id 'system-upgrade step 'failed
                       (if process
                           (format "upgrade-all failed (%s: %d)"
                                   (process-status process)
                                   (process-exit-status process))
                         "Could not start system upgrade worker"))))))
            (unless upgrade-all-fn
              (error "Backend %s does not support full system upgrade" backend-name))
            (setf (map-elt arch-maintain--sessions (hitl-plan-id plan))
                  (list :worker (arch--worker-buffer) :step-id step-id))
            (funcall upgrade-all-fn))))
      (hitl-plan-async (format "upgrading system on %s" (or host "local"))))))

(defun arch-maintain--next-step-id (plan current-step)
  "Return the step ID immediately following CURRENT-STEP in PLAN, or nil."
  (let ((tail (memq current-step (hitl-plan-steps plan))))
    (when (cadr tail)
      (hitl-plan-step-id (cadr tail)))))

(defun arch-maintain--apply-daemon-check ()
  "Check whether any active daemons require restarting after upgrades."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (target hitl-plan-current-target)
         (meta (hitl-plan-metadata plan))
         (host (or (plist-get target :host) (plist-get meta :host)))
         (backend-name (or (plist-get target :backend)
                           (plist-get meta :backend)
                           arch-default-backend))
         (upgraded (or (plist-get meta :upgraded-pkgs)
                       (plist-get target :upgraded-pkgs))))
    (run-hook-with-args 'arch-maintain-before-phase-functions
                        'daemon-restart-check plan step)
    (let* ((arch-host host)
           (arch-default-backend backend-name)
           (affected (arch-daemons-detect-restarts upgraded)))
      (if (null affected)
          (progn
            (run-hook-with-args 'arch-maintain-after-phase-functions
                                'daemon-restart-check plan step 'skipped)
            (hitl-plan-skip "no daemons require restart"))
        (hitl-plan-suspend
         (list :kind 'confirm
               :prompt (format "Restart %d affected daemon(s): %s?"
                               (length affected)
                               (mapconcat (lambda (u) (plist-get u :name))
                                          affected ", "))
               :units affected))))))

(defun arch-maintain--resume-daemon-check (response &rest _args)
  "Resume `daemon-restart-check' step with confirmation RESPONSE."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (request (hitl-plan-step-request step))
         (units (plist-get request :units))
         (selected
          (cond
           ((null response) nil)
           ((listp response)
            (seq-filter (lambda (u)
                          (or (member (plist-get u :id) response)
                              (member (plist-get u :name) response)))
                        units))
           (t units))))
    (if (null selected)
        (progn
          (run-hook-with-args 'arch-maintain-after-phase-functions
                              'daemon-restart-check plan step 'skipped)
          (hitl-plan-skip "daemon restarts declined"))
      (let* ((next-id (arch-maintain--next-step-id plan step))
             (new-steps (mapcar (lambda (u)
                                  (list :op 'restart-daemon :target u))
                                selected)))
        (hitl-plan-insert-steps plan next-id new-steps)
        (run-hook-with-args 'arch-maintain-after-phase-functions
                            'daemon-restart-check plan step 'done)
        (format "queued %d daemon restart(s)" (length new-steps))))))

(defun arch-maintain--apply-restart-daemon ()
  "Restart a daemon step inside an `arch-maintain' plan."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (target hitl-plan-current-target)
         (id (or (plist-get target :id)
                 (format "%s:%s"
                         (or (plist-get target :provider) 'systemd-system)
                         (plist-get target :unit))))
         (provider-sym (or (plist-get target :provider) 'systemd-system))
         (unit (or (plist-get target :unit) (arch-daemons--id-target id)))
         (provider (arch-daemons-get-provider provider-sym))
         (restart-fn (and provider (arch-daemons-provider-restart-fn provider))))
    (run-hook-with-args 'arch-maintain-before-phase-functions
                        'restart-daemon plan step)
    (unless restart-fn
      (error "No restart handler for daemon provider %s" provider-sym))
    (funcall restart-fn id)
    (run-hook-with-args 'arch-maintain-after-phase-functions
                        'restart-daemon plan step 'done)
    (format "restarted %s (%s)" unit provider-sym)))

(defun arch-maintain--apply-elpa-upgrade ()
  "Execute the `elpa-upgrade' step in an `arch-maintain' plan."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (step-id (hitl-plan-step-id step))
         (target hitl-plan-current-target)
         (pkgs (plist-get target :packages))
         (sync-done nil)
         (sync-msg nil))
    (run-hook-with-args 'arch-maintain-before-phase-functions
                        'elpa-upgrade plan step)
    (let ((res
           (apply #'arch-elpa-upgrade-packages
                  (append
                   (when pkgs (list pkgs))
                   (list :confirm nil
                         :callback
                         (lambda (summary)
                           (if (eq (hitl-plan-step-status step) 'active)
                               (arch-maintain--complete-deferred
                                plan step-id 'elpa-upgrade step 'done
                                (or (and summary (format "ELPA: %s" summary))
                                    "ELPA packages updated"))
                             (setq sync-done t
                                   sync-msg (and summary
                                                 (format "ELPA: %s" summary))))))))))
      (cond
       ((and (null res) sync-done)
        (run-hook-with-args 'arch-maintain-after-phase-functions
                            'elpa-upgrade plan step 'skipped)
        (hitl-plan-skip (or sync-msg "no ELPA updates needed")))
       (sync-done
        (run-hook-with-args 'arch-maintain-after-phase-functions
                            'elpa-upgrade plan step 'done)
        (or sync-msg "ELPA packages updated"))
       (t
        (hitl-plan-async "upgrading ELPA packages"))))))

(defun arch-maintain--cancel-step (plan _step)
  "Cancel active worker process for PLAN if running."
  (when-let* ((session (map-elt arch-maintain--sessions (hitl-plan-id plan)))
              (worker (plist-get session :worker))
              ((buffer-live-p worker))
              (proc (get-buffer-process worker))
              ((process-live-p proc)))
    (interrupt-process proc)))

(hitl-plan-register-domain
 'arch-maintain
 :label "System & ELPA Maintenance"
 :async-p t
 :yield-delay 0.005
 :concurrency 1
 :resolve-target #'identity
 :format-target #'arch-maintain--format-target
 :cancel-step #'arch-maintain--cancel-step)

(hitl-plan-register-op
 'arch-maintain 'system-upgrade
 :key ?s
 :label "Upgrade system packages"
 :describe (lambda ()
             (if (and (boundp 'hitl-plan-current-target)
                      hitl-plan-current-target)
                 (arch-maintain--format-target hitl-plan-current-target)
               "Upgrade system packages"))
 :apply #'arch-maintain--apply-system-upgrade)

(hitl-plan-register-op
 'arch-maintain 'daemon-restart-check
 :key ?c
 :label "Check daemon restarts"
 :describe (lambda ()
             (if (and (boundp 'hitl-plan-current-target)
                      hitl-plan-current-target)
                 (arch-maintain--format-target hitl-plan-current-target)
               "Check daemons needing restart"))
 :apply #'arch-maintain--apply-daemon-check
 :resume #'arch-maintain--resume-daemon-check)

(hitl-plan-register-op
 'arch-maintain 'restart-daemon
 :key ?r
 :label "Restart affected daemon"
 :describe (lambda ()
             (if (and (boundp 'hitl-plan-current-target)
                      hitl-plan-current-target)
                 (format "Restart %s"
                         (arch-maintain--format-target hitl-plan-current-target))
               "Restart daemon"))
 :apply #'arch-maintain--apply-restart-daemon)

(hitl-plan-register-op
 'arch-maintain 'elpa-upgrade
 :key ?e
 :label "Upgrade ELPA packages"
 :describe (lambda ()
             (if (and (boundp 'hitl-plan-current-target)
                      hitl-plan-current-target)
                 (arch-maintain--format-target hitl-plan-current-target)
               "Upgrade ELPA packages"))
 :apply #'arch-maintain--apply-elpa-upgrade)

;;;###autoload
(cl-defun arch-maintain-system (&key host backend system-packages upgrade-all elpa-packages execute)
  "Create and review/execute an ordered system maintenance `hitl-plan'.
Sequences: (1) system package upgrades, (2) daemon restart detection
with confirmation gate, and (3) ELPA package upgrades.
HOST and BACKEND override `arch-host' and `arch-default-backend'.
SYSTEM-PACKAGES overrides staged packages; UPGRADE-ALL forces full
upgrade when no staged cache exists.  ELPA-PACKAGES overrides default
ELPA upgrade targets.  When EXECUTE is non-nil (or confirmed
interactively), starts async execution."
  (interactive)
  (let* ((eff-host (or host arch-host))
         (eff-backend (or backend arch-default-backend))
         (cached (arch-updates-cached eff-host))
         (staged (or system-packages
                     (when cached
                       (mapcar #'arch-update-item-name
                               (seq-filter
                                (lambda (it)
                                  (eq (arch-update-item-state it) 'staged))
                                (plist-get cached :items))))))
         (do-all (or upgrade-all (and (null staged) (null cached))))
         (plan (hitl-plan-create
                :domain 'arch-maintain
                :execution 'steps
                :description (format "Maintain system (%s / %s)"
                                     (or eff-host "local") eff-backend)
                :targets (list (list :phase 'system-upgrade
                                     :host eff-host
                                     :backend eff-backend
                                     :packages staged
                                     :upgrade-all do-all))
                :ops '(system-upgrade)
                :metadata (list :host eff-host
                                :backend eff-backend
                                :upgraded-pkgs staged
                                :pause-on-error t))))
    (hitl-plan-insert-steps
     plan nil
     (list (list :op 'daemon-restart-check
                 :target (list :phase 'daemon-restart-check
                               :host eff-host
                               :backend eff-backend
                               :upgraded-pkgs staged))
           (list :op 'elpa-upgrade
                 :target (list :phase 'elpa-upgrade
                               :host eff-host
                               :packages elpa-packages))))
    (cond
     (execute
      (hitl-plan-execute-async plan :pause-on-error t))
     ((called-interactively-p 'any)
      (hitl-plan-review plan)
      (when (yes-or-no-p (format "Start ordered maintenance on %s now? "
                                 (or eff-host "local")))
        (hitl-plan-execute-async plan :pause-on-error t)))
     (t
      (hitl-plan-review plan)))
    plan))

(provide 'arch-updates)

;; Local Variables:
;; package-lint-main-file: "arch.el"
;; End:
;;; arch-updates.el ends here
