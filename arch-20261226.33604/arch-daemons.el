;;; arch-daemons.el --- Unified daemon management and restart dashboard -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, processes, services, systemd, docker, arch
;; URL: https://github.com/tychoish/arch.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Unified dashboard and control layer for system daemons and background
;; services across `systemd-user', `systemd-system', `sprite', `docker', and
;; `ollama'.  Integrates with `arch' host/TRAMP context, package-upgrade daemon
;; restart detection, `arch-daemons-config' declarative verification, and
;; `hitl-plan' staged daemon restarts.

;;; Code:

(require 'cl-lib)
(require 'dbus)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'json)
(require 'url)
(require 'logx)
(require 'arch)
(require 'sprite)
(require 'sprite-daemon)
(require 'hitl-plan)
(require 'hitl-plan-ui)

(autoload 'arch-daemons-config-annotate-entries "arch-daemons-config")
(declare-function journalctl--run "journalctl-mode" (opts &optional chunk))
(declare-function systemctl--list-units "systemctl" (manager patterns))
(declare-function systemctl--bus-for-manager "systemctl" (manager))
(declare-function systemctl-start "systemctl" (unit &optional manager async))
(declare-function systemctl-stop "systemctl" (unit &optional manager async))
(declare-function systemctl-restart "systemctl" (unit &optional manager if-running async))
(declare-function systemctl-reload "systemctl" (unit &optional manager async))
(declare-function systemctl-reload-or-restart "systemctl" (unit &optional manager if-running async))
(declare-function systemctl-enable "systemctl" (unit &optional manager runtime async))
(declare-function systemctl-disable "systemctl" (unit &optional manager runtime async))
(declare-function systemctl-mask "systemctl" (unit &optional manager runtime async))
(declare-function systemctl-unmask "systemctl" (unit &optional manager runtime async))
(declare-function systemctl-daemon-reload "systemctl" (&optional manager))
(declare-function systemctl-power-menu "systemctl" ())
(declare-function systemctl-status "systemctl-status" (unit &optional manager))
(declare-function systemctl-ui "systemctl-ui" (&optional manager))
(declare-function arch-debian--files "arch-debian" (name))
(declare-function sprite-resolve-list "sprite-daemon")
(declare-function sprite--running-p "sprite-daemon" (name))
(declare-function sprite-start-time "sprite-daemon" (sprite))
(declare-function sprite--format-uptime "sprite-daemon" (seconds))
(declare-function sprite-stop "sprite-daemon" (name))
(declare-function sprite-restart "sprite-daemon" (name))
(declare-function sprite-open-log "sprite-daemon" (name))
(declare-function sprite--log-buffer-name "sprite-daemon" (name))

(defgroup arch-daemons nil
  "Unified system service and daemon management dashboard."
  :group 'arch)

;;; Core Data Structures

(cl-defstruct (arch-daemons-provider
               (:constructor arch-daemons-provider--make))
  "A pluggable daemon backend provider."
  name
  label
  list-fn
  start-fn
  stop-fn
  restart-fn
  enable-fn
  disable-fn
  logs-fn
  inspect-fn
  reload-fn
  reload-or-restart-fn
  mask-fn
  unmask-fn
  status-fn)

(cl-defstruct (arch-daemons-item
               (:constructor arch-daemons-item--make))
  "A normalized representation of a system daemon or service."
  id
  name
  provider
  status
  details
  (config-status 'untracked)
  expected-status
  needs-restart-p
  restart-reason
  restart-package
  raw-data)

(defvar arch-daemons-providers (make-hash-table :test #'equal)
  "Registry of daemon providers keyed by provider name symbol.")

(defun arch-daemons-register-provider (provider)
  "Register an `arch-daemons-provider' struct PROVIDER."
  (unless (arch-daemons-provider-p provider)
    (error "Expected `arch-daemons-provider', got %S" provider))
  (setf (map-elt arch-daemons-providers (arch-daemons-provider-name provider))
        provider)
  provider)

(defun arch-daemons-get-provider (name)
  "Retrieve registered `arch-daemons-provider' by NAME symbol."
  (map-elt arch-daemons-providers name))

;;; Customization Variables

(defcustom arch-daemons-enabled-providers
  '(systemd-user systemd-system sprite docker ollama)
  "List of enabled daemon provider symbols in display order."
  :type '(repeat symbol)
  :group 'arch-daemons)

(defcustom arch-daemons-hidden-providers nil
  "List of daemon provider symbols currently hidden in the UI."
  :type '(repeat symbol)
  :group 'arch-daemons)

(defcustom arch-daemons-hidden-states nil
  "List of daemon states (e.g. `inactive', `failed') hidden in the UI."
  :type '(repeat symbol)
  :group 'arch-daemons)

(defcustom arch-daemons-systemd-backend 'auto
  "Backend used for systemd unit listing and control operations.
When `auto', uses `systemctl.el' over D-Bus on local hosts when
available and falls back to the `systemctl' CLI otherwise.
`systemctl-el' forces `systemctl.el'; `cli' forces shell commands."
  :type '(choice (const :tag "Auto (systemctl.el when local)" auto)
                 (const :tag "systemctl.el (D-Bus)" systemctl-el)
                 (const :tag "systemctl CLI" cli))
  :group 'arch-daemons)

(defcustom arch-daemons-systemd-show-only nil
  "If non-nil, only display these unit names from systemd providers."
  :type '(repeat string)
  :group 'arch-daemons)

(defcustom arch-daemons-systemd-show-all-excluding
  '("sys-devices-virtual-misc-rfkill.device")
  "Systemd unit names excluded when showing systemd units."
  :type '(repeat string)
  :group 'arch-daemons)

(defcustom arch-daemons-systemd-show-matching-fn
  #'arch-daemons-user-enabled-service-p
  "Predicate called with systemd unit info to decide inclusion.
When nil, all parsed system units are displayed."
  :type '(choice (const :tag "All units" nil) function)
  :group 'arch-daemons)

(defcustom arch-daemons-ollama-host "http://127.0.0.1:11434"
  "Base URL for the Ollama daemon API."
  :type 'string
  :group 'arch-daemons)

(defcustom arch-daemons-ollama-timeout 2
  "Timeout in seconds for Ollama API requests."
  :type 'integer
  :group 'arch-daemons)

(defvar-local arch-daemons--restart-map nil
  "Buffer-local hash table mapping item IDs to restart-needed plists.")

(defvar-local arch-daemons--only-needs-restart nil
  "When non-nil, show only daemons flagged as needing restart.")

;;; Faces

(defface arch-daemons-face-active
  '((t :inherit success :weight bold))
  "Face for active/running daemon status."
  :group 'arch-daemons)

(defface arch-daemons-face-inactive
  '((t :inherit shadow))
  "Face for inactive/stopped daemon status."
  :group 'arch-daemons)

(defface arch-daemons-face-failed
  '((t :inherit error :weight bold))
  "Face for failed daemon status."
  :group 'arch-daemons)

(defface arch-daemons-face-match
  '((t :inherit success))
  "Face for MATCH configuration status."
  :group 'arch-daemons)

(defface arch-daemons-face-desync
  '((t :inherit warning :weight bold))
  "Face for DESYNC configuration status or restart warning."
  :group 'arch-daemons)

(defface arch-daemons-face-untracked
  '((t :inherit shadow :slant italic))
  "Face for UNTRACKED configuration status."
  :group 'arch-daemons)

(defface arch-daemons-face-provider
  '((t :inherit font-lock-builtin-face))
  "Face for provider column."
  :group 'arch-daemons)

(defface arch-daemons-face-name
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for daemon name column."
  :group 'arch-daemons)

;;; Systemd Filtering Predicates

(defun arch-daemons-user-enabled-service-p (unit-info)
  "Return non-nil if UNIT-INFO is a user-enabled or user-relevant service.
UNIT-INFO can be a unit name string or a plist with :name
and :unit-file-state."
  (let ((unit-name (if (plistp unit-info) (plist-get unit-info :name) unit-info))
        (state (when (plistp unit-info) (plist-get unit-info :unit-file-state))))
    (and (stringp unit-name)
         (not (member unit-name arch-daemons-systemd-show-all-excluding))
         (or (null arch-daemons-systemd-show-only)
             (member unit-name arch-daemons-systemd-show-only))
         (or (and state (member state '("enabled" "enabled-runtime"
                                        "static" "generated" "indirect")))
             (not (string-match-p "^\\(sys-\\|dev-\\|run-\\|proc-\\|user-\\)"
                                  unit-name))))))

;;; Helper Utilities

(defun arch-daemons--run-command (args)
  "Execute ARGS command list synchronously in target host context."
  (let ((default-directory (arch--target-directory)))
    (with-temp-buffer
      (apply #'process-file (car args) nil t nil (cdr args))
      (buffer-string))))

(defun arch-daemons--executable-find (cmd)
  "Find CMD on `arch-host' (respecting remote TRAMP directories)."
  (let ((default-directory (arch--target-directory)))
    (if (file-remote-p default-directory)
        (executable-find cmd t)
      (executable-find cmd))))

(defun arch-daemons--id-target (id)
  "Extract service or target name from daemon ID (e.g. `provider:target')."
  (if-let* ((pos (string-search ":" id)))
      (substring id (1+ pos))
    id))

(defun arch-daemons--show-journalctl (&rest args)
  "Display journalctl output for ARGS in the active host context."
  (let ((default-directory (arch--target-directory)))
    (if (and (not (file-remote-p default-directory))
             (fboundp 'journalctl--run))
        (journalctl--run args)
      (let ((buf (get-buffer-create
                  (arch--buffer-name (format "*journalctl:%s*"
                                             (string-join args " "))))))
        (with-current-buffer buf
          (compilation-mode)
          (let ((inhibit-read-only t))
            (erase-buffer)
            (apply #'process-file "journalctl" nil t nil
                   (append args '("-n" "100" "--no-pager")))))
        (pop-to-buffer buf)
        buf))))

(defconst arch-daemons--systemd-unit-patterns
  '("*.service" "*.timer" "*.socket")
  "Unit glob patterns queried via `systemctl--list-units'.")

(defconst arch-daemons--systemctl-action-alist
  '((start . systemctl-start)
    (stop . systemctl-stop)
    (restart . systemctl-restart)
    (reload . systemctl-reload)
    (reload-or-restart . systemctl-reload-or-restart)
    (enable . systemctl-enable)
    (disable . systemctl-disable)
    (mask . systemctl-mask)
    (unmask . systemctl-unmask))
  "Mapping from systemd action symbols to `systemctl.el' functions.")

(defun arch-daemons--systemd-manager (provider-sym)
  "Return `systemctl' manager symbol (`user' or `system') for PROVIDER-SYM."
  (pcase provider-sym
    ('systemd-user 'user)
    ('systemd-system 'system)
    (_ (error "Unknown systemd provider: %S" provider-sym))))

(defun arch-daemons--use-systemctl-el-p ()
  "Return non-nil when `systemctl.el' should be used for `arch-host'."
  (and (not (eq arch-daemons-systemd-backend 'cli))
       (not (file-remote-p (arch--target-directory)))
       (or (eq arch-daemons-systemd-backend 'systemctl-el)
           (featurep 'dbusbind))
       (or (featurep 'systemctl)
           (require 'systemctl nil t))))

(defun arch-daemons--systemd-status-symbol (active)
  "Map systemd ACTIVE state string to an `arch-daemons-item' status symbol."
  (cond
   ((string-equal active "active") 'active)
   ((string-equal active "failed") 'failed)
   (t 'inactive)))

(defun arch-daemons--parse-systemd-line (line provider-sym)
  "Parse a single systemctl list-units LINE into an `arch-daemons-item'.
PROVIDER-SYM is `systemd-user' or `systemd-system'."
  (let ((trimmed (string-trim line)))
    (when (string-prefix-p "●" trimmed)
      (setq trimmed (string-trim (substring trimmed 1))))
    (let ((parts (split-string trimmed "[ \t]+" t)))
      (when (>= (length parts) 4)
        (let* ((unit (nth 0 parts))
               (load (nth 1 parts))
               (active (nth 2 parts))
               (sub (nth 3 parts))
               (desc (string-join (nthcdr 4 parts) " "))
               (status (arch-daemons--systemd-status-symbol active))
               (details (format "%s (%s/%s) %s" sub load active desc)))
          (arch-daemons-item--make
           :id (format "%s:%s" provider-sym unit)
           :name unit
           :provider provider-sym
           :status status
           :details details
           :config-status 'untracked
           :raw-data (list :name unit :load load :active active
                           :sub sub :desc desc)))))))

(defun arch-daemons--parse-systemd-units (output provider-sym)
  "Parse systemctl list-units OUTPUT lines into `arch-daemons-item' structs.
PROVIDER-SYM is `systemd-user' or `systemd-system'."
  (delq nil
        (mapcar (lambda (line)
                  (arch-daemons--parse-systemd-line line provider-sym))
                (split-string output "\n" t))))

(defun arch-daemons--systemctl-unit-to-item (unit-alist provider-sym)
  "Convert `systemctl.el' UNIT-ALIST into an `arch-daemons-item'.
PROVIDER-SYM is `systemd-user' or `systemd-system'."
  (let* ((unit (alist-get 'unit unit-alist))
         (active (or (alist-get 'active-state unit-alist) "inactive"))
         (sub (or (alist-get 'active-substate unit-alist) "-"))
         (desc (or (alist-get 'description unit-alist) ""))
         (dbus-path (alist-get 'dbus-path unit-alist))
         (status (arch-daemons--systemd-status-symbol active))
         (details (string-trim (format "%s (loaded/%s) %s" sub active desc))))
    (arch-daemons-item--make
     :id (format "%s:%s" provider-sym unit)
     :name unit
     :provider provider-sym
     :status status
     :details details
     :config-status 'untracked
     :raw-data (list :name unit :load "loaded" :active active
                     :sub sub :desc desc :dbus-path dbus-path))))

(defun arch-daemons--systemd-unavailable-item (provider-sym &optional reason)
  "Return a fallback unavailable `arch-daemons-item' for PROVIDER-SYM.
REASON overrides the default missing-executable details string."
  (arch-daemons-item--make
   :id (format "%s:unavailable" provider-sym)
   :name (symbol-name provider-sym)
   :provider provider-sym
   :status 'inactive
   :details (or reason "systemctl executable not found")
   :config-status 'untracked))

(defun arch-daemons--systemd-list-cli (provider-sym)
  "Fetch systemd units for PROVIDER-SYM via the `systemctl' CLI."
  (if (not (arch-daemons--executable-find "systemctl"))
      (list (arch-daemons--systemd-unavailable-item provider-sym))
    (let* ((base (if (eq provider-sym 'systemd-user)
                     '("systemctl" "--user")
                   '("systemctl")))
           (output (arch-daemons--run-command
                    (append base '("list-units"
                                   "--type=service,timer,socket" "--all"
                                   "--no-legend" "--no-pager")))))
      (arch-daemons--parse-systemd-units output provider-sym))))

(defun arch-daemons--systemd-list (provider-sym)
  "Fetch systemd units for PROVIDER-SYM via `systemctl.el' or CLI fallback."
  (let ((items
         (if (arch-daemons--use-systemctl-el-p)
             (condition-case err
                 (let* ((manager (arch-daemons--systemd-manager provider-sym))
                        (units (systemctl--list-units
                                manager arch-daemons--systemd-unit-patterns)))
                   (mapcar (lambda (u)
                             (arch-daemons--systemctl-unit-to-item u provider-sym))
                           units))
               (dbus-error
                (if (eq arch-daemons-systemd-backend 'auto)
                    (arch-daemons--systemd-list-cli provider-sym)
                  (list (arch-daemons--systemd-unavailable-item
                         provider-sym (error-message-string err))))))
           (arch-daemons--systemd-list-cli provider-sym))))
    (if (and (eq provider-sym 'systemd-system)
             (functionp arch-daemons-systemd-show-matching-fn))
        (seq-filter (lambda (item)
                      (or (string-suffix-p ":unavailable" (arch-daemons-item-id item))
                          (funcall arch-daemons-systemd-show-matching-fn
                                   (arch-daemons-item-name item))))
                    items)
      items)))

(defun arch-daemons--systemd-action (provider-sym action id)
  "Execute systemd ACTION symbol on unit ID for PROVIDER-SYM.
Uses `systemctl.el' D-Bus methods when active, or `systemctl' CLI."
  (let* ((unit (arch-daemons--id-target id))
         (manager (arch-daemons--systemd-manager provider-sym))
         (fn (alist-get action arch-daemons--systemctl-action-alist)))
    (if (and (arch-daemons--use-systemctl-el-p) fn (fboundp fn))
        (pcase action
          ((or 'restart 'reload-or-restart 'enable 'disable 'mask 'unmask)
           (funcall fn unit manager nil nil))
          (_
           (funcall fn unit manager nil)))
      (let ((prefix (if (eq provider-sym 'systemd-user)
                        '("systemctl" "--user")
                      '("sudo" "systemctl"))))
        (arch-daemons--run-command
         (append prefix (list (symbol-name action) unit)))))))

(defun arch-daemons--systemd-status (provider-sym id)
  "Show detailed status for systemd unit ID on PROVIDER-SYM."
  (let ((unit (arch-daemons--id-target id))
        (manager (arch-daemons--systemd-manager provider-sym)))
    (if (and (arch-daemons--use-systemctl-el-p)
             (or (featurep 'systemctl-status)
                 (require 'systemctl-status nil t))
             (fboundp 'systemctl-status))
        (systemctl-status unit manager)
      (unless (arch-daemons--executable-find "systemctl")
        (user-error "Systemctl executable not found"))
      (let* ((default-directory (arch--target-directory))
             (buf (get-buffer-create
                   (arch--buffer-name
                    (format "*systemctl (%s): %s*" manager unit))))
             (args (append (when (eq provider-sym 'systemd-user)
                             '("--user"))
                           (list "status" "-l" "--no-pager" "--" unit))))
        (with-current-buffer buf
          (special-mode)
          (let ((inhibit-read-only t))
            (erase-buffer)
            (apply #'process-file "systemctl" nil t nil args)
            (goto-char (point-min))))
        (pop-to-buffer buf)
        buf))))

(defun arch-daemons--systemd-inspect (provider-sym id)
  "Inspect systemd unit ID on PROVIDER-SYM.
Uses `systemctl-status' when `systemctl.el' is active, or journal logs."
  (if (and (arch-daemons--use-systemctl-el-p)
           (or (featurep 'systemctl-status)
               (require 'systemctl-status nil t))
           (fboundp 'systemctl-status))
      (systemctl-status (arch-daemons--id-target id)
                        (arch-daemons--systemd-manager provider-sym))
    (arch-daemons--show-journalctl
     (format (if (eq provider-sym 'systemd-user)
                 "--user-unit=%s"
               "--unit=%s")
             (arch-daemons--id-target id)))))

;;; Provider Implementations

;; 1. systemd-user
(defun arch-daemons-systemd-user-list ()
  "Fetch user systemd services, timers, and sockets."
  (arch-daemons--systemd-list 'systemd-user))

(defun arch-daemons-systemd-user-start (id)
  "Start user systemd unit ID."
  (arch-daemons--systemd-action 'systemd-user 'start id))

(defun arch-daemons-systemd-user-stop (id)
  "Stop user systemd unit ID."
  (arch-daemons--systemd-action 'systemd-user 'stop id))

(defun arch-daemons-systemd-user-restart (id)
  "Restart user systemd unit ID."
  (arch-daemons--systemd-action 'systemd-user 'restart id))

(defun arch-daemons-systemd-user-reload (id)
  "Reload user systemd unit ID."
  (arch-daemons--systemd-action 'systemd-user 'reload id))

(defun arch-daemons-systemd-user-reload-or-restart (id)
  "Reload or restart user systemd unit ID."
  (arch-daemons--systemd-action 'systemd-user 'reload-or-restart id))

(defun arch-daemons-systemd-user-enable (id)
  "Enable user systemd unit ID."
  (arch-daemons--systemd-action 'systemd-user 'enable id))

(defun arch-daemons-systemd-user-disable (id)
  "Disable user systemd unit ID."
  (arch-daemons--systemd-action 'systemd-user 'disable id))

(defun arch-daemons-systemd-user-mask (id)
  "Mask user systemd unit ID."
  (arch-daemons--systemd-action 'systemd-user 'mask id))

(defun arch-daemons-systemd-user-unmask (id)
  "Unmask user systemd unit ID."
  (arch-daemons--systemd-action 'systemd-user 'unmask id))

(defun arch-daemons-systemd-user-status (id)
  "Show detailed status for user systemd unit ID."
  (arch-daemons--systemd-status 'systemd-user id))

(defun arch-daemons-systemd-user-inspect (id)
  "Inspect user systemd unit ID."
  (arch-daemons--systemd-inspect 'systemd-user id))

(defun arch-daemons-systemd-user-logs (id)
  "View logs for user systemd unit ID."
  (arch-daemons--show-journalctl
   (format "--user-unit=%s" (arch-daemons--id-target id))))

;; 2. systemd-system
(defun arch-daemons-systemd-system-list ()
  "Fetch system systemd services filtered by inclusion predicate."
  (arch-daemons--systemd-list 'systemd-system))

(defun arch-daemons-systemd-system-start (id)
  "Start system systemd unit ID."
  (arch-daemons--systemd-action 'systemd-system 'start id))

(defun arch-daemons-systemd-system-stop (id)
  "Stop system systemd unit ID."
  (arch-daemons--systemd-action 'systemd-system 'stop id))

(defun arch-daemons-systemd-system-restart (id)
  "Restart system systemd unit ID."
  (arch-daemons--systemd-action 'systemd-system 'restart id))

(defun arch-daemons-systemd-system-reload (id)
  "Reload system systemd unit ID."
  (arch-daemons--systemd-action 'systemd-system 'reload id))

(defun arch-daemons-systemd-system-reload-or-restart (id)
  "Reload or restart system systemd unit ID."
  (arch-daemons--systemd-action 'systemd-system 'reload-or-restart id))

(defun arch-daemons-systemd-system-enable (id)
  "Enable system systemd unit ID."
  (arch-daemons--systemd-action 'systemd-system 'enable id))

(defun arch-daemons-systemd-system-disable (id)
  "Disable system systemd unit ID."
  (arch-daemons--systemd-action 'systemd-system 'disable id))

(defun arch-daemons-systemd-system-mask (id)
  "Mask system systemd unit ID."
  (arch-daemons--systemd-action 'systemd-system 'mask id))

(defun arch-daemons-systemd-system-unmask (id)
  "Unmask system systemd unit ID."
  (arch-daemons--systemd-action 'systemd-system 'unmask id))

(defun arch-daemons-systemd-system-status (id)
  "Show detailed status for system systemd unit ID."
  (arch-daemons--systemd-status 'systemd-system id))

(defun arch-daemons-systemd-system-inspect (id)
  "Inspect system systemd unit ID."
  (arch-daemons--systemd-inspect 'systemd-system id))

(defun arch-daemons-systemd-system-logs (id)
  "View logs for system systemd unit ID."
  (arch-daemons--show-journalctl
   (format "--unit=%s" (arch-daemons--id-target id))))

;; 3. sprite
(defun arch-daemons-sprite--make-item (sprite)
  "Construct an `arch-daemons-item' from SPRITE record."
  (let* ((name (cond
                ((and (fboundp 'sprite-p) (sprite-p sprite))
                 (sprite-name sprite))
                ((listp sprite)
                 (plist-get sprite :name))
                ((fboundp 'sprite-name)
                 (sprite-name sprite))
                (t (format "%s" sprite))))
         (running (ignore-errors (sprite--running-p name)))
         (status (if running 'active 'inactive))
         (start-time (when (and (fboundp 'sprite-start-time)
                                (or (not (fboundp 'sprite-p)) (sprite-p sprite)))
                       (sprite-start-time sprite)))
         (uptime (if (and start-time (fboundp 'sprite--format-uptime))
                     (sprite--format-uptime (float-time (time-since start-time)))
                   "unknown"))
         (details (format "running %s, uptime %s" (if running "yes" "no") uptime)))
    (arch-daemons-item--make
     :id (format "sprite:%s" name)
     :name name
     :provider 'sprite
     :status status
     :details details
     :config-status 'untracked
     :raw-data sprite)))

(defun arch-daemons-sprite-list ()
  "Fetch subordinate local Emacs daemons from `sprite.el'."
  (unless (file-remote-p (arch--target-directory))
    (let ((sprites (ignore-errors (sprite-resolve-list))))
      (mapcar #'arch-daemons-sprite--make-item sprites))))

(defun arch-daemons-sprite-stop (id)
  "Stop sprite daemon ID."
  (let ((name (arch-daemons--id-target id)))
    (when (fboundp 'sprite-stop)
      (sprite-stop name))))

(defun arch-daemons-sprite-restart (id)
  "Restart sprite daemon ID."
  (let ((name (arch-daemons--id-target id)))
    (when (fboundp 'sprite-restart)
      (sprite-restart name))))

(defun arch-daemons-sprite-logs (id)
  "View logs for sprite daemon ID."
  (let ((name (arch-daemons--id-target id)))
    (cond
     ((fboundp 'sprite-open-log)
      (sprite-open-log name))
     ((and (fboundp 'sprite--log-buffer-name)
           (get-buffer (sprite--log-buffer-name name)))
      (pop-to-buffer (sprite--log-buffer-name name)))
     (t (logx-echo "No log buffer available for sprite %s" name)))))

;; 4. docker
(defun arch-daemons-docker--parse-line (line)
  "Parse a single tab-separated docker output LINE into an `arch-daemons-item'."
  (let ((parts (split-string line "\t" t)))
    (when (>= (length parts) 3)
      (let* ((cid (nth 0 parts))
             (cname (nth 1 parts))
             (cstatus (nth 2 parts))
             (cports (or (nth 3 parts) ""))
             (status (if (string-prefix-p "Up" cstatus) 'active 'inactive))
             (details (format "%s %s" cstatus
                              (if (string-empty-p cports) ""
                                (concat "ports " cports)))))
        (arch-daemons-item--make
         :id (format "docker:%s" cname)
         :name cname
         :provider 'docker
         :status status
         :details details
         :config-status 'untracked
         :raw-data (list :id cid :name cname :status cstatus :ports cports))))))

(defun arch-daemons-docker-list ()
  "Fetch Docker containers via CLI in the active host context."
  (cond
   ((not (arch-daemons--executable-find "docker"))
    (list (arch-daemons-item--make
           :id "docker:unavailable"
           :name "docker"
           :provider 'docker
           :status 'inactive
           :details "docker executable not found"
           :config-status 'untracked)))
   (t
    (condition-case err
        (let* ((cmd '("docker" "container" "ls" "-a"
                      "--format" "{{.ID}}\t{{.Names}}\t{{.Status}}\t{{.Ports}}"))
               (output (arch-daemons--run-command cmd)))
          (delq nil (mapcar #'arch-daemons-docker--parse-line
                            (split-string output "\n" t))))
      (error
       (list (arch-daemons-item--make
              :id "docker:inactive"
              :name "docker"
              :provider 'docker
              :status 'inactive
              :details (format "Docker daemon inactive (%s)"
                               (error-message-string err))
              :config-status 'untracked)))))))

(defun arch-daemons-docker-start (id)
  "Start docker container ID."
  (arch-daemons--run-command
   (list "docker" "start" (arch-daemons--id-target id))))

(defun arch-daemons-docker-stop (id)
  "Stop docker container ID."
  (arch-daemons--run-command
   (list "docker" "stop" (arch-daemons--id-target id))))

(defun arch-daemons-docker-restart (id)
  "Restart docker container ID."
  (arch-daemons--run-command
   (list "docker" "restart" (arch-daemons--id-target id))))

(defun arch-daemons-docker-logs (id)
  "View logs for docker container ID."
  (let* ((cname (arch-daemons--id-target id))
         (default-directory (arch--target-directory))
         (buf (get-buffer-create
               (arch--buffer-name (format "*docker-logs:%s*" cname)))))
    (with-current-buffer buf
      (compilation-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (process-file "docker" nil t nil "logs" "--tail" "200" cname)))
    (pop-to-buffer buf)
    buf))

;; 5. ollama
(defun arch-daemons-ollama--model-to-item (m)
  "Convert an Ollama model plist M to an `arch-daemons-item'."
  (let* ((name (or (plist-get m :name) (plist-get m :model)))
         (size (or (plist-get m :size) 0))
         (vram (or (plist-get m :size_vram) 0))
         (vram-mb (/ vram (* 1024 1024)))
         (details (format "VRAM %dMB size %dMB" vram-mb (/ size (* 1024 1024)))))
    (arch-daemons-item--make
     :id (format "ollama:%s" name)
     :name name
     :provider 'ollama
     :status 'active
     :details details
     :config-status 'untracked
     :raw-data m)))

(defun arch-daemons-ollama--fallback-item (id details)
  "Create a fallback `arch-daemons-item' for Ollama with ID and DETAILS."
  (list (arch-daemons-item--make
         :id id
         :name "ollama"
         :provider 'ollama
         :status 'inactive
         :details details
         :config-status 'untracked)))

(defun arch-daemons-ollama-list ()
  "Fetch active Ollama models via HTTP API (`/api/ps')."
  (let ((url (concat arch-daemons-ollama-host "/api/ps"))
        (url-request-method "GET")
        (url-show-status nil)
        (buf nil))
    (condition-case nil
        (unwind-protect
            (progn
              (setq buf (url-retrieve-synchronously url t t arch-daemons-ollama-timeout))
              (unless buf
                (error "Failed to retrieve Ollama URL"))
              (with-current-buffer buf
                (goto-char (point-min))
                (unless (re-search-forward "\n\n" nil t)
                  (error "No HTTP response body found"))
                (let* ((json-object-type 'plist)
                       (json-array-type 'list)
                       (data (json-read))
                       (models (plist-get data :models)))
                  (if models
                      (mapcar #'arch-daemons-ollama--model-to-item models)
                    (arch-daemons-ollama--fallback-item
                     "ollama:idle"
                     "Ollama server running (no models loaded in VRAM)")))))
          (when (buffer-live-p buf)
            (kill-buffer buf)))
      (error
       (arch-daemons-ollama--fallback-item
        "ollama:inactive"
        "Ollama server inactive")))))

(defun arch-daemons-ollama-logs (_id)
  "View logs for Ollama daemon."
  (arch-daemons-systemd-system-logs "systemd-system:ollama.service"))

;;;###autoload
(defun arch-daemons-register-default-providers ()
  "Register standard built-in providers in `arch-daemons-providers'."
  (interactive)
  (arch-daemons-register-provider
   (arch-daemons-provider--make
    :name 'systemd-user
    :label "systemd-user"
    :list-fn #'arch-daemons-systemd-user-list
    :start-fn #'arch-daemons-systemd-user-start
    :stop-fn #'arch-daemons-systemd-user-stop
    :restart-fn #'arch-daemons-systemd-user-restart
    :enable-fn #'arch-daemons-systemd-user-enable
    :disable-fn #'arch-daemons-systemd-user-disable
    :logs-fn #'arch-daemons-systemd-user-logs
    :inspect-fn #'arch-daemons-systemd-user-inspect
    :reload-fn #'arch-daemons-systemd-user-reload
    :reload-or-restart-fn #'arch-daemons-systemd-user-reload-or-restart
    :mask-fn #'arch-daemons-systemd-user-mask
    :unmask-fn #'arch-daemons-systemd-user-unmask
    :status-fn #'arch-daemons-systemd-user-status))
  (arch-daemons-register-provider
   (arch-daemons-provider--make
    :name 'systemd-system
    :label "systemd-system"
    :list-fn #'arch-daemons-systemd-system-list
    :start-fn #'arch-daemons-systemd-system-start
    :stop-fn #'arch-daemons-systemd-system-stop
    :restart-fn #'arch-daemons-systemd-system-restart
    :enable-fn #'arch-daemons-systemd-system-enable
    :disable-fn #'arch-daemons-systemd-system-disable
    :logs-fn #'arch-daemons-systemd-system-logs
    :inspect-fn #'arch-daemons-systemd-system-inspect
    :reload-fn #'arch-daemons-systemd-system-reload
    :reload-or-restart-fn #'arch-daemons-systemd-system-reload-or-restart
    :mask-fn #'arch-daemons-systemd-system-mask
    :unmask-fn #'arch-daemons-systemd-system-unmask
    :status-fn #'arch-daemons-systemd-system-status))
  (arch-daemons-register-provider
   (arch-daemons-provider--make
    :name 'sprite
    :label "sprite"
    :list-fn #'arch-daemons-sprite-list
    :start-fn #'ignore
    :stop-fn #'arch-daemons-sprite-stop
    :restart-fn #'arch-daemons-sprite-restart
    :enable-fn #'ignore
    :disable-fn #'ignore
    :logs-fn #'arch-daemons-sprite-logs
    :inspect-fn #'arch-daemons-sprite-logs))
  (arch-daemons-register-provider
   (arch-daemons-provider--make
    :name 'docker
    :label "docker"
    :list-fn #'arch-daemons-docker-list
    :start-fn #'arch-daemons-docker-start
    :stop-fn #'arch-daemons-docker-stop
    :restart-fn #'arch-daemons-docker-restart
    :enable-fn #'ignore
    :disable-fn #'ignore
    :logs-fn #'arch-daemons-docker-logs
    :inspect-fn #'arch-daemons-docker-logs))
  (arch-daemons-register-provider
   (arch-daemons-provider--make
    :name 'ollama
    :label "ollama"
    :list-fn #'arch-daemons-ollama-list
    :start-fn #'ignore
    :stop-fn #'ignore
    :restart-fn #'ignore
    :enable-fn #'ignore
    :disable-fn #'ignore
    :logs-fn #'arch-daemons-ollama-logs
    :inspect-fn #'arch-daemons-ollama-logs)))

;;; Daemon Restart Detection

(defun arch-daemons--parse-checkservices (output)
  "Parse `checkservices' OUTPUT into daemon restart plists."
  (let ((results nil)
        (seen (make-hash-table :test #'equal)))
    (dolist (raw (split-string (or output "") "\n" t))
      (let ((line (string-trim raw)))
        (when (string-match
               "\\([a-zA-Z0-9_.@-]+\\.\\(?:service\\|socket\\|timer\\)\\)"
               line)
          (let* ((unit (match-string 1 line))
                 (provider (if (string-match-p "\\buser\\b\\|--user" line)
                               'systemd-user
                             'systemd-system))
                 (id (format "%s:%s" provider unit)))
            (unless (map-elt seen id)
              (setf (map-elt seen id) t)
              (push (list :id id
                          :name unit
                          :unit unit
                          :provider provider
                          :reason "checkservices: process holds deleted files")
                    results))))))
    (nreverse results)))

(defun arch-daemons--parse-needrestart (output)
  "Parse `needrestart -b' batch OUTPUT into daemon restart plists."
  (let ((results nil)
        (seen (make-hash-table :test #'equal)))
    (dolist (raw (split-string (or output "") "\n" t))
      (let ((line (string-trim raw)))
        (cond
         ((string-match "^NEEDRESTART-SVC:[ \t]*\\(.+\\)$" line)
          (let* ((unit (string-trim (match-string 1 line)))
                 (id (format "systemd-system:%s" unit)))
            (unless (map-elt seen id)
              (setf (map-elt seen id) t)
              (push (list :id id
                          :name unit
                          :unit unit
                          :provider 'systemd-system
                          :reason "needrestart: outdated libraries/binaries")
                    results))))
         ((string-match "^NEEDRESTART-USVC:[ \t]*\\(.+\\)$" line)
          (let* ((unit (string-trim (match-string 1 line)))
                 (id (format "systemd-user:%s" unit)))
            (unless (map-elt seen id)
              (setf (map-elt seen id) t)
              (push (list :id id
                          :name unit
                          :unit unit
                          :provider 'systemd-user
                          :reason "needrestart: outdated user unit libraries")
                    results)))))))
    (nreverse results)))

(defun arch-daemons--extract-exec-paths (exec-str)
  "Extract binary path tokens from systemd `ExecStart=' value EXEC-STR."
  (let ((paths nil))
    (when (stringp exec-str)
      (dolist (tok (split-string exec-str "[ ;{}]+" t))
        (when (string-match "path=\\(/[^ \t;]+\\)" tok)
          (push (match-string 1 tok) paths))
        (when (string-prefix-p "/" tok)
          (push tok paths))))
    (delete-dups (nreverse paths))))

(defun arch-daemons--parse-systemctl-show (output provider-sym)
  "Parse `systemctl show' OUTPUT for PROVIDER-SYM into unit spec plists."
  (let ((specs nil))
    (dolist (stanza (split-string (or output "") "\n\n+" t))
      (let ((unit nil)
            (fragment nil)
            (exec-paths nil))
        (dolist (line (split-string stanza "\n" t))
          (cond
           ((string-prefix-p "Id=" line)
            (setq unit (substring line 3)))
           ((string-prefix-p "FragmentPath=" line)
            (setq fragment (substring line (length "FragmentPath="))))
           ((string-prefix-p "ExecStart=" line)
            (setq exec-paths
                  (append exec-paths
                          (arch-daemons--extract-exec-paths
                           (substring line (length "ExecStart="))))))))
        (when (and unit (not (string-empty-p unit)))
          (push (list :unit unit
                      :provider provider-sym
                      :fragment-path (unless (string-empty-p (or fragment ""))
                                       fragment)
                      :exec-paths (delete-dups exec-paths))
                specs))))
    (nreverse specs)))

(defun arch-daemons--systemctl-active-unit-specs (provider-sym)
  "Query active service specs for PROVIDER-SYM via `systemctl.el' and D-Bus."
  (let* ((manager (arch-daemons--systemd-manager provider-sym))
         (bus (systemctl--bus-for-manager manager))
         (units (systemctl--list-units manager '("*.service")))
         (specs nil))
    (dolist (u units)
      (when (string-equal (alist-get 'active-state u) "active")
        (let* ((unit (alist-get 'unit u))
               (path (alist-get 'dbus-path u))
               (fragment (when path
                           (ignore-errors
                             (dbus-get-property
                              bus "org.freedesktop.systemd1" path
                              "org.freedesktop.systemd1.Unit" "FragmentPath"))))
               (exec-raw (when path
                           (ignore-errors
                             (dbus-get-property
                              bus "org.freedesktop.systemd1" path
                              "org.freedesktop.systemd1.Service" "ExecStart"))))
               (exec-paths (delq nil
                                 (delete-dups
                                  (mapcar (lambda (entry)
                                            (when (and (listp entry)
                                                       (stringp (car entry)))
                                              (car entry)))
                                          exec-raw)))))
          (push (list :unit unit
                      :provider provider-sym
                      :fragment-path (unless (string-empty-p (or fragment ""))
                                       fragment)
                      :exec-paths exec-paths)
                specs))))
    (nreverse specs)))

(defun arch-daemons--systemd-active-unit-specs-cli (provider-sym)
  "Query active service `FragmentPath' and `ExecStart' via CLI for PROVIDER-SYM."
  (when (arch-daemons--executable-find "systemctl")
    (let* ((base (if (eq provider-sym 'systemd-user)
                     '("systemctl" "--user")
                   '("systemctl")))
           (list-out (arch-daemons--run-command
                      (append base '("list-units" "--type=service"
                                     "--state=active" "--no-legend" "--no-pager"))))
           (units (delq nil
                        (mapcar (lambda (line)
                                  (let ((s (string-trim line)))
                                    (when (string-prefix-p "●" s)
                                      (setq s (string-trim (substring s 1))))
                                    (car (split-string s "[ \t]+" t))))
                                (split-string list-out "\n" t)))))
      (when units
        (arch-daemons--parse-systemctl-show
         (arch-daemons--run-command
          (append base '("show" "--property=Id,FragmentPath,ExecStart") units))
         provider-sym)))))

(defun arch-daemons--systemd-active-unit-specs (provider-sym)
  "Query active systemd unit `FragmentPath' and `ExecStart' for PROVIDER-SYM."
  (if (arch-daemons--use-systemctl-el-p)
      (condition-case nil
          (arch-daemons--systemctl-active-unit-specs provider-sym)
        (dbus-error
         (when (eq arch-daemons-systemd-backend 'auto)
           (arch-daemons--systemd-active-unit-specs-cli provider-sym))))
    (arch-daemons--systemd-active-unit-specs-cli provider-sym)))

(defun arch-daemons--match-files-against-units (pkg-files-alist unit-specs)
  "Match PKG-FILES-ALIST `((pkg . files) ...)' against active UNIT-SPECS."
  (let ((results nil)
        (seen (make-hash-table :test #'equal)))
    (dolist (spec unit-specs)
      (let* ((unit (plist-get spec :unit))
             (provider (plist-get spec :provider))
             (fragment (plist-get spec :fragment-path))
             (exec-paths (plist-get spec :exec-paths))
             (id (format "%s:%s" provider unit)))
        (catch 'matched
          (dolist (entry pkg-files-alist)
            (let ((pkg (car entry))
                  (files (cdr entry)))
              (when-let* ((hit
                           (seq-find
                            (lambda (fpath)
                              (or (and fragment (string-equal fpath fragment))
                                  (member fpath exec-paths)
                                  (string-match-p
                                   (format "/systemd/\\(?:system\\|user\\)/%s\\'"
                                           (regexp-quote unit))
                                   fpath)))
                            files)))
                (unless (map-elt seen id)
                  (setf (map-elt seen id) t)
                  (push (list :id id
                              :name unit
                              :unit unit
                              :provider provider
                              :package pkg
                              :reason (format "updated package %s owns %s" pkg hit))
                        results))
                (throw 'matched t)))))))
    (nreverse results)))

(defun arch-daemons--pacman-files-for-pkgs (pkgs)
  "Return `((pkg . files) ...)' alist via `pacman -Ql' for PKGS."
  (when pkgs
    (let ((output (arch-daemons--run-command (cons "pacman" (cons "-Ql" pkgs))))
          (table (make-hash-table :test #'equal)))
      (dolist (line (split-string output "\n" t))
        (when (string-match "^\\([^ \t]+\\)[ \t]+\\(/.*\\)$" line)
          (let ((pkg (match-string 1 line))
                (path (match-string 2 line)))
            (unless (string-suffix-p "/" path)
              (push path (map-elt table pkg))))))
      (let ((alist nil))
        (dolist (pkg pkgs)
          (when-let* ((files (map-elt table pkg)))
            (push (cons pkg (nreverse files)) alist)))
        (nreverse alist)))))

(defun arch-daemons--debian-files-for-pkgs (pkgs)
  "Return `((pkg . files) ...)' alist via `dpkg-query -L' for PKGS."
  (let ((alist nil))
    (dolist (pkg pkgs)
      (let* ((out (arch-daemons--run-command (list "dpkg-query" "-L" pkg)))
             (files (seq-filter (lambda (p)
                                  (and (string-prefix-p "/" p)
                                       (not (string-suffix-p "/" p))))
                                (split-string out "\n" t))))
        (when files
          (push (cons pkg files) alist))))
    (nreverse alist)))

;;;###autoload
(defun arch-daemons-pacman-restarts (&optional upgraded-pkgs)
  "Detect daemons needing restart after Arch package upgrades.
Prefers `checkservices', then `needrestart -b', and finally matches
`pacman -Ql' file paths of UPGRADED-PKGS against active systemd units."
  (cond
   ((arch-daemons--executable-find "checkservices")
    (arch-daemons--parse-checkservices
     (arch-daemons--run-command '("checkservices"))))
   ((arch-daemons--executable-find "needrestart")
    (arch-daemons--parse-needrestart
     (arch-daemons--run-command '("needrestart" "-b"))))
   (upgraded-pkgs
    (let ((pkg-files (arch-daemons--pacman-files-for-pkgs upgraded-pkgs))
          (unit-specs (append (arch-daemons--systemd-active-unit-specs 'systemd-system)
                              (arch-daemons--systemd-active-unit-specs 'systemd-user))))
      (arch-daemons--match-files-against-units pkg-files unit-specs)))
   (t nil)))

;;;###autoload
(defun arch-daemons-debian-restarts (&optional upgraded-pkgs)
  "Detect daemons needing restart after Debian/apt upgrades.
Prefers `needrestart -b', falling back to matching `dpkg-query -L'
file paths of UPGRADED-PKGS against active systemd units."
  (cond
   ((arch-daemons--executable-find "needrestart")
    (arch-daemons--parse-needrestart
     (arch-daemons--run-command '("needrestart" "-b"))))
   (upgraded-pkgs
    (let ((pkg-files (arch-daemons--debian-files-for-pkgs upgraded-pkgs))
          (unit-specs (append (arch-daemons--systemd-active-unit-specs 'systemd-system)
                              (arch-daemons--systemd-active-unit-specs 'systemd-user))))
      (arch-daemons--match-files-against-units pkg-files unit-specs)))
   (t nil)))

;;;###autoload
(defun arch-daemons-detect-restarts (&optional upgraded-pkgs)
  "Detect daemons needing restart using the current `arch' backend.
UPGRADED-PKGS is an optional list of recently upgraded package names."
  (let* ((backend (arch--default-backend))
         (fn (and backend (arch-backend-daemon-restarts-fn backend))))
    (when fn
      (mapcar
       (lambda (entry)
         (let* ((unit (or (plist-get entry :unit) (plist-get entry :name)))
                (provider (or (plist-get entry :provider) 'systemd-system))
                (id (or (plist-get entry :id)
                        (format "%s:%s" provider unit))))
           (list :id id
                 :name unit
                 :unit unit
                 :provider provider
                 :package (plist-get entry :package)
                 :reason (or (plist-get entry :reason) "restart required"))))
       (funcall fn upgraded-pkgs)))))

;;; Data Fetching & Aggregation

(defun arch-daemons--annotate-restarts (items &optional restart-map)
  "Apply restart-needed markers from RESTART-MAP onto ITEMS."
  (let ((table (or restart-map arch-daemons--restart-map)))
    (when (hash-table-p table)
      (dolist (item items)
        (when-let* ((info (map-elt table (arch-daemons-item-id item))))
          (setf (arch-daemons-item-needs-restart-p item) t)
          (setf (arch-daemons-item-restart-reason item)
                (plist-get info :reason))
          (setf (arch-daemons-item-restart-package item)
                (plist-get info :package))))))
  items)

(defun arch-daemons-fetch-all (&optional restart-map)
  "Gather `arch-daemons-item' structs from `arch-daemons-enabled-providers'.
Annotates items with `arch-daemons-config' and optional RESTART-MAP."
  (let ((item-groups nil))
    (dolist (provider-sym arch-daemons-enabled-providers)
      (when-let* ((provider (arch-daemons-get-provider provider-sym))
                  (fn (arch-daemons-provider-list-fn provider)))
        (condition-case err
            (push (funcall fn) item-groups)
          (error
           (logx-error :cat 'arch.daemons
                       :msg (format "arch-daemons: error fetching %s: %s"
                                    provider-sym (error-message-string err)))))))
    (let ((all-items (apply #'append (nreverse item-groups))))
      (arch-daemons-config-annotate-entries all-items)
      (arch-daemons--annotate-restarts all-items restart-map))))

;;; Filtering & Narrowing

(defun arch-daemons--item-visible-p (item)
  "Return non-nil if ITEM should be visible under current filters."
  (let ((provider (arch-daemons-item-provider item))
        (status (arch-daemons-item-status item)))
    (and (or (not arch-daemons--only-needs-restart)
             (arch-daemons-item-needs-restart-p item))
         (not (or (memq provider arch-daemons-hidden-providers)
                  (memq status arch-daemons-hidden-states)
                  (and (memq status '(active running))
                       (memq 'active arch-daemons-hidden-states))
                  (and (memq status '(inactive stopped))
                       (memq 'inactive arch-daemons-hidden-states)))))))

(defun arch-daemons-toggle-provider-filter (provider)
  "Toggle visibility of daemons from PROVIDER."
  (interactive
   (let ((providers (delete-dups
                     (append arch-daemons-enabled-providers
                             (hash-table-keys arch-daemons-providers)))))
     (list (intern (completing-read "Toggle provider: "
                                    (mapcar #'symbol-name providers)
                                    nil t)))))
  (setq arch-daemons-hidden-providers
        (if (memq provider arch-daemons-hidden-providers)
            (delq provider arch-daemons-hidden-providers)
          (cons provider arch-daemons-hidden-providers)))
  (arch-daemons-refresh))

(defun arch-daemons-toggle-state-filter (state)
  "Toggle visibility of daemons with STATE (`active', `inactive', `failed')."
  (interactive
   (list (intern (completing-read "Toggle state: "
                                  '("active" "inactive" "failed")
                                  nil t))))
  (setq arch-daemons-hidden-states
        (if (memq state arch-daemons-hidden-states)
            (delq state arch-daemons-hidden-states)
          (cons state arch-daemons-hidden-states)))
  (arch-daemons-refresh))

(defun arch-daemons-filter-toggle-needs-restart ()
  "Toggle filtering to only daemons marked as needing restart."
  (interactive)
  (setq arch-daemons--only-needs-restart
        (not arch-daemons--only-needs-restart))
  (arch-daemons-refresh))

(defun arch-daemons-filter-reset ()
  "Reset all filters and display all daemons."
  (interactive)
  (setq arch-daemons-hidden-providers nil
        arch-daemons-hidden-states nil
        arch-daemons--only-needs-restart nil)
  (arch-daemons-refresh)
  (logx-echo "arch-daemons: all filters cleared"))

(defun arch-daemons-filter-toggle-systemd-user ()
  "Toggle visibility of systemd-user daemons."
  (interactive)
  (arch-daemons-toggle-provider-filter 'systemd-user))

(defun arch-daemons-filter-toggle-systemd-system ()
  "Toggle visibility of systemd-system daemons."
  (interactive)
  (arch-daemons-toggle-provider-filter 'systemd-system))

(defun arch-daemons-filter-toggle-sprite ()
  "Toggle visibility of sprite daemons."
  (interactive)
  (arch-daemons-toggle-provider-filter 'sprite))

(defun arch-daemons-filter-toggle-docker ()
  "Toggle visibility of docker daemons."
  (interactive)
  (arch-daemons-toggle-provider-filter 'docker))

(defun arch-daemons-filter-toggle-ollama ()
  "Toggle visibility of ollama daemons."
  (interactive)
  (arch-daemons-toggle-provider-filter 'ollama))

(defun arch-daemons-filter-toggle-active ()
  "Toggle visibility of active/running daemons."
  (interactive)
  (arch-daemons-toggle-state-filter 'active))

(defun arch-daemons-filter-toggle-inactive ()
  "Toggle visibility of inactive/stopped daemons."
  (interactive)
  (arch-daemons-toggle-state-filter 'inactive))

(defun arch-daemons-filter-toggle-failed ()
  "Toggle visibility of failed daemons."
  (interactive)
  (arch-daemons-toggle-state-filter 'failed))

;;; Tabulated List Rendering

(defun arch-daemons--format-status (status)
  "Format STATUS symbol/string into propertized text."
  (let ((str (if (symbolp status) (symbol-name status) (format "%s" status))))
    (pcase status
      ((or 'active 'running) (propertize str 'face 'arch-daemons-face-active))
      ('failed (propertize str 'face 'arch-daemons-face-failed))
      (_ (propertize str 'face 'arch-daemons-face-inactive)))))

(defun arch-daemons--format-config-status (item)
  "Format ITEM configuration status and restart-required badge."
  (let* ((cs (arch-daemons-item-config-status item))
         (expected (arch-daemons-item-expected-status item))
         (base (pcase cs
                 ('match (propertize "MATCH" 'face 'arch-daemons-face-match))
                 ('desync (propertize (format "DESYNC (exp %s)" (or expected "active"))
                                      'face 'arch-daemons-face-desync))
                 (_ (propertize "UNTRACKED" 'face 'arch-daemons-face-untracked)))))
    (if (arch-daemons-item-needs-restart-p item)
        (concat base " " (propertize "[RESTART]" 'face 'arch-daemons-face-desync))
      base)))

(defun arch-daemons--format-details (item)
  "Format Details column string for ITEM."
  (let ((base (or (arch-daemons-item-details item) "")))
    (if-let* ((reason (and (arch-daemons-item-needs-restart-p item)
                           (arch-daemons-item-restart-reason item))))
        (if (string-empty-p base)
            reason
          (format "%s — %s" reason base))
      base)))

(defun arch-daemons--build-entry (item)
  "Convert `arch-daemons-item' ITEM into a `tabulated-list' entry."
  (list item
        (vector
         (propertize (arch-daemons-item-name item) 'face 'arch-daemons-face-name)
         (propertize (symbol-name (arch-daemons-item-provider item))
                     'face 'arch-daemons-face-provider)
         (arch-daemons--format-status (arch-daemons-item-status item))
         (arch-daemons--format-details item)
         (arch-daemons--format-config-status item))))

;;; hitl-plan Domain Integration

(defun arch-daemons--plan-target-id (target)
  "Extract daemon ID string from TARGET (`id' string or plist)."
  (if (stringp target) target (plist-get target :id)))

(defun arch-daemons--format-plan-target (target)
  "Format TARGET plist or ID string for display in `hitl-plan' UI."
  (let ((id (arch-daemons--plan-target-id target))
        (reason (and (plistp target) (plist-get target :reason))))
    (if reason
        (format "%s (%s)" id reason)
      id)))

(defun arch-daemons--apply-restart-step ()
  "Apply the current `restart-daemon' `hitl-plan' step asynchronously."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (step-id (hitl-plan-step-id step))
         (target hitl-plan-current-target)
         (id (arch-daemons--plan-target-id target))
         (provider-sym (if (and (plistp target) (plist-get target :provider))
                           (plist-get target :provider)
                         (when-let* ((pos (string-search ":" id)))
                           (intern (substring id 0 pos)))))
         (unit (arch-daemons--id-target id)))
    (run-at-time
     0 nil
     (lambda ()
       (condition-case err
           (let ((provider (arch-daemons-get-provider provider-sym)))
             (if-let* ((fn (and provider
                                (arch-daemons-provider-restart-fn provider))))
                 (progn
                   (funcall fn id)
                   (hitl-plan-complete-step
                    plan step-id 'done
                    (format "restarted %s (%s)" unit provider-sym)
                    (list :id id :unit unit :provider provider-sym)))
               (hitl-plan-complete-step
                plan step-id 'failed
                (format "no restart handler for %s" provider-sym))))
         (error
          (hitl-plan-complete-step
           plan step-id 'failed
           (error-message-string err))))))
    (hitl-plan-async (format "restarting %s" unit))))

(hitl-plan-register-domain
 'arch-daemons
 :label "Arch Daemons"
 :async-p t
 :yield-delay 0.005
 :concurrency 1
 :resolve-target #'identity
 :format-target #'arch-daemons--format-plan-target
 :cancel-step #'ignore
 :visit-target (lambda (_op _target) (arch-daemons)))

(hitl-plan-register-op
 'arch-daemons 'restart-daemon
 :key ?r
 :label "Restart daemon"
 :describe (lambda ()
             (if (and (boundp 'hitl-plan-current-target)
                      hitl-plan-current-target)
                 (format "Restart %s"
                         (arch-daemons--format-plan-target
                          hitl-plan-current-target))
               "restart-daemon"))
 :apply #'arch-daemons--apply-restart-step)

;;; Tabulated List Mode & Keymaps

(defvar arch-daemons-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'arch-daemons-inspect)
    (define-key map (kbd "l")   #'arch-daemons-view-logs)
    (define-key map (kbd "S")   #'arch-daemons-status)
    (define-key map (kbd "s")   #'arch-daemons-start)
    (define-key map (kbd "k")   #'arch-daemons-stop)
    (define-key map (kbd "r")   #'arch-daemons-restart)
    (define-key map (kbd "L")   #'arch-daemons-reload)
    (define-key map (kbd "O")   #'arch-daemons-reload-or-restart)
    (define-key map (kbd "e")   #'arch-daemons-enable)
    (define-key map (kbd "d")   #'arch-daemons-disable)
    (define-key map (kbd "M")   #'arch-daemons-mask)
    (define-key map (kbd "U")   #'arch-daemons-unmask)
    (define-key map (kbd "D")   #'arch-daemons-daemon-reload)
    (define-key map (kbd "R")   #'arch-daemons-check-restarts)
    (define-key map (kbd "A")   #'arch-daemons-restart-affected)
    (define-key map (kbd "f")   #'arch-daemons-filter-menu)
    (define-key map (kbd "/")   #'arch-daemons-filter-menu)
    (define-key map (kbd "v")   #'arch-daemons-verify-config)
    (define-key map (kbd "g")   #'arch-daemons-refresh)
    (define-key map (kbd "q")   #'quit-window)
    (define-key map (kbd "?")   #'arch-daemons-dispatch)
    (define-key map (kbd "m")   #'arch-daemons-dispatch)
    map)
  "Keymap for `arch-daemons-mode'.")

(define-derived-mode arch-daemons-mode tabulated-list-mode "arch-daemons"
  "Major mode for displaying system services and background daemons.

\\{arch-daemons-mode-map}"
  (when (= (hash-table-count arch-daemons-providers) 0)
    (arch-daemons-register-default-providers))
  (setq-local arch-daemons-hidden-providers
              (copy-sequence arch-daemons-hidden-providers))
  (setq-local arch-daemons-hidden-states
              (copy-sequence arch-daemons-hidden-states))
  (setq-local arch-daemons--restart-map nil)
  (setq-local arch-daemons--only-needs-restart nil)
  (setq tabulated-list-format
        [("Name" 30 t)
         ("Provider" 15 t)
         ("Status" 12 t)
         ("Details" 35 t)
         ("Config" 25 t)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key '("Name" . nil))
  (tabulated-list-init-header))

;;; Interactive Actions

(defun arch-daemons--item-at-point ()
  "Return `arch-daemons-item' at point or signal `user-error'."
  (or (tabulated-list-get-id)
      (user-error "No daemon item at point")))

(defun arch-daemons-refresh ()
  "Refresh the daemons dashboard buffer."
  (interactive)
  (let* ((items (arch-daemons-fetch-all arch-daemons--restart-map))
         (filtered (seq-filter #'arch-daemons--item-visible-p items)))
    (setq tabulated-list-entries (mapcar #'arch-daemons--build-entry filtered))
    (tabulated-list-print t)
    (let ((hidden-info nil))
      (when arch-daemons--only-needs-restart
        (push "needs-restart only" hidden-info))
      (when arch-daemons-hidden-providers
        (push (format "providers hidden: %s"
                      (mapconcat #'symbol-name arch-daemons-hidden-providers ","))
              hidden-info))
      (when arch-daemons-hidden-states
        (push (format "states hidden: %s"
                      (mapconcat #'symbol-name arch-daemons-hidden-states ","))
              hidden-info))
      (if hidden-info
          (logx-echo "arch-daemons: %d items shown (%d hidden: %s)"
                     (length filtered)
                     (- (length items) (length filtered))
                     (string-join (nreverse hidden-info) "; "))
        (logx-echo "arch-daemons: %d items" (length items))))))

;;;###autoload
(defun arch-daemons-check-restarts (&optional upgraded-pkgs)
  "Detect daemons needing restart for `arch-host' and refresh dashboard.
UPGRADED-PKGS is an optional list of recently upgraded package names."
  (interactive)
  (let ((restarts (arch-daemons-detect-restarts upgraded-pkgs))
        (table (make-hash-table :test #'equal)))
    (dolist (entry restarts)
      (setf (map-elt table (plist-get entry :id)) entry))
    (setq arch-daemons--restart-map table)
    (when (derived-mode-p 'arch-daemons-mode)
      (arch-daemons-refresh))
    (logx-info :cat 'arch.daemons :echo t
               :msg (format "arch-daemons: %d daemon(s) flagged for restart" (length restarts)))
    restarts))

;;;###autoload
(defun arch-daemons-restart-affected (&optional targets execute)
  "Create a `hitl-plan' to restart daemons needing restart.
TARGETS overrides the detected restart targets.  When EXECUTE is
non-nil, start async execution immediately; otherwise open review."
  (interactive)
  (let* ((items (or targets
                    (when (hash-table-p arch-daemons--restart-map)
                      (let ((vals nil))
                        (map-do (lambda (_k v) (push v vals))
                                arch-daemons--restart-map)
                        (nreverse vals)))
                    (arch-daemons-detect-restarts))))
    (unless items
      (user-error "No daemons currently flagged for restart"))
    (let ((plan (hitl-plan-create
                 :domain 'arch-daemons
                 :ops '(restart-daemon)
                 :targets items
                 :execution 'steps
                 :description (format "Restart %d affected daemon(s)"
                                      (length items)))))
      (if execute
          (hitl-plan-execute-async plan)
        (hitl-plan-review plan))
      plan)))

(defun arch-daemons--execute-action (action-name accessor-fn message-fmt)
  "Execute ACTION-NAME on daemon item at point using ACCESSOR-FN.
MESSAGE-FMT is the format string for the status message."
  (let* ((item (arch-daemons--item-at-point))
         (provider (arch-daemons-get-provider (arch-daemons-item-provider item))))
    (if-let* ((fn (and provider (funcall accessor-fn provider))))
        (progn
          (funcall fn (arch-daemons-item-id item))
          (logx-info :cat 'arch.daemons :echo t
                     :msg (format message-fmt
                                  (arch-daemons-item-name item)
                                  (arch-daemons-item-provider item)))
          (arch-daemons-refresh))
      (logx-warn :cat 'arch.daemons :echo t
                 :msg (format "Action '%s' not supported for provider %s"
                              action-name (arch-daemons-item-provider item))))))

(defun arch-daemons-start ()
  "Start the daemon at point."
  (interactive)
  (arch-daemons--execute-action
   "start" #'arch-daemons-provider-start-fn "Started %s (%s)"))

(defun arch-daemons-stop ()
  "Stop the daemon at point."
  (interactive)
  (arch-daemons--execute-action
   "stop" #'arch-daemons-provider-stop-fn "Stopped %s (%s)"))

(defun arch-daemons-restart ()
  "Restart the daemon at point."
  (interactive)
  (arch-daemons--execute-action
   "restart" #'arch-daemons-provider-restart-fn "Restarted %s (%s)"))

(defun arch-daemons-enable ()
  "Enable the daemon at point."
  (interactive)
  (arch-daemons--execute-action
   "enable" #'arch-daemons-provider-enable-fn "Enabled %s (%s)"))

(defun arch-daemons-disable ()
  "Disable the daemon at point."
  (interactive)
  (arch-daemons--execute-action
   "disable" #'arch-daemons-provider-disable-fn "Disabled %s (%s)"))

(defun arch-daemons-reload ()
  "Reload configuration for the daemon at point."
  (interactive)
  (arch-daemons--execute-action
   "reload" #'arch-daemons-provider-reload-fn "Reloaded %s (%s)"))

(defun arch-daemons-reload-or-restart ()
  "Reload or restart the daemon at point."
  (interactive)
  (arch-daemons--execute-action
   "reload-or-restart"
   #'arch-daemons-provider-reload-or-restart-fn
   "Reloaded/restarted %s (%s)"))

(defun arch-daemons-mask ()
  "Mask the daemon at point."
  (interactive)
  (arch-daemons--execute-action
   "mask" #'arch-daemons-provider-mask-fn "Masked %s (%s)"))

(defun arch-daemons-unmask ()
  "Unmask the daemon at point."
  (interactive)
  (arch-daemons--execute-action
   "unmask" #'arch-daemons-provider-unmask-fn "Unmasked %s (%s)"))

(defun arch-daemons-status ()
  "Show detailed status for the daemon at point."
  (interactive)
  (let* ((item (arch-daemons--item-at-point))
         (provider (arch-daemons-get-provider (arch-daemons-item-provider item))))
    (if-let* ((fn (and provider (arch-daemons-provider-status-fn provider))))
        (funcall fn (arch-daemons-item-id item))
      (arch-daemons-inspect))))

;;;###autoload
(defun arch-daemons-daemon-reload (&optional manager)
  "Reload systemd manager configuration for MANAGER (`user' or `system')."
  (interactive
   (list (when-let* ((item (and (derived-mode-p 'arch-daemons-mode)
                                (tabulated-list-get-id)))
                     (prov (arch-daemons-item-provider item))
                     ((memq prov '(systemd-user systemd-system))))
           (arch-daemons--systemd-manager prov))))
  (let ((mgr (or manager
                 (intern (completing-read "Daemon reload manager: "
                                          '("user" "system") nil t)))))
    (if (and (arch-daemons--use-systemctl-el-p)
             (fboundp 'systemctl-daemon-reload))
        (systemctl-daemon-reload mgr)
      (unless (arch-daemons--executable-find "systemctl")
        (user-error "Systemctl executable not found"))
      (arch-daemons--run-command
       (if (eq mgr 'user)
           '("systemctl" "--user" "daemon-reload")
         '("sudo" "systemctl" "daemon-reload"))))
    (logx-info :cat 'arch.daemons :echo t
               :msg (format "Reloaded systemd %s daemon" mgr))
    (when (derived-mode-p 'arch-daemons-mode)
      (arch-daemons-refresh))))

;;;###autoload
(defun arch-daemons-open-systemctl-ui (&optional manager)
  "Open `systemctl-ui' for MANAGER (`user' or `system')."
  (interactive
   (list (when-let* ((item (and (derived-mode-p 'arch-daemons-mode)
                                (tabulated-list-get-id)))
                     (prov (arch-daemons-item-provider item))
                     ((memq prov '(systemd-user systemd-system))))
           (arch-daemons--systemd-manager prov))))
  (when (file-remote-p (arch--target-directory))
    (user-error "`systemctl-ui' only supports local D-Bus"))
  (unless (and (or (featurep 'systemctl-ui)
                   (require 'systemctl-ui nil t))
               (fboundp 'systemctl-ui))
    (user-error "Package `systemctl-ui' is not available"))
  (if manager
      (systemctl-ui manager)
    (call-interactively #'systemctl-ui)))

;;;###autoload
(defun arch-daemons-systemctl-power-menu ()
  "Open `systemctl-power-menu' for local system power management."
  (interactive)
  (when (file-remote-p (arch--target-directory))
    (user-error "`systemctl-power-menu' only supports local D-Bus"))
  (unless (and (or (featurep 'systemctl)
                   (require 'systemctl nil t))
               (fboundp 'systemctl-power-menu))
    (user-error "Package `systemctl' is not available"))
  (systemctl-power-menu))

(defun arch-daemons-view-logs ()
  "View logs for the daemon at point."
  (interactive)
  (let* ((item (arch-daemons--item-at-point))
         (provider (arch-daemons-get-provider (arch-daemons-item-provider item))))
    (if-let* ((fn (and provider (arch-daemons-provider-logs-fn provider))))
        (funcall fn (arch-daemons-item-id item))
      (logx-echo "No log handler available for provider %s"
                 (arch-daemons-item-provider item)))))

(defun arch-daemons-inspect ()
  "Inspect details for the daemon at point."
  (interactive)
  (let* ((item (arch-daemons--item-at-point))
         (provider (arch-daemons-get-provider (arch-daemons-item-provider item))))
    (if-let* ((fn (and provider (arch-daemons-provider-inspect-fn provider))))
        (funcall fn (arch-daemons-item-id item))
      (arch-daemons-view-logs))))

(defun arch-daemons-verify-config ()
  "Trigger declarative config verification and refresh dashboard."
  (interactive)
  (arch-daemons-refresh)
  (logx-echo "arch-daemons: declarative config verification updated"))

;;; Transient Menus

(transient-define-prefix arch-daemons-filter-menu ()
  "Transient menu for filtering and narrowing the daemons dashboard."
  [["Providers"
    ("pu" arch-daemons-filter-toggle-systemd-user
     :description (lambda () (format "systemd-user (%s)"
                                     (if (memq 'systemd-user arch-daemons-hidden-providers)
                                         "HIDDEN" "SHOWN"))))
    ("ps" arch-daemons-filter-toggle-systemd-system
     :description (lambda () (format "systemd-system (%s)"
                                     (if (memq 'systemd-system arch-daemons-hidden-providers)
                                         "HIDDEN" "SHOWN"))))
    ("pe" arch-daemons-filter-toggle-sprite
     :description (lambda () (format "sprite (%s)"
                                     (if (memq 'sprite arch-daemons-hidden-providers)
                                         "HIDDEN" "SHOWN"))))
    ("pd" arch-daemons-filter-toggle-docker
     :description (lambda () (format "docker (%s)"
                                     (if (memq 'docker arch-daemons-hidden-providers)
                                         "HIDDEN" "SHOWN"))))
    ("po" arch-daemons-filter-toggle-ollama
     :description (lambda () (format "ollama (%s)"
                                     (if (memq 'ollama arch-daemons-hidden-providers)
                                         "HIDDEN" "SHOWN"))))
    ("pp" "Choose provider..." arch-daemons-toggle-provider-filter :transient t)]
   ["States"
    ("sa" arch-daemons-filter-toggle-active
     :description (lambda () (format "Active/Running (%s)"
                                     (if (memq 'active arch-daemons-hidden-states)
                                         "HIDDEN" "SHOWN"))))
    ("si" arch-daemons-filter-toggle-inactive
     :description (lambda () (format "Inactive/Stopped (%s)"
                                     (if (memq 'inactive arch-daemons-hidden-states)
                                         "HIDDEN" "SHOWN"))))
    ("sf" arch-daemons-filter-toggle-failed
     :description (lambda () (format "Failed (%s)"
                                     (if (memq 'failed arch-daemons-hidden-states)
                                         "HIDDEN" "SHOWN"))))
    ("ss" "Choose state..." arch-daemons-toggle-state-filter :transient t)
    ("nr" arch-daemons-filter-toggle-needs-restart
     :description (lambda () (format "Needs restart (%s)"
                                     (if arch-daemons--only-needs-restart
                                         "ONLY" "ALL"))))]
   ["Actions"
    ("fc" "Clear all filters (show all)" arch-daemons-filter-reset :transient t)
    ("g"  "Refresh view"                 arch-daemons-refresh :transient t)]])

(transient-define-prefix arch-daemons-dispatch ()
  "Transient menu for `arch-daemons' operations."
  [["Control"
    ("s" "Start daemon"           arch-daemons-start)
    ("k" "Stop daemon"            arch-daemons-stop)
    ("r" "Restart daemon"         arch-daemons-restart)
    ("L" "Reload daemon"          arch-daemons-reload)
    ("O" "Reload or restart"      arch-daemons-reload-or-restart)
    ("e" "Enable daemon"          arch-daemons-enable)
    ("d" "Disable daemon"         arch-daemons-disable)
    ("M" "Mask unit"              arch-daemons-mask)
    ("U" "Unmask unit"            arch-daemons-unmask)
    ("A" "Restart affected plan"  arch-daemons-restart-affected)]
   ["Inspect & Systemctl Tools"
    ("S"  "Unit status"           arch-daemons-status)
    ("l"  "View logs"             arch-daemons-view-logs)
    ("in" "Inspect details"       arch-daemons-inspect)
    ("D"  "Systemd daemon-reload" arch-daemons-daemon-reload)
    ("xu" "Open systemctl-ui"     arch-daemons-open-systemctl-ui)
    ("xp" "Power menu"            arch-daemons-systemctl-power-menu)
    ("v"  "Verify config"         arch-daemons-verify-config)
    ("R"  "Detect stale restarts" arch-daemons-check-restarts)
    ("g"  "Refresh"               arch-daemons-refresh)]
   ["Filter"
    ("fm" "Filter menu..."        arch-daemons-filter-menu)
    ("fa" "Toggle active"         arch-daemons-filter-toggle-active :transient t)
    ("fi" "Toggle inactive"       arch-daemons-filter-toggle-inactive :transient t)
    ("ff" "Toggle failed"         arch-daemons-filter-toggle-failed :transient t)
    ("fn" "Toggle needs-restart"  arch-daemons-filter-toggle-needs-restart :transient t)
    ("fc" "Clear filters"         arch-daemons-filter-reset :transient t)]])

;;;###autoload
(defun arch-daemons ()
  "Open the unified `arch-daemons' dashboard for `arch-host'."
  (interactive)
  (let ((buf (get-buffer-create (arch--buffer-name "*arch-daemons*")))
        (host arch-host)
        (backend arch-default-backend))
    (with-current-buffer buf
      (arch-daemons-mode)
      (arch--set-buffer-context host backend)
      (arch-daemons-refresh))
    (pop-to-buffer buf)
    buf))

(provide 'arch-daemons)
;;; arch-daemons.el ends here
