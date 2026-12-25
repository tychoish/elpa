;;; cmdr-ecosystem.el --- Optional ecosystem command bindings -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: convenience, tools
;; URL: https://github.com/tychoish/cmdr.el

;;; Commentary:
;; Bindings for common Emacs packages, one spec per package.  Each spec is
;; probed by an autoloaded command, so absent packages are skipped and nothing
;; is required.  Loading this library installs nothing.

;;; Code:

(require 'cmdr-spec)
(eval-when-compile (require 'cmdr-macros))

(autoload 'set-up-ssh-agent "cmdr-ops" nil t)
(autoload 'cmdr-enable-modes "cmdr-ops")
(declare-function magit-insert-worktrees "magit-worktree")
(declare-function magit-insert-modules "magit-submodule")
(declare-function dbus-ping "dbus" (bus service &optional timeout))
(defvar alert-default-style)

(defcustom cmdr-ssh-agent-retry-interval 300
  "Seconds to wait before probing for an SSH agent again after a failed probe.
Each probe can block for `cmdr-ssh-agent-probe-timeout' per candidate socket."
  :type 'number
  :group 'cmdr-ssh-agent)

(defvar cmdr--ssh-agent-failed-at nil
  "Time of the last failed hook-driven SSH agent probe, or nil.")

(defun cmdr-ensure-ssh-agent ()
  "Discover an SSH agent, retiring Eat and Magit hooks only after success.
After a failed probe, skip probing for `cmdr-ssh-agent-retry-interval' seconds."
  (unless (and cmdr--ssh-agent-failed-at
               (< (float-time (time-since cmdr--ssh-agent-failed-at))
                  cmdr-ssh-agent-retry-interval))
    (if (set-up-ssh-agent)
        (progn
          (setq cmdr--ssh-agent-failed-at nil)
          (remove-hook 'eat-mode-hook #'cmdr-ensure-ssh-agent)
          (remove-hook 'magit-mode-hook #'cmdr-ensure-ssh-agent))
      (setq cmdr--ssh-agent-failed-at (current-time)))))

(defun cmdr-magit-status-setup ()
  "Append worktree and module sections after Magit's defaults are loaded."
  (add-hook 'magit-status-sections-hook #'magit-insert-worktrees t)
  (add-hook 'magit-status-sections-hook #'magit-insert-modules t))

(defun cmdr-alert-select-style ()
  "Return an available notification backend independent of the current frame."
  (cond
   ((and (eq system-type 'darwin) (executable-find "terminal-notifier"))
    'notifier)
   ((and (eq system-type 'darwin)
         (or (fboundp 'do-applescript) (executable-find "osascript")))
    'osx-notifier)
   ((executable-find "notify-send") 'libnotify)
   ((and (eq system-type 'gnu/linux)
         (getenv "DBUS_SESSION_BUS_ADDRESS")
         (fboundp 'notifications-notify)
         (fboundp 'dbus-ping)
         (condition-case nil
             (dbus-ping :session "org.freedesktop.Notifications" 100)
           (error nil)))
    'notifications)
   (t 'message)))

(defun cmdr-alert-setup ()
  "Configure Alert to use an available notification backend."
  (setq alert-default-style (cmdr-alert-select-style)))

(defun cmdr-popper-setup ()
  "Enable Popper when entering a popup-capable buffer."
  (cmdr-enable-modes 'popper-mode))

(defun cmdr-popper-echo-setup ()
  "Enable Popper's echo display when Popper is enabled."
  (when (bound-and-true-p popper-mode)
    (cmdr-enable-modes 'popper-echo-mode)))

(defun cmdr-mail-setup ()
  "Enable Mailx's global integration when its library loads."
  (cmdr-enable-modes 'mailx-global-mode))

(cmdr-register-spec
  :name alert
  :probe alert
  :feature alert
  :activate-hook #'cmdr-alert-setup)

(cmdr-register-spec
  :name dired-icons
  :probe nerd-icons-dired-mode
  :hooks ((dired-mode-hook . nerd-icons-dired-mode)))

(cmdr-register-spec
  :name sqlite-extras
  :probe sqlite-extras-minor-mode
  :hooks ((sqlite-mode-hook . sqlite-extras-minor-mode)))

(make-read-extended-command-for-prefix "clipboard")
(make-read-extended-command-for-prefix "magit")
(make-read-extended-command-for-prefix "docker")
(make-read-extended-command-for-prefix "eat")
(make-read-extended-command-for-prefix "smerge")
(make-read-extended-command-for-prefix "diff-review")

(cmdr-register-spec
  :name clipboard
  :bindings (("C-x x c" . execute-extended-clipboard-command)))

(defvar magit-command-mode-map nil
  "Keymap for Magit extended commands beneath `/'.")

(autoload 'git-link "git-link" nil t)

(defun cmdr-git-link ()
  "Invoke `git-link' ensuring the generated URL is copied to the OS clipboard."
  (interactive)
  (let ((select-enable-clipboard t))
    (call-interactively #'git-link)))

(defun cmdr-magit-enable-diff-edit-hunk ()
  "Allow `magit-diff-edit-hunk-commit', which Magit disables by default."
  (put 'magit-diff-edit-hunk-commit 'disabled nil))

(cmdr-register-spec
  :name magit
  :probe magit-status
  :hooks ((magit-mode-hook . (cmdr-ensure-ssh-agent cmdr-magit-enable-diff-edit-hunk))
          (magit-status-mode-hook . cmdr-magit-status-setup))
  :settings ((magit-display-buffer-function . magit-display-buffer-same-window-except-diff-v1)
             (popper-reference-buffers . (magit-diff-mode magit-revision-mode)))
  :prefixes (("C-x g" . "magit"))
  :bindings (("C-x g s" . magit-status)
             ("C-x g f" . magit-branch)
             ("C-x g b" . magit-blame)
             ("C-x g l" . cmdr-git-link)
             ("C-x g x" . execute-extended-magit-command))
  :keymap-bindings ((magit magit-mode-map
                     :prefixes (("/" "magit-command" magit-command-mode-map))
                     :bindings (("/ x" . (cons "magit-commands" 'execute-extended-magit-command))
                                ("/ m" . (cons "(s)merge-commands" 'execute-extended-smerge-command))))
                    (magit magit-status-mode-map
                     ("C-n" . next-line)
                     ("C-p" . previous-line))))

(cmdr-register-spec
  :name smerge
  :probe smerge-mode
  :prefixes (("C-x g m" . "smerge"))
  :bindings (("C-x g m n" . smerge-vc-next-conflict)
             ("C-x g m k" . smerge-kill-current)
             ("C-x g m r" . smerge-kill-and-vc-next-conflict)
             ("C-x g m s" . smerge-start-session)
             ("C-x g m t" . smerge-keep-current)
             ("C-x g m x" . execute-extended-smerge-command)))

(cmdr-register-spec
  :name docker
  :probe docker
  :settings ((docker-terminal-backend . auto))
  :prefixes (("C-x d" . "docker"))
  :bindings (("C-x d d" . docker)
             ("C-x d c" . docker-containers)
             ("C-x d i" . docker-images)
             ("C-x d v" . docker-volumes)
             ("C-x d m" . docker-contexts)
             ("C-x d p" . docker-compose)
             ("C-x d x" . execute-extended-docker-command))
  :transient-suffixes ((docker docker (-1 0) ("m" "emacs docker commands" execute-extended-docker-command))))

(cmdr-register-spec
  :name shell
  :prefixes (("C-c s" . "shell"))
  :bindings (("C-c s m" . eshell)))

(cmdr-register-spec
  :name eat
  :probe eat
  :hooks ((eat-mode-hook . cmdr-ensure-ssh-agent))
  :prefixes (("C-c s" . "shell")
             ("C-c s e" . "shell-eat"))
  :bindings (("C-c s e e" . eat)
             ("C-c s e o" . eat-other-window)
             ("C-c s e p" . eat-project)
             ("C-c s e w" . eat-project-other-window)
             ("C-c s e m" . execute-extended-eat-command)))

(cmdr-register-spec
  :name anzu
  :probe anzu-query-replace
  :prefixes (("C-c q" . "anzu"))
  :bindings (("C-c q r" . anzu-query-replace)
             ("C-c q e" . anzu-query-replace-regexp)))

(cmdr-register-spec
  :name consult
  :probe consult-info
  :bindings (("C-c h i" . consult-info)
             ("C-c h m" . consult-man)))

;; consult-eglot bindings moved into `eglox-global-mode-map' (eglox.el).

(cmdr-register-spec
  :name revbufs
  :probe revbufs
  :bindings (("C-x C-b r" . revbufs)
             ("C-x x a" . revbufs)))

(autoload 'popper-toggle "popper" nil t)
(autoload 'popper-cycle "popper" nil t)
(autoload 'popper-kill-latest-popup "popper" nil t)
(autoload 'popper-toggle-type "popper" nil t)
(autoload 'switch-to-popup-buffer "cmdr-ops" nil t)

(cmdr-register-spec
  :name popper
  :probe popper-mode
  :hooks ((special-mode-hook . cmdr-popper-setup)
          (compilation-mode-hook . cmdr-popper-setup)
          (popper-mode-hook . cmdr-popper-echo-setup))
  :bindings (("C-c '" . popper-toggle)
             ("C-c C-'" . popper-toggle)
             ("C-c \\" . popper-cycle)
             ("C-c /" . switch-to-popup-buffer)
             ("C-c M-'" . popper-kill-latest-popup)
             ("C-c C-M-'" . popper-toggle-type))
  :settings ((popper-display-control . nil)
             (popper-echo-dispatch-keys . ("C-1" "C-2" "C-3" "C-4" "C-5" "C-6" "C-7" "C-8" "C-9"))
             (popper-reference-buffers . (arch-install-mode
                                          orgx-capture-shell-mode
                                          mcpkit-stats-mode
                                          logx-view-mode
                                          hitl-plan-mode
                                          elpaish-build-mode
                                          elpaish-check-mode
                                          elpaish-status-mode
                                          agent-shell-queue-item-view-mode
                                          agent-shell-quota-mode
                                          stax-dashboard-mode
                                          ert-results-mode
                                          help-mode
                                          Info-mode
                                          Custom-mode
                                          message-mode
                                          messages-buffer-mode
                                          backtrace-mode
                                          deadgrep-mode
                                          grep-mode
                                          occur-mode
                                          compilation-mode
                                          emacs-lisp-compilation-mode
                                          native-comp-limple-mode
                                          xref--xref-buffer-mode
                                          flymake-diagnostics-buffer-mode
                                          flymake-project-diagnostics-mode
                                          magit-process-mode
                                          profiler-report-mode
                                          Man-mode
                                          woman-mode
                                          jsonrpc-events-mode
                                          diff-mode
                                          denote-sequence-hierarchy-mode
                                          "\\*Warnings\\*"
                                          "\\*Shell Command Output\\*"
                                          "\\*Async Shell Command\\*"
                                          "\\*eldoc.*\\*"))))

(cmdr-register-spec
  :name dape
  :probe dape
  :deferred-keymaps (("C-c C-d" dape dape-global-map "dape")))

(cmdr-register-spec
  :name projectile
  :probe projectile-mode
  :deferred-keymaps (("C-c p" projectile projectile-command-map "projectile")))

(cmdr-register-spec
  :name ediff
  :probe ediff
  :settings ((ediff-window-setup-function . ediff-setup-windows-plain)
             (ediff-split-window-function . split-window-horizontally)))

(autoload 'mailx-select-account "mailx" nil t)
(autoload 'mailx-capture-task "mailx-org" nil t)
(autoload 'cmdr-frame-record-home-frame "cmdr-frame")

;; mailx owns its bindings: `mailx-command-map' (in mailx-keys.el) holds
;; the mailx and mu4e commands beneath C-c m, and mailx's minor modes
;; carry the compose and headers bindings.  This spec only wires the
;; prefix, the capture binding, the global mode, and the registry entries.
(cmdr-register-spec
  :name mail
  :probe mailx-select-account
  :feature mailx
  :activate-hook #'cmdr-mail-setup
  :hooks ((mu4e-main-mode-hook . cmdr-frame-record-home-frame)
          (mu4e-headers-mode-hook . cmdr-frame-record-home-frame)
          (mu4e-view-mode-hook . cmdr-frame-record-home-frame)
          (mu4e-compose-mode-hook . cmdr-frame-record-home-frame))
  :deferred-keymaps (("C-c m" mailx mailx-command-map "mailx"))
  :bindings (("C-c o c m" . mailx-capture-task))
  :commands ((cmdr-spec-command :category mu4e
                                :command mailx-select-account
                                :display-name "mail-select-account"
                                :description "select mail account"
                                :transient-key "ma")
             (cmdr-spec-command :category mu4e
                                :command mailx-jump-to-tier
                                :display-name "mail-jump-to-tier"
                                :description "jump to attention tier"
                                :transient-key "mv")
             (cmdr-spec-command :category mu4e
                                :command mailx-bulk-stage-current-view
                                :display-name "mail-bulk-stage"
                                :description "stage bulk triage plan"
                                :transient-key "mb")
             (cmdr-spec-command :category mu4e
                                :command mailx-capture-task
                                :display-name "mail-capture-task"
                                :description "capture task from message"
                                :transient-key "mt")
             (cmdr-spec-command :category mu4e
                                :command mailx-generate-refile-rule
                                :display-name "mail-generate-refile-rule"
                                :description "generate refile rule"
                                :transient-key "mr")
             (cmdr-spec-command :category mu4e
                                :command mailx-sync-and-classify-async
                                :display-name "mail-sync-and-classify"
                                :description "sync and classify mail async"
                                :transient-key "mu")
             (cmdr-spec-command :category mu4e
                                :command mu4e-compose-mail
                                :description "compose new email"
                                :transient-key "mc")
             (cmdr-spec-command :category mu4e
                                :command mu4e
                                :description "open mu4e dashboard"
                                :transient-key "mm")))

(autoload 'agent-shell-switch-buffer "agent-shell" nil t)
(autoload 'agent-shell-quota "agent-shell-quota" nil t)
(autoload 'diff-review-find-file "diff-review" nil t)
(autoload 'diff-review-magit-mode "diff-review-magit" nil t)
(autoload 'magit-dash-review-select "magit-dash-review" nil t)
(autoload 'magit-dash-review-send-to-agent "magit-dash-review" nil t)
(autoload 'magit-dash-review-stage-hitl "magit-dash-review-hitl" nil t)
(autoload 'magit-dash-review-critique-hunk "magit-dash-review" nil t)
(autoload 'magit-dash-review-draft-test "magit-dash-review" nil t)
(autoload 'magit-dash-review-promote-draft "magit-dash-review" nil t)
(autoload 'magit-dash-review-submit "magit-dash-review" nil t)
(autoload 'magit-dash-review-sync "magit-dash-review" nil t)
(autoload 'magit-dash-review-open-backend "magit-dash-review" nil t)

(defun cmdr-diff-review--activate ()
  "Enable `diff-review-magit-mode' when `diff-review' activates."
  (cond
   ((locate-library "diff-review-magit")
    (diff-review-magit-mode 1))
   (t
    (message "cmdr: diff-review-magit not found; skipping diff-review-magit-mode"))))

(cmdr-register-spec
  :name diff-review
  :probe diff-review-find-file
  :activate-hook #'cmdr-diff-review--activate
  :settings ((diff-review-command-prefix . "C-c ,"))
  :bindings (("C-x g v" . magit-dash-review-select))
  :keymap-bindings
  ((diff-review diff-review-file-command-map
    :bindings (("e" . magit-dash-review-send-to-agent)
               ("h" . magit-dash-review-stage-hitl)
               ("k" . magit-dash-review-critique-hunk)
               ("w" . magit-dash-review-draft-test)
               ("a" . magit-dash-review-promote-draft)
               ("s" . magit-dash-review-submit)
               ("y" . magit-dash-review-sync)
               ("m" . execute-extended-diff-review-command)))
   (diff-review diff-review-mode-map
    :bindings (("e" . magit-dash-review-send-to-agent)
               ("h" . magit-dash-review-stage-hitl)
               ("s" . magit-dash-review-submit)
               ("y" . magit-dash-review-sync)
               ("b" . magit-dash-review-open-backend)
               ("m" . execute-extended-diff-review-command)))))

(declare-function grepx-mode "grepx")
(declare-function telegax-mode "telegax")
(declare-function builder-mode "builder-mode")

(cmdr-register-spec
  :name grepx
  :probe grepx-menu
  :feature grepx
  :deferred-keymaps (("C-c g" grepx grepx-command-map "grepx"))
  :activate-hook #'grepx-mode)

(cmdr-register-spec
  :name telega
  :probe telega
  :feature telegax
  :deferred-keymaps (("C-c v" telegax telega-prefix-map "telega")
                     ("C-c n" telegax telega-prefix-map "telega"))
  :activate-hook #'telegax-mode)

(defun cmdr-builder-setup ()
  "Enable `builder-mode' when entering a Builder-managed buffer."
  (cmdr-enable-modes 'builder-mode))

(cmdr-register-spec
  :name builder
  :probe builder-compile
  :feature builder-mode
  :hooks ((compilation-mode-hook . cmdr-builder-setup)
          (go-ts-mode-hook . cmdr-builder-setup)
          (emacs-lisp-mode-hook . cmdr-builder-setup))
  :activate-hook #'builder-mode
  :bindings (("C-c t c" . builder-compile)))

(cmdr-register-spec
  :name aggressive-fill
  :doc "Only fill comments in programming modes."
  :probe aggressive-fill-paragraph-mode
  :hooks ((org-mode-hook . aggressive-fill-paragraph-mode)
          (markdown-mode-hook . aggressive-fill-paragraph-mode))
  :settings ((afp-fill-comments-only-mode-list prog-mode)))

;; The `fill' spec (afp honoring `orgx-fill-suppressed-p') moved into
;; `orgx-fill-guard-mode' (orgx), which owns that integration.

(provide 'cmdr-ecosystem)
;;; cmdr-ecosystem.el ends here
