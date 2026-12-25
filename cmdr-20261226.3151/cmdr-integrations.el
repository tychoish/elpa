;;; cmdr-integrations.el --- Package and personal integration cmdr specs -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: convenience, tools
;; URL: https://github.com/tychoish/cmdr.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Specs for mail, AI, network, notes, blogging, theme and tooling commands.
;; Every spec is probed by an autoloaded command, so absent packages are
;; skipped by `cmdr-spec-discover' and nothing here requires them.  Loading
;; this library installs nothing.

;;; Code:

(require 'cmdr-spec)
(eval-when-compile (require 'cmdr-macros))

(autoload 'cmdr-enable-modes "cmdr-ops")
(declare-function cmdr-cycle-buffer-displayed-elsewhere-p "cmdr-cycle")

(defun cmdr-agent-shell-setup ()
  "Enable available Agent Shell buffer integrations explicitly."
  (require 'ansi-color)
  (ansi-color-for-comint-mode-on)
  (face-remap-add-relative 'comint-highlight-input :weight 'bold)
  (cmdr-enable-modes 'agent-shell-quota-mode-line-mode
                     'agent-shell-queue-ask-steering-mode
                     'agent-shell-notifications-mode
                     'agent-shell-queue-overload-mode))

(defun cmdr-agent-shell-queue-setup ()
  "Enable the available global Agent Shell queue integration."
  (cmdr-enable-modes 'agent-shell-queue-global-mode))

(defun cmdr-agent-shell-mcpkit-setup ()
  "Enable the mcpkit Agent Shell integration and initialize its services."
  (cmdr-enable-modes 'mcpkit-agent-shell-mode)
  (if (fboundp 'mcpkit-init-services)
      (mcpkit-init-services)
    (message "cmdr: skipped unavailable function mcpkit-init-services")))

(defun cmdr-gptel-mcpkit-setup ()
  "Enable the mcpkit gptel integration."
  (cmdr-enable-modes 'mcpkit-gptel-mode))

(declare-function mcpkit-init-services "mcpkit")

(defun cmdr-denote-setup ()
  "Enable available Denote buffer and navigation integrations."
  (cmdr-enable-modes 'denote-tree-mode 'consult-notes-denote-mode
                     'denote-rename-buffer-mode))

(cmdr-register-spec
  :name agent-shell-notifications
  :probe (agent-shell-notifications-viewport-edit-mode
          agent-shell-notifications-viewport-view-mode)
  :hooks ((agent-shell-viewport-edit-mode-hook . agent-shell-notifications-viewport-edit-mode)
          (agent-shell-viewport-view-mode-hook . agent-shell-notifications-viewport-view-mode)))

(cmdr-register-spec
  :name magit-dash-prefetch
  :probe magit-dash-prune-lazy-prefetch
  :hooks ((magit-status-mode-hook . magit-dash-prune-lazy-prefetch)))


(make-read-extended-command-for-prefix "denote")
(make-read-extended-command-for-prefix "elpaish")
(make-read-extended-command-for-prefix "agent-shell")
(make-read-extended-command-for-prefix "gptel")
(make-read-extended-command-for-prefix "gptel-set-backend")
(make-read-extended-command-for-prefix "ollama")
(make-read-extended-command-for-prefix "ollama-tailnet")
(make-read-extended-command-for-prefix "tailscale")
(make-read-extended-command-for-prefix "logx")
(make-read-extended-command-for-prefix "mcpkit")

(declare-function denote-dash-global-mode "denote-dash")
(declare-function magit-dash-global-mode "magit-dash-global")

(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell-last-activity-time "agent-shell")
(declare-function agent-shell-viewport--buffer "agent-shell-viewport")
(declare-function agent-shell-viewport--shell-buffer "agent-shell-viewport")
(defvar agent-shell-prefer-viewport-interaction)

(defun cmdr--agent-shell-current-buffer ()
  "Return the shell buffer for the current agent-shell or viewport buffer."
  (if (derived-mode-p 'agent-shell-mode)
      (current-buffer)
    (agent-shell-viewport--shell-buffer)))

(defun cmdr--agent-shell-display-buffer (shell-buffer)
  "Display SHELL-BUFFER, respecting the agent-shell viewport preference."
  (switch-to-buffer
   (or (when agent-shell-prefer-viewport-interaction
         (agent-shell-viewport--buffer :shell-buffer shell-buffer :existing-only t))
       shell-buffer)))

(defun cmdr--agent-shell-displayed-p (shell-buffer &optional frame)
  "Return non-nil if SHELL-BUFFER or its viewport is shown elsewhere on FRAME."
  (let ((viewport (when (fboundp 'agent-shell-viewport--buffer)
                    (condition-case nil
                        (agent-shell-viewport--buffer
                         :shell-buffer shell-buffer :existing-only t)
                      (error nil)))))
    (cmdr-cycle-buffer-displayed-elsewhere-p
     shell-buffer
     (lambda (window-buffer)
       (or (and viewport (eq window-buffer viewport))
           (with-current-buffer window-buffer
             (and (derived-mode-p 'agent-shell-viewport-view-mode
                                  'agent-shell-viewport-edit-mode)
                  (fboundp 'agent-shell-viewport--shell-buffer)
                  (eq (agent-shell-viewport--shell-buffer) shell-buffer)))))
     frame)))

(cmdr-register-spec
  :name denote
  :probe denote-dash
  :feature denote-dash
  :deferred-keymaps (("C-c d" denote-dash denote-dash-global-map "denote"))
  :activate-hook (denote-dash-global-mode cmdr-denote-setup)
  :keymap-bindings ((denote-dash denote-dash-global-map
                     ("x" . (cons "denote-commands" 'execute-extended-denote-command)))
                    (denote-dash denote-dash-org-map
                     ("r" . denote-convert-subtree)))
  :cycle-groups ((:name denote-dash
                  :label "denote-dash"
                  :modes (denote-dash-mode)
                  :keymaps ((denote-dash denote-dash-mode-map))))
  :commands ((cmdr-spec-command :category denote
                                :command denote-dash
                                :description "denote list"
                                :transient-key "dv")
             (cmdr-spec-command :category denote
                                :command denote-dash-dispatch
                                :description "denote dispatch"
                                :transient-key "dd")
             (cmdr-spec-command :category denote
                                :command denote
                                :description "new note"
                                :transient-key "dn")
             (cmdr-spec-command :category denote
                                :command denote-journal-new-entry
                                :description "new journal entry"
                                :transient-key "dj")
             (cmdr-spec-command :category denote
                                :command denote-sequence-view-hierarchy
                                :description "denote sequence hierarchy"
                                :transient-key "ds")))

(cmdr-register-spec
  :name denote-sequence
  :probe denote-sequence-view-hierarchy
  :feature denote-sequence
  :cycle-groups ((:name denote-sequence-hierarchy
                  :label "denote-sequence-hierarchy"
                  :modes (denote-sequence-hierarchy-mode)
                  :keymaps ((denote-sequence denote-sequence-hierarchy-mode-map)))))

;; `magit-dash-open' loads first and enables `magit-dash-global-mode', which
;; leaves the main library to load on demand.  The `magit-dash' spec below
;; holds the core-library commands and fires once that library is loaded.
(cmdr-register-spec
  :name magit-dash-open
  :feature magit-dash-open
  :probe magit-dash-open
  :activate-hook #'magit-dash-global-mode
  :bindings (("C-c t d" . magit-dash-open)
             ("C-c t g" . magit-dash-open)
             ("C-x g d" . magit-dash-open)
             ("C-x g o" . magit-dash-open-repo)
             ("C-x g g" . magit-dash-gh-menu)
             ("C-x g w" . magit-dash-worktree-dispatch))
  :transient-suffixes ((magit-gh magit-gh (-1) ["magit-dash" ("g" "magit-dash: prune/CI logs/PR comments/gh auth" magit-dash-gh-menu)]))
  :commands ((cmdr-spec-command :category magit-dash
                                :command magit-dash-open
                                :description "repo dashboard"
                                :transient-key "rd")
             (cmdr-spec-command :category magit-dash
                                :command magit-dash-open-repo
                                :description "magit open repo"
                                :transient-key "rr")))

(cmdr-register-spec
  :name magit-dash
  :doc "Core magit-dash commands; activates once the full library is loaded."
  :feature magit-dash
  :probe magit-dash
  :cycle-groups ((:name magit-dash
                  :label "magit-dash"
                  :modes (magit-dash-mode magit-dash-actionable-mode
                          magit-dash-pr-dashboard-mode magit-dash-stack-mode)
                  :keymaps ((magit-dash magit-dash-mode-map)
                            (magit-dash-pr magit-dash-pr-dashboard-mode-map)
                            (magit-dash-stack magit-dash-stack-mode-map))))
  :commands ((cmdr-spec-command :category magit-dash
                                :command magit-dash-sync-all
                                :description "sync all dashboard repos"
                                :transient-key "rs")
             (cmdr-spec-command :category magit-dash
                                :command magit-dash-sync-repo
                                :description "sync one dashboard repo"
                                :transient-key "ru")))

(cmdr-register-spec
  :name magit-dash-pr
  :doc "Pull request dashboard entry point from `magit-dash-pr'."
  :feature magit-dash-pr
  :probe magit-dash-pr
  :commands ((cmdr-spec-command :category magit-dash
                                :command magit-dash-pr
                                :description "PR dashboard"
                                :transient-key "rp")))

(cmdr-register-spec
  :name magit-dash-pr-status
  :doc "PR next-action Org task sync commands from `magit-dash-pr-status-org'."
  :feature magit-dash-pr-status-org
  :probe magit-dash-pr-status-sync
  :commands ((cmdr-spec-command :category magit-dash
                                :command magit-dash-pr-status-sync
                                :description "sync PR tasks to org"
                                :transient-key "ro")
             (cmdr-spec-command :category magit-dash
                                :command magit-dash-pr-status-visit-file
                                :description "visit PR status org file"
                                :transient-key "rf")))

(cmdr-register-spec
  :name agent-shell
  :probe agent-shell
  :hooks ((agent-shell-mode-hook . cmdr-agent-shell-setup))
  :activate-hook (cmdr-agent-shell-queue-setup cmdr-agent-shell-mcpkit-setup)
  :cycle-groups ((:name agent-shell
                  :label "agent-shell"
                  :modes (agent-shell-mode agent-shell-viewport-view-mode
                          agent-shell-viewport-edit-mode)
                  :buffers agent-shell-buffers
                  :sort (lambda (left right)
                          (let ((left-time (agent-shell-last-activity-time
                                            :shell-buffer left))
                                (right-time (agent-shell-last-activity-time
                                             :shell-buffer right)))
                            (and left-time
                                 (or (not right-time)
                                     (time-less-p left-time right-time)))))
                  :current cmdr--agent-shell-current-buffer
                  :display cmdr--agent-shell-display-buffer
                  :displayed-p cmdr--agent-shell-displayed-p
                  :keymaps ((agent-shell agent-shell-mode-map)
                            (agent-shell-viewport agent-shell-viewport-view-mode-map)
                            (agent-shell-viewport agent-shell-viewport-edit-mode-map))))
  :settings ((popper-reference-buffers . (agent-shell-queue-item-view-mode
                                          agent-shell-quota-mode)))
  :prefixes (("C-c r" . "robot")
             ("C-c r s" . "agent-shell")
             ("C-c r s s" . "send"))
  :bindings (("C-c r p" . agent-shell-workflow-select)
             ("C-c r m" . agent-shell-menu-dispatch)
             ("C-c r s o" . agent-shell)
             ("C-c r s t" . agent-shell-toggle)
             ("C-c r s b" . agent-shell-switch-buffer)
             ("C-c r s n" . agent-shell-new-shell)
             ("C-c r s e" . agent-shell-new-temp-shell)
             ("C-c r s w" . agent-shell-new-worktree-shell)
             ("C-c r s p" . agent-shell-workflow-select)
             ("C-c r s m" . agent-shell-menu-dispatch)
             ("C-c r s a" . agent-shell-menu-select-action)
             ("C-c r s r" . agent-shell-menu-restart)
             ("C-c r s q" . agent-shell-queue-buffer-open)
             ("C-c r s u" . agent-shell-quota)
             ("C-c r s /" . agent-shell-queue-capture)
             ("C-c r s x" . execute-extended-agent-shell-command)
             ("C-c r s s d" . agent-shell-send-dwim)
             ("C-c r s s r" . agent-shell-send-region)
             ("C-c r s s s" . agent-shell-send-region-to)
             ("C-c r s s f" . agent-shell-send-file)
             ("C-c r s s t" . agent-shell-send-file-to)
             ("C-c r s s b" . agent-shell-menu-send-buffer)
             ("C-c r s s p" . agent-shell-menu-send-file)
             ("C-c r s s y" . agent-shell-yank-dwim))
  :keymap-bindings ((agent-shell agent-shell-mode-map
                     ("C-c j" . (cons "robot-agent-shell" (cmdr-keys-prefix cmdr-mode-map "C-c r s" "agent-shell")))
                     ("C-c C-c" . agent-shell-submit)
                     ("C-c C-k" . agent-shell-interrupt)
                     ("C-c C-s" . agent-shell-prompt-steer)
                     ("C-c s" . agent-shell-prompt-steer)
                     ("C-c C-r" . agent-shell-menu-restart)
                     ("C-c r" . agent-shell-menu-restart))
                    (agent-shell-queue agent-shell-queue-mode-map
                     ("C-c j" . (cons "robot-agent-shell" (cmdr-keys-prefix cmdr-mode-map "C-c r s" "agent-shell")))))
  :commands ((cmdr-spec-command :category agent-shell
                                :command agent-shell-new-shell
                                :description "new agent shell"
                                :transient-key "an")
             (cmdr-spec-command :category agent-shell
                                :command agent-shell-menu-new-shell-in-dir
                                :description "new agent shell (dir)"
                                :transient-key "ad")
             (cmdr-spec-command :category agent-shell
                                :command agent-shell-switch-buffer
                                :transient-key "ab"
                                :description "switch agent shell buffer")
             (cmdr-spec-command :category agent-shell
                                :command agent-shell-queue-buffer-open
                                :description "open queue"
                                :transient-key "aq")
             (cmdr-spec-command :category agent-shell
                                :command agent-shell-workflow-select
                                :description "workflows"
                                :transient-key "ap")))

(cmdr-register-spec
  :name tailscale
  :probe tailscale-status
  :prefixes (("C-c r" . "robot")
             ("C-c r n" . "network"))
  :bindings (("C-c r n s" . tailscale-status)
             ("C-c r n c" . tailscale-connect)
             ("C-c r n d" . tailscale-disconnect)
             ("C-c r n y" . tailscale-copy-ip)
             ("C-c r n f" . tailscale-file-send)
             ("C-c r n x" . execute-extended-tailscale-command))
  :commands ((cmdr-spec-command :category network
                                :command tailscale-status
                                :description "tailscale status"
                                :transient-key "ns")
             (cmdr-spec-command :category network
                                :command tailscale-copy-ip
                                :description "copy node IP"
                                :transient-key "ny")
             (cmdr-spec-command :category network
                                :command tailscale-file-send
                                :description "send file via Taildrop"
                                :transient-key "nf")))

;; The raw mu4e bindings that used to live in a separate `mail' spec moved
;; into mailx's own `mailx-command-map' (see the `mail' spec in
;; cmdr-ecosystem.el, which now owns the whole C-c m prefix).

(autoload 'orgx-plan-dispatch-heading "orgx-plan-dispatch" nil t)
(autoload 'orgx-plan-dispatch-agenda "orgx-plan-dispatch" nil t)
(autoload 'orgx-plan-dispatch-sweep "orgx-plan-dispatch" nil t)

(cmdr-register-spec
  :name org
  :probe orgx-capture
  :hooks ((org-mode-hook . orgx-fill-guard-mode)
          (markdown-mode-hook . orgx-fill-guard-mode))
  ;; The M-o binding and the popper-reference-buffers entry moved into
  ;; orgx (orgx-global-mode-map and orgx-global-managed-settings); cmdr
  ;; keeps the command registry and theme-color integration wiring.
  :settings ((orgx-color-function . cmdr-theme-get-color))
  :commands ((cmdr-spec-command :row 2
                                :category org-mode
                                :command orgx-capture
                                :description "org-capture with template"
                                :transient-key "oc")
             (cmdr-spec-command :row 2
                                :category org-mode
                                :command org-agenda
                                :description "org-agenda view dispatch"
                                :transient-key "oa")
             (cmdr-spec-command :row 2
                                :category org-mode
                                :command orgx-find-heading
                                :description "jump to org heading"
                                :transient-key "oh")
             (cmdr-spec-command :row 2
                                :category org-mode
                                :command orgx-plan-dispatch-heading
                                :description "dispatch heading to plan"
                                :transient-key "od")
             (cmdr-spec-command :row 2
                                :category org-mode
                                :command orgx-plan-dispatch-agenda
                                :description "dispatchable plans agenda"
                                :transient-key "op")
             (cmdr-spec-command :row 2
                                :category org-mode
                                :command orgx-plan-dispatch-sweep
                                :description "sweep headings for planning"
                                :transient-key "os")))

(cmdr-register-spec
  :name org-agenda
  :probe org-agenda
  :feature org-agenda
  :cycle-groups ((:name org-agenda
                  :label "org-agenda"
                  :modes (org-agenda-mode)
                  :keymaps ((org-agenda org-agenda-mode-map)))))

(cmdr-register-spec
  :name stax
  :probe stax-add-current
  :cycle-groups ((:name stax
                  :label "stax"
                  :modes (stax-dashboard-mode)))
  :commands ((cmdr-spec-command :category stax
                                :command stax-add-current
                                :description "park current buffer"
                                :transient-key "xa")
             (cmdr-spec-command :category stax
                                :command stax-pick
                                :description "pick from current stack"
                                :transient-key "xp")
             (cmdr-spec-command :category stax
                                :command stax-pick-anywhere
                                :description "pick across all stacks"
                                :transient-key "xf")
             (cmdr-spec-command :category stax
                                :command stax-dashboard
                                :description "stax dashboard"
                                :transient-key "xd")
             (cmdr-spec-command :category stax
                                :command stax-dispatch
                                :description "stax dispatch menu"
                                :transient-key "xx")))

(autoload 'stax-plan-start "stax-plan" nil t)
(autoload 'stax-plan-submit-review "stax-plan" nil t)
(autoload 'stax-plan-revise "stax-plan" nil t)
(autoload 'stax-plan-signoff "stax-plan" nil t)

(cmdr-register-spec
  :name stax-plan
  :doc "Stax software factory plan lifecycle commands from `stax-plan'."
  :feature stax-plan
  :probe stax-add-current
  :commands ((cmdr-spec-command :category stax
                                :command stax-plan-start
                                :description "start stax plan"
                                :transient-key "xs")
             (cmdr-spec-command :category stax
                                :command stax-plan-submit-review
                                :description "submit stax plan for review"
                                :transient-key "xv")
             (cmdr-spec-command :category stax
                                :command stax-plan-revise
                                :description "revise stax plan"
                                :transient-key "xr")
             (cmdr-spec-command :category stax
                                :command stax-plan-signoff
                                :description "sign off stax plan"
                                :transient-key "xo")))

(cmdr-register-spec
  :name mcpkit
  :probe mcpkit-menu
  :feature mcpkit-menu
  :prefixes (("C-c r" . "robot")
             ("C-c r c" . "mcpkit"))
  :bindings (("C-c r c c" . mcpkit-menu)
             ("C-c r c l" . mcpkit-list-services)
             ("C-c r c s" . mcpkit-start-service)
             ("C-c r c k" . mcpkit-stop-service)
             ("C-c r c i" . mcpkit-init-services)
             ("C-c r c r" . mcpkit-restart-all-services)
             ("C-c r c p" . mcpkit-show-endpoint)
             ("C-c r c t" . mcpkit-stats-view-logs)
             ("C-c r c x" . execute-extended-mcpkit-command))
  :transient-suffixes ((mcpkit-menu mcpkit-menu (-1 -1 0) ("x" "extended mcpkit commands" execute-extended-mcpkit-command))))

(cmdr-register-spec
  :name logx
  :probe logx-show-logs
  :feature logx-view
  :bindings (("C-c t l" . logx-show-logs))
  :keymap-bindings ((logx-view logx-view-mode-map
                     ("x" . (cons "logx-commands" 'execute-extended-logx-command)))))

(cmdr-register-spec
  :name sprite
  :probe sprite-list
  :hooks ((sprite-state-global-mode-hook . annotated-completing-read-setup-history)
          (sprite-state-reload-hook . cmdr-spec-discover-soon))
  :settings ((popper-reference-buffers . (mcpkit-stats-mode logx-view-mode))
             (sprite-mode-map-prefix . ("C-c t z" . cmdr-mode-map)))
  :commands ((cmdr-spec-command :row 2
                                :category sprite
                                :command sprite-list
                                :description "sprite dashboard"
                                :transient-key "sd")
             (cmdr-spec-command :row 2
                                :category sprite
                                :command sprite-create
                                :description "spawn sprite"
                                :transient-key "ss")
             (cmdr-spec-command :row 2
                                :category sprite
                                :command sprite-open-frame
                                :description "open frame in sprite"
                                :transient-key "sf")))

(cmdr-register-spec
  :name arch
  :probe arch-list
  :hooks ((arch-elp-after-package-install-hook . cmdr-spec-discover-soon))
  :settings ((popper-reference-buffers . (arch-install-mode hitl-plan-mode)))
  :commands ((cmdr-spec-command :row 2
                                :category arch
                                :command arch-find-package
                                :description "arch package info"
                                :transient-key "li")
             (cmdr-spec-command :row 2
                                :category arch
                                :command arch-list
                                :description "arch package list"
                                :transient-key "ll")
             (cmdr-spec-command :row 2
                                :category arch
                                :command arch-updates
                                :description "pending system updates"
                                :transient-key "lu")
             (cmdr-spec-command :row 2
                                :category arch
                                :command arch-maintain-system
                                :description "maintain system and ELPA"
                                :transient-key "lm")
             (cmdr-spec-command :row 2
                                :category arch
                                :command arch-elp-upgrade-packages
                                :description "upgrade configured packages"
                                :exclude-from-transient t)))

(cmdr-register-spec
  :name elpaish
  :probe elpaish-menu
  :settings ((popper-reference-buffers . (elpaish-build-mode elpaish-check-mode elpaish-status-mode)))
  :transient-suffixes ((elpaish-menu elpaish-menu (-1 -1 0) ("x" "extended elpaish commands" execute-extended-elpaish-command))))

(cmdr-register-spec
  :name whitespace
  :probe toggle-local-whitespace-cleanup
  :settings ((whitespace-style . (face trailing tabs spaces lines newline missing-newline-at-eof empty space-mark tab-mark newline-mark)))
  :prefixes (("C-c t w" . "whitespace"))
  :bindings (("C-c t w c" . whitespace-cleanup)
             ("C-c t w t" . toggle-local-whitespace-cleanup)))

(cmdr-register-spec
  :name gptel
  :probe gptel
  :activate-hook #'cmdr-gptel-mcpkit-setup
  :prefixes (("C-c r" . "robot")
             ("C-c r g" . "gptel"))
  :bindings (("C-c r g g" . gptel)
             ("C-c r g r" . gptel-rewrite)
             ("C-c r g a" . gptel-agent)
             ("C-c r g w" . gptel-aibo-summon)
             ("C-c r g b" . execute-extended-gptel-set-backend-command)
             ("C-c r g x" . execute-extended-gptel-command))
  :keymap-bindings ((gptel gptel-mode-map
                     ("C-c m" . gptel-menu))))

(cmdr-register-spec
  :name ollama
  :probe ollama-list-models
  :prefixes (("C-c r" . "robot")
             ("C-c r o" . "ollama"))
  :bindings (("C-c r o o" . ollama-transient-menu)
             ("C-c r o s" . ollama-status)
             ("C-c r o l" . ollama-list-models)
             ("C-c r o p" . ollama-pull-model)
             ("C-c r o d" . ollama-delete-model)
             ("C-c r o c" . ollama-copy-model)
             ("C-c r o i" . ollama-show-model)
             ("C-c r o k" . ollama-check-server)
             ("C-c r o x" . execute-extended-ollama-command)))

(cmdr-register-spec
  :name ollama-tailnet
  :probe ollama-tailnet-models
  :prefixes (("C-c r" . "robot")
             ("C-c r o" . "ollama")
             ("C-c r o t" . "tailnet"))
  :bindings (("C-c r o t s" . ollama-tailnet-status)
             ("C-c r o t d" . ollama-tailnet-discover-hosts)
             ("C-c r o t p" . ollama-tailnet-pull-model)
             ("C-c r o t r" . ollama-tailnet-service-restart)
             ("C-c r o t t" . ollama-tailnet-service-status)
             ("C-c r o t b" . ollama-tailnet-set-gptel-backend)
             ("C-c r o t l" . ollama-tailnet-models)
             ("C-c r o t f" . ollama-tailnet-search-model)
             ("C-c r o t x" . execute-extended-ollama-tailnet-command))
  :transient-suffixes ((ollama-transient ollama-transient-menu (-1 0) ("x" "emacs ollama commands" execute-extended-ollama-command))))

(defun cmdr-hud-modeline-column-numbers ()
  "Show column numbers in the mode line."
  (column-number-mode 1))

(cmdr-register-spec
  :name hud-modeline
  :probe hud-modeline-mode
  :hooks ((hud-modeline-mode-hook . cmdr-hud-modeline-column-numbers))
  :prefixes (("C-c t" . "core")
             ("C-c t t" . "theme"))
  :bindings (("C-c t t i" . toggle-hud-modeline-icons)
             ("C-c t t s" . toggle-hud-modeline-show-buffer-size)))

(cmdr-register-spec
  :name arch-list
  :probe arch-list
  :prefixes (("C-c t" . "core"))
  :bindings (("C-c t a" . arch-list)))

(cmdr-register-spec
  :name arch-daemons
  :probe arch-daemons
  :prefixes (("C-c t" . "core"))
  :bindings (("C-c t s" . arch-daemons)))

;; The former `eglox' spec moved into eglox: its commands bind in
;; `eglox-global-mode-map' (eglox.el) and `eglox-global-mode' is enabled
;; from the user's init, so cmdr holds nothing for eglox.

(cmdr-register-spec
  :name tools
  :prefixes (("C-c t" . "core")
             ("C-c t t" . "theme")
             ("C-c h" . "docs"))
  :bindings (("C-c t t r" . disable-all-themes)
             ("C-c t k" . execute-extended-clipboard-command)
             ("C-c t e" . execute-extended-elpaish-command)
             ("C-c t j" . journalctl)
             ("C-c t c" . builder-compile)
             ("C-c h q" . kill-eldoc-and-help-buffers)))

(cmdr-register-spec
  :name emacs
  :doc "Emacs configuration and package maintenance commands."
  :commands ((cmdr-spec-command :row 2
                                :category emacs
                                :command builder-emacs-conf-recompile-all
                                :display-name "recompile-emacs-conf"
                                :description "recompile configuration"
                                :transient-key "er")
             (cmdr-spec-command :row 2
                                :category emacs
                                :command arch-elp-upgrade-packages
                                :display-name "upgrade-emacs-packages"
                                :description "upgrade packages"
                                :transient-key "eu")))

;; Small packages configured only through a mode hook.

(defun cmdr-erc-require-tracking ()
  "Load `tracking' for ERC buffers."
  (require 'tracking))

(defun cmdr-latex-setup ()
  "Enable reftex and line wrapping, and disable auto-fill, in LaTeX buffers."
  (turn-on-reftex)
  (visual-line-mode 1)
  (turn-off-auto-fill))

(cmdr-register-spec
  :name erc-tracking
  :probe tracking-mode
  :hooks ((erc-mode-hook . cmdr-erc-require-tracking)))

(cmdr-register-spec
  :name latex
  :probe LaTeX-mode
  :hooks ((LaTeX-mode-hook . cmdr-latex-setup)))

(cmdr-register-spec
  :name overmark
  :probe overmark-global-mode
  :hooks ((prog-mode-hook . overmark-global-mode)
          (text-mode-hook . overmark-global-mode)))

(cmdr-register-spec
  :name treesit-auto
  :probe treesit-auto-mode
  :hooks ((prog-mode-hook . treesit-auto-mode)))

(cmdr-register-spec
  :name dashux
  :probe dashux-setup-savehist
  :hooks ((savehist-mode-hook . dashux-setup-savehist)))

(defun cmdr-nerd-icons-completion-setup ()
  "Enable `nerd-icons-completion-mode' once, on first minibuffer use."
  (remove-hook 'minibuffer-setup-hook #'cmdr-nerd-icons-completion-setup)
  (cmdr-enable-modes 'nerd-icons-completion-mode))

(cmdr-register-spec
  :name nerd-icons-completion
  :probe nerd-icons-completion-mode
  :hooks ((minibuffer-setup-hook . cmdr-nerd-icons-completion-setup)))

(provide 'cmdr-integrations)
;;; cmdr-integrations.el ends here
