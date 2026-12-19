;;; agent-shell-workflow-multi-package.el --- Multi-package release workflow -*- lexical-binding: t -*-

;; Author: tycho garen
;; Maintainer: tychoish
;; Keywords: tools, agent-shell
;; Version: 0.1.0
;; URL: https://github.com/tychoish/agent-shell-workflow

;; This file is not part of GNU Emacs

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Coordinated multi-repository release workflow for `agent-shell-workflow'.
;; Supports:
;; - Resolving target repositories by `magit-dash' tag (e.g. `emacs'),
;;   workflow group, or explicit path list.
;; - Inspecting dirty and unpushed repositories and confirming the plan.
;; - Authoring commit series via shared session (`together'), serialized
;;   `agent-shell-queue' per-repo sessions (`serial'), or `gptel' proposals.
;; - Confirming and pushing commits, polling GitHub Actions CI classically,
;;   running `group-fix-ci' with a user diff-review gate until CI is green.
;; - Post-CI user choice to rebuild ELPAish (local or GitHub workflow + wait)
;;   followed by `arch-elpa-upgrade-packages', or upgrade directly.
;;
;; Load-time pure: starts no timers, processes, or prompts on `require'.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-shell-workflow)
(require 'agent-shell-workflow-utils)
(require 'agent-shell-workflow-ci-loop)
(eval-when-compile (require 'agent-shell-workflow))

(declare-function agent-shell-workflow-library--group-create-commit-pre-op
                  "agent-shell-workflow-library" (ctx &optional callback))
(declare-function agent-shell-workflow-library--group-fix-ci-pre-op
                  "agent-shell-workflow-github" (ctx &optional callback))
(declare-function agent-shell-workflow-library--resolve-repo-slug
                  "agent-shell-workflow-github" (&optional repo))
(declare-function agent-shell-workflow-resolve-repo-group
                  "agent-shell-workflow" (group))
(declare-function agent-shell-queue-item-id "agent-shell-queue-core" (item))
(declare-function hitl-ask "hitl" (&rest args))
(declare-function hitl-plan-add-op "hitl-plan" (plan op targets))
(declare-function hitl-plan-review "hitl-plan-ui" (plan &optional select))
(declare-function hitl-plan-ui-refresh-plan "hitl-plan-ui" (plan))
(declare-function gptel-request "gptel-request" (prompt &rest args))
(declare-function magit-dash-repo-tags "magit-dash" (repo))
(declare-function magit-dash-repo-path "magit-dash" (repo))
(declare-function elpaish-ops-rebuild "elpaish-ops" (&key package stream behind-only))
(declare-function elpaish-ops-workflow-run "elpaish-ops" (&optional workflow repo ref))
(declare-function arch-elpa-upgrade-packages "arch-elpa-bootstrap" (&rest args))

(defvar magit-dash-repo-list)
(defvar elpaish-github-repo-slug)
(defvar arch-elpa--active-plan)
(defvar arch-elpa-packages-list)
(defvar agent-shell-queue-item-done-hook)

(defgroup agent-shell-workflow-multi-package nil
  "Coordinated multi-repository commit, CI, and package upgrade workflow."
  :group 'agent-shell-workflow)

(defcustom agent-shell-workflow-multi-package-default-commit-mode 'together
  "Default commit authoring mode for multi-package runs.
Valid values are `together' (one shared session), `serial' (one
`agent-shell-queue' session per repository), and `gptel' (structured
proposals reviewed before committing)."
  :type '(choice (const :tag "Shared session (together)" together)
                 (const :tag "Per-repo serial queue" serial)
                 (const :tag "gptel commit proposals" gptel))
  :group 'agent-shell-workflow-multi-package)

(defcustom agent-shell-workflow-multi-package-poll-interval 30
  "Seconds between CI status poll checks while waiting for CI."
  :type 'integer
  :group 'agent-shell-workflow-multi-package)

(defcustom agent-shell-workflow-multi-package-max-ci-rounds 3
  "Maximum number of `fix-ci' repair cycles before halting."
  :type 'integer
  :group 'agent-shell-workflow-multi-package)

(defconst agent-shell-workflow-multi-package--failing-conclusions
  '("failure" "cancelled" "timed_out" "action_required" "startup_failure")
  "GitHub Actions conclusions treated as CI failures.")

(defconst agent-shell-workflow-multi-package--pending-statuses
  '("queued" "in_progress" "waiting" "pending" "requested")
  "GitHub Actions statuses treated as still running.")

(defconst agent-shell-workflow-multi-package--gptel-commit-schema
  '(:type "object"
    :properties
    (:commits
     (:type "array"
      :items
      (:type "object"
       :properties (:message (:type "string")
                    :files (:type "array" :items (:type "string")))
       :required ["message" "files"]))
     :summary (:type "string"))
    :required ["commits" "summary"])
  "JSON schema for structured `gptel' commit series proposals.")

(defvar agent-shell-workflow-multi-package--runs (make-hash-table :test #'equal)
  "Active and recent multi-package run state plists keyed by run ID.")

(defvar agent-shell-workflow-multi-package--serial-watchers (make-hash-table :test #'equal)
  "Map from terminal serial queue item ID to run ID.")

;;; Repository Resolution and Inspection

(defun agent-shell-workflow-multi-package--canonical-dir (dir)
  "Return expanded directory string for DIR with trailing slash."
  (file-name-as-directory (expand-file-name dir)))

(defun agent-shell-workflow-multi-package--package-name (dir)
  "Derive probable Emacs package symbol name from DIR basename."
  (let* ((base (file-name-nondirectory (directory-file-name dir)))
         (trimmed (replace-regexp-in-string "\\.el\\'" "" base)))
    (intern trimmed)))

(cl-defun agent-shell-workflow-multi-package-resolve-repos (&key tag group repos)
  "Resolve repository directory paths from TAG, GROUP, or REPOS.
REPOS takes precedence, then TAG (against `magit-dash-repo-list'), then
GROUP (via `agent-shell-workflow-resolve-repo-group').  Signals
`user-error' if no matching local directories are found."
  (let ((raw
         (cond
          ((consp repos) repos)
          (tag
           (unless (and (boundp 'magit-dash-repo-list)
                        (fboundp 'magit-dash-repo-tags)
                        (fboundp 'magit-dash-repo-path))
             (user-error "Tag resolution requires `magit-dash' to be loaded"))
           (let ((tag-sym (if (symbolp tag) tag (intern (format "%s" tag)))))
             (thread-last magit-dash-repo-list
               (seq-filter (lambda (r) (memq tag-sym (magit-dash-repo-tags r))))
               (seq-map #'magit-dash-repo-path))))
          (group
           (agent-shell-workflow-resolve-repo-group
            (if (stringp group) (intern group) group)))
          (t
           (list default-directory)))))
    (let ((dirs (thread-last raw
                  (seq-filter #'stringp)
                  (seq-map #'agent-shell-workflow-multi-package--canonical-dir)
                  (seq-filter #'file-directory-p)
                  seq-uniq)))
      (unless dirs
        (user-error "No local repositories resolved for multi-package workflow"))
      dirs)))

(defun agent-shell-workflow-multi-package--git-lines (dir &rest args)
  "Run Git with ARGS in DIR and return trimmed output string."
  (let ((default-directory dir))
    (or (ignore-errors (apply #'agent-shell-workflow-library--git-output args)) "")))

(defun agent-shell-workflow-multi-package--ahead-count (dir)
  "Return number of commits HEAD is ahead of upstream in DIR."
  (let ((counts (agent-shell-workflow-multi-package--git-lines
                 dir "rev-list" "--left-right" "--count" "@{u}...HEAD")))
    (if (string-match "\\`[0-9]+[ \t]+\\([0-9]+\\)\\'" counts)
        (string-to-number (match-string 1 counts))
      0)))

(defun agent-shell-workflow-multi-package--has-upstream-p (dir)
  "Return non-nil if HEAD in DIR has a configured upstream branch."
  (not (string-empty-p
        (agent-shell-workflow-multi-package--git-lines
         dir "rev-parse" "--abbrev-ref" "--symbolic-full-name" "@{u}"))))

(defun agent-shell-workflow-multi-package-inspect-repo (dir)
  "Inspect local Git state of repository at DIR.
Returns a plist describing `:dir', `:name', `:package-name', `:branch',
`:head', `:status', `:dirty-p', `:upstream-p', `:ahead', and `:slug'."
  (let* ((canon (agent-shell-workflow-multi-package--canonical-dir dir))
         (name (file-name-nondirectory (directory-file-name canon)))
         (status (agent-shell-workflow-multi-package--git-lines canon "status" "--short"))
         (diff (agent-shell-workflow-multi-package--git-lines canon "diff" "HEAD"))
         (dirty-p (agent-shell-workflow-library--git-dirty-p status diff))
         (branch (let ((b (agent-shell-workflow-multi-package--git-lines
                           canon "rev-parse" "--abbrev-ref" "HEAD")))
                   (if (string-empty-p b) "HEAD" b)))
         (head (agent-shell-workflow-multi-package--git-lines canon "rev-parse" "HEAD"))
         (upstream-p (agent-shell-workflow-multi-package--has-upstream-p canon))
         (ahead (if upstream-p
                    (agent-shell-workflow-multi-package--ahead-count canon)
                  (if (string-empty-p head) 0 1)))
         (slug (let ((default-directory canon))
                 (ignore-errors (agent-shell-workflow-library--resolve-repo-slug canon)))))
    (list :dir canon
          :name name
          :package-name (agent-shell-workflow-multi-package--package-name canon)
          :slug slug
          :branch branch
          :head head
          :status status
          :dirty-p (and dirty-p t)
          :upstream-p (and upstream-p t)
          :ahead ahead)))

;;; Pure CI Run Classification & GPTel Parsing

(defun agent-shell-workflow-multi-package--sha-match-p (run-sha expected-sha)
  "Return non-nil when RUN-SHA matches EXPECTED-SHA."
  (and (stringp run-sha)
       (stringp expected-sha)
       (not (string-empty-p run-sha))
       (not (string-empty-p expected-sha))
       (or (string-prefix-p run-sha expected-sha)
           (string-prefix-p expected-sha run-sha))))

(defun agent-shell-workflow-multi-package--classify-ci-runs (runs expected-sha)
  "Classify GitHub Actions RUNS list for EXPECTED-SHA.
Returns a plist (:verdict SYM :actual-sha STR :failing-checks LIST
:failing-runs LIST :runs LIST) compatible with `agent-shell-workflow-ci-loop'."
  (let* ((matching (seq-filter
                    (lambda (r)
                      (agent-shell-workflow-multi-package--sha-match-p
                       (map-elt r 'headSha) expected-sha))
                    runs))
         (pending (seq-filter
                   (lambda (r)
                     (let ((st (map-elt r 'status))
                           (conc (map-elt r 'conclusion)))
                       (or (member st agent-shell-workflow-multi-package--pending-statuses)
                           (null conc)
                           (string-empty-p (format "%s" conc)))))
                   matching))
         (failing (seq-filter
                   (lambda (r)
                     (member (map-elt r 'conclusion)
                             agent-shell-workflow-multi-package--failing-conclusions))
                   matching)))
    (cond
     ((null matching)
      (list :verdict 'pending
            :actual-sha expected-sha
            :runs nil
            :failing-checks nil
            :reason "awaiting-ci-registration"))
     (pending
      (list :verdict 'pending
            :actual-sha expected-sha
            :runs matching
            :failing-checks nil
            :reason "ci-in-progress"))
     (failing
      (list :verdict 'failed
            :actual-sha expected-sha
            :runs matching
            :failing-runs failing
            :failing-checks
            (seq-map (lambda (r)
                       (list :name (or (map-elt r 'displayTitle)
                                       (format "run-%s" (map-elt r 'databaseId)))
                             :conclusion (map-elt r 'conclusion)
                             :url (map-elt r 'url)))
                     failing)))
     (t
      (list :verdict 'succeeded
            :actual-sha expected-sha
            :runs matching
            :failing-checks nil)))))

(defun agent-shell-workflow-multi-package--parse-gptel-commits (response)
  "Parse structured JSON RESPONSE from `gptel-request' into commit specs.
Returns (:summary STR :commits ((:message STR :files LIST) ...)) or nil."
  (when (stringp response)
    (when-let* ((parsed (ignore-errors
                          (json-parse-string response
                                             :object-type 'plist
                                             :array-type 'list)))
                (raw-commits (plist-get parsed :commits)))
      (let ((valid (seq-filter
                    (lambda (c)
                      (and (stringp (plist-get c :message))
                           (not (string-empty-p (string-trim (plist-get c :message))))
                           (listp (plist-get c :files))
                           (seq-every-p #'stringp (plist-get c :files))))
                    raw-commits)))
        (when valid
          (list :summary (or (plist-get parsed :summary) "")
                :commits valid))))))

;;; HITL / Interactive Prompt Adapter

(cl-defun agent-shell-workflow-multi-package--prompt-user
    (&key id prompt options default-value callback)
  "Ask the user PROMPT with OPTIONS and invoke CALLBACK with the choice.
ID identifies the `hitl-ask' request when available and DEFAULT-VALUE
selects the default option; otherwise falls back to
`annotated-completing-read' or `completing-read'."
  (if (fboundp 'hitl-ask)
      (hitl-ask
       :id id
       :prompt prompt
       :kind :single-choice
       :options options
       :default-value (or default-value (car options))
       :callback (lambda (choice _q) (funcall callback choice)))
    (let* ((table (seq-map (lambda (opt) (cons opt "")) options))
           (choice (if (fboundp 'annotated-completing-read)
                       (annotated-completing-read
                        table
                        :prompt (concat prompt "\nChoice: ")
                        :default (or default-value (car options))
                        :require-match t)
                     (completing-read
                      (concat prompt "\nChoice: ")
                      options nil t nil nil
                      (or default-value (car options))))))
      (funcall callback choice))))

;;; Run Store & Lifecycle Helpers

(defun agent-shell-workflow-multi-package--get-run (run-id)
  "Return mutable run plist for RUN-ID, or signal `user-error'."
  (or (map-elt agent-shell-workflow-multi-package--runs run-id)
      (user-error "Unknown multi-package workflow run: %s" run-id)))

(defun agent-shell-workflow-multi-package--set-state (run state &optional err)
  "Transition RUN plist to STATE and optionally record ERR message.
Returns the updated RUN."
  (plist-put run :state state)
  (when err
    (plist-put run :error err))
  run)

(defun agent-shell-workflow-multi-package--cancel-timer (run)
  "Cancel any active CI polling timer on RUN."
  (when-let* ((tm (plist-get run :poll-timer)))
    (when (timerp tm)
      (cancel-timer tm))
    (plist-put run :poll-timer nil)))

(defun agent-shell-workflow-multi-package--inspect-all (dirs)
  "Inspect all repository paths in DIRS and partition by working-tree state.
Returns (:infos LIST :dirty LIST :unpushed LIST :clean LIST)."
  (let* ((infos (seq-map #'agent-shell-workflow-multi-package-inspect-repo dirs))
         (dirty (seq-filter (lambda (i) (plist-get i :dirty-p)) infos))
         (unpushed (seq-filter (lambda (i)
                                 (and (not (plist-get i :dirty-p))
                                      (> (or (plist-get i :ahead) 0) 0)))
                               infos))
         (clean (seq-filter (lambda (i)
                              (and (not (plist-get i :dirty-p))
                                   (zerop (or (plist-get i :ahead) 0))))
                            infos)))
    (list :infos infos :dirty dirty :unpushed unpushed :clean clean)))

(defun agent-shell-workflow-multi-package--format-summary (part)
  "Format partitioned repository inspection PART into a readable summary."
  (let ((dirty (plist-get part :dirty))
        (unpushed (plist-get part :unpushed))
        (clean (plist-get part :clean)))
    (string-join
     (delq nil
           (list
            (when dirty
              (concat "Dirty repositories:\n"
                      (mapconcat (lambda (i)
                                   (format "  - %s [%s]\n%s"
                                           (plist-get i :name)
                                           (plist-get i :branch)
                                           (plist-get i :status)))
                                 dirty "\n")))
            (when unpushed
              (concat "Clean repositories with unpushed commits:\n"
                      (mapconcat (lambda (i)
                                   (format "  - %s [%s] (%d ahead)"
                                           (plist-get i :name)
                                           (plist-get i :branch)
                                           (plist-get i :ahead)))
                                 unpushed "\n")))
            (when clean
              (format "Clean & up-to-date (skipped for commit): %s"
                      (mapconcat (lambda (i) (plist-get i :name)) clean ", ")))))
     "\n\n")))

;;; Async Git & GitHub Execution Helpers

(defun agent-shell-workflow-multi-package--run-git-async-list (dirs args-fn callback)
  "Run git command returned by ARGS-FN across DIRS asynchronously.
Calls CALLBACK with an alist of (DIR . (:ok BOOL :output STR))."
  (let ((remaining (copy-sequence dirs))
        (results nil))
    (if (null remaining)
        (funcall callback nil)
      (cl-labels ((step (rest)
                    (if (null rest)
                        (funcall callback (nreverse results))
                      (let* ((dir (car rest))
                             (args (funcall args-fn dir))
                             (default-directory dir)
                             (buf (generate-new-buffer " *asw-mp-git*")))
                        (make-process
                         :name (format "asw-mp-git-%s" (file-name-nondirectory
                                                        (directory-file-name dir)))
                         :buffer buf
                         :command (cons "git" args)
                         :noquery t
                         :sentinel
                         (lambda (proc _event)
                           (when (memq (process-status proc) '(exit signal))
                             (let ((ok (and (eq (process-status proc) 'exit)
                                            (zerop (process-exit-status proc))))
                                   (out (if (buffer-live-p buf)
                                            (with-current-buffer buf
                                              (string-trim (buffer-string)))
                                          "")))
                               (when (buffer-live-p buf) (kill-buffer buf))
                               (push (cons dir (list :ok ok :output out)) results)
                               (step (cdr rest))))))))))
        (step remaining)))))

(defun agent-shell-workflow-multi-package--fetch-runs-async (slug callback)
  "Fetch recent GitHub Actions runs for SLUG asynchronously.
Invokes CALLBACK with the parsed list of run alists (or nil)."
  (if (not (and slug (executable-find "gh" t)))
      (funcall callback nil)
    (let ((buf (generate-new-buffer " *asw-mp-gh*")))
      (make-process
       :name (format "asw-mp-gh-%s" slug)
       :buffer buf
       :command (list "gh" "run" "list"
                      "--repo" slug
                      "--limit" "20"
                      "--json"
                      "databaseId,displayTitle,status,conclusion,headBranch,headSha,createdAt,updatedAt,startedAt,url")
       :noquery t
       :sentinel
       (lambda (proc _event)
         (when (memq (process-status proc) '(exit signal))
           (let* ((raw (if (buffer-live-p buf)
                           (with-current-buffer buf (buffer-string))
                         ""))
                  (parsed (when (and (eq (process-status proc) 'exit)
                                     (zerop (process-exit-status proc))
                                     (not (string-empty-p raw)))
                            (ignore-errors
                              (json-parse-string raw
                                                 :object-type 'alist
                                                 :array-type 'list)))))
             (when (buffer-live-p buf) (kill-buffer buf))
             (funcall callback (and (listp parsed) parsed)))))))))

;;; Step 1 & 2: Commit Phase (Together / Serial / GPTel)

(defun agent-shell-workflow-multi-package--mode-label (mode)
  "Return human-readable option string for commit MODE."
  (pcase mode
    ('together "Commit via shared session (together)")
    ('serial "Commit via per-repo agent-shell-queue (serial)")
    ('gptel "Propose commits via gptel & confirm")
    (_ "Commit via shared session (together)")))

(defun agent-shell-workflow-multi-package--label-to-mode (choice)
  "Convert prompt CHOICE string back to commit mode symbol."
  (cond
   ((string-match-p "serial" choice) 'serial)
   ((string-match-p "gptel" choice) 'gptel)
   ((string-match-p "together\\|shared" choice) 'together)
   (t nil)))

(defun agent-shell-workflow-multi-package--dispatch-commit (run-id mode)
  "Execute the commit phase for RUN-ID using commit MODE."
  (let* ((run (agent-shell-workflow-multi-package--get-run run-id))
         (dirty (plist-get run :dirty-repos)))
    (plist-put run :commit-mode mode)
    (agent-shell-workflow-multi-package--set-state run 'committing)
    (cond
     ((null dirty)
      (agent-shell-workflow-multi-package--on-commit-done run-id))
     ((eq mode 'together)
      (agent-shell-workflow-dispatch
       'multi-package-commit
       :repos dirty
       :args (list :multi-package-run-id run-id)))
     ((eq mode 'serial)
      (agent-shell-workflow-multi-package--dispatch-serial-commits run-id dirty))
     ((eq mode 'gptel)
      (agent-shell-workflow-multi-package--dispatch-gptel-commits run-id dirty))
     (t
      (user-error "Unsupported commit mode: %S" mode)))))

(defun agent-shell-workflow-multi-package--on-queue-item-done (_buf-name item)
  "Watch `agent-shell-queue-item-done-hook' for serial commit completion of ITEM."
  (when-let* ((id (and item
                       (if (and (recordp item)
                                (fboundp 'agent-shell-queue-item-id))
                           (ignore-errors (agent-shell-queue-item-id item))
                         (plist-get item :id))))
              (run-id (map-elt agent-shell-workflow-multi-package--serial-watchers id)))
    (map-delete agent-shell-workflow-multi-package--serial-watchers id)
    (when (zerop (hash-table-count agent-shell-workflow-multi-package--serial-watchers))
      (remove-hook 'agent-shell-queue-item-done-hook
                   #'agent-shell-workflow-multi-package--on-queue-item-done))
    (agent-shell-workflow-multi-package--on-commit-done run-id)))

(defun agent-shell-workflow-multi-package--dispatch-serial-commits (run-id dirty-dirs)
  "Queue per-repo `group-create-commit-series' turns for DIRTY-DIRS in RUN-ID."
  (let* ((dispatched (agent-shell-workflow-dispatch-group
                      'group-create-commit-series dirty-dirs :serial t))
         (last-item-id (car (last (delq nil (seq-map #'cdr dispatched))))))
    (if (or (stringp last-item-id) (symbolp last-item-id))
        (progn
          (setf (map-elt agent-shell-workflow-multi-package--serial-watchers
                         last-item-id)
                run-id)
          (add-hook 'agent-shell-queue-item-done-hook
                    #'agent-shell-workflow-multi-package--on-queue-item-done))
      ;; If queue returned no trackable item ID, proceed to push confirmation.
      (agent-shell-workflow-multi-package--on-commit-done run-id))))

(defun agent-shell-workflow-multi-package--apply-gptel-proposals (run-id proposals)
  "Apply approved `gptel' commit PROPOSALS across dirty repos for RUN-ID."
  (seq-do
   (lambda (entry)
     (let* ((dir (car entry))
            (commits (plist-get (cdr entry) :commits))
            (default-directory dir))
       (seq-do
        (lambda (commit)
          (let ((files (plist-get commit :files))
                (msg (plist-get commit :message)))
            (when files
              (apply #'agent-shell-workflow-library--git-output
                     (append '("add" "--") files))
              (agent-shell-workflow-library--git-output "commit" "-m" msg))))
        commits)))
   proposals)
  (agent-shell-workflow-multi-package--on-commit-done run-id))

(defun agent-shell-workflow-multi-package--dispatch-gptel-commits (run-id dirty-dirs)
  "Generate structured commit proposals via `gptel-request' for DIRTY-DIRS.
Associates the pending proposal batch with RUN-ID."
  (unless (fboundp 'gptel-request)
    (user-error "Commit mode `gptel' requires `gptel' to be loaded"))
  (let ((pending (length dirty-dirs))
        (proposals nil)
        (errors nil))
    (seq-do
     (lambda (dir)
       (let* ((default-directory dir)
              (status (agent-shell-workflow-multi-package--git-lines dir "status" "--short"))
              (diff (agent-shell-workflow-multi-package--git-lines dir "diff" "HEAD"))
              (log (agent-shell-workflow-multi-package--git-lines dir "log" "--oneline" "-n" "5"))
              (prompt (format
                       "Propose a logical series of conventional commits for `%s`.
Status:\n%s\n\nDiff:\n%s\n\nRecent log:\n%s\n
Return JSON with `summary` and `commits` ([{message, files}])."
                       dir status diff log)))
         (gptel-request
          prompt
          :schema agent-shell-workflow-multi-package--gptel-commit-schema
          :callback
          (lambda (resp _info)
            (let ((parsed (agent-shell-workflow-multi-package--parse-gptel-commits resp)))
              (if parsed
                  (push (cons dir parsed) proposals)
                (push (cons dir (or resp "invalid gptel response")) errors))
              (cl-decf pending)
              (when (zerop pending)
                (if errors
                    (let ((run (agent-shell-workflow-multi-package--get-run run-id)))
                      (agent-shell-workflow-multi-package--set-state
                       run 'blocked
                       (format "gptel proposal failed: %S" errors))
                      (message "Multi-package workflow %s blocked: gptel proposal failed"
                               run-id))
                  (let ((ordered (nreverse proposals)))
                    (agent-shell-workflow-multi-package--prompt-user
                     :id (format "mp-gptel-%s" run-id)
                     :prompt
                     (format "Review proposed gptel commit series:\n\n%s\n\nApply commits?"
                             (mapconcat
                              (lambda (e)
                                (format "### %s\n%s"
                                        (car e)
                                        (mapconcat
                                         (lambda (c)
                                           (format "  * %s [%s]"
                                                   (plist-get c :message)
                                                   (string-join (plist-get c :files) ", ")))
                                         (plist-get (cdr e) :commits)
                                         "\n")))
                              ordered "\n\n"))
                     :options '("Apply commits" "Cancel")
                     :default-value "Apply commits"
                     :callback
                     (lambda (choice)
                       (if (equal choice "Apply commits")
                           (agent-shell-workflow-multi-package--apply-gptel-proposals
                            run-id ordered)
                         (agent-shell-workflow-multi-package-cancel run-id))))))))))))
     dirty-dirs)))

;;; Step 3: Push Confirmation & Push

(defun agent-shell-workflow-multi-package--on-commit-done (run-id)
  "Re-inspect candidate repos for RUN-ID and prompt to confirm push."
  (let* ((run (agent-shell-workflow-multi-package--get-run run-id))
         (candidates (seq-uniq (append (plist-get run :dirty-repos)
                                       (plist-get run :unpushed-repos))))
         (part (agent-shell-workflow-multi-package--inspect-all candidates))
         (infos (plist-get part :infos))
         (still-dirty (plist-get part :dirty))
         (to-push (seq-filter (lambda (i) (> (or (plist-get i :ahead) 0) 0)) infos)))
    (plist-put run :push-repos (seq-map (lambda (i) (plist-get i :dir)) to-push))
    (if (null to-push)
        (progn
          (message "Multi-package run %s: no unpushed commits; moving to post-CI options" run-id)
          (agent-shell-workflow-multi-package--prompt-post-ci run-id))
      (agent-shell-workflow-multi-package--set-state run 'awaiting-push-confirm)
      (let ((summary
             (mapconcat
              (lambda (i)
                (let* ((dir (plist-get i :dir))
                       (range (if (plist-get i :upstream-p) "@{u}..HEAD" "-n 3"))
                       (commits (agent-shell-workflow-multi-package--git-lines
                                 dir "log" "--oneline" range)))
                  (format "- %s [%s]%s:\n%s"
                          (plist-get i :name)
                          (plist-get i :branch)
                          (if (plist-get i :dirty-p) " (STILL DIRTY)" "")
                          (if (string-empty-p commits) "  (new commits)" commits))))
              to-push "\n\n")))
        (agent-shell-workflow-multi-package--prompt-user
         :id (format "mp-push-%s" run-id)
         :prompt (format "Ready to push %d repository(ies)%s:\n\n%s"
                         (length to-push)
                         (if still-dirty " (warning: some repos still have uncommitted changes)" "")
                         summary)
         :options '("Push and watch CI" "Skip CI & go to ELPAish/Upgrade" "Cancel")
         :default-value "Push and watch CI"
         :callback
         (lambda (choice)
           (cond
            ((equal choice "Push and watch CI")
             (agent-shell-workflow-multi-package--push-repos
              run-id (plist-get run :push-repos)))
            ((equal choice "Skip CI & go to ELPAish/Upgrade")
             (agent-shell-workflow-multi-package--prompt-post-ci run-id))
            (t
             (agent-shell-workflow-multi-package-cancel run-id)))))))))

(defun agent-shell-workflow-multi-package--push-repos (run-id dirs)
  "Push DIRS asynchronously for RUN-ID, then begin CI polling."
  (let ((run (agent-shell-workflow-multi-package--get-run run-id)))
    (agent-shell-workflow-multi-package--set-state run 'pushing)
    (agent-shell-workflow-multi-package--run-git-async-list
     dirs
     (lambda (dir)
       (let ((info (agent-shell-workflow-multi-package-inspect-repo dir)))
         (if (plist-get info :upstream-p)
             '("push")
           (list "push" "-u" "origin" (plist-get info :branch)))))
     (lambda (push-results)
       (let ((failed (seq-filter (lambda (r) (not (plist-get (cdr r) :ok))) push-results)))
         (if failed
             (progn
               (agent-shell-workflow-multi-package--set-state
                run 'blocked
                (format "Git push failed for: %s"
                        (mapconcat (lambda (f)
                                     (format "%s (%s)" (car f) (plist-get (cdr f) :output)))
                                   failed "; ")))
               (message "Multi-package run %s blocked: %s"
                        run-id (plist-get run :error)))
           (let ((ci-table (or (plist-get run :ci-states)
                               (make-hash-table :test #'equal))))
             (seq-do
              (lambda (dir)
                (let* ((info (agent-shell-workflow-multi-package-inspect-repo dir))
                       (existing (map-elt ci-table dir))
                       (loop (or (and existing
                                      (plist-get
                                       (agent-shell-workflow-ci-loop-after-repair
                                        existing
                                        (list :local-head (plist-get info :head)
                                              :remote-sha (plist-get info :head)
                                              :dirty-p (plist-get info :dirty-p)))
                                       :loop))
                                 (agent-shell-workflow-ci-loop-activate
                                  (agent-shell-workflow-ci-loop-stage
                                   :id (format "%s-%s" run-id (plist-get info :name))
                                   :repository (or (plist-get info :slug) (plist-get info :name))
                                   :branch (plist-get info :branch)
                                   :expected-sha (plist-get info :head)
                                   :resource dir)))))
                  (setf (map-elt ci-table dir) loop)))
              dirs)
             (plist-put run :ci-states ci-table)
             (plist-put run :ci-watch-repos dirs)
             (agent-shell-workflow-multi-package--start-ci-poll run-id))))))))

;;; Step 4 & 5: Classical CI Wait, fix-ci, and Review Loop

(defun agent-shell-workflow-multi-package--start-ci-poll (run-id)
  "Begin periodic non-blocking CI status polling for RUN-ID."
  (let* ((run (agent-shell-workflow-multi-package--get-run run-id))
         (interval (or (plist-get run :poll-interval)
                       agent-shell-workflow-multi-package-poll-interval)))
    (agent-shell-workflow-multi-package--cancel-timer run)
    (agent-shell-workflow-multi-package--set-state run 'waiting-ci)
    (message "Multi-package run %s: waiting for CI on %d repo(s) (polling every %ds)"
             run-id (length (plist-get run :ci-watch-repos)) interval)
    (plist-put run :poll-timer
               (run-with-timer
                (min 10 interval) interval
                (lambda ()
                  (agent-shell-workflow-multi-package--poll-ci-tick run-id))))))

(defun agent-shell-workflow-multi-package--poll-ci-tick (run-id)
  "Poll GitHub Actions runs once for every waiting repo in RUN-ID."
  (let ((run (map-elt agent-shell-workflow-multi-package--runs run-id)))
    (when (and run (eq (plist-get run :state) 'waiting-ci))
      (let* ((ci-table (plist-get run :ci-states))
             (dirs (seq-filter
                    (lambda (d)
                      (let ((st (plist-get (map-elt ci-table d) :state)))
                        (eq st 'active)))
                    (plist-get run :ci-watch-repos)))
             (pending-fetches (length dirs)))
        (if (zerop pending-fetches)
            (agent-shell-workflow-multi-package--evaluate-ci-round run-id)
          (seq-do
           (lambda (dir)
             (let* ((loop (map-elt ci-table dir))
                    (slug (plist-get loop :repository))
                    (sha (plist-get loop :expected-sha)))
               (agent-shell-workflow-multi-package--fetch-runs-async
                slug
                (lambda (runs)
                  (when (eq (plist-get run :state) 'waiting-ci)
                    (let* ((obs (agent-shell-workflow-multi-package--classify-ci-runs runs sha))
                           (step (agent-shell-workflow-ci-loop-step-observation loop obs)))
                      (setf (map-elt ci-table dir) (plist-get step :loop)))
                    (cl-decf pending-fetches)
                    (when (zerop pending-fetches)
                      (agent-shell-workflow-multi-package--evaluate-ci-round run-id)))))))
           dirs))))))

(defun agent-shell-workflow-multi-package--evaluate-ci-round (run-id)
  "Evaluate aggregated CI loop states for RUN-ID after a poll cycle."
  (let* ((run (agent-shell-workflow-multi-package--get-run run-id))
         (ci-table (plist-get run :ci-states))
         (dirs (plist-get run :ci-watch-repos))
         (still-active nil)
         (failed-dirs nil)
         (blocked-dirs nil))
    (seq-do
     (lambda (dir)
       (let* ((loop (map-elt ci-table dir))
              (st (plist-get loop :state)))
         (cond
          ((eq st 'completed) nil)
          ((memq st '(blocked expired)) (push dir blocked-dirs))
          ((plist-get loop :active-attempt) (push dir failed-dirs))
          (t (push dir still-active)))))
     dirs)
    (cond
     (still-active
      ;; Keep waiting until all active repos finish their CI run.
      nil)
     (failed-dirs
      (agent-shell-workflow-multi-package--cancel-timer run)
      (let ((round (1+ (or (plist-get run :ci-round) 0)))
            (max-rounds (or (plist-get run :max-ci-rounds)
                            agent-shell-workflow-multi-package-max-ci-rounds)))
        (if (> round max-rounds)
            (progn
              (agent-shell-workflow-multi-package--set-state
               run 'blocked
               (format "Exceeded max CI repair rounds (%d)" max-rounds))
              (message "Multi-package run %s blocked: max CI rounds exceeded" run-id))
          (plist-put run :ci-round round)
          (plist-put run :failing-repos (nreverse failed-dirs))
          (agent-shell-workflow-multi-package--dispatch-fix-ci run-id))))
     (blocked-dirs
      (agent-shell-workflow-multi-package--cancel-timer run)
      (agent-shell-workflow-multi-package--set-state
       run 'blocked
       (format "CI loop blocked/expired on: %s"
               (string-join (nreverse blocked-dirs) ", ")))
      (message "Multi-package run %s blocked: %s" run-id (plist-get run :error)))
     (t
      (agent-shell-workflow-multi-package--cancel-timer run)
      (message "Multi-package run %s: all CI runs green!" run-id)
      (agent-shell-workflow-multi-package--prompt-post-ci run-id)))))

(defun agent-shell-workflow-multi-package--dispatch-fix-ci (run-id)
  "Dispatch `multi-package-fix-ci' across failing repos in RUN-ID."
  (let* ((run (agent-shell-workflow-multi-package--get-run run-id))
         (failing (plist-get run :failing-repos)))
    (agent-shell-workflow-multi-package--set-state run 'fixing-ci)
    (agent-shell-workflow-dispatch
     'multi-package-fix-ci
     :repos failing
     :args (list :multi-package-run-id run-id))))

(defun agent-shell-workflow-multi-package--on-fix-ci-done (run-id)
  "Present `fix-ci' diffs/commits in RUN-ID for user review before pushing."
  (let* ((run (agent-shell-workflow-multi-package--get-run run-id))
         (failing (plist-get run :failing-repos))
         (summary
          (mapconcat
           (lambda (dir)
             (let* ((info (agent-shell-workflow-multi-package-inspect-repo dir))
                    (diff (agent-shell-workflow-multi-package--git-lines dir "diff" "HEAD"))
                    (new-log (if (plist-get info :upstream-p)
                                 (agent-shell-workflow-multi-package--git-lines
                                  dir "log" "--oneline" "@{u}..HEAD")
                               "")))
               (format "### %s [%s]\nStatus:\n%s\n\nNew commits:\n%s\n\nDiff:\n%s"
                       (plist-get info :name)
                       (plist-get info :branch)
                       (if (string-empty-p (plist-get info :status)) "(clean)" (plist-get info :status))
                       (if (string-empty-p new-log) "(none)" new-log)
                       (if (string-empty-p diff) "(no uncommitted diff)" diff))))
           failing "\n\n")))
    (agent-shell-workflow-multi-package--set-state run 'awaiting-fix-review)
    (agent-shell-workflow-multi-package--prompt-user
     :id (format "mp-fix-review-%s-%d" run-id (or (plist-get run :ci-round) 1))
     :prompt (format "Review CI fixes (round %d) before pushing:\n\n%s"
                     (or (plist-get run :ci-round) 1) summary)
     :options '("Approve, commit, and push fixes" "Re-run fix-ci" "Abort workflow")
     :default-value "Approve, commit, and push fixes"
     :callback
     (lambda (choice)
       (cond
        ((equal choice "Approve, commit, and push fixes")
         (seq-do
          (lambda (dir)
            (let* ((info (agent-shell-workflow-multi-package-inspect-repo dir))
                   (default-directory dir))
              (when (plist-get info :dirty-p)
                (agent-shell-workflow-library--git-output "add" "-A")
                (agent-shell-workflow-library--git-output
                 "commit" "-m" (format "fix(ci): repair CI failure (round %d)"
                                       (or (plist-get run :ci-round) 1))))))
          failing)
         (agent-shell-workflow-multi-package--push-repos run-id failing))
        ((equal choice "Re-run fix-ci")
         (agent-shell-workflow-multi-package--dispatch-fix-ci run-id))
        (t
         (agent-shell-workflow-multi-package-cancel run-id)))))))

;;; Step 6: Post-CI ELPAish Rebuild + arch-elpa-upgrade-packages

(defun agent-shell-workflow-multi-package--upgrade-targets (run)
  "Return list of installed package symbols corresponding to RUN's repos."
  (let* ((dirs (plist-get run :repos))
         (candidates (seq-map #'agent-shell-workflow-multi-package--package-name dirs)))
    (if (boundp 'arch-elpa-packages-list)
        (seq-filter (lambda (p) (memq p arch-elpa-packages-list)) candidates)
      candidates)))

(defun agent-shell-workflow-multi-package--run-arch-upgrade (run-id &optional refresh)
  "Run or append to the `arch-elpa-upgrade-packages' plan for RUN-ID.
When REFRESH is non-nil, pass `:refresh t' to `arch-elpa-upgrade-packages'."
  (let* ((run (agent-shell-workflow-multi-package--get-run run-id))
         (pkgs (agent-shell-workflow-multi-package--upgrade-targets run)))
    (agent-shell-workflow-multi-package--set-state run 'upgrading-packages)
    (cond
     ((and (boundp 'arch-elpa--active-plan)
           arch-elpa--active-plan
           (fboundp 'hitl-plan-add-op)
           pkgs)
      (hitl-plan-add-op
       arch-elpa--active-plan 'upgrade
       (seq-map (lambda (pkg) (list :pkg pkg :force nil)) pkgs))
      (when (fboundp 'hitl-plan-ui-refresh-plan)
        (hitl-plan-ui-refresh-plan arch-elpa--active-plan))
      (when (fboundp 'hitl-plan-review)
        (hitl-plan-review arch-elpa--active-plan nil))
      (agent-shell-workflow-multi-package--set-state run 'completed)
      (message "Multi-package run %s: appended %d package(s) to active arch-elpa plan"
               run-id (length pkgs)))
     ((fboundp 'arch-elpa-upgrade-packages)
      (apply #'arch-elpa-upgrade-packages
             (append pkgs (list :refresh (and refresh t) :async t)))
      (agent-shell-workflow-multi-package--set-state run 'completed)
      (message "Multi-package run %s: started arch-elpa-upgrade-packages plan" run-id))
     (t
      (agent-shell-workflow-multi-package--set-state
       run 'blocked "arch-elpa-upgrade-packages is not available")
      (message "Multi-package run %s: arch-elpa-upgrade-packages unavailable" run-id)))))

(defun agent-shell-workflow-multi-package--wait-elpaish-ci (run-id repo-slug)
  "Poll GitHub Actions for ELPAish REPO-SLUG until latest run completes.
Advances RUN-ID to `arch-elpa-upgrade-packages' on success."
  (let* ((run (agent-shell-workflow-multi-package--get-run run-id))
         (interval (or (plist-get run :poll-interval)
                       agent-shell-workflow-multi-package-poll-interval)))
    (agent-shell-workflow-multi-package--cancel-timer run)
    (agent-shell-workflow-multi-package--set-state run 'waiting-elpaish-ci)
    (plist-put run :poll-timer
               (run-with-timer
                (min 10 interval) interval
                (lambda ()
                  (when (eq (plist-get run :state) 'waiting-elpaish-ci)
                    (agent-shell-workflow-multi-package--fetch-runs-async
                     repo-slug
                     (lambda (runs)
                       (when-let* ((latest (car runs)))
                         (let ((st (map-elt latest 'status))
                               (conc (map-elt latest 'conclusion)))
                           (unless (or (member st agent-shell-workflow-multi-package--pending-statuses)
                                       (null conc)
                                       (string-empty-p (format "%s" conc)))
                             (agent-shell-workflow-multi-package--cancel-timer run)
                             (if (member conc agent-shell-workflow-multi-package--failing-conclusions)
                                 (progn
                                   (agent-shell-workflow-multi-package--set-state
                                    run 'blocked
                                    (format "ELPAish workflow failed (%s)" conc))
                                   (message "Multi-package run %s: ELPAish workflow failed (%s)"
                                            run-id conc))
                               (agent-shell-workflow-multi-package--run-arch-upgrade
                                run-id t)))))))))))))

(defun agent-shell-workflow-multi-package--prompt-post-ci (run-id)
  "Prompt user for post-CI ELPAish rebuild and upgrade choice in RUN-ID."
  (let* ((run (agent-shell-workflow-multi-package--get-run run-id))
         (pkgs (agent-shell-workflow-multi-package--upgrade-targets run)))
    (agent-shell-workflow-multi-package--set-state run 'awaiting-post-ci-choice)
    (agent-shell-workflow-multi-package--prompt-user
     :id (format "mp-post-ci-%s" run-id)
     :prompt (format "CI is green. Choose post-CI step for %s:"
                     (if pkgs
                         (mapconcat #'symbol-name pkgs ", ")
                       "ELPA packages"))
     :options '("Rebuild ELPAish locally & wait, then arch-elpa-upgrade-packages"
                "Dispatch ELPAish GitHub workflow & wait, then arch-elpa-upgrade-packages"
                "Run arch-elpa-upgrade-packages directly"
                "Complete without upgrading")
     :default-value "Rebuild ELPAish locally & wait, then arch-elpa-upgrade-packages"
     :callback
     (lambda (choice)
       (cond
        ((string-match-p "locally" choice)
         (if (not (fboundp 'elpaish-ops-rebuild))
             (progn
               (agent-shell-workflow-multi-package--set-state
                run 'blocked "elpaish-ops-rebuild is not available")
               (message "Multi-package run %s: elpaish-ops-rebuild unavailable" run-id))
           (agent-shell-workflow-multi-package--set-state run 'rebuilding-elpaish)
           (let ((res (elpaish-ops-rebuild
                       :behind-only t
                       :stream (or (plist-get run :elpaish-stream) 'snapshot))))
             (if (equal (plist-get res :status) "error")
                 (progn
                   (agent-shell-workflow-multi-package--set-state
                    run 'blocked (format "ELPAish rebuild failed: %S" (plist-get res :errors)))
                   (message "Multi-package run %s: ELPAish rebuild failed" run-id))
               (agent-shell-workflow-multi-package--run-arch-upgrade run-id t)))))
        ((string-match-p "GitHub workflow" choice)
         (if (not (fboundp 'elpaish-ops-workflow-run))
             (progn
               (agent-shell-workflow-multi-package--set-state
                run 'blocked "elpaish-ops-workflow-run is not available")
               (message "Multi-package run %s: elpaish-ops-workflow-run unavailable" run-id))
           (let* ((res (elpaish-ops-workflow-run))
                  (slug (or (plist-get res :repo)
                            (and (boundp 'elpaish-github-repo-slug) elpaish-github-repo-slug))))
             (if (equal (plist-get res :status) "ok")
                 (agent-shell-workflow-multi-package--wait-elpaish-ci run-id slug)
               (agent-shell-workflow-multi-package--set-state
                run 'blocked (format "ELPAish workflow dispatch failed: %S" res))
               (message "Multi-package run %s: ELPAish dispatch failed" run-id)))))
        ((string-match-p "directly" choice)
         (agent-shell-workflow-multi-package--run-arch-upgrade run-id nil))
        (t
         (agent-shell-workflow-multi-package--set-state run 'completed)
         (message "Multi-package run %s completed" run-id)))))))

;;; Workflow Specs for Shared Commit and CI Repair

(defun agent-shell-workflow-multi-package--commit-post-op (_buf ctx _resp)
  "Chain from `multi-package-commit' turn completion to push confirmation.
Reads `:multi-package-run-id' from CTX."
  (when-let* ((run-id (plist-get (plist-get ctx :args) :multi-package-run-id)))
    (agent-shell-workflow-multi-package--on-commit-done run-id))
  :done)

(defun agent-shell-workflow-multi-package--fix-ci-post-op (_buf ctx _resp)
  "Chain from `multi-package-fix-ci' turn completion to fix review gate.
Reads `:multi-package-run-id' from CTX."
  (when-let* ((run-id (plist-get (plist-get ctx :args) :multi-package-run-id)))
    (agent-shell-workflow-multi-package--on-fix-ci-done run-id))
  :done)

(agent-shell-workflow-define multi-package-commit
  :doc "Create logical commit series across dirty repos in a multi-package run"
  :category "Release"
  :args ((multi-package-run-id :prompt "Multi-package run ID: "))
  :pre-op #'agent-shell-workflow-library--group-create-commit-pre-op
  :post-op #'agent-shell-workflow-multi-package--commit-post-op
  :together t
  :shell-reuse always
  :clear t
  :template "Create a logical series of conventional commits (or a single commit when changes are cohesive) in each dirty repository below ({{commit-group-dirty-count}} dirty, {{commit-group-clean-count}} clean):

## Dirty Repositories (Status, Diff, Recent Commits):
{{commit-group-report}}

## Clean Repositories (skipped):
{{commit-group-clean}}

## Guidelines:
- Treat the supplied Git status, diff, and history as authoritative.
- Work in each dirty repository explicitly (`git -C <path> ...`); leave clean repositories untouched.
- Stage all changes per dirty repository and commit; do NOT push yet.
- Use conventional commit style matching each repository's history.
- Include a `Co-authored-by:` trailer identifying the AI assistant."
  :submit t
  :target :session-reuse
  :buffer-display :background)

(agent-shell-workflow-define multi-package-fix-ci
  :doc "Repair failing CI runs in a multi-package release loop"
  :category "Release"
  :args ((multi-package-run-id :prompt "Multi-package run ID: ")
         (branch :prompt "Branch (optional): " :optional t))
  :pre-op #'agent-shell-workflow-library--group-fix-ci-pre-op
  :post-op #'agent-shell-workflow-multi-package--fix-ci-post-op
  :together t
  :clear t
  :template "Investigate and fix the failing CI runs across these repositories ({{ci-group-failed-count}} failing, {{ci-group-healthy-count}} passing).

## Failing Repositories & Pre-Downloaded Artifacts:
{{ci-group-report}}

## Passing Repositories (skipped):
{{ci-group-healthy}}

## Instructions:
1. Inspect the failing logs in parallel and identify root causes.
2. Implement targeted fixes and verify locally with narrow tests or `elisp_validate`.
3. Do NOT push yet; the release coordinator will review your diffs before pushing."
  :submit t
  :target :session-reuse
  :buffer-display :background)

;;; Public Entrypoints

;;;###autoload
(cl-defun agent-shell-workflow-multi-package-run
    (&key tag group repos commit-mode poll-interval max-ci-rounds elpaish-stream)
  "Run the coordinated multi-package commit, CI, and upgrade workflow.
Resolves target repositories from REPOS, TAG (e.g. `emacs' in
`magit-dash'), or GROUP.  COMMIT-MODE selects `together' (default),
`serial' (`agent-shell-queue'), or `gptel'.  POLL-INTERVAL and
MAX-CI-ROUNDS govern the classical CI polling/repair loop.
ELPAISH-STREAM selects the target ELPAish archive stream."
  (interactive
   (let* ((tags (when (and (boundp 'magit-dash-repo-list)
                           (fboundp 'magit-dash-repo-tags))
                  (thread-last magit-dash-repo-list
                    (seq-mapcat #'magit-dash-repo-tags)
                    seq-uniq
                    (seq-map #'symbol-name))))
          (tag-str (when tags
                     (completing-read "Repository tag (empty for group): "
                                      tags nil t)))
          (tag-sym (when (and tag-str (not (string-empty-p tag-str)))
                     (intern tag-str)))
          (grp (unless tag-sym
                 (let ((name (completing-read
                              "Repository group: "
                              (mapcar (lambda (e) (symbol-name (car e)))
                                      agent-shell-workflow-repo-groups)
                              nil t)))
                   (unless (string-empty-p name) (intern name))))))
     (list :tag tag-sym :group grp)))
  (let* ((dirs (agent-shell-workflow-multi-package-resolve-repos
                :tag tag :group group :repos repos))
         (mode (or commit-mode
                   agent-shell-workflow-multi-package-default-commit-mode))
         (part (agent-shell-workflow-multi-package--inspect-all dirs))
         (dirty (plist-get part :dirty))
         (unpushed (plist-get part :unpushed))
         (run-id (format "mp-%s-%04x"
                         (format-time-string "%Y%m%dT%H%M%S")
                         (random #xffff)))
         (run (list :id run-id
                    :state 'preflight
                    :repos dirs
                    :dirty-repos (seq-map (lambda (i) (plist-get i :dir)) dirty)
                    :unpushed-repos (seq-map (lambda (i) (plist-get i :dir)) unpushed)
                    :commit-mode mode
                    :poll-interval (or poll-interval
                                       agent-shell-workflow-multi-package-poll-interval)
                    :max-ci-rounds (or max-ci-rounds
                                       agent-shell-workflow-multi-package-max-ci-rounds)
                    :ci-round 0
                    :elpaish-stream (or elpaish-stream 'snapshot))))
    (setf (map-elt agent-shell-workflow-multi-package--runs run-id) run)
    (cond
     ((and (null dirty) (null unpushed))
      (agent-shell-workflow-multi-package--prompt-user
       :id (format "mp-clean-%s" run-id)
       :prompt (format "All %d repositories are clean and pushed.\nProceed to ELPAish / arch-elpa-upgrade-packages?"
                       (length dirs))
       :options '("Proceed to ELPAish/Upgrade" "Cancel")
       :default-value "Proceed to ELPAish/Upgrade"
       :callback
       (lambda (choice)
         (if (equal choice "Proceed to ELPAish/Upgrade")
             (agent-shell-workflow-multi-package--prompt-post-ci run-id)
           (agent-shell-workflow-multi-package-cancel run-id)))))
     ((null dirty)
      (agent-shell-workflow-multi-package--on-commit-done run-id))
     (t
      (agent-shell-workflow-multi-package--set-state run 'awaiting-commit-confirm)
      (let* ((default-opt (agent-shell-workflow-multi-package--mode-label mode))
             (all-opts (list (agent-shell-workflow-multi-package--mode-label 'together)
                             (agent-shell-workflow-multi-package--mode-label 'serial)
                             (agent-shell-workflow-multi-package--mode-label 'gptel)
                             "Cancel"))
             (ordered-opts (cons default-opt (remove default-opt all-opts))))
        (agent-shell-workflow-multi-package--prompt-user
         :id (format "mp-commit-%s" run-id)
         :prompt (format "Multi-package workflow across %d repo(s):\n\n%s"
                         (length dirs)
                         (agent-shell-workflow-multi-package--format-summary part))
         :options ordered-opts
         :default-value default-opt
         :callback
         (lambda (choice)
           (if-let* ((chosen-mode
                      (agent-shell-workflow-multi-package--label-to-mode choice)))
               (agent-shell-workflow-multi-package--dispatch-commit run-id chosen-mode)
             (agent-shell-workflow-multi-package-cancel run-id)))))))
    run-id))

;;;###autoload
(defun agent-shell-workflow-multi-package-cancel (&optional run-id)
  "Cancel active multi-package workflow RUN-ID (or latest active run)."
  (interactive)
  (let* ((target-id
          (or run-id
              (car (seq-filter
                    (lambda (id)
                      (not (memq (plist-get (map-elt agent-shell-workflow-multi-package--runs id)
                                            :state)
                                 '(completed cancelled))))
                    (map-keys agent-shell-workflow-multi-package--runs)))))
         (run (and target-id (map-elt agent-shell-workflow-multi-package--runs target-id))))
    (unless run
      (user-error "No active multi-package workflow run to cancel"))
    (agent-shell-workflow-multi-package--cancel-timer run)
    (agent-shell-workflow-multi-package--set-state run 'cancelled)
    (message "Cancelled multi-package workflow run %s" target-id)
    run))

;;;###autoload
(defun agent-shell-workflow-multi-package-status (&optional run-id)
  "Report status for multi-package RUN-ID or all recorded runs."
  (interactive)
  (let ((runs (if run-id
                  (list (agent-shell-workflow-multi-package--get-run run-id))
                (map-values agent-shell-workflow-multi-package--runs))))
    (if (null runs)
        (message "No multi-package workflow runs recorded")
      (let ((summary
             (mapconcat
              (lambda (r)
                (format "%s: state=%s mode=%s repos=%d ci-round=%d%s"
                        (plist-get r :id)
                        (plist-get r :state)
                        (plist-get r :commit-mode)
                        (length (plist-get r :repos))
                        (or (plist-get r :ci-round) 0)
                        (if (plist-get r :error)
                            (format " error=%s" (plist-get r :error))
                          "")))
              runs "\n")))
        (message "%s" summary)
        summary))))

(provide 'agent-shell-workflow-multi-package)

;; Local Variables:
;; package-lint-main-file: "agent-shell-workflow.el"
;; End:
;;; agent-shell-workflow-multi-package.el ends here
