;;; telega-bot-emacs.el --- Emacs remote-control route handlers -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: comm, tools, telegram
;; URL: https://github.com/tychoish/telega-bot

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Headless-safe Emacs remote-control route handlers for `telega-bot':
;;   - `/ctx': Inspect, set, or clear active repo/project/buffer context.
;;   - `/repo' (`/repos'): Paginated `magit-dash' repo picker and async
;;     status, fetch, pull/sync, and topic-branch update flows.
;;   - `/save': Dirty file-visiting buffer summary and non-blocking
;;     `save-some-buffers' confirmation for verified clean buffers.
;;
;; Optional integrations (`magit-dash', `cmdr', `builder', `elpaish-ops')
;; are loaded lazily on demand and never required at file load time.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'map)
(require 'telega-bot)
(require 'telega-bot-context)

(declare-function magit-dash--all-repos "magit-dash" ())
(declare-function magit-dash-repo-name "magit-dash" (repo))
(declare-function magit-dash-repo-path "magit-dash" (repo))
(declare-function magit-dash-repo-branch "magit-dash" (repo))
(declare-function magit-dash-repo-worktree "magit-dash" (repo))
(declare-function magit-dash-repo-auto-pull "magit-dash" (repo))
(declare-function magit-dash-repo-auto-fetch "magit-dash" (repo))
(declare-function magit-dash-repo-hooks "magit-dash" (repo))
(declare-function magit-dash--run-git "magit-dash"
                  (path args on-success &optional on-error))
(declare-function magit-dash--fetch-async "magit-dash" (repo on-complete))
(declare-function magit-dash--pull-async "magit-dash" (repo on-complete))
(declare-function magit-dash--auto-sync-async "magit-dash" (repo on-complete))
(declare-function magit-dash--guarded-op-run "magit-dash"
                  (repo label op-fn on-complete))
(declare-function magit-dash-update-branch "magit-dash-update"
                  (dir &rest args))
(declare-function magit-dash-update--conflict-report "magit-dash-update"
                  (dir unmerged &optional include-hunks max-chars))
(declare-function cmdr--entry-available-p "cmdr" (entry &optional origin))
(declare-function cmdr-command-command "cmdr" (entry))
(declare-function cmdr-command-description "cmdr" (entry))
(declare-function cmdr-command-category "cmdr" (entry))
(declare-function builder--get-candidates "builder-core" (&optional directory command))
(declare-function builder-select "builder-core" (&optional target &rest args))
(declare-function builder-candidate-id "builder-core" (cand))
(declare-function builder-candidate-action "builder-core" (cand))
(declare-function builder-candidate-name "builder-core" (cand))
(declare-function builder-candidate-command "builder-core" (cand))
(declare-function builder-candidate-priority "builder-core" (cand))
(declare-function elpaish-ops-status "elpaish-ops" (&rest args))
(declare-function elpaish-ops-rebuild "elpaish-ops" (&rest args))
(declare-function elpaish-ops-workflow-run "elpaish-ops" (&optional workflow repo ref))
(declare-function elpaish-async-build-package-in-sprite "elpaish-async" (recipe &rest args))
(declare-function sprite-fleet-active-p "sprite-fleet" ())
(declare-function sprite-future-then "sprite-future" (future on-resolve &optional on-reject))

(defvar cmdr-command-table)
(defvar elpaish-async-local-fallback)

;;; Customization

(defcustom telega-bot-emacs-command-alist nil
  "Explicitly allowlisted Emacs commands exposed via `/cmd'.
Each entry is a plist with `:command' (symbol), optional `:category'
\(string or symbol), `:description' (string), `:confirm' (boolean),
and `:args-fn' (function of CTX returning an argument list)."
  :type '(repeat sexp)
  :group 'telega-bot)

(defcustom telega-bot-emacs-allowed-cmdr-commands nil
  "Allowlisted command symbols imported from `cmdr-command-table' for `/cmd'."
  :type '(repeat symbol)
  :group 'telega-bot)

;;; Helpers

(defun telega-bot-emacs--ensure-feature (feature &optional probe-fn)
  "Ensure optional FEATURE (or mocked PROBE-FN) is available."
  (unless (or (featurep feature)
              (and probe-fn (fboundp probe-fn)))
    (unless (locate-library (symbol-name feature))
      (error "Required integration `%s' is not installed" feature))
    (require feature)))

(defun telega-bot-emacs--command-arg (text)
  "Return the argument substring after the slash command in TEXT."
  (let ((trimmed (string-trim (or text ""))))
    (if (string-match "\\`/[[:graph:]]+[[:space:]]+\\([[:ascii:][:nonascii:]]+\\)\\'" trimmed)
        (string-trim (match-string 1 trimmed))
      "")))

(defun telega-bot-emacs--assert-auth-bot (bot-or-name)
  "Resolve BOT-OR-NAME and enforce non-empty allowlist authorization."
  (let ((bot (telega-bot-get bot-or-name)))
    (unless bot
      (error "Bot %s not found in registry" bot-or-name))
    (unless (or (telega-bot-allowed-users bot)
                (telega-bot-allowed-chats bot))
      (error "Emacs routes require non-empty :allowed-users or :allowed-chats on %s"
             (telega-bot-name bot)))
    (setf (telega-bot-require-auth bot) t)
    bot))

;;; Context Command (/ctx)

(defun telega-bot-emacs--format-context (ctx)
  "Format human-readable summary of CTX."
  (if (null ctx)
      "No active context set.\nUse /repo, /shells, or `/ctx repo <path>`."
    (string-join
     (delq nil
           (list "Active Context:"
                 (when-let* ((r (telega-bot-context-repo ctx)))
                   (format "- Repo: %s" r))
                 (when-let* ((p (telega-bot-context-project ctx)))
                   (format "- Project: %s" p))
                 (when-let* ((b (telega-bot-context-buffer ctx)))
                   (format "- Buffer: %s" b))
                 (when-let* ((s (telega-bot-context-shell ctx)))
                   (format "- Shell: %s" s))
                 (when-let* ((t-id (telega-bot-context-thread-id ctx)))
                   (format "- Thread: %s" t-id))))
     "\n")))

(defun telega-bot-emacs--handle-ctx (bot user-id chat-id thread-id text)
  "Handle `/ctx' command on BOT for USER-ID, CHAT-ID, THREAD-ID, and TEXT."
  (let* ((arg (telega-bot-emacs--command-arg text))
         (parts (split-string arg " " t))
         (sub (car parts))
         (val (string-join (cdr parts) " ")))
    (pcase sub
      ((or "" "show")
       (let* ((ctx (telega-bot-context-get user-id chat-id))
              (summary (telega-bot-emacs--format-context ctx)))
         (if ctx
             (let ((clr-tok (telega-bot-callback-register
                             bot "cx:c" t
                             :user-id user-id :chat-id chat-id :single-use t
                             :fn (lambda (&rest args)
                                   (telega-bot-context-clear user-id chat-id)
                                   (telega-bot-send-response
                                    "Context cleared."
                                    :bot (map-elt args :bot)
                                    :chat-id (map-elt args :chat-id)
                                    :thread-id (map-elt args :thread-id))))))
               (telega-bot-send-keyboard
                summary
                (list (list (cons "Clear Context" clr-tok)))
                :bot bot :chat-id chat-id :thread-id thread-id))
           (telega-bot-send-response
            summary :bot bot :chat-id chat-id :thread-id thread-id))))
      ("clear"
       (telega-bot-context-clear user-id chat-id)
       (telega-bot-send-response
        "Context cleared." :bot bot :chat-id chat-id :thread-id thread-id))
      ("repo"
       (if (and (not (string-empty-p val)) (file-directory-p val))
           (let ((ctx (telega-bot-context-set
                       user-id chat-id
                       :thread-id thread-id
                       :repo val
                       :project val)))
             (telega-bot-send-response
              (telega-bot-emacs--format-context ctx)
              :bot bot :chat-id chat-id :thread-id thread-id))
         (telega-bot-send-response
          (format "Directory not found: %s" val)
          :bot bot :chat-id chat-id :thread-id thread-id)))
      ("project"
       (if (and (not (string-empty-p val)) (file-directory-p val))
           (let ((ctx (telega-bot-context-set
                       user-id chat-id
                       :thread-id thread-id
                       :project val)))
             (telega-bot-send-response
              (telega-bot-emacs--format-context ctx)
              :bot bot :chat-id chat-id :thread-id thread-id))
         (telega-bot-send-response
          (format "Directory not found: %s" val)
          :bot bot :chat-id chat-id :thread-id thread-id)))
      ((or "buf" "buffer")
       (if-let* ((buf (and (not (string-empty-p val)) (get-buffer val))))
           (let ((ctx (telega-bot-context-set
                       user-id chat-id
                       :thread-id thread-id
                       :buffer buf)))
             (telega-bot-send-response
              (telega-bot-emacs--format-context ctx)
              :bot bot :chat-id chat-id :thread-id thread-id))
         (telega-bot-send-response
          (format "Buffer not found: %s" val)
          :bot bot :chat-id chat-id :thread-id thread-id)))
      (_
       (telega-bot-send-response
        "Usage: /ctx [show|clear|repo PATH|project PATH|buf NAME]"
        :bot bot :chat-id chat-id :thread-id thread-id)))))

;;; Feature 1: Repository Update Flow (/repo)

(defun telega-bot-emacs--repo-label (repo active-repo)
  "Format button label for magit-dash REPO against ACTIVE-REPO."
  (let* ((name (or (magit-dash-repo-name repo)
                   (file-name-nondirectory
                    (directory-file-name (magit-dash-repo-path repo)))))
         (path (expand-file-name (magit-dash-repo-path repo)))
         (branch (magit-dash-repo-branch repo))
         (wt (magit-dash-repo-worktree repo))
         (prefix (if (and active-repo (equal path active-repo)) "* " ""))
         (wt-tag (if wt " [wt]" ""))
         (br-tag (if branch (format " (%s)" branch) "")))
    (truncate-string-to-width (format "%s%s%s%s" prefix name br-tag wt-tag)
                              48 nil nil "...")))

(defun telega-bot-emacs--repo-sync-p (repo)
  "Return non-nil when REPO configures `magit-dash--auto-sync-async'."
  (or (magit-dash-repo-auto-pull repo)
      (magit-dash-repo-auto-fetch repo)
      (plist-get (magit-dash-repo-hooks repo) :sync)))

(defun telega-bot-emacs--repo-protected-branch-p (branch)
  "Return non-nil if BRANCH is a protected default branch."
  (member branch '("main" "master")))

(defun telega-bot-emacs--format-conflicts (dir result)
  "Format conflict summary string for DIR and `magit-dash-update-branch' RESULT."
  (let* ((conflicts (or (plist-get result :conflicts)
                        (when-let* ((unmerged (plist-get result :unmerged)))
                          (magit-dash-update--conflict-report dir unmerged t 2000))))
         (lines (mapcar (lambda (c)
                          (format "- %s (%s)"
                                  (plist-get c :file)
                                  (or (plist-get c :kind) "conflict")))
                        conflicts)))
    (if lines
        (format "Merge conflict in %s:\n%s"
                dir (string-join lines "\n"))
      (format "Merge conflict in %s." dir))))

(defun telega-bot-emacs--repo-run-status (bot repo chat-id thread-id)
  "Fetch async git status for REPO and reply to CHAT-ID/THREAD-ID via BOT."
  (let ((dir (magit-dash-repo-path repo))
        (name (magit-dash-repo-name repo)))
    (magit-dash--run-git
     dir
     '("status" "-sb")
     (lambda (out)
       (telega-bot-send-long-response
        (format "Status for %s (%s):\n%s" name dir (if (string-empty-p out) "(clean)" out))
        :bot bot :chat-id chat-id :thread-id thread-id))
     (lambda (err code)
       (telega-bot-send-response
        (format "Git status failed for %s (exit %s): %s" name code err)
        :bot bot :chat-id chat-id :thread-id thread-id)))))

(defun telega-bot-emacs--repo-run-fetch (bot repo chat-id thread-id)
  "Run `magit-dash--fetch-async' for REPO and send outcome via BOT."
  (let ((name (magit-dash-repo-name repo)))
    (telega-bot-send-response
     (format "Fetching %s..." name)
     :bot bot :chat-id chat-id :thread-id thread-id)
    (magit-dash--fetch-async
     repo
     (lambda (status &optional err)
       (telega-bot-send-long-response
        (if (eq status 'ok)
            (format "Fetch complete: %s" name)
          (format "Fetch %s for %s: %s" status name (or err "")))
        :bot bot :chat-id chat-id :thread-id thread-id)))))

(defun telega-bot-emacs--repo-run-pull-or-sync (bot repo chat-id thread-id)
  "Run guarded pull or auto-sync for REPO and send outcome via BOT."
  (let ((name (magit-dash-repo-name repo))
        (use-sync (telega-bot-emacs--repo-sync-p repo)))
    (telega-bot-send-response
     (format "Running %s for %s..." (if use-sync "auto-sync" "pull") name)
     :bot bot :chat-id chat-id :thread-id thread-id)
    (if use-sync
        (magit-dash--auto-sync-async
         repo
         (lambda (status &optional err)
           (telega-bot-send-long-response
            (format "Auto-sync %s for %s%s"
                    status name (if err (format ": %s" err) ""))
            :bot bot :chat-id chat-id :thread-id thread-id)))
      (magit-dash--guarded-op-run
       repo "pull"
       #'magit-dash--pull-async
       (lambda (status &optional err)
         (telega-bot-send-long-response
          (format "Pull %s for %s%s"
                  status name (if err (format ": %s" err) ""))
          :bot bot :chat-id chat-id :thread-id thread-id))))))

(defun telega-bot-emacs--repo-run-topic-update (bot repo chat-id thread-id)
  "Run `magit-dash-update-branch' for REPO and report conflicts via BOT."
  (let* ((dir (expand-file-name (magit-dash-repo-path repo)))
         (name (magit-dash-repo-name repo))
         (res (magit-dash-update-branch
               dir :merge t :fetch t :include-hunks t))
         (outcome (plist-get res :outcome)))
    (telega-bot-send-long-response
     (cond
      ((eq outcome 'conflict)
       (telega-bot-emacs--format-conflicts dir res))
      ((plist-get res :error)
       (format "Topic update failed for %s: %s" name (plist-get res :error)))
      (t
       (format "Topic update (%s) for %s: %s"
               (or (plist-get res :branch) (magit-dash-repo-branch repo) "branch")
               name
               (or outcome 'ok))))
     :bot bot :chat-id chat-id :thread-id thread-id)))

(defun telega-bot-emacs--repo-send-actions (bot repo user-id chat-id thread-id)
  "Update context to REPO and send action inline keyboard."
  (let* ((dir (expand-file-name (magit-dash-repo-path repo)))
         (name (magit-dash-repo-name repo))
         (branch (magit-dash-repo-branch repo))
         (st-tok (telega-bot-callback-register
                  bot "rp:st" repo
                  :user-id user-id :chat-id chat-id
                  :fn (lambda (&rest args)
                        (telega-bot-emacs--repo-run-status
                         (map-elt args :bot) (map-elt args :payload)
                         (map-elt args :chat-id) (map-elt args :thread-id)))))
         (ft-tok (telega-bot-callback-register
                  bot "rp:ft" repo
                  :user-id user-id :chat-id chat-id
                  :fn (lambda (&rest args)
                        (telega-bot-emacs--repo-run-fetch
                         (map-elt args :bot) (map-elt args :payload)
                         (map-elt args :chat-id) (map-elt args :thread-id)))))
         (pl-tok (telega-bot-callback-register
                  bot "rp:pl" repo
                  :user-id user-id :chat-id chat-id :single-use t
                  :fn (lambda (&rest args)
                        (let* ((b (map-elt args :bot))
                               (r (map-elt args :payload))
                               (cid (map-elt args :chat-id))
                               (tid (map-elt args :thread-id))
                               (yes (telega-bot-callback-register
                                     b "rp:pc" r :user-id user-id :chat-id cid :single-use t
                                     :fn (lambda (&rest cargs)
                                           (telega-bot-emacs--repo-run-pull-or-sync
                                            (map-elt cargs :bot) (map-elt cargs :payload)
                                            (map-elt cargs :chat-id) (map-elt cargs :thread-id)))))
                               (no (telega-bot-callback-register
                                    b "rp:x" nil :user-id user-id :chat-id cid :single-use t
                                    :fn (lambda (&rest cargs)
                                          (telega-bot-send-response
                                           "Cancelled." :bot (map-elt cargs :bot)
                                           :chat-id (map-elt cargs :chat-id)
                                           :thread-id (map-elt cargs :thread-id))))))
                          (telega-bot-send-keyboard
                           (format "Confirm pull/sync for %s?" (magit-dash-repo-name r))
                           (list (list (cons "Confirm" yes) (cons "Cancel" no)))
                           :bot b :chat-id cid :thread-id tid)))))
         (tu-btn
          (unless (telega-bot-emacs--repo-protected-branch-p branch)
            (cons "Topic Update"
                  (telega-bot-callback-register
                   bot "rp:tu" repo
                   :user-id user-id :chat-id chat-id :single-use t
                   :fn (lambda (&rest args)
                         (let* ((b (map-elt args :bot))
                                (r (map-elt args :payload))
                                (cid (map-elt args :chat-id))
                                (tid (map-elt args :thread-id))
                                (yes (telega-bot-callback-register
                                      b "rp:tc" r :user-id user-id :chat-id cid :single-use t
                                      :fn (lambda (&rest cargs)
                                            (telega-bot-emacs--repo-run-topic-update
                                             (map-elt cargs :bot) (map-elt cargs :payload)
                                             (map-elt cargs :chat-id) (map-elt cargs :thread-id)))))
                                (no (telega-bot-callback-register
                                     b "rp:x" nil :user-id user-id :chat-id cid :single-use t
                                     :fn (lambda (&rest cargs)
                                           (telega-bot-send-response
                                            "Cancelled." :bot (map-elt cargs :bot)
                                            :chat-id (map-elt cargs :chat-id)
                                            :thread-id (map-elt cargs :thread-id))))))
                           (telega-bot-send-keyboard
                            (format "Merge origin default into topic branch for %s?"
                                    (magit-dash-repo-name r))
                            (list (list (cons "Confirm Merge" yes) (cons "Cancel" no)))
                            :bot b :chat-id cid :thread-id tid)))))))
         (rows (delq nil
                     (list (list (cons "Status" st-tok) (cons "Fetch" ft-tok))
                           (delq nil (list (cons "Pull / Sync" pl-tok) tu-btn))))))
    (telega-bot-context-set user-id chat-id
                            :thread-id thread-id
                            :repo dir
                            :project dir)
    (telega-bot-send-keyboard
     (format "Repository: %s\nPath: %s%s"
             name dir (if branch (format "\nBranch: %s" branch) ""))
     rows
     :bot bot :chat-id chat-id :thread-id thread-id)))

(defun telega-bot-emacs--repo-send-page (bot user-id chat-id thread-id page &optional filter)
  "Send paginated repository picker at PAGE (optional FILTER) to CHAT-ID."
  (telega-bot-emacs--ensure-feature 'magit-dash #'magit-dash--all-repos)
  (let* ((all (magit-dash--all-repos))
         (repos (if (and filter (not (string-empty-p filter)))
                    (seq-filter (lambda (r)
                                  (string-match-p
                                   (regexp-quote filter)
                                   (or (magit-dash-repo-name r) "")))
                                all)
                  all))
         (ctx (telega-bot-context-get user-id chat-id))
         (active-repo (when ctx (telega-bot-context-repo ctx))))
    (if (null repos)
        (telega-bot-send-response
         "No matching repositories found."
         :bot bot :chat-id chat-id :thread-id thread-id)
      (let ((rows (telega-bot-paginate-keyboard
                   repos
                   :page page
                   :page-size 8
                   :columns 1
                   :item-fn (lambda (repo)
                              (cons (telega-bot-emacs--repo-label repo active-repo)
                                    (telega-bot-callback-register
                                     bot "rp:s" repo
                                     :user-id user-id :chat-id chat-id
                                     :fn (lambda (&rest args)
                                           (telega-bot-emacs--repo-send-actions
                                            (map-elt args :bot)
                                            (map-elt args :payload)
                                            (map-elt args :user-id)
                                            (map-elt args :chat-id)
                                            (map-elt args :thread-id))))))
                   :page-cb-fn (lambda (p) (format "rp:p:%d" p)))))
        (telega-bot-send-keyboard
         (format "Select repository (%d total):" (length repos))
         rows
         :bot bot :chat-id chat-id :thread-id thread-id)))))

;;; Feature 2: Safe Dirty-Buffer Summary & Save (/save)

(defun telega-bot-emacs--classify-dirty-buffers (&optional project-dir)
  "Partition modified file-visiting buffers into clean, conflict, and unwritable.
Returns a plist with `:clean', `:project-clean', `:conflict', and
`:unwritable' buffer lists."
  (let (clean project-clean conflict unwritable)
    (dolist (buf (buffer-list))
      (when-let* ((file (buffer-file-name buf))
                  ((buffer-modified-p buf)))
        (cond
         ((not (verify-visited-file-modtime buf))
          (push buf conflict))
         ((not (file-writable-p file))
          (push buf unwritable))
         (t
          (push buf clean)
          (when (and project-dir (file-in-directory-p file project-dir))
            (push buf project-clean))))))
    (list :clean (nreverse clean)
          :project-clean (nreverse project-clean)
          :conflict (nreverse conflict)
          :unwritable (nreverse unwritable))))

(defun telega-bot-emacs--format-save-summary (classified project-dir)
  "Build readable summary string for CLASSIFIED dirty buffers."
  (let* ((clean (plist-get classified :clean))
         (proj (plist-get classified :project-clean))
         (conflict (plist-get classified :conflict))
         (unwritable (plist-get classified :unwritable))
         (fmt-list (lambda (bufs)
                     (mapconcat (lambda (b)
                                  (format "  - %s (%s)"
                                          (buffer-name b)
                                          (abbreviate-file-name (buffer-file-name b))))
                                bufs "\n"))))
    (string-join
     (delq nil
           (list
            (format "Unsaved buffers summary%s:"
                    (if project-dir (format " [project: %s]" project-dir) ""))
            (format "Clean-saveable (%d):%s"
                    (length clean)
                    (if clean (concat "\n" (funcall fmt-list clean)) " none"))
            (when project-dir
              (format "Project clean-saveable (%d)" (length proj)))
            (when conflict
              (format "External-conflict (%d, skipped to prevent overwrite prompt):\n%s"
                      (length conflict) (funcall fmt-list conflict)))
            (when unwritable
              (format "Unwritable (%d, skipped):\n%s"
                      (length unwritable) (funcall fmt-list unwritable)))))
     "\n")))

(defun telega-bot-emacs--execute-safe-save (bot target-bufs chat-id thread-id)
  "Save verified clean TARGET-BUFS via `save-some-buffers' and report via BOT."
  (let* ((allowed (seq-filter
                   (lambda (b)
                     (and (buffer-live-p b)
                          (buffer-modified-p b)
                          (buffer-file-name b)
                          (verify-visited-file-modtime b)
                          (file-writable-p (buffer-file-name b))))
                   target-bufs))
         (before-count (length allowed))
         (save-errors nil))
    (condition-case err
        (save-some-buffers
         t
         (lambda ()
           (and (memq (current-buffer) allowed)
                (buffer-modified-p (current-buffer))
                (verify-visited-file-modtime (current-buffer)))))
      (error
       (setq save-errors (error-message-string err))))
    (let* ((remaining (seq-filter (lambda (b)
                                    (and (buffer-live-p b) (buffer-modified-p b)))
                                  allowed))
           (saved (- before-count (length remaining))))
      (telega-bot-send-response
       (cond
        (save-errors
         (format "Saved %d/%d buffers; error: %s" saved before-count save-errors))
        (remaining
         (format "Saved %d/%d buffers (%d skipped/still modified)."
                 saved before-count (length remaining)))
        (t
         (format "Saved %d clean buffer(s)." saved)))
       :bot bot :chat-id chat-id :thread-id thread-id))))

(defun telega-bot-emacs--handle-save (bot user-id chat-id thread-id)
  "Inspect dirty buffers and prompt single-use save confirmation."
  (let* ((ctx (telega-bot-context-get user-id chat-id))
         (project-dir (when ctx (or (telega-bot-context-project ctx)
                                    (telega-bot-context-repo ctx))))
         (classified (telega-bot-emacs--classify-dirty-buffers project-dir))
         (clean (plist-get classified :clean))
         (proj (plist-get classified :project-clean))
         (summary (telega-bot-emacs--format-save-summary classified project-dir)))
    (if (and (null clean) (null (plist-get classified :conflict))
             (null (plist-get classified :unwritable)))
        (telega-bot-send-response
         "No modified file-visiting buffers."
         :bot bot :chat-id chat-id :thread-id thread-id)
      (let (buttons)
        (when clean
          (push (cons (format "Save Clean (%d)" (length clean))
                      (telega-bot-callback-register
                       bot "sv:a" clean
                       :user-id user-id :chat-id chat-id :ttl 300 :single-use t
                       :fn (lambda (&rest args)
                             (telega-bot-emacs--execute-safe-save
                              (map-elt args :bot)
                              (map-elt args :payload)
                              (map-elt args :chat-id)
                              (map-elt args :thread-id)))))
                buttons))
        (when (and project-dir proj (/= (length proj) (length clean)))
          (push (cons (format "Save Project Only (%d)" (length proj))
                      (telega-bot-callback-register
                       bot "sv:p" proj
                       :user-id user-id :chat-id chat-id :ttl 300 :single-use t
                       :fn (lambda (&rest args)
                             (telega-bot-emacs--execute-safe-save
                              (map-elt args :bot)
                              (map-elt args :payload)
                              (map-elt args :chat-id)
                              (map-elt args :thread-id)))))
                buttons))
        (push (cons "Cancel"
                    (telega-bot-callback-register
                     bot "sv:x" nil
                     :user-id user-id :chat-id chat-id :ttl 300 :single-use t
                     :fn (lambda (&rest args)
                           (telega-bot-send-response
                            "Save cancelled."
                            :bot (map-elt args :bot)
                            :chat-id (map-elt args :chat-id)
                            :thread-id (map-elt args :thread-id)))))
              buttons)
        (telega-bot-send-keyboard
         summary (list (nreverse buttons))
         :bot bot :chat-id chat-id :thread-id thread-id)))))

;;; Feature 3: Paginated Allowlisted Command Selector (/cmd)

(defun telega-bot-emacs--context-dir (ctx)
  "Return active directory from CTX or `default-directory'."
  (or (when ctx
        (or (telega-bot-context-repo ctx)
            (telega-bot-context-project ctx)))
      default-directory))

(defun telega-bot-emacs--collect-commands (ctx)
  "Return allowlisted command descriptor plists available in CTX."
  (let ((dir (telega-bot-emacs--context-dir ctx))
        (origin-buf (when (and ctx (telega-bot-context-buffer ctx))
                      (get-buffer (telega-bot-context-buffer ctx))))
        items
        seen)
    (dolist (spec telega-bot-emacs-command-alist)
      (when-let* ((cmd (plist-get spec :command))
                  ((symbolp cmd))
                  ((commandp cmd)))
        (let ((cat (or (plist-get spec :category) "general")))
          (push cmd seen)
          (push (list :command cmd
                      :category (if (symbolp cat) (symbol-name cat) cat)
                      :description (or (plist-get spec :description)
                                       (symbol-name cmd))
                      :confirm (plist-get spec :confirm)
                      :args-fn (plist-get spec :args-fn))
                items))))
    (when (and telega-bot-emacs-allowed-cmdr-commands
               (boundp 'cmdr-command-table)
               (fboundp 'cmdr--entry-available-p))
      (let ((check-buf (if (buffer-live-p origin-buf)
                           origin-buf
                         (generate-new-buffer " *telega-bot-cmdr-check*"))))
        (unwind-protect
            (with-current-buffer check-buf
              (setq default-directory dir)
              (dolist (group cmdr-command-table)
                (dolist (entry (cdr group))
                  (let ((cmd (cmdr-command-command entry)))
                    (when (and (memq cmd telega-bot-emacs-allowed-cmdr-commands)
                               (not (memq cmd seen))
                               (cmdr--entry-available-p entry check-buf))
                      (let ((cat (or (cmdr-command-category entry) (car group) 'general)))
                        (push cmd seen)
                        (push (list :command cmd
                                    :category (if (symbolp cat) (symbol-name cat) cat)
                                    :description (or (cmdr-command-description entry)
                                                     (symbol-name cmd))
                                    :confirm nil
                                    :args-fn nil)
                              items)))))))
          (unless (eq check-buf origin-buf)
            (when (buffer-live-p check-buf)
              (kill-buffer check-buf))))))
    (nreverse items)))

(defun telega-bot-emacs--cmd-allowed-p (cmd ctx)
  "Return command descriptor plist if CMD is currently allowlisted in CTX."
  (seq-find (lambda (it) (eq (plist-get it :command) cmd))
            (telega-bot-emacs--collect-commands ctx)))

(defun telega-bot-emacs--run-allowed-command (bot desc user-id chat-id thread-id)
  "Execute allowlisted command DESC inside context for USER-ID and CHAT-ID."
  (let* ((ctx (telega-bot-context-get user-id chat-id))
         (cmd (plist-get desc :command)))
    (if (not (telega-bot-emacs--cmd-allowed-p cmd ctx))
        (telega-bot-send-response
         (format "Command `%s' is not allowlisted or unavailable." cmd)
         :bot bot :chat-id chat-id :thread-id thread-id)
      (let* ((dir (telega-bot-emacs--context-dir ctx))
             (buf (when (and ctx (telega-bot-context-buffer ctx))
                    (get-buffer (telega-bot-context-buffer ctx))))
             (args-fn (plist-get desc :args-fn))
             (res (if (buffer-live-p buf)
                      (with-current-buffer buf
                        (let ((default-directory dir))
                          (if args-fn
                              (apply cmd (funcall args-fn ctx))
                            (call-interactively cmd))))
                    (let ((default-directory dir))
                      (if args-fn
                          (apply cmd (funcall args-fn ctx))
                        (call-interactively cmd))))))
        (telega-bot-send-long-response
         (if (or (stringp res) (numberp res) (symbolp res))
             (format "Ran %s -> %s" cmd res)
           (format "Ran %s." cmd))
         :bot bot :chat-id chat-id :thread-id thread-id)))))

(defun telega-bot-emacs--send-cmd-page (bot user-id chat-id thread-id category page)
  "Send paginated command selector for CATEGORY at PAGE."
  (let* ((ctx (telega-bot-context-get user-id chat-id))
         (all (telega-bot-emacs--collect-commands ctx))
         (filtered (if (or (null category) (string-empty-p category) (equal category "all"))
                       all
                     (seq-filter (lambda (it)
                                   (equal (plist-get it :category) category))
                                 all)))
         (cat-token (or (and category (not (string-empty-p category)) category) "all")))
    (if (null filtered)
        (telega-bot-send-response
         "No allowlisted commands available."
         :bot bot :chat-id chat-id :thread-id thread-id)
      (let ((rows (telega-bot-paginate-keyboard
                   filtered
                   :page page :page-size 6 :columns 2
                   :item-fn (lambda (desc)
                              (let* ((cmd (plist-get desc :command))
                                     (label (if (plist-get desc :confirm)
                                                (format "%s*" (symbol-name cmd))
                                              (symbol-name cmd))))
                                (cons (truncate-string-to-width label 28 nil nil "...")
                                      (telega-bot-callback-register
                                       bot "cm:r" desc
                                       :user-id user-id :chat-id chat-id
                                       :fn (lambda (&rest args)
                                             (let* ((b (map-elt args :bot))
                                                    (d (map-elt args :payload))
                                                    (uid (map-elt args :user-id))
                                                    (cid (map-elt args :chat-id))
                                                    (tid (map-elt args :thread-id)))
                                               (if (not (plist-get d :confirm))
                                                   (telega-bot-emacs--run-allowed-command
                                                    b d uid cid tid)
                                                 (let ((yes (telega-bot-callback-register
                                                             b "cm:y" d
                                                             :user-id uid :chat-id cid :single-use t
                                                             :fn (lambda (&rest cargs)
                                                                   (telega-bot-emacs--run-allowed-command
                                                                    (map-elt cargs :bot)
                                                                    (map-elt cargs :payload)
                                                                    (map-elt cargs :user-id)
                                                                    (map-elt cargs :chat-id)
                                                                    (map-elt cargs :thread-id)))))
                                                       (no (telega-bot-callback-register
                                                            b "cm:x" nil
                                                            :user-id uid :chat-id cid :single-use t
                                                            :fn (lambda (&rest cargs)
                                                                  (telega-bot-send-response
                                                                   "Cancelled."
                                                                   :bot (map-elt cargs :bot)
                                                                   :chat-id (map-elt cargs :chat-id)
                                                                   :thread-id (map-elt cargs :thread-id))))))
                                                   (telega-bot-send-keyboard
                                                    (format "Confirm running `%s'?"
                                                            (plist-get d :command))
                                                    (list (list (cons "Confirm" yes)
                                                                (cons "Cancel" no)))
                                                    :bot b :chat-id cid :thread-id tid)))))))))
                   :page-cb-fn (lambda (p)
                                 (let ((tok (telega-bot-callback-register
                                             bot "cm:p" (cons cat-token p)
                                             :user-id user-id :chat-id chat-id
                                             :fn (lambda (&rest args)
                                                   (let ((pair (map-elt args :payload)))
                                                     (telega-bot-emacs--send-cmd-page
                                                      (map-elt args :bot)
                                                      (map-elt args :user-id)
                                                      (map-elt args :chat-id)
                                                      (map-elt args :thread-id)
                                                      (car pair) (cdr pair)))))))
                                   tok)))))
        (telega-bot-send-keyboard
         (format "Commands [%s] (%d):" cat-token (length filtered))
         rows :bot bot :chat-id chat-id :thread-id thread-id)))))

(defun telega-bot-emacs--handle-cmd (bot user-id chat-id thread-id arg)
  "Show category picker or command page for `/cmd ARG'."
  (let* ((ctx (telega-bot-context-get user-id chat-id))
         (all (telega-bot-emacs--collect-commands ctx))
         (cats (seq-uniq (mapcar (lambda (d) (plist-get d :category)) all))))
    (cond
     ((null all)
      (telega-bot-send-response
       "No allowlisted commands configured."
       :bot bot :chat-id chat-id :thread-id thread-id))
     ((or (not (string-empty-p arg)) (= (length cats) 1))
      (telega-bot-emacs--send-cmd-page
       bot user-id chat-id thread-id (if (string-empty-p arg) (car cats) arg) 0))
     (t
      (let ((rows (telega-bot-paginate-keyboard
                   (append cats '("all"))
                   :page 0 :page-size 8 :columns 2
                   :item-fn (lambda (cat)
                              (cons cat
                                    (telega-bot-callback-register
                                     bot "cm:c" cat
                                     :user-id user-id :chat-id chat-id
                                     :fn (lambda (&rest args)
                                           (telega-bot-emacs--send-cmd-page
                                            (map-elt args :bot)
                                            (map-elt args :user-id)
                                            (map-elt args :chat-id)
                                            (map-elt args :thread-id)
                                            (map-elt args :payload) 0))))))))
        (telega-bot-send-keyboard
         "Select command category:" rows
         :bot bot :chat-id chat-id :thread-id thread-id))))))

;;; Feature 4: Build & ELPAish Routes (/build, /elpaish)

(defvar-local telega-bot-emacs--build-finish-targets nil
  "One-shot (bot chat-id thread-id) list notified on compilation finish.")

(defun telega-bot-emacs--buffer-tail (buf &optional lines)
  "Return the last LINES (default 30) of text from BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (save-excursion
        (goto-char (point-max))
        (forward-line (- (or lines 30)))
        (string-trim (buffer-substring-no-properties (point) (point-max)))))))

(defun telega-bot-emacs--on-build-finish (buf status)
  "Deliver compilation finish STATUS and tail from BUF to registered targets."
  (when (buffer-live-p buf)
    (let ((targets (with-current-buffer buf
                     (prog1 (nreverse telega-bot-emacs--build-finish-targets)
                       (setq-local telega-bot-emacs--build-finish-targets nil)
                       (remove-hook 'compilation-finish-functions
                                    #'telega-bot-emacs--on-build-finish t))))
          (tail (telega-bot-emacs--buffer-tail buf 30))
          (trimmed-status (string-trim (or status "finished"))))
      (dolist (tgt targets)
        (let ((bot (plist-get tgt :bot))
              (cid (plist-get tgt :chat-id))
              (tid (plist-get tgt :thread-id)))
          (telega-bot-send-long-response
           (format "Build %s (%s):\n\n%s"
                   (buffer-name buf) trimmed-status (or tail ""))
           :bot bot :chat-id cid :thread-id tid))))))

(defun telega-bot-emacs--build-candidates (dir)
  "Return sorted list of `builder-candidate' structs for DIR."
  (unless (fboundp 'builder--get-candidates)
    (telega-bot-emacs--ensure-feature 'builder-core #'builder--get-candidates)
    (when (and (not (featurep 'builder-tasks))
               (locate-library "builder-tasks"))
      (require 'builder-tasks)))
  (let* ((table (with-temp-buffer
                  (setq default-directory dir)
                  (builder--get-candidates dir)))
         (cands (if (hash-table-p table) (map-values table) table)))
    (seq-sort-by #'builder-candidate-priority #'< cands)))

(defun telega-bot-emacs--start-build (bot cand dir user-id chat-id thread-id)
  "Run builder candidate CAND in DIR and push finish tail to Telegram."
  (let* ((target-sym (or (builder-candidate-id cand)
                         (builder-candidate-action cand)
                         (builder-candidate-name cand)))
         (proj-name (file-name-nondirectory (directory-file-name dir)))
         (buf-name (format "*telega-builder:%s:%s*"
                           proj-name (builder-candidate-name cand)))
         (active-buf (builder-select target-sym
                                     :force t
                                     :directory dir
                                     :buffer-name buf-name)))
    (telega-bot-context-set user-id chat-id
                            :thread-id thread-id
                            :project dir
                            :buffer active-buf)
    (when (buffer-live-p active-buf)
      (with-current-buffer active-buf
        (push (list :bot bot :chat-id chat-id :thread-id thread-id)
              telega-bot-emacs--build-finish-targets)
        (add-hook 'compilation-finish-functions
                  #'telega-bot-emacs--on-build-finish nil t)))
    (telega-bot-send-response
     (format "Started `%s' in %s (%s)"
             (builder-candidate-name cand)
             (if (bufferp active-buf) (buffer-name active-buf) buf-name)
             dir)
     :bot bot :chat-id chat-id :thread-id thread-id)))

(defun telega-bot-emacs--send-build-page (bot user-id chat-id thread-id dir page)
  "Send paginated builder tasks for DIR at PAGE."
  (let ((cands (telega-bot-emacs--build-candidates dir)))
    (if (null cands)
        (telega-bot-send-response
         (format "No builder tasks found in %s." dir)
         :bot bot :chat-id chat-id :thread-id thread-id)
      (let ((rows (telega-bot-paginate-keyboard
                   cands
                   :page page :page-size 8 :columns 1
                   :item-fn (lambda (cand)
                              (cons (truncate-string-to-width
                                     (format "%s (%s)"
                                             (builder-candidate-name cand)
                                             (builder-candidate-command cand))
                                     48 nil nil "...")
                                    (telega-bot-callback-register
                                     bot "bd:t" (cons cand dir)
                                     :user-id user-id :chat-id chat-id
                                     :fn (lambda (&rest args)
                                           (let ((pair (map-elt args :payload)))
                                             (telega-bot-emacs--start-build
                                              (map-elt args :bot)
                                              (car pair) (cdr pair)
                                              (map-elt args :user-id)
                                              (map-elt args :chat-id)
                                              (map-elt args :thread-id)))))))
                   :page-cb-fn (lambda (p)
                                 (telega-bot-callback-register
                                  bot "bd:p" (cons dir p)
                                  :user-id user-id :chat-id chat-id
                                  :fn (lambda (&rest args)
                                        (let ((pair (map-elt args :payload)))
                                          (telega-bot-emacs--send-build-page
                                           (map-elt args :bot)
                                           (map-elt args :user-id)
                                           (map-elt args :chat-id)
                                           (map-elt args :thread-id)
                                           (car pair) (cdr pair)))))))))
        (telega-bot-send-keyboard
         (format "Builder tasks for %s:" dir) rows
         :bot bot :chat-id chat-id :thread-id thread-id)))))

(defun telega-bot-emacs--handle-build (bot user-id chat-id thread-id arg)
  "Handle `/build [tail]' command."
  (let* ((ctx (telega-bot-context-get user-id chat-id))
         (dir (telega-bot-emacs--context-dir ctx)))
    (if (string-prefix-p "tail" arg)
        (let* ((buf-arg (string-trim (string-remove-prefix "tail" arg)))
               (buf (or (and (not (string-empty-p buf-arg)) (get-buffer buf-arg))
                        (when (and ctx (telega-bot-context-buffer ctx))
                          (get-buffer (telega-bot-context-buffer ctx)))
                        (seq-find (lambda (b)
                                    (string-prefix-p "*telega-builder:" (buffer-name b)))
                                  (buffer-list)))))
          (if (not (buffer-live-p buf))
              (telega-bot-send-response
               "No active compilation buffer found."
               :bot bot :chat-id chat-id :thread-id thread-id)
            (telega-bot-send-long-response
             (format "Tail of %s:\n\n%s"
                     (buffer-name buf)
                     (or (telega-bot-emacs--buffer-tail buf 30) "(empty)"))
             :bot bot :chat-id chat-id :thread-id thread-id)))
      (telega-bot-emacs--send-build-page bot user-id chat-id thread-id dir 0))))

(defun telega-bot-emacs--format-elpaish-status (res)
  "Format `elpaish-ops-status' result plist RES."
  (let* ((total (plist-get res :total_packages))
         (behind (plist-get res :behind_count))
         (pkgs (seq-into (plist-get res :packages) 'list))
         (lines (mapcar (lambda (p)
                          (format "- %s (delta: %s)"
                                  (plist-get p :package)
                                  (or (plist-get p :delta) "behind")))
                        pkgs)))
    (if lines
        (format "ELPAish: %d/%d behind\n%s" behind total (string-join lines "\n"))
      (format "ELPAish: %d/%d behind (all up to date)" behind total))))

(defun telega-bot-emacs--elpaish-rebuild-pkg (bot pkg chat-id thread-id)
  "Rebuild PKG via sprite or `elpaish-ops-rebuild' and report via BOT."
  (if (and (fboundp 'sprite-fleet-active-p)
           (sprite-fleet-active-p)
           (fboundp 'elpaish-async-build-package-in-sprite)
           (fboundp 'sprite-future-then))
      (let ((elpaish-async-local-fallback 'never))
        (telega-bot-send-response
         (format "Building %s in sprite..." pkg)
         :bot bot :chat-id chat-id :thread-id thread-id)
        (sprite-future-then
         (elpaish-async-build-package-in-sprite pkg)
         (lambda (res)
           (telega-bot-send-long-response
            (format "ELPAish sprite build %s: %S" pkg res)
            :bot bot :chat-id chat-id :thread-id thread-id))
         (lambda (err)
           (telega-bot-send-response
            (format "ELPAish sprite build failed for %s: %S" pkg err)
            :bot bot :chat-id chat-id :thread-id thread-id))))
    (telega-bot-emacs--ensure-feature 'elpaish-ops #'elpaish-ops-rebuild)
    (let ((res (elpaish-ops-rebuild :package pkg)))
      (telega-bot-send-long-response
       (format "ELPAish rebuild (%s): %s (count=%s)"
               pkg (plist-get res :status) (plist-get res :count))
       :bot bot :chat-id chat-id :thread-id thread-id))))

(defun telega-bot-emacs--handle-elpaish (bot user-id chat-id thread-id arg)
  "Handle `/elpaish [build PKG]' menu and actions."
  (telega-bot-emacs--ensure-feature 'elpaish-ops #'elpaish-ops-status)
  (if (string-prefix-p "build " arg)
      (let* ((pkg (string-trim (string-remove-prefix "build " arg)))
             (yes (telega-bot-callback-register
                   bot "bd:ep" pkg :user-id user-id :chat-id chat-id :single-use t
                   :fn (lambda (&rest args)
                         (telega-bot-emacs--elpaish-rebuild-pkg
                          (map-elt args :bot) (map-elt args :payload)
                          (map-elt args :chat-id) (map-elt args :thread-id)))))
             (no (telega-bot-callback-register
                  bot "bd:x" nil :user-id user-id :chat-id chat-id :single-use t
                  :fn (lambda (&rest args)
                        (telega-bot-send-response
                         "Cancelled." :bot (map-elt args :bot)
                         :chat-id (map-elt args :chat-id)
                         :thread-id (map-elt args :thread-id))))))
        (telega-bot-send-keyboard
         (format "Confirm ELPAish build for package `%s'?" pkg)
         (list (list (cons "Confirm Build" yes) (cons "Cancel" no)))
         :bot bot :chat-id chat-id :thread-id thread-id))
    (let* ((st-tok (telega-bot-callback-register
                    bot "bd:es" nil :user-id user-id :chat-id chat-id
                    :fn (lambda (&rest args)
                          (telega-bot-emacs--ensure-feature 'elpaish-ops #'elpaish-ops-status)
                          (let ((res (elpaish-ops-status :behind-only t)))
                            (telega-bot-send-long-response
                             (telega-bot-emacs--format-elpaish-status res)
                             :bot (map-elt args :bot)
                             :chat-id (map-elt args :chat-id)
                             :thread-id (map-elt args :thread-id))))))
           (rb-tok (telega-bot-callback-register
                    bot "bd:eb" nil :user-id user-id :chat-id chat-id :single-use t
                    :fn (lambda (&rest args)
                          (let* ((b (map-elt args :bot))
                                 (cid (map-elt args :chat-id))
                                 (tid (map-elt args :thread-id))
                                 (yes (telega-bot-callback-register
                                       b "bd:ebc" nil :user-id user-id :chat-id cid :single-use t
                                       :fn (lambda (&rest cargs)
                                             (telega-bot-emacs--ensure-feature
                                              'elpaish-ops #'elpaish-ops-rebuild)
                                             (let ((res (elpaish-ops-rebuild :behind-only t)))
                                               (telega-bot-send-long-response
                                                (format "Rebuild behind: status=%s count=%s rebuilt=%S errors=%S"
                                                        (plist-get res :status)
                                                        (plist-get res :count)
                                                        (plist-get res :rebuilt)
                                                        (plist-get res :errors))
                                                :bot (map-elt cargs :bot)
                                                :chat-id (map-elt cargs :chat-id)
                                                :thread-id (map-elt cargs :thread-id))))))
                                 (no (telega-bot-callback-register
                                      b "bd:x" nil :user-id user-id :chat-id cid :single-use t
                                      :fn (lambda (&rest cargs)
                                            (telega-bot-send-response
                                             "Cancelled." :bot (map-elt cargs :bot)
                                             :chat-id (map-elt cargs :chat-id)
                                             :thread-id (map-elt cargs :thread-id))))))
                            (telega-bot-send-keyboard
                             "Confirm rebuilding all behind ELPAish packages?"
                             (list (list (cons "Confirm Rebuild" yes) (cons "Cancel" no)))
                             :bot b :chat-id cid :thread-id tid)))))
           (wf-tok (telega-bot-callback-register
                    bot "bd:ew" nil :user-id user-id :chat-id chat-id :single-use t
                    :fn (lambda (&rest args)
                          (let* ((b (map-elt args :bot))
                                 (cid (map-elt args :chat-id))
                                 (tid (map-elt args :thread-id))
                                 (yes (telega-bot-callback-register
                                       b "bd:ewc" nil :user-id user-id :chat-id cid :single-use t
                                       :fn (lambda (&rest cargs)
                                             (telega-bot-emacs--ensure-feature
                                              'elpaish-ops #'elpaish-ops-workflow-run)
                                             (let ((res (elpaish-ops-workflow-run)))
                                               (telega-bot-send-long-response
                                                (format "Workflow dispatch: %S" res)
                                                :bot (map-elt cargs :bot)
                                                :chat-id (map-elt cargs :chat-id)
                                                :thread-id (map-elt cargs :thread-id))))))
                                 (no (telega-bot-callback-register
                                      b "bd:x" nil :user-id user-id :chat-id cid :single-use t
                                      :fn (lambda (&rest cargs)
                                            (telega-bot-send-response
                                             "Cancelled." :bot (map-elt cargs :bot)
                                             :chat-id (map-elt cargs :chat-id)
                                             :thread-id (map-elt cargs :thread-id))))))
                            (telega-bot-send-keyboard
                             "Confirm dispatching ELPAish GitHub workflow?"
                             (list (list (cons "Confirm Dispatch" yes) (cons "Cancel" no)))
                             :bot b :chat-id cid :thread-id tid))))))
      (telega-bot-send-keyboard
       "ELPAish operations:"
       (list (list (cons "Status (Behind)" st-tok)
                   (cons "Rebuild Behind" rb-tok))
             (list (cons "Dispatch Workflow" wf-tok)))
       :bot bot :chat-id chat-id :thread-id thread-id))))

;;; Route Registration

;;;###autoload
(defun telega-bot-emacs-register-routes (bot-or-name)
  "Register Emacs remote-control routes on allowlisted BOT-OR-NAME."
  (let ((bot (telega-bot-emacs--assert-auth-bot bot-or-name)))
    (telega-bot-callback-install-prefix bot "cx:")
    (telega-bot-callback-install-prefix bot "rp:")
    (telega-bot-callback-install-prefix bot "sv:")
    (telega-bot-callback-install-prefix bot "cm:")
    (telega-bot-callback-install-prefix bot "bd:")

    ;; Stateless pagination callback for /repo
    (telega-bot--register-handler
     'telega-bot-emacs-repo-page bot
     :operation :callback
     :pattern "rp:p:"
     :fn (lambda (&rest args)
           (let* ((b (or (map-elt args :bot) bot))
                  (data (map-elt args :data))
                  (uid (map-elt args :user-id))
                  (cid (map-elt args :chat-id))
                  (ctx (telega-bot-context-get uid cid))
                  (tid (when ctx (telega-bot-context-thread-id ctx)))
                  (page (string-to-number (string-remove-prefix "rp:p:" data))))
             (telega-bot-with-headless-guard b cid tid
               (telega-bot-emacs--repo-send-page b uid cid tid page)))))

    (telega-bot--register-handler
     'telega-bot-emacs-ctx bot
     :operation :command
     :pattern "/ctx"
     :fn (lambda (&rest args)
           (let ((b (or (map-elt args :bot) bot))
                 (uid (map-elt args :user-id))
                 (cid (map-elt args :chat-id))
                 (tid (map-elt args :thread-id))
                 (text (map-elt args :text)))
             (telega-bot-with-headless-guard b cid tid
               (telega-bot-emacs--handle-ctx b uid cid tid text)))))

    (dolist (pat '("/repo" "/repos"))
      (telega-bot--register-handler
       (intern (format "telega-bot-emacs-%s" (substring pat 1)))
       bot
       :operation :command
       :pattern pat
       :fn (lambda (&rest args)
             (let* ((b (or (map-elt args :bot) bot))
                    (uid (map-elt args :user-id))
                    (cid (map-elt args :chat-id))
                    (tid (map-elt args :thread-id))
                    (filter (telega-bot-emacs--command-arg (map-elt args :text))))
               (telega-bot-context-set uid cid :thread-id tid)
               (telega-bot-with-headless-guard b cid tid
                 (telega-bot-emacs--repo-send-page b uid cid tid 0 filter))))))

    (telega-bot--register-handler
     'telega-bot-emacs-save bot
     :operation :command
     :pattern "/save"
     :fn (lambda (&rest args)
           (let ((b (or (map-elt args :bot) bot))
                 (uid (map-elt args :user-id))
                 (cid (map-elt args :chat-id))
                 (tid (map-elt args :thread-id)))
             (telega-bot-with-headless-guard b cid tid
               (telega-bot-emacs--handle-save b uid cid tid)))))

    (dolist (pat '("/cmd" "/cmds"))
      (telega-bot--register-handler
       (intern (format "telega-bot-emacs-%s" (substring pat 1)))
       bot
       :operation :command
       :pattern pat
       :fn (lambda (&rest args)
             (let ((b (or (map-elt args :bot) bot))
                   (uid (map-elt args :user-id))
                   (cid (map-elt args :chat-id))
                   (tid (map-elt args :thread-id))
                   (arg (telega-bot-emacs--command-arg (map-elt args :text))))
               (telega-bot-with-headless-guard b cid tid
                 (telega-bot-emacs--handle-cmd b uid cid tid arg))))))

    (telega-bot--register-handler
     'telega-bot-emacs-build bot
     :operation :command
     :pattern "/build"
     :fn (lambda (&rest args)
           (let ((b (or (map-elt args :bot) bot))
                 (uid (map-elt args :user-id))
                 (cid (map-elt args :chat-id))
                 (tid (map-elt args :thread-id))
                 (arg (telega-bot-emacs--command-arg (map-elt args :text))))
             (telega-bot-with-headless-guard b cid tid
               (telega-bot-emacs--handle-build b uid cid tid arg)))))

    (telega-bot--register-handler
     'telega-bot-emacs-elpaish bot
     :operation :command
     :pattern "/elpaish"
     :fn (lambda (&rest args)
           (let ((b (or (map-elt args :bot) bot))
                 (uid (map-elt args :user-id))
                 (cid (map-elt args :chat-id))
                 (tid (map-elt args :thread-id))
                 (arg (telega-bot-emacs--command-arg (map-elt args :text))))
             (telega-bot-with-headless-guard b cid tid
               (telega-bot-emacs--handle-elpaish b uid cid tid arg)))))
    bot))

(provide 'telega-bot-emacs)
;; Local Variables:
;; package-lint-main-file: "telega-bot.el"
;; End:
;;; telega-bot-emacs.el ends here
