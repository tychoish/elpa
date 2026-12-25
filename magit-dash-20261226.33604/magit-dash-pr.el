;;; magit-dash-pr.el --- Fetch GitHub PR comments and review threads to disk -*- lexical-binding: t -*-

;; Author: tycho garen
;; Maintainer: tychoish
;; Version: 0.1.0
;; Keywords: vc, tools, magit, github
;; URL: https://github.com/tychoish/dot-emacs

;; This file is not part of GNU Emacs

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Provides `magit-dash-pr-fetch', which downloads PR review threads and
;; issue comments for the current branch's pull request to a local directory
;; under plans/.  Writes an index file that records the PR state, which
;; threads are unresolved, who created each thread, and who last commented.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'logx)
(require 'tabulated-list)
(require 'transient)
(require 'savehist)
(require 'annotated-completing-read)
(require 'dashux)
(require 'gen)

(defvar magit-dash-pr-refresh-max-processes)

(require 'magit-dash-gh)
(require 'magit-dash-pr-cache)
(require 'magit-dash-worktree)
(require 'magit-dash-review-json)

(declare-function magit-dash-chain-plan "magit-dash-chain")
(declare-function magit-dash-worktree-clean-plan "magit-dash-worktree-clean")
(declare-function magit-dash-pr-worktrees-plan "magit-dash-pr-worktrees")
(declare-function magit-dash-worktree-clean-plan-targets "magit-dash-worktree-clean")
(declare-function magit-dash-worktree-clean-entry-target "magit-dash-worktree-clean")
(declare-function magit-dash-chain-resume "magit-dash-chain")
(declare-function magit-dash-chain-open "magit-dash-chain")
(declare-function magit-dash-chain-push-plan "magit-dash-chain")

(autoload 'magit-dash-pr-status-sync "magit-dash-pr-status-org" nil t)
(autoload 'magit-dash-pr-status-sync-here "magit-dash-pr-status-org" nil t)
(autoload 'magit-dash-pr-status-visit-file "magit-dash-pr-status-org" nil t)
(autoload 'magit-dash-pr-status-start-timer "magit-dash-pr-status-org" nil t)
(autoload 'magit-dash-pr-status-stop-timer "magit-dash-pr-status-org" nil t)
(declare-function magit-dash-pr-status-collect-all-async "magit-dash-pr-status")
(declare-function magit-dash-pr-status-fetch-one "magit-dash-pr-status")
(declare-function magit-toplevel "magit-git")
(declare-function magit-get-current-branch "magit-git")
(declare-function magit-dash--print-entry "magit-dash" (id cols))
(declare-function magit-call-git "magit-process")
(declare-function magit-status-setup-buffer "magit-status")
(declare-function magit-dash--format-age "magit-dash")
(declare-function magit-dash-repo-p "magit-dash")
(declare-function magit-dash-repo-path "magit-dash")
(declare-function magit-dash-repo-name "magit-dash")
(declare-function magit-dash-repo-repo "magit-dash")
(declare-function magit-dash-repo-upstream-repo "magit-dash")
(declare-function magit-dash-repo-tags "magit-dash")
(declare-function magit-dash-repo-gh-account "magit-dash")
(declare-function magit-dash-repo-gh-host "magit-dash")
(declare-function magit-dash-repo-pr "magit-dash")
(declare-function magit-dash-repo-path "magit-dash")
(defvar magit-dash-repo-list)

(defvar-local magit-dash-pr-dashboard--parent-directory nil
  "Repository directory used when point is outside a PR row.")

(declare-function eat "eat" (&optional program arg))
(declare-function agent-shell "agent-shell" ())
(declare-function magit-dash-ci--dispatch-prompt "magit-dash-gh-ci"
                  (id args &optional context-dir))
(declare-function magit-dash--repo-at-point "magit-dash")
(declare-function magit-dash--repo-at-point-p "magit-dash")
(declare-function magit-dash-worktree-uncommitted-changes-p "magit-dash-worktree")
(declare-function magit-dash-worktree-symlink-worktree "magit-dash-worktree")
(declare-function magit-dash-worktree-main-dir "magit-dash-worktree")
(declare-function magit-dash-gh--live-directory "magit-dash-gh" (&optional dir))
(declare-function magit-dash-gh--git-exit "magit-dash-gh" (dir &rest args))
(declare-function magit-dash-gh--git-ok-p "magit-dash-gh" (path &rest args))
(declare-function magit-dash-gh--git-string "magit-dash-gh" (dir &rest args))
(declare-function magit-dash-gh-actions-fetch-for-pr "magit-dash-gh-actions")
(declare-function magit-dash-review-file "magit-dash-review" (root pr-number &optional repo))
(declare-function magit-dash-review-pr "magit-dash-review" (&optional pr-number-or-url repo-dir))
(declare-function code-review-start "code-review" (url))

(defun magit-dash-pr-code-review-available-p ()
  "Return non-nil when `code-review' is installed and available."
  (fboundp 'code-review-start))
;;; Configuration

(defvar magit-dash-pr-thread-limit 100
  "Maximum number of review threads to fetch per pull request.")

(defconst magit-dash-pr-known-options '(:required-approvals)
  "Keys accepted in the `:pr' plist of `magit-dash-register'.
:required-approvals  approvals needed before a PR is ready to merge.")

(defun magit-dash-pr-check-options (name opts)
  "Warn about problems in OPTS, the `:pr' plist registered for repo NAME.
Unknown keys and a `:required-approvals' that is not a natural number are
reported; consumers fall back to their defaults for the latter."
  (seq-do (lambda (pair)
            (let ((k (car pair)))
              (unless (memq k magit-dash-pr-known-options)
                (logx-warn :cat 'magit-dash
                           :msg (format "Unknown :pr option %S for %s" k name)))))
          (seq-partition opts 2))
  (when (and (plist-member opts :required-approvals)
             (not (natnump (plist-get opts :required-approvals))))
    (logx-warn :cat 'magit-dash
               :msg (format ":pr :required-approvals for %s must be a natural number; using the default"
                            name))))

(defun magit-dash-pr-repo-option (slug key default &optional dir)
  "Return option KEY from the `:pr' plist of the repo registered as SLUG.
SLUG is an owner/name string.  Return DEFAULT when the repo is not
registered or does not set KEY.  DIR identifies the registered checkout."
  (let* ((repo (seq-find (lambda (r)
                           (or (equal (magit-dash-repo-repo r) slug)
                               (and dir (magit-dash-repo-path r)
                                    (equal (file-truename dir)
                                           (file-truename (magit-dash-repo-path r))))))
                         magit-dash-repo-list))
         (opts (and repo (magit-dash-repo-pr repo))))
    (if (plist-member opts key) (plist-get opts key) default)))

;;; Internal helpers

(defun magit-dash-pr--parse-threads (graphql-response)
  "Extract thread summaries from GRAPHQL-RESPONSE alist.
Returns a list of plists :id :resolved :path :creator :last-commentor.
:resolved is t when the thread is resolved, nil otherwise."
  (when-let* ((data      (map-elt graphql-response 'data))
              (repo      (map-elt data 'repository))
              (pr        (map-elt repo 'pullRequest))
              (rt        (map-elt pr 'reviewThreads))
              (nodes     (map-elt rt 'nodes)))
    (seq-map
     (lambda (thread)
       (let* ((comments     (map-elt (map-elt thread 'comments) 'nodes))
              (first-comment (car comments))
              (last-comment  (car (last comments))))
         (list :id             (or (map-elt thread 'id) "")
               :resolved       (eq (map-elt thread 'isResolved) t)
               :path           (or (map-elt thread 'path) "")
               :creator        (or (map-elt (map-elt first-comment 'author) 'login) "")
               :last-commentor (or (map-elt (map-elt last-comment  'author) 'login) ""))))
     nodes)))

(defun magit-dash-pr--thread-table (thread)
  "Convert THREAD plist to a string-keyed hash-table for serialization."
  (map-into (list (cons "id" (or (plist-get thread :id) ""))
                  (cons "resolved" (if (plist-get thread :resolved)
                                       t
                                     :false))
                  (cons "path" (or (plist-get thread :path) ""))
                  (cons "creator" (or (plist-get thread :creator) ""))
                  (cons "last_commentor" (or (plist-get thread :last-commentor) "")))
            '(hash-table :test equal)))

(defun magit-dash-pr--truncate-text (text max-chars)
  "Truncate TEXT to MAX-CHARS characters, appending \"...\" if truncated."
  (if (and text max-chars (> (length text) max-chars))
      (concat (substring text 0 (max 0 (- max-chars 3))) "...")
    (or text "")))

(defun magit-dash-pr-parse-unresolved-threads (graphql-response &optional limit max-chars include-resolved)
  "Extract review thread summaries from GRAPHQL-RESPONSE alist.
Returns plists with :id :path :line :outdated :author :body :comments.
When INCLUDE-RESOLVED is non-nil, includes resolved threads as well.
Caps thread count at LIMIT (default 20, max 50) and each comment's body at
MAX-CHARS (default 1000)."
  (let* ((limit (min (or limit 20) 50))
         (max-chars (or max-chars 1000))
         (data (map-elt graphql-response 'data))
         (repo (map-elt data 'repository))
         (pr (map-elt repo 'pullRequest))
         (rt (map-elt pr 'reviewThreads))
         (nodes (map-elt rt 'nodes))
         (filtered (if include-resolved
                       nodes
                     (seq-filter (lambda (th) (not (eq (map-elt th 'isResolved) t)))
                                 nodes)))
         (capped-nodes (seq-take filtered limit)))
    (seq-map
     (lambda (thread)
       (let* ((comments-nodes (map-nested-elt thread '(comments nodes)))
              (first-comment (car comments-nodes))
              (creator (or (map-nested-elt first-comment '(author login)) "unknown"))
              (outdated (eq (map-elt thread 'isOutdated) t))
              (resolved (eq (map-elt thread 'isResolved) t))
              (comments (mapcar
                         (lambda (c)
                           (list :id (or (map-elt c 'id) "")
                                 :author (or (map-nested-elt c '(author login)) "unknown")
                                 :body (magit-dash-pr--truncate-text
                                        (map-elt c 'body) max-chars)
                                 :created_at (or (map-elt c 'createdAt) "")
                                 :database_id (map-elt c 'databaseId)
                                 :commit_oid (map-nested-elt c '(commit oid))))
                         comments-nodes))
              (body (magit-dash-pr--truncate-text
                     (map-elt first-comment 'body) max-chars)))
         (list :id (or (map-elt thread 'id) "")
               :path (or (map-elt thread 'path) "")
               :line (map-elt thread 'line)
               :start_line (map-elt thread 'startLine)
               :diff_side (map-elt thread 'diffSide)
               :original_line (map-elt thread 'originalLine)
               :original_start_line (map-elt thread 'originalStartLine)
               :resolved (if resolved t :false)
               :outdated (if outdated t :false)
               :author creator
               :body body
               :comments (vconcat comments))))
     capped-nodes)))

(defun magit-dash-pr--threads-graphql-args (slug number &optional limit)
  "Return the `gh' argv for fetching review threads of PR NUMBER in SLUG."
  (let* ((parts (split-string slug "/"))
         (owner (car parts))
         (repo (cadr parts))
         (first-count (min (max (or limit 20) 1) 50))
         (query "query($owner:String! $repo:String! $number:Int! $first:Int!){
  repository(owner:$owner name:$repo){
    pullRequest(number:$number){
      reviewThreads(first:$first){
        nodes{
          id isResolved isOutdated path line startLine diffSide originalLine originalStartLine
          comments(first:50){
            nodes{ id databaseId author{login} body createdAt commit{oid} }
          }
        }
      }
    }
  }
}"))
    (unless (and owner repo)
      (error "Invalid repository slug: %s" slug))
    (list "api" "graphql"
          "-f" (concat "query=" query)
          "-f" (concat "owner=" owner)
          "-f" (concat "repo=" repo)
          "-F" (format "number=%d" number)
          "-F" (format "first=%d" first-count))))

(defun magit-dash-pr-fetch-threads-graphql (slug number &optional limit max-chars dir include-resolved)
  "Fetch review threads for PR NUMBER in SLUG synchronously.
SLUG is an \"owner/repo\" string.  DIR is optional working directory.
When INCLUDE-RESOLVED is non-nil, includes resolved threads.
Returns a list of plists."
  (let ((argv (magit-dash-pr--threads-graphql-args slug number limit)))
    (pcase-let* ((`(,code . ,output)
                  (magit-dash-gh--call-process argv (or dir default-directory))))
      (unless (eq code 0)
        (error "Failed to fetch review threads for %s#%d: %s" slug number output))
      (let ((parsed (condition-case err
                        (json-parse-string output :array-type 'list :object-type 'alist)
                      (error (error "Failed to parse GraphQL response: %s"
                                    (error-message-string err))))))
        (magit-dash-pr-parse-unresolved-threads parsed limit max-chars include-resolved)))))

(defun magit-dash-pr-fetch-threads-graphql-async (slug number on-success on-error &optional limit max-chars dir include-resolved)
  "Fetch review threads for PR NUMBER in SLUG asynchronously.
Uses `magit-dash-gh--run-process'.  Calls ON-SUCCESS with the list of
thread plists, or ON-ERROR with an error message string."
  (condition-case err
      (let ((argv (magit-dash-pr--threads-graphql-args slug number limit)))
        (magit-dash-gh--run-process
         argv
         (or dir default-directory)
         (lambda (output)
           (condition-case parse-err
               (let ((parsed (json-parse-string output :array-type 'list :object-type 'alist)))
                 (funcall on-success
                          (magit-dash-pr-parse-unresolved-threads
                           parsed limit max-chars include-resolved)))
             (error
              (funcall on-error
                       (format "Failed to parse GraphQL response: %s"
                               (error-message-string parse-err))))))
         (lambda (output _code)
           (funcall on-error
                    (format "Failed to fetch review threads for %s#%d: %s"
                            slug number output)))))
    (error (funcall on-error (error-message-string err)))))

(defun magit-dash-pr--graphql-query ()
  "Return the GraphQL query string for fetching review threads."
  (format "query($owner:String! $repo:String! $number:Int!){
  repository(owner:$owner name:$repo){
    pullRequest(number:$number){
      reviewThreads(first:%d){
        nodes{
          id isResolved path
          comments(first:100){
            nodes{ author{login} body createdAt }
          }
        }
      }
    }
  }
}" magit-dash-pr-thread-limit))

;;; Pipeline steps

(defun magit-dash-pr--step-finalize (ctx)
  "Write the index file and report completion to the user."
  (let* ((dir      (plist-get ctx :dir))
         (pr-info  (plist-get ctx :pr-info))
         (threads  (plist-get ctx :threads))
         (files    (plist-get ctx :files))
         (author   (map-elt (map-elt pr-info 'author) 'login))
         (has-unresolved (seq-some (lambda (th) (not (plist-get th :resolved)))
                                   threads))
         (data (magit-dash-gh--index-table
                "collected_at"           (format-time-string "%Y-%m-%dT%H:%M:%SZ" nil t)
                "type"                   "pr"
                "pr_number"              (or (map-elt pr-info 'number) 0)
                "title"                  (or (map-elt pr-info 'title) "")
                "branch"                 (or (map-elt pr-info 'headRefName) "")
                "state"                  (or (map-elt pr-info 'state) "")
                "author"                 (or author "")
                "review_decision"        (or (map-elt pr-info 'reviewDecision) "")
                "has_unresolved_threads" (if has-unresolved t :false)
                "artifact_count"         (length files)
                "files"                  (apply #'vector
                                                (seq-map (lambda (f)
                                                           (magit-dash-gh--file-table
                                                            (plist-get f :path)
                                                            (plist-get f :type)))
                                                         files))
                "threads"                (apply #'vector
                                                (seq-map #'magit-dash-pr--thread-table
                                                         threads)))))
    (magit-dash-gh--write-index dir data)
    (logx-info :cat 'magit-dash.pr
               :msg (format "magit-gh-pr: done — %d file(s) in %s" (length files) dir)
               :count (length files)
               :dir dir
               :echo t)))

(defun magit-dash-pr--step-comments (ctx)
  "Fetch issue-style comments on the PR, write pr-issue-comments.json."
  (let* ((owner    (plist-get ctx :owner))
         (repo     (plist-get ctx :repo))
         (pr-num   (plist-get ctx :pr-number))
         (repo-dir (plist-get ctx :repo-dir))
         (endpoint (format "/repos/%s/%s/issues/%s/comments" owner repo pr-num)))
    (logx-echo "magit-gh-pr: fetching issue comments...")
    (magit-dash-gh--run-process
     (list "api" endpoint "--paginate")
     repo-dir
     (lambda (output)
       (let ((file "pr-issue-comments.json"))
         (with-temp-file (expand-file-name file (plist-get ctx :dir))
           (insert output))
         (magit-dash-pr--step-finalize
          (magit-dash-gh--add-file ctx file "issue-comments"))))
     (magit-dash-gh--make-error-handler "magit-gh-pr" "issue-comments"))))

(defun magit-dash-pr--step-threads (ctx)
  "Fetch review threads via GraphQL, write pr-review-threads.json."
  (let* ((owner    (plist-get ctx :owner))
         (repo     (plist-get ctx :repo))
         (pr-num   (plist-get ctx :pr-number))
         (repo-dir (plist-get ctx :repo-dir)))
    (logx-echo "magit-gh-pr: fetching review threads...")
    (magit-dash-gh--run-process
     (list "api" "graphql"
           "-f" (format "query=%s" (magit-dash-pr--graphql-query))
           "-f" (format "owner=%s" owner)
           "-f" (format "repo=%s" repo)
           "-F" (format "number=%d" (string-to-number (format "%s" pr-num))))
     repo-dir
     (lambda (output)
       (let* ((file    "pr-review-threads.json")
              (parsed  (json-parse-string output
                                          :array-type  'list
                                          :object-type 'alist))
              (threads (or (magit-dash-pr--parse-threads parsed) nil)))
         (with-temp-file (expand-file-name file (plist-get ctx :dir))
           (insert output))
         (magit-dash-pr--step-comments
          (magit-dash-gh--add-file
           (plist-put ctx :threads threads)
           file "review-threads"))))
     (magit-dash-gh--make-error-handler "magit-gh-pr" "review-threads"))))

(defun magit-dash-pr--step-info (ctx)
  "Fetch PR metadata, write pr-info.json, then continue to threads."
  (let* ((pr-arg   (plist-get ctx :pr-arg))
         (repo-dir (plist-get ctx :repo-dir))
         (args     (append
                    '("pr" "view")
                    (when pr-arg (list (number-to-string pr-arg)))
                    '("--json"
                      "number,title,state,author,body,createdAt,updatedAt,reviewDecision,headRefName,baseRefName"))))
    (logx-echo "magit-gh-pr: fetching PR info...")
    (magit-dash-gh--run-process
     args
     repo-dir
     (lambda (output)
       (let* ((pr-info  (json-parse-string output :object-type 'alist))
              (pr-num   (map-elt pr-info 'number))
              (branch   (or (map-elt pr-info 'headRefName)
                            (plist-get ctx :branch)))
              (slug     (magit-dash-gh--branch-slug branch))
              (dir      (magit-dash-gh--collect-dir
                         (plist-get ctx :root) 'pr slug pr-num))
              (file     "pr-info.json")
              (ctx2     (copy-sequence ctx))
              (ctx2     (plist-put ctx2 :pr-info pr-info))
              (ctx2     (plist-put ctx2 :pr-number pr-num))
              (ctx2     (plist-put ctx2 :dir dir)))
         (with-temp-file (expand-file-name file dir)
           (insert output))
         (magit-dash-pr--step-threads
          (magit-dash-gh--add-file ctx2 file "metadata"))))
     (magit-dash-gh--make-error-handler "magit-gh-pr" "pr-info"))))

;;; Public API

;;;###autoload
(defun magit-dash-pr-fetch (&optional pr-number)
  "Download review threads for PR-NUMBER (or current branch's PR).
When PR-NUMBER is nil, auto-detects the PR for the current branch.

Creates an artifact directory under plans/ containing:
  pr-info.json            — PR metadata and review decision
  pr-review-threads.json  — all review threads with resolved status
  pr-issue-comments.json  — top-level (non-review) comments
  index.json              — collection summary with per-thread
                            creator/last-commentor"
  (interactive)
  (magit-dash-gh--check-gh)
  (let* ((repo-dir  (magit-dash-gh--repo-dir))
         (root      (or (magit-toplevel)
                        (user-error "Not inside a git repository")))
         (branch    (magit-get-current-branch))
         (repo-info (magit-dash-gh--repo-info))
         (ctx       (list :branch   branch
                          :root     root
                          :repo-dir repo-dir
                          :owner    (plist-get repo-info :owner)
                          :repo     (plist-get repo-info :repo)
                          :pr-arg   pr-number
                          :files    nil
                          :threads  nil)))
    (magit-dash-pr--step-info ctx)))

;;;; PR dashboard mode

(defcustom magit-dash-pr-worktree-path-format 'dot-wt
  "Format or strategy for PR worktree checkout paths.
Can be:
- `dot-wt' (default): creates `<repo-root>/.wt/<name>'
- `sibling': creates `<parent>/<repo-base>-<name>'
- A string format where `%r' is the repo root, `%b' is the repo base name,
  and `%n' is the worktree name (e.g. \"pr-42\").
- A function called with (REPO-DIR NAME ENTRY) returning an absolute
  path string."
  :type '(choice (const :tag "Sibling directory (<repo>-<name>)" sibling)
                 (const :tag "Subdirectory under .wt/ (<repo>/.wt/<name>)" dot-wt)
                 (string :tag "Format string (%r=repo, %b=repo-base, %n=name)")
                 (function :tag "Custom function"))
  :group 'magit-dash)

(defconst magit-dash-pr--default-columns
  '((org . nil) (repo . t) (pr . t) (author . t) (ci . nil) (status . t) (title . t) (base . nil) (worktree . t) (drift . t) (updated . t) (age . nil) (comments . t) (review . t) (approvals . t) (threads . t) (new . nil))
  "Default enabled state of each PR dashboard column.
Columns missing from a persisted `magit-dash-pr-columns' fall back to this.")

(defvar magit-dash-pr-columns
  (copy-tree magit-dash-pr--default-columns)
  "Alist of (COLUMN-SYMBOL . ENABLED) for the PR dashboard.
Persisted across sessions via `savehist-additional-variables'.")


(defconst magit-dash-pr--all-columns
  '(org repo pr author ci status title base worktree drift updated age comments review approvals threads new)
  "All available PR dashboard columns in display order.
Grouped into identity (org, repo, pr, author), branch/CI status (ci, status),
details (title, base, worktree, drift, updated, age, comments), and review
status (review, approvals, threads, new).")

(defconst magit-dash-pr--column-defs
  '((org      . ("Org"     10 t))
    (repo     . ("Repo"    16 t))
    (pr       . ("PR#"     5  nil))
    (author   . ("Author"  14 t))
    (base     . ("Base"    12 t))
    (ci       . ("CI"      3  t))
    (status   . ("Status"  14 t))
    (drift    . ("Drift"   8  t))
    (title    . ("Title"   38 t))
    (worktree . ("WT"      3  t))
    (updated  . ("Updated" 8  nil))
    (age      . ("Age"     6  nil))
    (comments . ("Cmts"    8  nil))
    (review   . ("Review"  14 t))
    (approvals . ("Appr"   6  t))
    (threads  . ("Thr"     3  t))
    (new      . ("New"     4  t)))
  "Alist of COLUMN-SYMBOL to default (LABEL WIDTH SORTABLE) for PR columns.
Org and Repo widths are computed dynamically in
`magit-dash-pr-dashboard--build-format'.")

(defcustom magit-dash-pr-show-org nil
  "When non-nil, display a separate Org column in the PR dashboard.
Kept in sync with `magit-dash-pr-columns'."
  :type 'boolean
  :group 'magit-dash
  :set (lambda (sym val)
         (set-default sym val)
         (when (boundp 'magit-dash-pr-columns)
           (setf (alist-get 'org magit-dash-pr-columns) (and val t)))))

(defun magit-dash-pr--column-enabled-p (col)
  "Return non-nil when column COL is enabled in `magit-dash-pr-columns'."
  (if (eq col 'org)
      (or (and (boundp 'magit-dash-pr-show-org) magit-dash-pr-show-org)
          (cdr (assq 'org magit-dash-pr-columns)))
    (if-let* ((entry (assq col magit-dash-pr-columns)))
        (cdr entry)
      (if (eq col 'updated)
          (if-let* ((age-entry (assq 'age magit-dash-pr-columns)))
              (cdr age-entry)
            t)
        (cdr (assq col magit-dash-pr--default-columns))))))

(defvar-local magit-dash-pr-dashboard--filters
  (list :state "open" :author "@me" :repo nil :org nil)
  "Current PR dashboard filters plist.
Keys: :state (\"open\"/\"closed\"), :author, :repo (OWNER/NAME), :org,
:review-requested (\"@me\"/login/\"any\"/\"none\"),
:review (\"approved\"/\"pending\"/\"changes-requested\"),
:stack (\"stacked\"/\"main\"),
:ci (\"passing\"/\"failing\"/\"pending\"/\"not-failing\"/\"none\"),
:pending-reviews (integer or comparator string like \"0\", \">=1\", \"2+\"),
:conflicts (non-nil for conflicting PRs).")

(defcustom magit-dash-pr-default-scope '(:type me)
  "Default bounded pull request discovery scope."
  :type 'sexp
  :group 'magit-dash)

(defcustom magit-dash-pr-repo-sets nil
  "Named repository sets: (NAME . REPOSITORIES) or (NAME . TAG)."
  :type '(alist :key-type string :value-type sexp)
  :group 'magit-dash)

(defcustom magit-dash-pr-saved-filters nil
  "Alist of (NAME . FILTER-PLIST) saved filter presets for the PR dashboard.
Each FILTER-PLIST uses the same keys as `magit-dash-pr-dashboard--filters'
plus optional `:hide-failing'.  Persisted via `savehist-additional-variables'."
  :type '(alist :key-type string :value-type plist)
  :group 'magit-dash)

(defvar magit-dash-pr-saved-filter-history nil
  "History list for saved PR dashboard filter selection.")

(defvar magit-dash-pr-author-history nil
  "History list for PR dashboard author filter selection.")

(defvar magit-dash-pr--author-cache (make-hash-table :test #'equal)
  "Cache mapping downcased repo slug to known PR author login strings.
Populated as PRs are built and seeded from `magit-dash-pr-cache-list'.
Safe to retain across refreshes because PR authors do not change.")

(defun magit-dash-pr--record-author (repo login)
  "Cache author LOGIN under REPO in `magit-dash-pr--author-cache'.
Ignores empty or non-string values.  REPO is normalized to lowercase."
  (when (and (stringp repo) (not (string-empty-p repo))
             (stringp login) (not (string-empty-p login)))
    (let* ((key (downcase repo))
           (existing (map-elt magit-dash-pr--author-cache key)))
      (unless (member login existing)
        (setf (map-elt magit-dash-pr--author-cache key)
              (cons login existing))))))

(defun magit-dash-pr-dashboard--known-authors (&optional repo org)
  "Return sorted, deduplicated author logins for REPO or ORG.
When both REPO and ORG are nil, returns authors across all cached repos.
Seeds `magit-dash-pr--author-cache' from non-gone records in
`magit-dash-pr-cache-list', then merges authors from the in-memory cache
and current buffer rows."
  (let* ((repo-key (and (stringp repo) (not (string-empty-p repo)) (downcase repo)))
         (org-prefix (and (stringp org) (not (string-empty-p org))
                          (concat (downcase org) "/")))
         (in-scope-p (lambda (slug)
                       (and (stringp slug)
                            (let ((low (downcase slug)))
                              (and (or (null repo-key) (equal low repo-key))
                                   (or (null org-prefix) (string-prefix-p org-prefix low)))))))
         (author-logins nil))
    (seq-do
     (lambda (record)
       (unless (plist-get record :gone)
         (let ((payload (plist-get record :payload)))
           (when (listp payload)
             (magit-dash-pr--record-author
              (plist-get record :repo)
              (map-elt (map-elt payload 'author) 'login))))))
     (ignore-errors (magit-dash-pr-cache-list repo org)))
    (map-do (lambda (slug logins)
              (when (funcall in-scope-p slug)
                (setq author-logins (append logins author-logins))))
            magit-dash-pr--author-cache)
    (seq-do (lambda (entry)
              (let* ((id (car entry))
                     (login (map-elt (map-elt (plist-get id :pr) 'author) 'login)))
                (when (and (stringp login) (not (string-empty-p login))
                           (funcall in-scope-p (plist-get id :repo)))
                  (push login author-logins))))
            (or (and (boundp 'magit-dash-pr-dashboard--all-entries)
                     magit-dash-pr-dashboard--all-entries)
                (and (boundp 'tabulated-list-entries)
                     tabulated-list-entries)))
    (sort (delete-dups author-logins) #'string-lessp)))

(defun magit-dash-pr--active-columns ()
  "Return PR column symbols that are currently enabled, in display order.
The author column is omitted for an `@me' view and the repo column for a
view filtered to one repository, since every row would repeat the value."
  (seq-filter (lambda (column)
                (and (magit-dash-pr--column-enabled-p column)
                     (not (and (eq column 'author)
                               (local-variable-p 'magit-dash-pr-dashboard--filters)
                               (equal (plist-get magit-dash-pr-dashboard--filters :author)
                                      "@me")))
                     (not (and (eq column 'repo)
                               (local-variable-p 'magit-dash-pr-dashboard--filters)
                               (plist-get magit-dash-pr-dashboard--filters :repo)))))
              magit-dash-pr--all-columns))

(defun magit-dash-pr-toggle-column (col)
  "Toggle visibility of column COL in the PR dashboard and refresh."
  (interactive
   (list (intern (completing-read "Toggle PR column: "
                                  (seq-map #'symbol-name
                                           magit-dash-pr--all-columns)
                                  nil t))))
  (let ((new-val (not (magit-dash-pr--column-enabled-p col))))
    (setf (alist-get col magit-dash-pr-columns) new-val)
    (when (eq col 'org)
      (setq magit-dash-pr-show-org new-val)))
  (when (derived-mode-p 'magit-dash-pr-dashboard-mode)
    (setq tabulated-list-format (magit-dash-pr-dashboard--build-format))
    (tabulated-list-init-header)
    (when tabulated-list-entries
      (setq tabulated-list-entries
            (seq-map (lambda (entry)
                       (let ((id (car entry)))
                         (magit-dash-pr-dashboard--build-entry
                          (plist-get id :pr)
                          (plist-get id :repo))))
                     tabulated-list-entries))
      (magit-dash-pr-dashboard--print))
    (magit-dash-pr-dashboard-refresh)))

(defun magit-dash-pr-toggle-org ()
  "Toggle visibility of the Org column in the PR dashboard."
  (interactive)
  (magit-dash-pr-toggle-column 'org))

(defun magit-dash-pr--split-slug (slug)
  "Split SLUG (owner/repo or repo) into cons (OWNER . REPO)."
  (if (and slug (string-match "\\`\\([^/]+\\)/\\([^/]+\\)\\'" slug))
      (cons (match-string 1 slug) (match-string 2 slug))
    (cons "" (or slug ""))))

(defcustom magit-dash-pr-fetch-limit 100
  "Number of pull requests to request from GitHub per listing.
`gh' defaults to 30, which silently truncates busy repositories.
`magit-dash-pr-dashboard-fetch-more' doubles the limit for one buffer."
  :type 'integer
  :group 'magit-dash)

(defvar-local magit-dash-pr-dashboard--limit nil
  "Per-buffer PR fetch limit; nil means `magit-dash-pr-fetch-limit'.")

(defvar-local magit-dash-pr-dashboard--hide-failing nil
  "When non-nil, rows whose CI is failing are omitted from the dashboard.")

(defvar-local magit-dash-pr-dashboard--all-entries nil
  "Unfiltered tabulated-list entries fetched for the current PR dashboard.
Client-side filters derive `tabulated-list-entries' from this list so
async CI/status enrichment and filter changes never lose fetched rows.")

(defvar-local magit-dash-pr-dashboard--marked-entries nil
  "List of marked PR keys (cons of (REPO . NUMBER)) in the current PR dashboard.")

(defface magit-dash-pr-ci-pass-face
  '((t :inherit success))
  "Face for passing CI status in the PR dashboard."
  :group 'magit-dash)

(defface magit-dash-pr-ci-fail-face
  '((t :inherit error))
  "Face for failing CI status in the PR dashboard."
  :group 'magit-dash)

(defface magit-dash-pr-ci-pending-face
  '((t :inherit warning))
  "Face for pending CI status in the PR dashboard."
  :group 'magit-dash)

(defun magit-dash-pr-dashboard--build-format (&optional width entries)
  "Return `tabulated-list-format' vector with elastic columns.
Uses active columns.  WIDTH is available window width; when nil,
`window-width' is used.  ENTRIES is the list of tabulated-list entries."
  (let* ((ents (or entries (and (boundp 'tabulated-list-entries) tabulated-list-entries)))
         (active (magit-dash-pr--active-columns))
         (show-org (magit-dash-pr--column-enabled-p 'org))
         (raw-repo (when ents
                     (seq-reduce (lambda (w e)
                                   (let* ((slug (or (plist-get (car e) :repo) ""))
                                          (pair (magit-dash-pr--split-slug slug))
                                          (name (if show-org (cdr pair) (if (string-empty-p (cdr pair)) (car pair) (cdr pair)))))
                                     (max w (length name))))
                                 ents 0)))
         (raw-org (when (and show-org ents)
                    (seq-reduce (lambda (w e)
                                  (let* ((slug (or (plist-get (car e) :repo) ""))
                                         (pair (magit-dash-pr--split-slug slug)))
                                    (max w (length (car pair)))))
                                ents 0)))
         (org-width (if show-org (max 6 (+ (or raw-org 3) 2)) 0))
         (fixed-width (seq-reduce
                       (lambda (acc col)
                         (if (and (not (eq col 'repo))
                                  (not (eq col 'org)))
                             (+ acc (cadr (alist-get col magit-dash-pr--column-defs)))
                           acc))
                       active 0))
         (min-repo-width 5)
         (avail-repo (max min-repo-width
                          (- (or width (window-width)) (+ fixed-width org-width 2))))
         (repo-cap (and raw-repo (> raw-repo 0) (max min-repo-width (+ raw-repo 3))))
         (repo-width (if repo-cap
                         (max min-repo-width (min avail-repo repo-cap))
                       (max 12 avail-repo))))
    (apply #'vector
           (seq-map (lambda (col)
                      (pcase col
                        ('org  `("Org"  ,org-width  t))
                        ('repo `("Repo" ,repo-width t))
                        (_     (alist-get col magit-dash-pr--column-defs))))
                    active))))

(defvar-keymap magit-dash-pr-dashboard-review-map
  :doc "Review, worktree and CI keys under `c' in PR dashboard."
  "r" #'magit-dash-pr-dashboard-diff-review
  "v" #'magit-dash-pr-dashboard-diff-review
  "w" #'magit-dash-pr-dashboard-create-worktree
  "a" #'magit-dash-pr-dashboard-create-all-worktrees
  "i" #'magit-dash-pr-dashboard-fetch-ci)

(defvar-keymap magit-dash-pr-dashboard-mark-map
  :doc "Mark keys, mounted on `m' in `magit-dash-pr-dashboard-mode-map'."
  "m" #'magit-dash-pr-dashboard-menu
  "?" #'magit-dash-pr-dashboard-menu
  "t" #'magit-dash-pr-dashboard-toggle-mark
  "u" #'magit-dash-pr-dashboard-unmark
  "c" #'magit-dash-pr-dashboard-unmark-all
  "a" #'magit-dash-pr-dashboard-mark-all)

(defvar-keymap magit-dash-pr-dashboard-view-map
  :doc "View keys, mounted on `v' in `magit-dash-pr-dashboard-mode-map'."
  "o" #'magit-dash-pr-toggle-org
  "t" #'magit-dash-pr-toggle-column
  "s" #'magit-dash-pr-dashboard-switch-view
  "n" #'magit-dash-pr-dashboard-open-view
  "b" #'magit-dash-pr-dashboard-switch-buffer
  "c" #'magit-dash-pr-dashboard-clone-view
  "v" #'magit-dash-pr-dashboard-diff-review)

(defvar-keymap magit-dash-pr-dashboard-toggle-map
  :doc "Display toggles under t in the PR dashboard."
  "c" #'magit-dash-pr-toggle-column
  "o" #'magit-dash-pr-toggle-org)

(defvar-keymap magit-dash-pr-dashboard-filter-map
  :doc "Filter keys, mounted on `f' in `magit-dash-pr-dashboard-mode-map'."
  "f" #'magit-dash-pr-dashboard-set-filter
  "a" #'magit-dash-pr-dashboard-filter-by-author
  "c" #'magit-dash-pr-dashboard-clear-filters
  "x" #'magit-dash-pr-dashboard-toggle-hide-failing
  "s" #'magit-dash-pr-dashboard-save-filter
  "l" #'magit-dash-pr-dashboard-apply-saved-filter
  "d" #'magit-dash-pr-dashboard-delete-saved-filter)

(defun magit-dash-pr-dashboard--setup-code-review-keys ()
  "Bind or unbind the code-review key `b' in `magit-dash-pr-dashboard-review-map'."
  (if (magit-dash-pr-code-review-available-p)
      (keymap-set magit-dash-pr-dashboard-review-map "b" #'magit-dash-pr-dashboard-code-review)
    (keymap-unset magit-dash-pr-dashboard-review-map "b" t)))

(defvar magit-dash-pr-dashboard-mode-map
  (let ((m (make-sparse-keymap)))
    (keymap-set m "RET" #'magit-dash-pr-dashboard-open-browser)
    (keymap-set m "b"   #'magit-dash-pr-dashboard-open-browser)
    (keymap-set m "c"   (cons "review" magit-dash-pr-dashboard-review-map))
    (keymap-set m "m"   (cons "mark" magit-dash-pr-dashboard-mark-map))
    (keymap-set m "v"   (cons "views" dashux-map))
    (keymap-set m "t"   (cons "toggles" magit-dash-pr-dashboard-toggle-map))
    (keymap-set m "f"   (cons "filter" magit-dash-pr-dashboard-filter-map))
    (keymap-set m "w"   #'magit-dash-pr-dashboard-open-worktree)
    (keymap-set m "a"   #'magit-dash-pr-dashboard-create-all-worktrees)
    (keymap-set m "k"   #'magit-dash-pr-dashboard-clean-merged-worktrees)
    (keymap-set m "d"   #'magit-dash-pr-dashboard-open-dired)
    (keymap-set m "e"   #'magit-dash-pr-dashboard-open-eat)
    (keymap-set m "s"   #'magit-dash-pr-dashboard-open-agent-shell)
    (keymap-set m "F"   #'magit-dash-pr-dashboard-fix-ci)
    (keymap-set m "o"   (cons "pr-status" (make-sparse-keymap)))
    (keymap-set m "o s" #'magit-dash-pr-status-sync-here)
    (keymap-set m "o o" #'magit-dash-pr-status-sync)
    (keymap-set m "o f" #'magit-dash-pr-status-visit-file)
    (keymap-set m "o t" #'magit-dash-pr-status-start-timer)
    (keymap-set m "o x" #'magit-dash-pr-status-stop-timer)
    (keymap-set m "*"   #'magit-dash-pr-dashboard-mark-all)
    (keymap-set m "SPC"   #'magit-dash-pr-dashboard-toggle-mark)
    (keymap-set m "g"   #'magit-dash-pr-dashboard-refresh)
    (keymap-set m "r"   #'magit-dash-pr-dashboard-refresh-entries)
    (keymap-set m "y"   #'magit-dash-pr-cache-prune)
    (keymap-set m "+"   #'magit-dash-pr-dashboard-fetch-more)
    (keymap-set m "/"   #'magit-dash-pr-dashboard-set-filter)
    (keymap-set m "C-/"   #'magit-dash-pr-dashboard-clear-filters)
    (keymap-set m "q"   #'magit-dash-pr-dashboard-quit)
    (keymap-set m "?"   #'magit-dash-pr-dashboard-menu)
    m)
  "Keymap for `magit-dash-pr-dashboard-mode'.")

(magit-dash-pr-dashboard--setup-code-review-keys)

(define-derived-mode magit-dash-pr-dashboard-mode tabulated-list-mode "PRs"
  "Major mode for the pull request dashboard."
  (setq-local magit-dash-pr-dashboard--filters
              (magit-dash-pr--scope-filters magit-dash-pr-default-scope))
  (setq-local magit-dash-pr-columns (copy-tree magit-dash-pr-columns))
  (setq-local magit-dash-pr-show-org magit-dash-pr-show-org)
  (setq-local magit-dash-pr-dashboard--reviewed-heads
              (make-hash-table :test #'equal))
  (setq tabulated-list-format (magit-dash-pr-dashboard--build-format))
  (setq tabulated-list-sort-key nil)
  (when (fboundp 'magit-dash--print-entry)
    (setq-local tabulated-list-printer #'magit-dash--print-entry))
  (setq-local mode-line-process " [a: create all worktrees, ?: menu]")
  (tabulated-list-init-header)
  (setq-local magit-dash-pr-dashboard--all-entries nil)
  (setq-local magit-dash-pr-dashboard--marked-entries nil)
  (setq-local magit-dash-pr-dashboard--parent-directory default-directory)
  (add-hook 'kill-buffer-hook #'magit-dash-pr-dashboard--cancel-status-collection nil t)
  (add-hook 'post-command-hook #'magit-dash-pr-dashboard--update-directory nil t)
  (magit-dash-pr-dashboard--setup-code-review-keys)
  (magit-dash-pr--migrate-views)
  (dashux-mode 1))

(defun magit-dash-pr--parse-status-rollup (rollup)
  "Calculate overall CI state from GitHub ROLLUP check runs or contexts.
ROLLUP may be a list of check runs/contexts, a vector, or an alist with `state'.
Returns \"SUCCESS\", \"FAILURE\", \"PENDING\", \"ERROR\", or nil."
  (cond
   ((null rollup) nil)
   ;; Single object fallback with `state' (alist, plist, or hash-table)
   ((and (consp rollup) (consp (car rollup)) (symbolp (caar rollup))
         (or (assq 'state rollup) (assq :state rollup)))
    (upcase (format "%s" (or (alist-get 'state rollup) (alist-get :state rollup)))))
   ((and (listp rollup) (keywordp (car-safe rollup)) (plist-get rollup :state))
    (upcase (format "%s" (plist-get rollup :state))))
   (t
    (let ((items (magit-dash-gh-latest-checks rollup)))
      (if (null items)
          nil
        (let ((has-failure nil)
              (has-pending nil)
              (has-success nil))
          (seq-do
           (lambda (item)
             (when (or (consp item) (hash-table-p item))
               (let* ((state (when-let* ((s (or (map-elt item 'state) (map-elt item :state))))
                               (upcase (format "%s" s))))
                      (status (when-let* ((s (or (map-elt item 'status) (map-elt item :status))))
                                (upcase (format "%s" s))))
                      (conclusion (when-let* ((c (or (map-elt item 'conclusion) (map-elt item :conclusion))))
                                    (upcase (format "%s" c)))))
                 (cond
                  ;; Direct failure conclusion or error/failure state
                  ((or (member conclusion '("FAILURE" "TIMED_OUT" "STARTUP_FAILURE" "ACTION_REQUIRED" "CANCELLED"))
                       (member state '("FAILURE" "ERROR")))
                   (setq has-failure t))
                  ;; In-progress / pending status or state
                  ((or (member status '("IN_PROGRESS" "QUEUED" "WAITING" "PENDING" "REQUESTED"))
                       (equal state "PENDING")
                       (and (not (equal status "COMPLETED")) (or (null conclusion) (string-empty-p conclusion))))
                   (setq has-pending t))
                  ;; Completed success
                  ((or (member conclusion '("SUCCESS" "NEUTRAL" "SKIPPED"))
                       (equal state "SUCCESS"))
                   (setq has-success t))))))
           items)
          (cond
           (has-failure "FAILURE")
           (has-pending "PENDING")
           (has-success "SUCCESS")
           (t nil))))))))

(defun magit-dash-pr-dashboard--format-ci (rollup-state)
  "Format CI ROLLUP-STATE string for display using checkmark/x glyphs.
Uses the same ✓/x/☼ indicators as the repository dashboard."
  (pcase rollup-state
    ("SUCCESS" (propertize "✓" 'face 'magit-dash-pr-ci-pass-face))
    ((or "FAILURE" "ERROR") (propertize "x" 'face 'magit-dash-pr-ci-fail-face))
    ("PENDING" (propertize "☼" 'face 'magit-dash-pr-ci-pending-face))
    (_ (propertize "—" 'face 'shadow))))

(defun magit-dash-pr-dashboard--format-review (decision)
  "Format review DECISION string for display."
  (pcase decision
    ("APPROVED" (propertize "approved" 'face 'success))
    ("CHANGES_REQUESTED" (propertize "changes req" 'face 'error))
    ("REVIEW_REQUIRED" (propertize "needed" 'face 'warning))
    (_ "")))

;;;; Combined merge, CI, divergence and stack status

(defvar-local magit-dash-pr-dashboard--local-state nil
  "Hash table of (REPO . NUMBER) to the local worktree state of that PR.
Each value is a plist (:ahead N :dirty BOOL) read from the PR's existing
worktree.  Nil until the first scan after a refresh; the scan fills it
asynchronously, one worktree at a time.")

(defun magit-dash-pr-dashboard--parse-local-state (output)
  "Parse `git status --porcelain=v2 --branch' OUTPUT into (:ahead N :dirty BOOL)."
  (let ((ahead 0)
        (dirty nil))
    (seq-do (lambda (line)
              (cond
               ((string-match "\\`# branch\\.ab \\+\\([0-9]+\\)" line)
                (setq ahead (string-to-number (match-string 1 line))))
               ((and (not (string-empty-p line))
                     (not (string-prefix-p "#" line)))
                (setq dirty t))))
            (split-string output "\n"))
    (list :ahead ahead :dirty dirty)))

(defun magit-dash-pr-dashboard--scan-local (buf queue)
  "Fill BUF's local state from QUEUE, a list of (KEY . DIRECTORY), one at a time.
Rebuild the rows once the queue is empty."
  (cond
   ((not (buffer-live-p buf))
    nil)
   ((null queue)
    (with-current-buffer buf
      (magit-dash-pr-dashboard--rebuild-entries)))
   (t
    (let ((key (caar queue))
          (out (generate-new-buffer " *magit-dash-pr-local*")))
      (make-process
       :name "magit-dash-pr-local"
       :buffer out
       :command (list "git" "-C" (cdar queue) "status" "--porcelain=v2" "--branch")
       :noquery t
       :sentinel
       (lambda (proc _event)
         (when (memq (process-status proc) '(exit signal))
           (let ((output (and (zerop (process-exit-status proc))
                              (with-current-buffer out (buffer-string)))))
             (kill-buffer out)
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (when output
                   (setf (map-elt magit-dash-pr-dashboard--local-state key)
                         (magit-dash-pr-dashboard--parse-local-state output)))))
             (magit-dash-pr-dashboard--scan-local buf (cdr queue))))))))))

(defun magit-dash-pr-dashboard--enrich-local (buf)
  "Scan the existing worktrees of BUF's rows for unpushed work, once per refresh."
  (when (and (buffer-live-p buf)
             (with-current-buffer buf
               (null magit-dash-pr-dashboard--local-state)))
    (with-current-buffer buf
      (setq magit-dash-pr-dashboard--local-state (make-hash-table :test #'equal))
      (when-let* ((queue
                   (seq-keep (lambda (entry)
                               (let* ((id (car entry))
                                      (dir (magit-dash-pr-dashboard--worktree-path id)))
                                 (when (and dir (file-directory-p dir))
                                   (cons (magit-dash-pr-dashboard--norm-key
                                          (plist-get id :repo) (plist-get id :number))
                                         dir))))
                             tabulated-list-entries)))
        (magit-dash-pr-dashboard--scan-local buf queue)))))

(defun magit-dash-pr-dashboard--format-local (repo number)
  "Return the unpushed-work marker for the worktree of REPO and NUMBER, or nil.
Shows an up-arrow icon with the count of unpushed commits, and `*' when
the worktree has uncommitted changes."
  (when-let* ((state (and magit-dash-pr-dashboard--local-state
                          (map-elt magit-dash-pr-dashboard--local-state
                                   (magit-dash-pr-dashboard--norm-key repo number))))
              (ahead (plist-get state :ahead))
              (dirty (plist-get state :dirty))
              ((or (> ahead 0) dirty)))
    (concat (magit-dash-pr-dashboard--icon
             "nf-oct-arrow_up" "↑" 'warning
             (format "Local worktree: %d unpushed commit(s)%s" ahead
                     (if dirty ", uncommitted changes" "")))
            (when (> ahead 0)
              (number-to-string ahead))
            (when dirty
              "*"))))

(defvar-local magit-dash-pr-dashboard--comparisons nil
  "Hash table of (REPO BASE-SHA HEAD-SHA) to (AHEAD . BEHIND) counts.
Counts are immutable for a SHA pair and never reused for a changed head/base.
A nil value records an unsuccessful attempt until the next refresh.")

(defvar-local magit-dash-pr-dashboard--comparison-pending nil
  "Hash table of SHA comparison keys currently being fetched.")

(defun magit-dash-pr-dashboard--format-drift (pr repo)
  "Format base/head commit drift for PR in REPO.
Returns an empty string when counts are unknown or the branch is up to date
(0 ahead and 0 behind)."
  (let ((counts (and magit-dash-pr-dashboard--comparisons
                     (map-elt magit-dash-pr-dashboard--comparisons
                              (list repo (map-elt pr 'baseRefOid)
                                    (map-elt pr 'headRefOid))))))
    (if (not (consp counts))
        ""
      (let ((ahead (car counts))
            (behind (cdr counts)))
        (if (and (zerop ahead) (zerop behind))
            ""
          (propertize
           (concat (when (> ahead 0) (format "↑%d" ahead))
                   (when (> behind 0) (format "↓%d" behind)))
           'help-echo (format "%d ahead, %d behind the PR base" ahead behind)))))))

(declare-function nerd-icons-octicon "nerd-icons" (icon-name &rest args))

(defun magit-dash-pr-dashboard--icon (name fallback &optional face help)
  "Return the nerd-icons octicon NAME, or the string FALLBACK without nerd-icons.
FACE and HELP (a `help-echo' string) are applied to the result."
  (propertize (if (fboundp 'nerd-icons-octicon)
                  (nerd-icons-octicon name)
                fallback)
              'face face
              'help-echo help))

(defun magit-dash-pr-dashboard--threads-awaiting (status repo)
  "Return the number of unresolved threads in STATUS awaiting the user.
A thread awaits a reply when its last comment is not by the current user
of REPO.  GitHub does not expose per-thread read state, so a thread the
user has replied to last counts as answered."
  (let ((me (magit-dash-pr-dashboard--resolve-me-login repo)))
    (seq-count (lambda (author)
                 (not (and me (string-equal-ignore-case author me))))
               (and (magit-dash-pr-dashboard--valid-status-p status)
                    (plist-get status :thread-last-authors)))))

(defun magit-dash-pr-dashboard--format-status (pr repo status)
  "Return combined branch/CI status for PR in REPO using cached review STATUS.
Shows the CI glyph, `conflict' when conflicting, an arrow icon and the
number of the displayed PR that PR is stacked onto, and a comment icon
when review threads await a reply from the current user."
  (let* ((base (map-elt pr 'baseRefName))
         (number (map-elt pr 'number))
         (parent (and base
                      (seq-find
                       (lambda (entry)
                         (let ((other (plist-get (car entry) :pr)))
                           (and (equal repo (plist-get (car entry) :repo))
                                (not (equal number (map-elt other 'number)))
                                (equal base (map-elt other 'headRefName)))))
                       tabulated-list-entries)))
         (awaiting (magit-dash-pr-dashboard--threads-awaiting status repo))
         (mergeable (map-elt pr 'mergeable))
         (conflict (or (equal mergeable "CONFLICTING")
                       (equal (map-elt pr 'mergeStateStatus) "DIRTY"))))
    (string-join
     (delq nil
           (list (magit-dash-pr-dashboard--format-ci
                  (or (magit-dash-pr--parse-status-rollup (map-elt pr 'statusCheckRollup))
                      (plist-get status :ci)))
                 (when conflict
                   (propertize "conflict" 'face 'error))
                 (when parent
                   (concat (magit-dash-pr-dashboard--icon
                            "nf-oct-arrow_left" "←" nil
                            (format "Stacked on PR #%d (this PR's base is its head branch)"
                                    (map-elt (plist-get (car parent) :pr) 'number)))
                           (number-to-string (map-elt (plist-get (car parent) :pr) 'number))))
                 (magit-dash-pr-dashboard--format-local repo number)
                 (when (> awaiting 0)
                   (magit-dash-pr-dashboard--icon
                    "nf-oct-comment" "💬" 'warning
                    (format "%d review thread(s) awaiting your reply" awaiting)))))
     " ")))

(defun magit-dash-pr-dashboard--finish-comparison (buf dir pending key output)
  "Finish comparison KEY for BUF from DIR, removing it from PENDING.
Parse OUTPUT if present; failed or malformed replies retain unknown counts."
  (map-delete pending key)
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let ((counts
             (and output
                  (ignore-errors
                    (let* ((data (json-parse-string output :object-type 'alist))
                           (ahead (map-elt data 'ahead_by))
                           (behind (map-elt data 'behind_by)))
                      (and (natnump ahead) (natnump behind)
                           (cons ahead behind)))))))
        (setf (map-elt magit-dash-pr-dashboard--comparisons key) counts)
        (magit-dash-pr-dashboard--rebuild-entries)
        (magit-dash-pr-dashboard--enrich-comparisons buf dir)))))

(defun magit-dash-pr-dashboard--enrich-comparisons (buf dir)
  "Fetch exact PR base/head divergence for BUF asynchronously from DIR.
Requests run one at a time and are deduplicated by repository and SHA pair.
Failures leave unknown counts and can be retried on the next refresh."
  (magit-dash-pr-dashboard--enrich-local buf)
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (unless magit-dash-pr-dashboard--comparisons
        (setq magit-dash-pr-dashboard--comparisons (make-hash-table :test #'equal)))
      (unless magit-dash-pr-dashboard--comparison-pending
        (setq magit-dash-pr-dashboard--comparison-pending (make-hash-table :test #'equal)))
      (when (zerop (map-length magit-dash-pr-dashboard--comparison-pending))
        (when-let* ((entry
                    (seq-find
                     (lambda (entry)
                       (let* ((id (car entry))
                              (pr (plist-get id :pr))
                              (base (map-elt pr 'baseRefOid))
                              (head (map-elt pr 'headRefOid)))
                         (and (stringp base) (not (string-empty-p base))
                              (stringp head) (not (string-empty-p head))
                              (not (map-contains-key
                                    magit-dash-pr-dashboard--comparisons
                                    (list (plist-get id :repo) base head))))))
                     tabulated-list-entries)))
          (let* ((id (car entry))
                 (pr (plist-get id :pr))
                 (key (list (plist-get id :repo) (map-elt pr 'baseRefOid)
                            (map-elt pr 'headRefOid)))
                 (pending magit-dash-pr-dashboard--comparison-pending))
            (setf (map-elt pending key) t)
            (condition-case err
                (magit-dash-gh--run-process
                 (list "api" (format "repos/%s/compare/%s...%s"
                                     (nth 0 key) (nth 1 key) (nth 2 key))
                       "--jq" "{ahead_by, behind_by}")
                 dir
                 (lambda (output)
                   (magit-dash-pr-dashboard--finish-comparison
                    buf dir pending key output))
                 (lambda (_output _code)
                   (magit-dash-pr-dashboard--finish-comparison
                    buf dir pending key nil)))
              (error
               (logx-warn :cat 'magit-dash.pr
                          :msg (format "magit-gh: comparison unavailable: %s"
                                       (error-message-string err))
                          :error (error-message-string err))
               (magit-dash-pr-dashboard--finish-comparison
                buf dir pending key nil)))))))))

;;;; Cached review status (approvals and unresolved threads)

(defvar-local magit-dash-pr-dashboard--statuses nil
  "Hash table of (REPO . NUMBER) to the cached `:status' plist of that PR.
Created on first use.  Rows read their approvals, threads and fallback CI
cells from it; rows without an entry show blank cells.")

(defvar-local magit-dash-pr-dashboard--status-cancel nil
  "Function cancelling the in-flight status collection of this buffer, or nil.")

(defconst magit-dash-pr-dashboard--status-keys
  '(:ci :approvals :required :requested :changes-requested :threads-open
    :threads-outdated :failing :truncated :bucket
    :thread-last-authors :reviews-submitted)
  "Keys of a PR plist that make up a cached `:status'.")

(put 'magit-dash-pr-dashboard--statuses 'permanent-local t)
(put 'magit-dash-pr-dashboard--status-cancel 'permanent-local t)

(defun magit-dash-pr-dashboard--norm-key (repo number)
  "Return the canonical (REPO . NUMBER) key with REPO downcased.
GitHub repo names are case-insensitive but rows keep their original
case (cache warm-start and live discovery may differ), so the status
table, marks, row matching and status fills all go through this one
helper at their boundary and a row keeps its status and mark when a live
row replaces a warm-start one."
  (cons (if (stringp repo)
            (downcase repo)
          repo)
        number))

(defun magit-dash-pr-dashboard--status (repo number)
  "Return the status plist held for REPO and NUMBER in this buffer, or nil."
  (when magit-dash-pr-dashboard--statuses
    (map-elt magit-dash-pr-dashboard--statuses
             (magit-dash-pr-dashboard--norm-key repo number))))

(defun magit-dash-pr-dashboard--cancel-status-collection ()
  "Cancel this buffer's in-flight status collection, if any."
  (when (functionp magit-dash-pr-dashboard--status-cancel)
    (funcall magit-dash-pr-dashboard--status-cancel))
  (setq magit-dash-pr-dashboard--status-cancel nil))

(put 'magit-dash-pr-dashboard--cancel-status-collection 'permanent-local-hook t)

(defun magit-dash-pr-dashboard--set-status (repo number status)
  "Hold STATUS for REPO and NUMBER in this buffer's status table."
  (unless magit-dash-pr-dashboard--statuses
    (setq magit-dash-pr-dashboard--statuses (make-hash-table :test #'equal)))
  (setf (map-elt magit-dash-pr-dashboard--statuses
                 (magit-dash-pr-dashboard--norm-key repo number))
        status))

(defun magit-dash-pr-dashboard--valid-status-p (status)
  "Return non-nil when STATUS is a plist with correctly typed display fields."
  (and (consp status)
       (plistp status)
       (let ((requested (plist-get status :requested))
             (ci (plist-get status :ci))
             (changes (plist-get status :changes-requested)))
         (and (proper-list-p requested)
              (seq-every-p #'stringp requested)
              (seq-every-p (lambda (key)
                             (let ((value (plist-get status key)))
                               (or (null value) (natnump value))))
                           '(:threads-open :threads-outdated :approvals :required))
              (or (null ci) (stringp ci))
              (or (null changes) (eq changes t) (natnump changes))))))

(defun magit-dash-pr-dashboard--meaningful-status-p (status)
  "Return non-nil when STATUS is valid, not error-shaped and has a non-nil field."
  (and (magit-dash-pr-dashboard--valid-status-p status)
       (null (plist-get status :error))
       (seq-some (lambda (key)
                   (plist-get status key))
                 '(:ci :approvals :required :requested :changes-requested
                   :threads-open :threads-outdated :failing))))

(defun magit-dash-pr-dashboard--hold-record-status (record)
  "Hold the valid `:status' of cache RECORD in this buffer's table; return RECORD."
  (when-let* ((status (plist-get record :status))
              ((magit-dash-pr-dashboard--valid-status-p status)))
    (magit-dash-pr-dashboard--set-status
     (plist-get record :repo) (plist-get record :number) status))
  record)

(defun magit-dash-pr--status-from-pr (pr)
  "Return the cacheable status plist selected from the PR plist PR."
  (seq-mapcat (lambda (key)
                (list key (plist-get pr key)))
              magit-dash-pr-dashboard--status-keys))

(defun magit-dash-pr-dashboard--format-approvals (status &optional pr)
  "Format the approvals cell for STATUS as approved/required.
A trailing `!' marks requested changes; requested reviewers are in the
help text.  When STATUS is absent, falls back to `reviewDecision' on PR."
  (if (and (magit-dash-pr-dashboard--valid-status-p status)
           (numberp (plist-get status :approvals)))
      (let* ((approvals (plist-get status :approvals))
             (required (plist-get status :required))
             (changes (plist-get status :changes-requested))
             (blocked (and changes (not (eql changes 0))))
             (text (concat (if (numberp required)
                               (format "%d/%d" approvals required)
                             (number-to-string approvals))
                           (if blocked "!" "")))
             (requested (plist-get status :requested)))
        (propertize text
                    'face (cond
                           (blocked 'error)
                           ((and (numberp required) (>= approvals required)) 'success)
                           (t 'warning))
                    'help-echo (concat (if blocked "Changes requested. " "")
                                       (if requested
                                           (concat "Requested: " (string-join requested ", "))
                                         "No pending review requests"))))
    (pcase (and pr (map-elt pr 'reviewDecision))
      ("APPROVED"
       (propertize "✓" 'face 'success 'help-echo "Approved"))
      ("CHANGES_REQUESTED"
       (propertize "!" 'face 'error 'help-echo "Changes requested"))
      ("REVIEW_REQUIRED"
       (propertize "0/?" 'face 'warning 'help-echo "Review required"))
      (_ ""))))

(defun magit-dash-pr-dashboard--format-threads (status)
  "Format the open unresolved thread count of STATUS; blank when zero or unknown."
  (let ((open (and (magit-dash-pr-dashboard--valid-status-p status)
                   (plist-get status :threads-open))))
    (if (and (natnump open) (> open 0))
        (propertize (number-to-string open)
                    'face 'warning
                    'help-echo (format "%d unresolved thread(s), %d outdated"
                                       open (or (plist-get status :threads-outdated) 0)))
      "")))

;;;; New since last review

(defconst magit-dash-pr-dashboard--reviewed-negative-ttl 60
  "Seconds a no-review-file result is reused before the path is resolved again.")

(defvar magit-dash-pr-dashboard--reviewed-heads (make-hash-table :test #'equal)
  "Map of (REPO . NUMBER) to a plist describing that PR's review file.
Keys: `:file' (resolved path or nil), `:mtime', `:state' (`ok', `none' or
`unreadable'), `:head', `:source' (`verdict' or `head_oid') and `:checked'.
A `none' entry is reused for `magit-dash-pr-dashboard--reviewed-negative-ttl'
seconds, so a render of unreviewed rows spawns no process after the first;
an `ok' or `unreadable' entry is reused until the file's mtime changes.
Growth is bounded by the PRs shown: it is emptied on every dashboard refresh.")

(defun magit-dash-pr-dashboard--reviewed (repo number)
  "Return a plist (:state :head :source) for the review file of REPO and NUMBER.
:state is `ok' (a head was found), `none' (no file, no head, or no local
checkout) or `unreadable' (malformed JSON, messaged once per file mtime).
Local and read only: no network.  Cached per (REPO . NUMBER); see
`magit-dash-pr-dashboard--reviewed-heads'."
  (let* ((key (magit-dash-pr-dashboard--norm-key repo number))
         (entry (map-elt magit-dash-pr-dashboard--reviewed-heads key))
         (now (float-time))
         (fresh-none (and entry
                          (eq (plist-get entry :state) 'none)
                          (< (- now (plist-get entry :checked))
                             magit-dash-pr-dashboard--reviewed-negative-ttl)))
         (file (and entry (plist-get entry :file)))
         (mtime (and file (file-attribute-modification-time (file-attributes file)))))
    (cond
     (fresh-none
      entry)
     ((and mtime (time-equal-p mtime (plist-get entry :mtime)))
      entry)
     (t
      (when (and file (null mtime))
        (setf (map-elt magit-dash-pr-dashboard--reviewed-heads key) nil))
      (let* ((root (magit-dash-pr-dashboard--find-local-path repo))
             (file (when root
                     (require 'magit-dash-review)
                     (magit-dash-review-file root number repo)))
             (mtime (and file (file-attribute-modification-time (file-attributes file))))
             (result (list :file (and mtime file) :mtime mtime :state 'none
                           :head nil :source nil :checked now)))
        (when mtime
          (condition-case err
              (let* ((data (magit-dash-review-json-read-file file))
                     (verdict (and (hash-table-p data) (map-elt data "verdict")))
                     (md (and (hash-table-p data) (map-elt data "magit_dash")))
                     (usable (lambda (value)
                               (and (stringp value) (not (string-empty-p value)))))
                     (head (seq-find usable
                                     (list (and (hash-table-p verdict) (map-elt verdict "head"))
                                           (and (hash-table-p verdict)
                                                (map-elt verdict "submitted_head"))
                                           (and (hash-table-p md) (map-elt md "head_oid")))))
                     (from-verdict (and (hash-table-p verdict)
                                        (or (funcall usable (map-elt verdict "head"))
                                            (funcall usable
                                                     (map-elt verdict "submitted_head"))))))
                (unless (hash-table-p data)
                  (signal 'json-error (list "not a JSON object")))
                (setq result
                      (plist-put
                       (plist-put
                        (plist-put result :head head)
                        :state (if head 'ok 'none))
                       :source (if from-verdict 'verdict 'head_oid))))
            ((json-error file-error)
             (logx-warn :cat 'magit-dash.pr
                        :msg (format "magit-dash-pr: review file %s is unreadable: %s"
                                     file (error-message-string err))
                        :file file
                        :error (error-message-string err)
                        :echo t)
             (setq result (plist-put result :state 'unreadable)))))
        (setf (map-elt magit-dash-pr-dashboard--reviewed-heads key) result)
        result)))))

(defun magit-dash-pr-dashboard--format-new (repo number head)
  "Format the new-since-review cell for REPO and NUMBER given the PR's HEAD.
\"new\" when the last-reviewed head differs from HEAD.  Blank otherwise,
with help text saying whether the PR was never reviewed, was reviewed and
is unchanged, or has an unreadable review file; fully empty when HEAD is
unknown.  A head that comes only from `magit_dash.head_oid' (synced, no
verdict) is not a review: it gives a neutral blank cell, never new or
unchanged.  Heads match when one is a prefix of the other (both at least 7
characters), so an abbreviated hash never reads as new."
  (if (not (and (stringp head) (not (string-empty-p head))))
      ""
    (let* ((info (magit-dash-pr-dashboard--reviewed repo number))
           (reviewed (plist-get info :head)))
      (cond
       ((eq (plist-get info :state) 'unreadable)
        (propertize " " 'help-echo "review file unreadable"))
       ((null reviewed)
        (propertize " " 'help-echo "Never reviewed"))
       ((eq (plist-get info :source) 'head_oid)
        (propertize " " 'help-echo "synced review file, no verdict recorded"))
       ((or (equal reviewed head)
            (and (>= (min (length reviewed) (length head)) 7)
                 (or (string-prefix-p reviewed head)
                     (string-prefix-p head reviewed))))
        (propertize " " 'help-echo "Unchanged since last review"))
       (t
        (propertize "new" 'face 'warning
                    'help-echo (format "New commits since last review (was %s, now %s)"
                                       (substring reviewed 0 (min 8 (length reviewed)))
                                       (substring head 0 (min 8 (length head))))))))))

(defun magit-dash-pr-dashboard--format-age (updated-at)
  "Format UPDATED-AT ISO timestamp as a human-readable age string."
  (when (and updated-at (not (equal updated-at "")))
    (condition-case nil
        (magit-dash--format-age
         (float-time (time-since (date-to-time updated-at))))
      (error "?"))))

(defun magit-dash-pr-dashboard--comments-count (pr)
  "Return the comment count from PR alist.
Handles both an integer `comments' field and a nested `(totalCount . N)' alist,
as well as a top-level `commentsCount' integer."
  (let ((c (map-elt pr 'comments)))
    (cond
     ((numberp c) c)
     ((and c (map-elt c 'totalCount)) (map-elt c 'totalCount))
     (t (let ((n (map-elt pr 'commentsCount)))
          (if (numberp n) n 0))))))

(defun magit-dash-pr-dashboard--format-comments (pr status)
  "Return the comments cell of PR as `R(C)': reviews submitted, comment count.
The review count comes from STATUS; until it is known only `(C)' is
shown.  The help text spells out both numbers."
  (let ((reviews (and (magit-dash-pr-dashboard--valid-status-p status)
                      (plist-get status :reviews-submitted)))
        (comments (magit-dash-pr-dashboard--comments-count pr)))
    (propertize (format "%s(%d)" (if (natnump reviews) reviews "") comments)
                'help-echo (format "%s submitted, %d comment(s)"
                                   (if (natnump reviews)
                                       (format "%d review(s)" reviews)
                                     "reviews unknown")
                                   comments))))

(defun magit-dash-pr--scope-filters (scope)
  "Translate bounded SCOPE to discovery filters."
  (let ((state (or (plist-get scope :state) "open")))
  (pcase (plist-get scope :type)
    ('me (list :state state :author (or (plist-get scope :value) "@me")))
    ('me-reviews (list :state state :review-requested (or (plist-get scope :value) "@me")))
    ('repo (let ((repo (plist-get scope :value)))
             (unless (and (stringp repo) (string-match-p "\\`[^/ ]+/[^/ ]+\\'" repo))
               (user-error "Invalid repository scope: %S" repo))
             (list :state state :repo repo)))
    ('org (let ((owner (plist-get scope :value)))
            (unless (and (stringp owner) (not (string-empty-p (string-trim owner))))
              (user-error "Owner scope is empty"))
            (list :state state :org owner)))
    ('repo-set
     (let ((repos (plist-get scope :repos)))
       (unless (and (consp repos)
                    (seq-every-p (lambda (repo)
                                   (and (stringp repo)
                                        (string-match-p "\\`[^/ ]+/[^/ ]+\\'" repo)))
                                 repos))
         (user-error "Repository set must contain valid OWNER/NAME repositories"))
       (list :state state :repos (seq-uniq repos))))
    (_ (user-error "Unknown bounded PR scope: %S" scope)))))

(defun magit-dash-pr--scope-label (scope)
  "Return a short display label for bounded SCOPE."
  (pcase (plist-get scope :type)
    ('me (or (plist-get scope :value) "@me"))
    ('me-reviews (concat (or (plist-get scope :value) "@me") ":reviews"))
    ('repo (plist-get scope :value))
    ('org (concat "owner:" (plist-get scope :value)))
    ('repo-set (or (plist-get scope :name)
                   (format "%d repos" (length (plist-get scope :repos)))))))

(defun magit-dash-pr--read-scope (&optional kind)
  "Read bounded scope KIND, or prompt for its type."
  (let* ((kind (or kind (annotated-completing-read
                        '(("@me" . "Authored PRs") ("@me:reviews" . "Requested reviews")
                          ("this-repo" . "One repository") ("this-org" . "One owner")
                          ("repo-set" . "Configured set, tag, or selected repositories"))
                        :prompt "PR scope: " :require-match t)))
         (repos (when (boundp 'magit-dash-repo-list)
                  (thread-last magit-dash-repo-list
                    (seq-map #'magit-dash-repo-upstream-repo)
                    (seq-filter #'identity)
                    seq-uniq)))
         (context (ignore-errors (magit-dash-pr-dashboard--current-repo-slug))))
    (pcase kind
      ("@me" '(:type me))
      ("@me:reviews" '(:type me-reviews))
      ("this-repo"
       (list :type 'repo :value
             (or context
                 (if repos
                     (annotated-completing-read (seq-map #'list repos)
                                                :prompt "Repository: " :require-match t)
                   (read-string "Repository (OWNER/NAME): ")))))
      ("this-org"
       (list :type 'org :value
             (or (car (split-string (or context "") "/" t))
                 (if repos
                     (annotated-completing-read
                      (thread-last repos
                        (seq-map (lambda (repo) (car (split-string repo "/"))))
                        seq-uniq (seq-map #'list))
                      :prompt "Owner: " :require-match t)
                   (read-string "Owner: ")))))
      ("repo-set"
       (let* ((tags (when (boundp 'magit-dash-repo-list)
                      (thread-last magit-dash-repo-list
                        (seq-mapcat #'magit-dash-repo-tags) seq-uniq)))
              (choice (annotated-completing-read
                       (append '(("select" . "Select repositories"))
                               (seq-map (lambda (entry) (cons (car entry) "configured set"))
                                        magit-dash-pr-repo-sets)
                               (seq-map (lambda (tag) (cons (format "tag:%s" tag) "repository tag"))
                                        tags))
                       :prompt "Repository set: " :require-match t))
              (preset (cdr (assoc choice magit-dash-pr-repo-sets)))
              (tag (if (string-prefix-p "tag:" choice) (substring choice 4)
                     (when (stringp preset) preset)))
              (selected
               (cond
                (tag (thread-last magit-dash-repo-list
                       (seq-filter (lambda (repo)
                                     (member (if (stringp tag) (intern tag) tag)
                                             (magit-dash-repo-tags repo))))
                       (seq-map #'magit-dash-repo-upstream-repo)
                       (seq-filter #'identity)))
                (preset preset)
                (repos (annotated-completing-read (seq-map #'list repos)
                                                  :prompt "Repositories: " :require-match t
                                                  :multiple t))
                (t (split-string
                    (read-string "Repositories (OWNER/NAME, comma-separated): ")
                    "[, \t]+" t)))))
         (let ((scope (list :type 'repo-set :name choice :repos selected)))
           (magit-dash-pr--scope-filters scope)
           scope)))
      (_ (user-error "Unknown PR scope: %s" kind)))))

(defun magit-dash-pr--discover-scoped (filters args dir success)
  "Discover bounded FILTERS with ARGS in DIR and call SUCCESS with JSON.
Repository sets run one authenticated `gh pr list' per repository."
  (if (not (plist-get filters :repos))
      (magit-dash-gh--run-process args dir success)
    (magit-dash-pr--scope-filters (list :type 'repo-set :repos (plist-get filters :repos)))
    (let ((rows nil)
          (failed nil)
          (limit magit-dash-pr-dashboard--limit))
      (gen-run-async
       (lambda (repo done)
         (magit-dash-gh--run-process
          (magit-dash-pr-dashboard--build-args
           (plist-put (copy-sequence filters) :repo repo) limit)
          (or (magit-dash-pr-dashboard--find-local-path repo) dir)
          (lambda (output)
            (unwind-protect
                (condition-case failure
                    (seq-do (lambda (pr)
                              (push (cons (cons 'repository (list (cons 'nameWithOwner repo))) pr)
                                    rows))
                            (json-parse-string output :object-type 'alist :array-type 'list
                                               :null-object nil :false-object nil))
                  (error (setq failed t)
                         (logx-error :cat 'magit-dash.pr
                                     :msg (format "PR set discovery failed for %s: %s" repo
                                                  (error-message-string failure))
                                     :repo repo
                                     :error (error-message-string failure))))
              (funcall done)))
          (lambda (output _code)
            (setq failed t)
            (logx-error :cat 'magit-dash.pr
                        :msg (format "PR set discovery failed for %s: %s" repo output)
                        :repo repo
                        :error output)
            (funcall done))))
       (plist-get filters :repos)
       :concurrency (max 1 (or (bound-and-true-p magit-dash-max-concurrent-ci-jobs) 4))
       :on-done (lambda ()
                  (unless failed (funcall success (json-encode (vconcat rows)))))))))

(defun magit-dash-pr-dashboard--build-args (filters &optional limit)
  "Return a gh args list for fetching PRs matching FILTERS plist.
When :repo is set, uses `gh pr list -R REPO' (includes CI status).
Otherwise uses `gh search prs' for cross-repo listing.
LIMIT defaults to `magit-dash-pr-fetch-limit'."
  (let* ((limit (number-to-string (or limit magit-dash-pr-fetch-limit)))
         (state (or (plist-get filters :state) "open"))
         (repo (plist-get filters :repo))
         (author (plist-get filters :author))
         (org (plist-get filters :org))
         (review-requested (plist-get filters :review-requested)))
    (unless (seq-some (lambda (value)
                        (and (stringp value) (not (string-empty-p (string-trim value)))))
                      (list repo author org
                            (unless (member review-requested '("any" "none"))
                              review-requested)))
      (error "PR discovery requires an author, reviewer, repository, or owner scope"))
    (if repo
        (append
         (list "pr" "list" "-R" repo "--state" state
               "--json"
               "number,title,state,mergedAt,author,createdAt,updatedAt,comments,reviewDecision,reviewRequests,statusCheckRollup,isDraft,url,headRefName,headRefOid,baseRefName,baseRefOid,mergeable,mergeStateStatus,isCrossRepository,headRepositoryOwner"
               "--jq" (if (plist-get filters :conflicts)
                          "map(select(.mergeable == \"CONFLICTING\" or .mergeStateStatus == \"DIRTY\") | . + {commentsCount: (.comments | length)} | del(.comments))"
                        "map(. + {commentsCount: (.comments | length)} | del(.comments))")
               "--limit" limit)
         (when author (list "--author" author)))
      (append
       (list "search" "prs"
             "--state" (if (member state '("open" "closed")) state "open")
             "--json"
             "number,title,state,repository,author,createdAt,updatedAt,commentsCount,isDraft,url"
             "--limit" limit)
       (when author
         (list "--author" author))
       (when (and review-requested
                  (not (member review-requested '("any" "none"))))
         (list "--review-requested" review-requested))
       (when org
         (list "--owner" org))))))

(defconst magit-dash-pr-dashboard--title-width 36
  "Maximum display width for PR title column.")

(defun magit-dash-pr-dashboard--entry-key (entry)
  "Return unique, case-normalized key `(REPO . NUMBER)' for PR ENTRY plist.
See `magit-dash-pr-dashboard--norm-key'."
  (magit-dash-pr-dashboard--norm-key (plist-get entry :repo) (plist-get entry :number)))

(defun magit-dash-pr-dashboard--entry-marked-p (entry)
  "Return non-nil if PR ENTRY is marked in the current dashboard."
  (and (bound-and-true-p magit-dash-pr-dashboard--marked-entries)
       (member (magit-dash-pr-dashboard--entry-key entry)
               magit-dash-pr-dashboard--marked-entries)
       t))

;;;; Point-preserving redraw and CI filter

(defun magit-dash-pr-dashboard--key-at (pos)
  "Return the (REPO . NUMBER) key of the row at buffer position POS, or nil."
  (save-excursion
    (goto-char pos)
    (when-let* ((id (tabulated-list-get-id)))
      (magit-dash-pr-dashboard--entry-key id))))

(defun magit-dash-pr-dashboard--goto-key (key)
  "Move point to the row for KEY; return non-nil if found."
  (goto-char (point-min))
  (let (found)
    (while (and (not found) (not (eobp)))
      (if (equal key (magit-dash-pr-dashboard--key-at (point)))
          (setq found t)
        (forward-line 1)))
    found))

(defun magit-dash-pr-dashboard--rebuilt-entries (entries)
  "Return ENTRIES rebuilt from their ids for the current marks and columns."
  (seq-map (lambda (entry)
             (let ((id (car entry)))
               (magit-dash-pr-dashboard--build-entry
                (plist-get id :pr)
                (plist-get id :repo)
                (plist-get id :fetched-at))))
           entries))

(defun magit-dash-pr-dashboard--print ()
  "Redraw the table, keeping every window's point and scroll position.
Rows are matched by (REPO . NUMBER) because async CI enrichment rebuilds
row ids, which defeats `tabulated-list-print's `equal' matching.
A filter change can add or drop a column (see `magit-dash-pr--active-columns');
the format, header and rows are rebuilt first when their widths disagree."
  (unless (= (length tabulated-list-format) (length (magit-dash-pr--active-columns)))
    (setq tabulated-list-format (magit-dash-pr-dashboard--build-format))
    (tabulated-list-init-header)
    (setq tabulated-list-entries
          (magit-dash-pr-dashboard--rebuilt-entries tabulated-list-entries)))
  (let* ((buf-key (magit-dash-pr-dashboard--key-at (point)))
         (buf-line (line-number-at-pos (point)))
         (buf-col (current-column))
         (saved (seq-map (lambda (win)
                           (list win
                                 (magit-dash-pr-dashboard--key-at (window-point win))
                                 (magit-dash-pr-dashboard--key-at (window-start win))
                                 (save-excursion
                                   (goto-char (window-point win))
                                   (current-column))
                                 (line-number-at-pos (window-point win))))
                         (get-buffer-window-list nil nil t))))
    (tabulated-list-print t)
    (if (and buf-key (magit-dash-pr-dashboard--goto-key buf-key))
        (move-to-column buf-col)
      (goto-char (point-min))
      (forward-line (1- (max 1 (min buf-line (count-lines (point-min) (point-max))))))
      (move-to-column buf-col))
    (seq-do (lambda (item)
              (pcase-let ((`(,win ,point-key ,start-key ,col ,line) item))
                (when (window-live-p win)
                  (when start-key
                    (save-excursion
                      (when (magit-dash-pr-dashboard--goto-key start-key)
                        (set-window-start win (point) t))))
                  (save-excursion
                    (if (and point-key (magit-dash-pr-dashboard--goto-key point-key))
                        (move-to-column col)
                      (goto-char (point-min))
                      (forward-line (1- (max 1 (min line (count-lines (point-min) (point-max))))))
                      (move-to-column col))
                    (set-window-point win (point))))))
            saved)
    (magit-dash-pr-dashboard--update-directory)))

(defun magit-dash-pr-dashboard--entry-ci-state (entry)
  "Return the resolved CI state string for tabulated-list ENTRY, or nil."
  (let* ((id (car entry))
         (pr (plist-get id :pr))
         (status (magit-dash-pr-dashboard--status
                  (plist-get id :repo) (plist-get id :number))))
    (or (magit-dash-pr--parse-status-rollup (map-elt pr 'statusCheckRollup))
        (and (magit-dash-pr-dashboard--valid-status-p status)
             (plist-get status :ci)))))

(defun magit-dash-pr-dashboard--failing-entry-p (entry)
  "Return non-nil when tabulated-list ENTRY has failing CI."
  (member (magit-dash-pr-dashboard--entry-ci-state entry) '("FAILURE" "ERROR")))

(defun magit-dash-pr-dashboard--apply-ci-filter (entries)
  "Drop failing-CI rows from ENTRIES when `--hide-failing' is set."
  (if magit-dash-pr-dashboard--hide-failing
      (seq-remove #'magit-dash-pr-dashboard--failing-entry-p entries)
    entries))

(defun magit-dash-pr-dashboard--requested-reviewers (pr status)
  "Return list of requested reviewer identifiers for PR and STATUS, or `:unknown'.
Checks STATUS `:requested' first, then PR `reviewRequests'."
  (cond
   ((and (magit-dash-pr-dashboard--valid-status-p status)
         (plist-member status :requested))
    (plist-get status :requested))
   ((assq 'reviewRequests pr)
    (let* ((raw (map-elt pr 'reviewRequests))
           (items (if (vectorp raw)
                      (append raw nil)
                    raw)))
      (seq-keep (lambda (item)
                  (cond
                   ((stringp item) item)
                   ((or (consp item) (hash-table-p item))
                    (or (map-elt item 'login)
                        (map-elt item 'slug)
                        (map-elt item 'name)))
                   (t nil)))
                items)))
   (t :unknown)))

(defun magit-dash-pr-dashboard--entry-review-state (entry)
  "Return review state string for ENTRY, or nil when unknown.
Possible non-nil values are \"approved\", \"pending\", and
\"changes-requested\"."
  (let* ((id (car entry))
         (pr (plist-get id :pr))
         (decision (map-elt pr 'reviewDecision))
         (status (magit-dash-pr-dashboard--status
                  (plist-get id :repo) (plist-get id :number)))
         (valid (magit-dash-pr-dashboard--valid-status-p status))
         (changes (and valid (plist-get status :changes-requested)))
         (approvals (and valid (plist-get status :approvals)))
         (required (and valid (plist-get status :required))))
    (cond
     ((or (equal decision "CHANGES_REQUESTED")
          (eq changes t)
          (and (numberp changes) (> changes 0)))
      "changes-requested")
     ((or (equal decision "APPROVED")
          (and (numberp approvals) (numberp required) (>= approvals required)))
      "approved")
     ((or (equal decision "REVIEW_REQUIRED")
          (numberp approvals)
          (assq 'reviewDecision pr))
      "pending")
     (t nil))))

(defun magit-dash-pr-dashboard--parse-count-spec (spec)
  "Parse pending-review count SPEC into a (OP . TARGET) cons, or nil if invalid.
Accepts a non-negative integer or a string: \"N\", \"=N\", \">N\", \">=N\",
\"<N\", \"<=N\", or \"N+\"."
  (cond
   ((natnump spec)
    (cons #'= spec))
   ((stringp spec)
    (let ((trimmed (string-trim spec)))
      (cond
       ((string-match "\\`\\([0-9]+\\)\\+\\'" trimmed)
        (cons #'>= (string-to-number (match-string 1 trimmed))))
       ((string-match "\\`\\(<=\\|>=\\|<\\|>\\|=\\)?\\([0-9]+\\)\\'" trimmed)
        (let ((op (pcase (match-string 1 trimmed)
                    ("<=" #'<=)
                    (">=" #'>=)
                    ("<" #'<)
                    (">" #'>)
                    (_ #'=))))
          (cons op (string-to-number (match-string 2 trimmed)))))
       (t nil))))
   (t nil)))

(defun magit-dash-pr-dashboard--match-count-p (count spec)
  "Return non-nil when non-negative integer COUNT satisfies SPEC."
  (when-let* (((natnump count))
              (parsed (magit-dash-pr-dashboard--parse-count-spec spec)))
    (funcall (car parsed) count (cdr parsed))))

(defun magit-dash-pr-dashboard--entry-matches-filter-p (entry filters)
  "Return non-nil when tabulated-list ENTRY satisfies client-side FILTERS.
Evaluates `:conflicts', `--hide-failing', `:ci', `:review', `:stack',
`:review-requested', and `:pending-reviews'."
  (let* ((id (car entry))
         (pr (plist-get id :pr))
         (repo (plist-get id :repo))
         (base (map-elt pr 'baseRefName))
         (status (magit-dash-pr-dashboard--status repo (plist-get id :number)))
         (ci (magit-dash-pr-dashboard--entry-ci-state entry))
         (ci-filter (plist-get filters :ci))
         (review-filter (plist-get filters :review))
         (stack-filter (plist-get filters :stack))
         (req-filter (plist-get filters :review-requested))
         (pending-filter (plist-get filters :pending-reviews))
         (reviewers (when (or req-filter pending-filter)
                      (magit-dash-pr-dashboard--requested-reviewers pr status)))
         (known-reviewers-p (not (eq reviewers :unknown))))
    (and
     (or (not (plist-get filters :conflicts))
         (equal (or (plist-get id :mergeable) (map-elt pr 'mergeable)) "CONFLICTING")
         (equal (or (plist-get id :merge-state-status) (map-elt pr 'mergeStateStatus)) "DIRTY"))
     (or (not magit-dash-pr-dashboard--hide-failing)
         (not (member ci '("FAILURE" "ERROR"))))
     (pcase ci-filter
       ((or 'nil "") t)
       ("passing" (equal ci "SUCCESS"))
       ("failing" (member ci '("FAILURE" "ERROR")))
       ("pending" (equal ci "PENDING"))
       ("not-failing" (not (member ci '("FAILURE" "ERROR"))))
       ("none" (null ci))
       (_ t))
     (pcase review-filter
       ((or 'nil "") t)
       (_ (equal (magit-dash-pr-dashboard--entry-review-state entry) review-filter)))
     (pcase stack-filter
       ((or 'nil "") t)
       ("main" (and (stringp base) (member base '("main" "master"))))
       ("stacked" (and (stringp base)
                       (not (string-empty-p base))
                       (not (member base '("main" "master")))))
       (_ t))
     (pcase req-filter
       ((or 'nil "") t)
       ("any" (and known-reviewers-p (consp reviewers)))
       ("none" (and known-reviewers-p (null reviewers)))
       (_
        (let ((target (if (equal req-filter "@me")
                          (magit-dash-pr-dashboard--resolve-me-login repo)
                        req-filter)))
          (cond
           ;; Cross-repo search already filtered server-side; keep rows until enriched.
           ((and (not (plist-get filters :repo))
                 (or (not known-reviewers-p) (null target)))
            t)
           ((or (not known-reviewers-p) (null target))
            nil)
           (t
            (let ((down (downcase target)))
              (seq-some (lambda (r) (equal (downcase r) down)) reviewers)))))))
     (or (null pending-filter)
         (equal pending-filter "")
         (and known-reviewers-p
              (magit-dash-pr-dashboard--match-count-p
               (length reviewers) pending-filter))))))

(defun magit-dash-pr-dashboard--apply-filters (entries &optional filters)
  "Return ENTRIES matching client-side predicates in FILTERS.
FILTERS defaults to `magit-dash-pr-dashboard--filters'."
  (let ((active (or filters magit-dash-pr-dashboard--filters)))
    (let ((visible (seq-filter (lambda (entry)
                                 (magit-dash-pr-dashboard--entry-matches-filter-p entry active))
                               entries)))
      (if (and dashux-mode dashux--current)
          (dashux-filter-items (dashux-backend-for-mode) dashux--current visible)
        visible))))

(defun magit-dash-pr-dashboard--string-or-empty (value)
  "Return VALUE when it is a string, else the empty string."
  (if (stringp value)
      value
    ""))

(defun magit-dash-pr-dashboard--sanitize-pr (pr)
  "Return PR with `:null' turned into nil and malformed fields neutralized.
A string `number' becomes an integer and a non-alist `author' becomes nil.
Signals `wrong-type-argument' when PR has no usable number."
  (let* ((pr (magit-dash-pr-cache--null-to-nil pr))
         (number (map-elt pr 'number)))
    (when (stringp number)
      (setq number (string-to-number number)))
    (unless (integerp number)
      (signal 'wrong-type-argument (list 'integerp number)))
    (setq pr (cons (cons 'number number)
                   (seq-remove (lambda (cell)
                                 (eq (car-safe cell) 'number))
                               pr)))
    (if (consp (map-elt pr 'author))
        pr
      (cons (cons 'author nil)
            (seq-remove (lambda (cell)
                          (eq (car-safe cell) 'author))
                        pr)))))

(defun magit-dash-pr-dashboard--build-entry (pr repo-name &optional fetched-at)
  "Return a `tabulated-list-entries' entry for PR in REPO-NAME.
Uses active columns.  FETCHED-AT is the cache timestamp of rows loaded
from the PR cache; such rows are dimmed once stale.  A nil FETCHED-AT
marks freshly fetched data and is never dimmed."
  (let* ((pr (magit-dash-pr-dashboard--sanitize-pr pr))
         (number (map-elt pr 'number))
         (entry-id (list :number number
                         :repo repo-name
                         :updated (map-elt pr 'updatedAt)
                         :head-ref (map-elt pr 'headRefName)
                         :mergeable (map-elt pr 'mergeable)
                         :merge-state-status (map-elt pr 'mergeStateStatus)
                         :fetched-at fetched-at
                         :pr pr))
         (is-marked (magit-dash-pr-dashboard--entry-marked-p entry-id))
         (pair (magit-dash-pr--split-slug repo-name))
         (org-str (car pair))
         (short-repo (if (string-empty-p (cdr pair)) (car pair) (cdr pair)))
         (status (magit-dash-pr-dashboard--status repo-name number))
         (active (magit-dash-pr--active-columns)))
    (magit-dash-pr--record-author repo-name (map-elt (map-elt pr 'author) 'login))
    (list entry-id
          (let ((cells
                 (apply #'vector
                        (seq-map
                         (lambda (col)
                           (pcase col
                             ('org org-str)
                             ('repo
                              (if is-marked
                                  (propertize short-repo 'face 'bold)
                                short-repo))
                             ('author
                              (magit-dash-pr-dashboard--string-or-empty
                               (map-elt (map-elt pr 'author) 'login)))
                             ('base
                              (magit-dash-pr-dashboard--string-or-empty
                               (map-elt pr 'baseRefName)))
                             ('worktree
                              (if (magit-dash-pr-dashboard--worktree-exists-p entry-id)
                                  (propertize "✓" 'face 'success)
                                (propertize "·" 'face 'shadow)))
                             ('pr
                              (let ((s (number-to-string number)))
                                (if is-marked
                                    (propertize (concat "*" s) 'face 'bold)
                                  s)))
                             ('title
                              (let ((t-str (truncate-string-to-width
                                            (magit-dash-pr-dashboard--string-or-empty
                                             (map-elt pr 'title))
                                            magit-dash-pr-dashboard--title-width nil nil "…")))
                                (if is-marked
                                    (propertize t-str 'face 'bold)
                                  t-str)))
                             ('ci
                              (magit-dash-pr-dashboard--format-ci
                               (or (magit-dash-pr--parse-status-rollup (map-elt pr 'statusCheckRollup))
                                   (plist-get status :ci))))
                             ('status
                              (magit-dash-pr-dashboard--format-status pr repo-name status))
                             ('drift
                              (magit-dash-pr-dashboard--format-drift pr repo-name))
                             ('approvals
                              (magit-dash-pr-dashboard--format-approvals status pr))
                             ('threads
                              (magit-dash-pr-dashboard--format-threads status))
                             ('new
                              (magit-dash-pr-dashboard--format-new
                               repo-name number
                               (or (map-elt pr 'headRefOid)
                                   (plist-get (magit-dash-pr-cache-get repo-name number)
                                              :head-sha))))
                             ('updated
                              (or (magit-dash-pr-dashboard--format-age (map-elt pr 'updatedAt)) "?"))
                             ('age
                              (or (magit-dash-pr-dashboard--format-age
                                   (or (map-elt pr 'createdAt) (map-elt pr 'updatedAt))) "?"))
                             ('comments
                              (magit-dash-pr-dashboard--format-comments pr status))
                             ('review
                              (magit-dash-pr-dashboard--format-review (map-elt pr 'reviewDecision)))))
                         active))))
            (if (and fetched-at
                     (magit-dash-pr-cache-stale-p (list :fetched-at fetched-at)))
                (magit-dash-pr-cache-dim-cells cells)
              cells)))))

(defun magit-dash-pr-dashboard--cache-row (pr repo-name &optional search-p)
  "Write PR, an alist for REPO-NAME, to the PR cache.
SEARCH-P says PR came from cross-repo search (see `magit-dash-pr-cache-put').
The cache merges PR over its cached payload, so a sparse discovery
result never discards richer cached data; per-field timestamps keep the
merged-in volatile fields (CI, review) looking as old as they are, and a
PR older than the cached one is ignored.  A bad record or PR is skipped
with a message and never signals."
  (condition-case err
      (when-let* ((number (map-elt pr 'number)))
        (magit-dash-pr-cache-put repo-name number pr nil nil search-p))
    (error
     (logx-warn :cat 'magit-dash.pr
                :msg (format "magit-gh: could not cache %s: %s"
                             repo-name (error-message-string err))
                :repo repo-name
                :error (error-message-string err))
     nil)))

(defvar magit-dash-pr-dashboard--author-login nil
  "Optional override login used to resolve \"@me\" author filters.")

(defvar magit-dash-pr--cached-login-only nil
  "Non-nil prevents local filter evaluation from initiating login discovery.")

(defvar magit-dash-pr--repo-hosts)
(defvar magit-dash-pr--account-logins)

(defun magit-dash-pr-dashboard--resolve-me-login (repo)
  "Return the gh login for \"@me\" in REPO (owner/name slug), or nil."
  (or (if magit-dash-pr--cached-login-only
          (let* ((host (or (map-elt magit-dash-pr--repo-hosts repo) "github.com"))
                 (login (map-elt magit-dash-pr--account-logins (cons :default host))))
            (when (stringp login) login))
        (magit-dash-pr--account-login
         (or (magit-dash-pr-dashboard--find-local-path repo) repo)))
      (when (and (stringp repo) (bound-and-true-p magit-dash-repo-list))
        (let ((down (downcase repo)))
          (seq-some
           (lambda (r)
             (when (or (and (stringp (magit-dash-repo-repo r))
                            (equal (downcase (magit-dash-repo-repo r)) down))
                       (and (stringp (magit-dash-repo-upstream-repo r))
                            (equal (downcase (magit-dash-repo-upstream-repo r)) down)))
               (magit-dash-repo-gh-account r)))
           magit-dash-repo-list)))
      (bound-and-true-p magit-dash-pr-dashboard--author-login)))

(defun magit-dash-pr-dashboard--cached-entries (filters)
  "Return table entries built from the PR cache for FILTERS.
Applies `:state' (open, closed, merged, all), `:repo', `:org', `:author'
\(including `@me'), and client-side filters.  Rows keep their effective
cache timestamp so stale ones are dimmed, and a record without one (or
with a future one) counts as stale.  Ghost (`:gone') records are skipped
only in open-state views, as is any record that cannot be turned into a
row (with a message)."
  (let* ((state (upcase (or (plist-get filters :state) "open")))
         (org (plist-get filters :org))
         (author (plist-get filters :author))
         (per-repo (plist-get filters :repo)))
    (magit-dash-pr-dashboard--apply-filters
     (thread-last
       (magit-dash-pr-cache-list per-repo org)
       (seq-remove (lambda (record)
                     (and (equal state "OPEN") (plist-get record :gone))))
       (seq-keep
        (lambda (record)
          (condition-case err
              (let* ((pr (magit-dash-pr-dashboard--sanitize-pr
                          (plist-get record :payload)))
                     (repo (plist-get record :repo))
                     (pr-state (upcase (let ((st (map-elt pr 'state)))
                                         (if (stringp st) st "OPEN"))))
                     (merged-at (map-elt pr 'mergedAt)))
                (when (and (cond
                            ((equal state "ALL") t)
                            ((equal state "CLOSED")
                             (if per-repo
                                 (equal pr-state "CLOSED")
                               (member pr-state '("CLOSED" "MERGED"))))
                            ((equal state "MERGED")
                             (or (equal pr-state "MERGED")
                                 (and (equal pr-state "CLOSED")
                                      (stringp merged-at)
                                      (not (string-empty-p merged-at)))))
                            (t (equal state pr-state)))
                           (or (null org)
                               (string-prefix-p (concat (downcase org) "/") (downcase repo)))
                           (or (null author)
                               (string-empty-p author)
                               (let ((target (if (equal author "@me")
                                                 (magit-dash-pr-dashboard--resolve-me-login repo)
                                               author))
                                     (pr-author (map-elt (map-elt pr 'author) 'login)))
                                 (cond
                                  ((null target) (string-prefix-p "@" author))
                                  ((not (and (stringp pr-author)
                                             (not (string-empty-p pr-author))))
                                   nil)
                                  (t (string-equal-ignore-case target pr-author))))))
                  (magit-dash-pr-dashboard--hold-record-status record)
                  (magit-dash-pr-dashboard--build-entry
                   pr repo
                   (if (magit-dash-pr-cache-future-p record)
                       0
                     (or (magit-dash-pr-cache-effective-fetched-at record) 0)))))
            (error
             (logx-warn :cat 'magit-dash.pr
                        :msg (format "magit-gh: skipping unusable cached PR %s#%s: %s"
                                     (plist-get record :repo) (plist-get record :number)
                                     (error-message-string err))
                        :repo (plist-get record :repo)
                        :pr (plist-get record :number)
                        :error (error-message-string err))
             nil)))))
     filters)))

(defun magit-dash-pr-dashboard--evict-ghosts (filters entries output)
  "Mark cached PRs missing from a complete discovery of FILTERS as gone.
ENTRIES are the rows built from OUTPUT, the raw `gh' JSON.  The PR
numbers seen come from OUTPUT itself, and nothing is evicted unless every
raw row has an integer number and became exactly one entry, so a row that
failed to build cannot make a live PR look missing (an empty OUTPUT
still means every PR is gone).  Only an unfiltered per-repo discovery
that returned fewer rows than the limit covers its repo completely;
anything else (search across repos, author, conflicts or review filters,
hide-failing, a possibly truncated result) evicts nothing.  Only records
of the covered state scope are marked."
  (let ((repo (plist-get filters :repo))
        (state (upcase (or (plist-get filters :state) "open")))
        (raw (condition-case nil
                 (json-parse-string (string-trim output)
                                    :array-type 'list :object-type 'alist)
               (error :invalid))))
    (when (and repo
               (listp raw)
               (not (plist-get filters :author))
               (not magit-dash-pr-dashboard--hide-failing)
               (not (seq-some (lambda (k) (plist-get filters k))
                              '(:conflicts :ci :review :stack :review-requested :pending-reviews)))
               (= (length raw) (length entries))
               (< (length raw)
                  (or magit-dash-pr-dashboard--limit magit-dash-pr-fetch-limit)))
      (let ((seen (seq-map (lambda (pr)
                             (and (consp pr) (alist-get 'number pr)))
                           raw)))
        (when (seq-every-p #'integerp seen)
          (seq-do
           (lambda (record)
             (when (and (not (memql (plist-get record :number) seen))
                        (or (equal state "ALL")
                            (equal state (upcase (let ((st (map-elt (plist-get record :payload) 'state)))
                                                   (if (stringp st) st "OPEN"))))))
               (magit-dash-pr-cache-mark-gone repo (plist-get record :number))))
           (magit-dash-pr-cache-list repo)))))))

(defun magit-dash-pr-dashboard--parse-output (output filters &optional unfiltered)
  "Parse gh JSON OUTPUT into tabulated list entries using FILTERS for context.
Returns nil when OUTPUT is not a JSON array.  A row that cannot be built
is skipped with a message and never aborts the rest.  When UNFILTERED is
non-nil, skip client-side filtering and return all built entries."
  (let ((trimmed (string-trim output)))
    (when (string-prefix-p "[" trimmed)
      (when-let* ((prs (json-parse-string trimmed :array-type 'list :object-type 'alist)))
        (let* ((per-repo-p (plist-get filters :repo))
               (entries
                (seq-keep (lambda (pr)
                            (condition-case err
                                (magit-dash-pr-dashboard--build-entry
                                 pr
                                 (if per-repo-p
                                     (plist-get filters :repo)
                                   (or (map-elt (map-elt pr 'repository) 'nameWithOwner)
                                       "unknown")))
                              (error
                               (logx-warn :cat 'magit-dash.pr
                                          :msg (format "magit-gh: skipping unusable PR %S: %s"
                                                       (map-elt pr 'number) (error-message-string err))
                                          :pr (map-elt pr 'number)
                                          :error (error-message-string err)
                                          :echo t)
                               nil)))
                          prs)))
          (if unfiltered
              entries
            (magit-dash-pr-dashboard--apply-filters entries filters)))))))

(defun magit-dash-pr-dashboard--merge-ci (buf repo output)
  "Merge CI, review, branch and merge metadata from OUTPUT into rows.
Updates REPO's rows in BUF.
OUTPUT is `gh pr list' JSON."
  (when (buffer-live-p buf)
    (let ((trimmed (string-trim output)))
      (when (string-prefix-p "[" trimmed)
        (when-let* ((items (json-parse-string trimmed :array-type 'list :object-type 'alist))
                    (table (make-hash-table :test #'eql)))
          (seq-do (lambda (item)
                    (setf (map-elt table (map-elt item 'number)) item))
                  items)
          (with-current-buffer buf
            (let* ((filters magit-dash-pr-dashboard--filters)
                   (source (or magit-dash-pr-dashboard--all-entries
                               tabulated-list-entries))
                   (new-entries
                    (seq-map (lambda (entry)
                               (let* ((id (car entry))
                                      (match (and (equal (plist-get id :repo) repo)
                                                  (map-elt table (plist-get id :number)))))
                                 (if match
                                     (let* ((rollup (map-elt match 'statusCheckRollup))
                                            (head-ref (map-elt match 'headRefName))
                                            (base-ref (map-elt match 'baseRefName))
                                            (base-sha (map-elt match 'baseRefOid))
                                            (head-sha (map-elt match 'headRefOid))
                                            (st (map-elt match 'state))
                                            (merged-at (map-elt match 'mergedAt))
                                            (mergeable (map-elt match 'mergeable))
                                            (merge-state (map-elt match 'mergeStateStatus))
                                            (review-dec (map-elt match 'reviewDecision))
                                            (review-reqs (assq 'reviewRequests match))
                                            (pr-data (plist-get id :pr))
                                            (merged (append
                                                     (when rollup (list (cons 'statusCheckRollup rollup)))
                                                     (when head-ref (list (cons 'headRefName head-ref)))
                                                     (when base-ref (list (cons 'baseRefName base-ref)))
                                                     (when base-sha (list (cons 'baseRefOid base-sha)))
                                                     (when head-sha (list (cons 'headRefOid head-sha)))
                                                     (when st (list (cons 'state st)))
                                                     (when (and merged-at (not (eq merged-at :null)))
                                                       (list (cons 'mergedAt merged-at)))
                                                     (when mergeable (list (cons 'mergeable mergeable)))
                                                     (when merge-state (list (cons 'mergeStateStatus merge-state)))
                                                     (when (assq 'reviewDecision match)
                                                       (list (cons 'reviewDecision review-dec)))
                                                     (when review-reqs
                                                       (list (cons 'reviewRequests (cdr review-reqs))))
                                                     pr-data)))
                                       (magit-dash-pr-dashboard--build-entry merged repo))
                                   entry)))
                             source)))
              (when magit-dash-pr-dashboard--all-entries
                (setq magit-dash-pr-dashboard--all-entries new-entries))
              (setq tabulated-list-entries
                    (magit-dash-pr-dashboard--apply-filters new-entries filters))
              (magit-dash-pr-dashboard--rebuild-entries))))))))

(defun magit-dash-pr-dashboard--enrich-ci (buf state dir &optional entries)
  "Fetch CI status and PR metadata per repo and merge it into BUF's rows for STATE.
Uses `gen-run-async'.  Used for aggregate (cross-repo) views, whose
listing endpoint does not return `statusCheckRollup' or `mergedAt'.  DIR is the
working directory for `gh'.  ENTRIES optionally restricts the visible rows."
  (when (buffer-live-p buf)
    (let* ((gh-state (if (equal state "closed") "all" state))
           (repos (delete-dups
                   (with-current-buffer buf
                     (seq-remove #'null
                                 (seq-map (lambda (entry) (plist-get (car entry) :repo))
                                          (or entries tabulated-list-entries))))))
           (fetch-limit (number-to-string
                         (max 200 (or (buffer-local-value 'magit-dash-pr-dashboard--limit buf)
                                      magit-dash-pr-fetch-limit))))
           (limit (or (bound-and-true-p magit-dash-max-concurrent-ci-jobs)
                      (max 2 (round (* 1.5 (if (fboundp 'num-processors)
                                               (num-processors)
                                             4)))))))
      (if (fboundp 'gen-run-async)
          (gen-run-async
           (lambda (repo done)
             (if (not (buffer-live-p buf))
                  (funcall done)
                (magit-dash-gh--run-process
                 (list "pr" "list" "-R" repo "--state" gh-state
                       "--json" "number,state,mergedAt,reviewDecision,reviewRequests,statusCheckRollup,headRefName,headRefOid,baseRefName,baseRefOid,mergeable,mergeStateStatus,isCrossRepository,headRepositoryOwner" "--limit" fetch-limit)
                 dir
                 (lambda (output)
                   (magit-dash-pr-dashboard--merge-ci buf repo output)
                   (magit-dash-pr-dashboard--enrich-comparisons buf dir)
                   (funcall done))
                (lambda (_output _code)
                  (funcall done)))))
           repos
           :concurrency limit
           :delay (or (bound-and-true-p magit-dash-queue-yield-delay) 0.0))
        (seq-do (lambda (repo)
                  (magit-dash-gh--run-process
                   (list "pr" "list" "-R" repo "--state" gh-state
                         "--json" "number,state,mergedAt,reviewDecision,reviewRequests,statusCheckRollup,headRefName,headRefOid,baseRefName,baseRefOid,mergeable,mergeStateStatus,isCrossRepository,headRepositoryOwner" "--limit" fetch-limit)
                   dir
                   (lambda (output)
                     (magit-dash-pr-dashboard--merge-ci buf repo output)
                     (magit-dash-pr-dashboard--enrich-comparisons buf dir))
                   (lambda (_output _code) nil)))
                repos)))))

(defconst magit-dash-pr-dashboard--view-fields
  "number,title,state,mergedAt,author,createdAt,updatedAt,comments,reviewDecision,reviewRequests,statusCheckRollup,isDraft,url,headRefName,headRefOid,baseRefName,baseRefOid,mergeable,mergeStateStatus,isCrossRepository,headRepositoryOwner"
  "JSON fields requested when refreshing a single PR with `gh pr view'.")

(defun magit-dash-pr-dashboard--view-args (key)
  "Return `gh' args viewing the PR identified by KEY, a (REPO . NUMBER) cons."
  (list "pr" "view" (number-to-string (cdr key)) "-R" (car key)
        "--json" magit-dash-pr-dashboard--view-fields
        "--jq" ". + {commentsCount: (.comments | length)} | del(.comments)"))

(defun magit-dash-pr-dashboard--replace-row (buf key output)
  "Replace the row for KEY in BUF using `gh pr view' JSON OUTPUT.
Fields missing from OUTPUT keep their old values.  Under an open-PRs
filter (a nil state means open) a PR that is no longer open is dropped,
as a full refresh would; a missing or null state counts as open.
Malformed OUTPUT is logged and keeps the row."
  (when (and (buffer-live-p buf)
             (string-prefix-p "{" (string-trim output)))
    (with-current-buffer buf
      (if-let* ((fresh (condition-case err
                           (json-parse-string (string-trim output) :object-type 'alist)
                         (error
                          (logx-error :cat 'magit-dash.pr
                                      :msg (format "magit-gh: malformed output refreshing %s#%s: %s"
                                                   (car key) (cdr key) (error-message-string err))
                                      :repo (car key)
                                      :pr (cdr key)
                                      :error (error-message-string err)
                                      :echo t)
                          nil)))
                ((listp fresh)))
          (let ((gone-p (and (equal (upcase (or (plist-get magit-dash-pr-dashboard--filters :state)
                                                "open"))
                                    "OPEN")
                             (not (equal (upcase (let ((st (map-elt fresh 'state)))
                                                   (if (stringp st) st "OPEN")))
                                         "OPEN")))))
            (let* ((source (or magit-dash-pr-dashboard--all-entries
                               tabulated-list-entries))
                   (updated
                    (seq-keep
                     (lambda (entry)
                       (if (not (equal key (magit-dash-pr-dashboard--entry-key (car entry))))
                           entry
                         (let ((merged (magit-dash-pr-cache-merge-payload
                                        fresh (plist-get (car entry) :pr)))
                               (repo (plist-get (car entry) :repo)))
                           (magit-dash-pr-dashboard--cache-row fresh repo)
                           (unless gone-p
                             (magit-dash-pr-dashboard--build-entry merged repo)))))
                     source)))
              (when magit-dash-pr-dashboard--all-entries
                (setq magit-dash-pr-dashboard--all-entries updated))
              (setq tabulated-list-entries
                    (magit-dash-pr-dashboard--apply-filters updated)))
            (magit-dash-pr-dashboard--rebuild-entries))
        nil))))

;;;; Status fill and per-row status refresh

(defun magit-dash-pr-dashboard--status-worse-p (new old)
  "Return non-nil when truncated status NEW reports less than truncated OLD."
  (seq-some (lambda (key)
              (< (or (plist-get new key) 0) (or (plist-get old key) 0)))
            '(:threads-open :approvals)))

(defun magit-dash-pr-dashboard--store-status (repo number status pr)
  "Hold and cache STATUS for REPO and NUMBER; return non-nil when it was stored.
PR is the row's alist, used as the cache payload when none is cached yet.
Nothing is written (and no cache file is read) when STATUS equals the
held status.  Nothing is written either when STATUS is invalid, has no
meaningful field, is error-shaped, or is truncated and would replace a
complete or a better truncated status.  Only `:status' is rewritten, so a
stale record stays stale.  With no cached record, the record gets the
row's original-case repo rather than the downcased key."
  (let ((held (magit-dash-pr-dashboard--status repo number)))
    (when (and (magit-dash-pr-dashboard--meaningful-status-p status)
               (not (equal status held)))
      (let* ((prior (magit-dash-pr-cache-get repo number))
             (old (or held (plist-get prior :status)))
             (key (magit-dash-pr-dashboard--norm-key repo number))
             (row-repo (or (seq-some
                            (lambda (entry)
                              (when (equal key (magit-dash-pr-dashboard--entry-key (car entry)))
                                (plist-get (car entry) :repo)))
                            (and (not prior) tabulated-list-entries))
                           repo)))
        (when (and (not (equal status old))
                   (not (and old
                             (plist-get status :truncated)
                             (or (not (plist-get old :truncated))
                                 (magit-dash-pr-dashboard--status-worse-p status old)))))
          (magit-dash-pr-dashboard--set-status repo number status)
          (magit-dash-pr-cache-put-status row-repo number status
                                          (or (plist-get prior :payload) pr)
                                          prior)
          t)))))

(defun magit-dash-pr-dashboard--rebuild-keys (keys)
  "Rebuild the rows whose (REPO . NUMBER) key is in KEYS and reprint."
  (let ((rebuild
         (lambda (entries)
           (seq-map (lambda (entry)
                      (let ((id (car entry)))
                        (if (member (magit-dash-pr-dashboard--entry-key id) keys)
                            (magit-dash-pr-dashboard--build-entry
                             (plist-get id :pr) (plist-get id :repo)
                             (plist-get id :fetched-at))
                          entry)))
                    entries))))
    (if magit-dash-pr-dashboard--all-entries
        (progn
          (setq magit-dash-pr-dashboard--all-entries
                (funcall rebuild magit-dash-pr-dashboard--all-entries))
          (setq tabulated-list-entries
                (magit-dash-pr-dashboard--apply-filters
                 magit-dash-pr-dashboard--all-entries)))
      (setq tabulated-list-entries
            (magit-dash-pr-dashboard--apply-filters
             (funcall rebuild tabulated-list-entries)))))
  (magit-dash-pr-dashboard--print))

(defun magit-dash-pr-dashboard--fill-statuses (buf prs)
  "Fill the rows of BUF from PRS, status plists from the async collection.
Match on (REPO . NUMBER); PRs with no row are ignored, rows without a
match are left blank."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let ((rows (map-into (seq-map (lambda (entry)
                                       (cons (magit-dash-pr-dashboard--entry-key (car entry))
                                             (plist-get (car entry) :pr)))
                                     (or magit-dash-pr-dashboard--all-entries
                                         tabulated-list-entries))
                            '(hash-table :test equal)))
            (changed nil))
        (seq-do (lambda (pr)
                  (let ((key (magit-dash-pr-dashboard--norm-key
                              (plist-get pr :repo) (plist-get pr :number))))
                    (when (and (map-contains-key rows key)
                               (magit-dash-pr-dashboard--store-status
                                (car key) (cdr key)
                                (magit-dash-pr--status-from-pr pr)
                                (map-elt rows key)))
                      (push key changed))))
                prs)
        (when changed
          (magit-dash-pr-dashboard--rebuild-keys changed))))))

(defun magit-dash-pr-dashboard--collect-missing-statuses (buf dir cancelled-p &optional entries)
  "Fetch review status for rows in BUF that still lack one, using DIR.
CANCELLED-P stops new tasks when non-nil.  ENTRIES restricts the visible rows."
  (when (and (buffer-live-p buf) (not (funcall cancelled-p)))
    (let ((missing
           (with-current-buffer buf
             (seq-filter
              (lambda (entry)
                (let ((id (car entry)))
                  (and (stringp (plist-get id :repo))
                       (integerp (plist-get id :number))
                       (not (magit-dash-pr-dashboard--meaningful-status-p
                             (magit-dash-pr-dashboard--status
                              (plist-get id :repo) (plist-get id :number)))))))
              (or entries tabulated-list-entries)))))
      (when missing
        (magit-dash-pr--run-limited
         (seq-map
          (lambda (entry)
            (let* ((id (car entry))
                   (key (magit-dash-pr-dashboard--entry-key id))
                   (pr (plist-get id :pr)))
              (lambda (done)
                (if (or (funcall cancelled-p) (not (buffer-live-p buf)))
                    (funcall done)
                  (magit-dash-pr-dashboard--refresh-status buf key pr dir done)))))
          missing)
         magit-dash-pr-refresh-max-processes)))))

(defun magit-dash-pr-dashboard--collect-statuses (buf dir &optional entries)
  "Collect review status for open PRs into BUF's rows.
Only visible ENTRIES are fetched via `magit-dash-pr-status-fetch-one' using DIR.
Cancels any collection still running for BUF."
  (require 'magit-dash-pr-status)
  (with-current-buffer buf
    (magit-dash-pr-dashboard--cancel-status-collection)
    (let ((cancelled nil))
      (setq magit-dash-pr-dashboard--status-cancel
            (lambda () (setq cancelled t)))
      (magit-dash-pr-dashboard--collect-missing-statuses
       buf dir (lambda () cancelled) entries))))

(defun magit-dash-pr-dashboard--refresh-status (buf key pr dir &optional done)
  "Fetch the status of KEY (REPO . NUMBER) for BUF and store it with PR.
On failure the existing status, cached and displayed, is left untouched.
DONE, a function of no arguments, runs once the fetch has finished either way."
  (magit-dash-pr-status-fetch-one
   (car key) (cdr key) dir
   (lambda (status)
     (unwind-protect
         (when (buffer-live-p buf)
           (with-current-buffer buf
             (when (magit-dash-pr-dashboard--store-status (car key) (cdr key) status pr)
               (magit-dash-pr-dashboard--rebuild-keys (list key)))))
       (when done
         (funcall done))))
   (lambda (err)
     (logx-warn :cat 'magit-dash.pr
                :msg (format "magit-gh: could not refresh status of %s#%s: %s"
                             (car key) (cdr key) err)
                :repo (car key)
                :pr (cdr key)
                :error err)
     (when done
       (funcall done)))))

(defcustom magit-dash-pr-refresh-max-processes 4
  "Most `gh' processes `magit-dash-pr-dashboard-refresh-entries' runs at once."
  :type 'integer
  :group 'magit-dash)

(defun magit-dash-pr--run-limited (tasks limit)
  "Run TASKS at most LIMIT at a time.
Each task is a function taking one DONE callback it must call when its
work has finished.  A task that signals is messaged and counts as done."
  (let ((queue (copy-sequence tasks))
        (active 0)
        (pump nil))
    (setq pump
          (lambda ()
            (while (and queue (< active (max 1 limit)))
              (let ((task (pop queue))
                    (finished nil))
                (setq active (1+ active))
                (let ((done (lambda ()
                              (unless finished
                                (setq finished t)
                                (setq active (1- active))
                                (funcall pump)))))
                  (condition-case err
                      (funcall task done)
                    (error
                     (logx-error :cat 'magit-dash.pr
                                 :msg (format "magit-gh: refresh task failed: %s"
                                              (error-message-string err))
                                 :error (error-message-string err))
                     (funcall done))))))))
    (funcall pump)))

(defun magit-dash-pr-dashboard-refresh-entries (&optional entries)
  "Refresh only ENTRIES (entry plists) from GitHub, one `gh pr view' each.
Without ENTRIES, refresh the marked PRs, else the PR at point.  No PR
discovery query runs and no other row changes."
  (interactive)
  (unless (derived-mode-p 'magit-dash-pr-dashboard-mode)
    (user-error "Not in a PR dashboard buffer"))
  (let* ((entries (or entries
                      (magit-dash-pr-dashboard--marked-or-at-point-entries)
                      (list (magit-dash-pr-dashboard--entry-at-point))))
         (buf (current-buffer))
         (dir (or (ignore-errors (magit-dash-gh--repo-dir))
                  (expand-file-name "~"))))
    (logx-echo "magit-gh: refreshing %d PR(s)..." (length entries))
    (magit-dash-pr--prime-account-logins
     (magit-dash-pr--entries-prime-dirs entries dir))
    (require 'magit-dash-pr-status)
    (magit-dash-pr--run-limited
     (seq-mapcat
      (lambda (entry)
        (let ((key (magit-dash-pr-dashboard--entry-key entry)))
          (list
           (lambda (done)
             (magit-dash-gh--run-process
              (magit-dash-pr-dashboard--view-args key) dir
              (lambda (output)
                (unwind-protect
                    (progn
                      (magit-dash-pr-dashboard--replace-row buf key output)
                      (magit-dash-pr-dashboard--enrich-comparisons buf dir))
                  (funcall done)))
              (lambda (output _code)
                (logx-warn :cat 'magit-dash.pr
                           :msg (format "magit-gh: could not refresh %s#%s: %s"
                                        (car key) (cdr key) (string-trim output))
                           :repo (car key)
                           :pr (cdr key)
                           :error (string-trim output))
                (funcall done))))
           (lambda (done)
             (magit-dash-pr-dashboard--refresh-status
              buf key (plist-get entry :pr) dir done)))))
      entries)
     magit-dash-pr-refresh-max-processes)))

(defun magit-dash-pr-dashboard-refresh ()
  "Refresh visible PRs in a filtered view, or discover the current bounded scope."
  (interactive)
  (if (and (derived-mode-p 'magit-dash-pr-dashboard-mode) dashux-mode
           dashux--current (dashux-state-clauses dashux--current)
           magit-dash-pr-dashboard--all-entries)
      (when tabulated-list-entries
        (magit-dash-pr-dashboard-refresh-entries (seq-map #'car tabulated-list-entries)))
    (magit-dash-pr-dashboard--refresh-scoped)))

(defvar-local magit-dash-pr-dashboard--last-merged-keys nil
  "List of (REPO . NUMBER) keys detected as newly merged on the last refresh.")

(defun magit-dash-pr-dashboard--detect-merged (prev-entries new-entries filters)
  "Return (NOW-MERGED . VANISHED) comparing PREV-ENTRIES against NEW-ENTRIES.
NOW-MERGED contains entries that transitioned from open to merged within
NEW-ENTRIES.  VANISHED contains previously open entries missing from an
\"open\" discovery under FILTERS."
  (let* ((state (downcase (or (plist-get filters :state) "open")))
         (prev-open (make-hash-table :test #'equal))
         (new-keys (make-hash-table :test #'equal))
         (now-merged nil)
         (vanished nil))
    (seq-do (lambda (entry)
              (let* ((id (car entry))
                     (pr (plist-get id :pr))
                     (key (magit-dash-pr-dashboard--entry-key id)))
                (when (and key pr (not (magit-dash-pr--pr-merged-p pr)))
                  (setf (map-elt prev-open key) entry))))
            prev-entries)
    (seq-do (lambda (entry)
              (let* ((id (car entry))
                     (pr (plist-get id :pr))
                     (key (magit-dash-pr-dashboard--entry-key id)))
                (when key
                  (setf (map-elt new-keys key) t)
                  (when (and (map-elt prev-open key)
                             pr
                             (magit-dash-pr--pr-merged-p pr))
                    (push key now-merged)))))
            new-entries)
    (when (string= state "open")
      (map-do (lambda (key _entry)
                (unless (map-elt new-keys key)
                  (push key vanished)))
              prev-open))
    (cons (nreverse now-merged) (nreverse vanished))))

(defun magit-dash-pr-dashboard--report-merged (merged-keys)
  "Report MERGED-KEYS in the echo area and structured log."
  (when merged-keys
    (let ((labels (seq-map (lambda (k) (format "%s#%s" (car k) (cdr k)))
                           merged-keys)))
      (logx-info :cat 'magit-dash.pr
                 :msg (format "magit-gh: merged PR(s): %s" (string-join labels ", "))
                 :count (length labels)
                 :echo t))))

(defun magit-dash-pr-dashboard--check-vanished-merged (buf vanished dir)
  "Asynchronously check whether VANISHED PR keys merged and notify in BUF.
Checks at most 5 vanished PRs to avoid spawning bursts on filter changes."
  (seq-do
   (lambda (key)
     (let ((repo (car key))
           (num (cdr key)))
       (when (and (stringp repo) (integerp num))
         (magit-dash-gh--run-process
          (list "pr" "view" (number-to-string num)
                "--repo" repo "--json" "state,mergedAt")
          dir
          (lambda (out)
            (let ((data (ignore-errors
                          (json-parse-string out :object-type 'alist))))
              (when (and data (magit-dash-pr--pr-merged-p data))
                (when (buffer-live-p buf)
                  (with-current-buffer buf
                    (cl-pushnew key magit-dash-pr-dashboard--last-merged-keys
                                :test #'equal)))
                (magit-dash-pr-dashboard--report-merged (list key)))))
          #'ignore))))
   (seq-take vanished 5)))

(defun magit-dash-pr-dashboard--refresh-scoped ()
  "Fetch PRs matching current filters and repopulate the PR table.
When invoked outside `magit-dash-pr-dashboard-mode', safely redirects
to the PR dashboard buffer if live, preventing accidental corruption of
other buffers."
  (interactive)
  (if (not (derived-mode-p 'magit-dash-pr-dashboard-mode))
      (if-let* ((dash-buf (or (get-buffer (or (bound-and-true-p magit-dash-pr-buffer-name)
                                              "*magit-dash-prs*"))
                              (car (magit-dash-pr-dashboard--buffers)))))
          (if (and (buffer-live-p dash-buf)
                   (with-current-buffer dash-buf (derived-mode-p 'magit-dash-pr-dashboard-mode)))
              (with-current-buffer dash-buf
                (magit-dash-pr-dashboard-refresh))
            (when (called-interactively-p 'interactive)
              (user-error "Buffer is not in magit-dash-pr-dashboard-mode")))
        (when (called-interactively-p 'interactive)
          (user-error "No PR dashboard buffer exists")))
    (clrhash magit-dash-pr-dashboard--reviewed-heads)
    (setq magit-dash-pr-dashboard--local-state nil)
    (when magit-dash-pr-dashboard--comparisons
      (map-do (lambda (key value)
                (unless value
                  (map-delete magit-dash-pr-dashboard--comparisons key)))
              magit-dash-pr-dashboard--comparisons))
    (let* ((filters magit-dash-pr-dashboard--filters)
           (args (unless (plist-get filters :repos)
                   (magit-dash-pr-dashboard--build-args
                    filters magit-dash-pr-dashboard--limit)))
           (buf (current-buffer))
           (dir (or (ignore-errors (magit-dash-gh--repo-dir))
                    (expand-file-name "~"))))
      (setq tabulated-list-format (magit-dash-pr-dashboard--build-format))
      (tabulated-list-init-header)
      (when tabulated-list-entries
        (magit-dash-pr-dashboard--rebuild-entries))
      (unless tabulated-list-entries
        (setq tabulated-list-entries
              (magit-dash-pr-dashboard--cached-entries filters))
        (when tabulated-list-entries
          (magit-dash-pr-dashboard--print)))
      (magit-dash-pr--prime-account-logins)
      (logx-echo "magit-gh: fetching PRs...")
      (magit-dash-pr--discover-scoped
       filters args dir
       (lambda (output)
         (cond
          ((not (string-prefix-p "[" (string-trim output)))
           (logx-warn :cat 'magit-dash.pr
                      :msg "magit-gh: discovery returned no usable result; kept cached rows"
                      :echo t))
          ((and (buffer-live-p buf)
                (with-current-buffer buf
                  (and (derived-mode-p 'magit-dash-pr-dashboard-mode)
                       (equal filters magit-dash-pr-dashboard--filters))))
           (with-current-buffer buf
             (let* ((prev-entries (or magit-dash-pr-dashboard--all-entries
                                      tabulated-list-entries))
                    (all-entries (or (magit-dash-pr-dashboard--parse-output output filters t) nil))
                    (transitions (and prev-entries
                                      (magit-dash-pr-dashboard--detect-merged
                                       prev-entries all-entries filters)))
                    (now-merged (car transitions))
                    (vanished (cdr transitions)))
               (setq magit-dash-pr-dashboard--all-entries all-entries)
               (seq-do (lambda (entry)
                         (magit-dash-pr-dashboard--cache-row
                          (plist-get (car entry) :pr)
                          (plist-get (car entry) :repo)
                          (not (plist-get filters :repo))))
                       all-entries)
               (setq tabulated-list-entries
                     (magit-dash-pr-dashboard--apply-filters all-entries filters))
               (magit-dash-pr-dashboard--evict-ghosts
                filters tabulated-list-entries output)
               (setq magit-dash-pr-dashboard--last-merged-keys now-merged)
               (magit-dash-pr-dashboard--update-mode-line)
               (setq tabulated-list-format
                     (magit-dash-pr-dashboard--build-format
                      (window-width (get-buffer-window buf t))
                      tabulated-list-entries))
               (tabulated-list-init-header)
               (magit-dash-pr-dashboard--print)
               (logx-info :cat 'magit-dash.pr
                          :msg (if now-merged
                                   (format "magit-gh: %d PR(s) — merged: %s"
                                           (length tabulated-list-entries)
                                           (string-join (seq-map (lambda (k)
                                                                   (format "%s#%s" (car k) (cdr k)))
                                                                 now-merged)
                                                        ", "))
                                 (format "magit-gh: %d PR(s)"
                                         (length tabulated-list-entries)))
                          :count (length tabulated-list-entries)
                          :echo t)
               (when vanished
                 (magit-dash-pr-dashboard--check-vanished-merged buf vanished dir))))
           (unless (plist-get filters :repo)
             (magit-dash-pr-dashboard--enrich-ci
              buf (or (plist-get filters :state) "open") dir))
           (with-current-buffer buf
             (magit-dash-pr-dashboard--rebuild-entries))
           (magit-dash-pr-dashboard--enrich-comparisons buf dir)
           (magit-dash-pr-dashboard--collect-statuses buf dir))))))))

(defun magit-dash-pr-dashboard--entry-at-point ()
  "Return the PR entry plist at point or signal `user-error'."
  (or (tabulated-list-get-id)
      (user-error "No pull request at point")))

(defun magit-dash-pr-dashboard--rebuild-entries ()
  "Rebuild `tabulated-list-entries' in place to reflect current marks."
  (when (derived-mode-p 'tabulated-list-mode)
    (setq tabulated-list-entries
          (magit-dash-pr-dashboard--rebuilt-entries tabulated-list-entries))
    (magit-dash-pr-dashboard--print)))

(defun magit-dash-pr-dashboard-toggle-mark ()
  "Toggle mark on the pull request at point and advance to the next line."
  (interactive)
  (let* ((entry (magit-dash-pr-dashboard--entry-at-point))
         (key (magit-dash-pr-dashboard--entry-key entry)))
    (setq magit-dash-pr-dashboard--marked-entries
          (if (member key magit-dash-pr-dashboard--marked-entries)
              (delete key magit-dash-pr-dashboard--marked-entries)
            (cons key magit-dash-pr-dashboard--marked-entries)))
    (magit-dash-pr-dashboard--rebuild-entries)
    (forward-line 1)))

(defun magit-dash-pr-dashboard-mark ()
  "Mark the pull request at point and advance to the next line."
  (interactive)
  (let* ((entry (magit-dash-pr-dashboard--entry-at-point))
         (key (magit-dash-pr-dashboard--entry-key entry)))
    (unless (member key magit-dash-pr-dashboard--marked-entries)
      (push key magit-dash-pr-dashboard--marked-entries))
    (magit-dash-pr-dashboard--rebuild-entries)
    (forward-line 1)))

(defun magit-dash-pr-dashboard-unmark ()
  "Unmark the pull request at point and advance to the next line."
  (interactive)
  (let* ((entry (magit-dash-pr-dashboard--entry-at-point))
         (key (magit-dash-pr-dashboard--entry-key entry)))
    (setq magit-dash-pr-dashboard--marked-entries
          (delete key magit-dash-pr-dashboard--marked-entries))
    (magit-dash-pr-dashboard--rebuild-entries)
    (forward-line 1)))

(defun magit-dash-pr-dashboard-unmark-all ()
  "Clear all marks in the pull request dashboard."
  (interactive)
  (setq magit-dash-pr-dashboard--marked-entries nil)
  (magit-dash-pr-dashboard--rebuild-entries)
  (logx-echo "magit-gh: cleared all marks"))

(defun magit-dash-pr-dashboard-mark-all ()
  "Mark all pull requests currently listed in the dashboard."
  (interactive)
  (setq magit-dash-pr-dashboard--marked-entries
        (seq-map (lambda (entry)
                   (magit-dash-pr-dashboard--entry-key (car entry)))
                 tabulated-list-entries))
  (magit-dash-pr-dashboard--rebuild-entries)
  (logx-echo "magit-gh: marked %d PR(s)" (length magit-dash-pr-dashboard--marked-entries)))

(defun magit-dash-pr-dashboard--marked-or-at-point-entries ()
  "Return list of marked PR entry plists, or nil if no entries are marked."
  (when (and (bound-and-true-p magit-dash-pr-dashboard--marked-entries)
             tabulated-list-entries)
    (seq-filter #'magit-dash-pr-dashboard--entry-marked-p
                (seq-map #'car tabulated-list-entries))))

(defun magit-dash-pr-dashboard--pr-url (&optional entry)
  "Return the pull request URL for ENTRY (or entry at point).
ENTRY may be an entry plist, a PR alist/plist, a URL string, or
nil (which resolves to the entry at point)."
  (cond
   ((and (stringp entry) (string-match-p "\\`https?://" entry))
    entry)
   (t
    (let* ((ent (or entry (magit-dash-pr-dashboard--entry-at-point)))
           (pr (or (plist-get ent :pr) ent))
           (url (or (map-elt pr 'url)
                    (map-elt pr :url)
                    (and (listp pr) (plist-get pr :url))
                    (and (listp pr) (cdr (assq 'url pr))))))
      (or url
          (let ((repo (or (plist-get ent :repo)
                          (map-elt pr 'repo)
                          (map-elt pr :repo)))
                (num (or (plist-get ent :number)
                         (map-elt pr 'number)
                         (map-elt pr :number))))
            (when (and repo num)
              (format "https://github.com/%s/pull/%s" repo num))))))))

(defun magit-dash-pr-dashboard-open-browser ()
  "Open the pull request at point in a web browser."
  (interactive)
  (when-let* ((url (magit-dash-pr-dashboard--pr-url)))
    (browse-url url)))

;;;###autoload
(defun magit-dash-pr-code-review (url)
  "Open a `code-review' buffer for pull request URL.
Signals `user-error' if URL is missing or if `code-review'
cannot be loaded."
  (interactive
   (list (or (and (derived-mode-p 'magit-dash-pr-dashboard-mode)
                  (ignore-errors (magit-dash-pr-dashboard--pr-url)))
             (read-string "Pull request URL: "))))
  (unless (and (stringp url) (not (string-empty-p url)))
    (user-error "A pull request URL is required"))
  (unless (magit-dash-pr-code-review-available-p)
    (user-error "Package `code-review' is not available"))
  (code-review-start url))

;;;###autoload
(defun magit-dash-pr-dashboard-code-review (&optional entry)
  "Open a `code-review' buffer for the pull request at point (or ENTRY)."
  (interactive)
  (let ((url (magit-dash-pr-dashboard--pr-url entry)))
    (unless url
      (user-error "No pull request URL found for entry"))
    (magit-dash-pr-code-review url)))

;;;###autoload
(defalias 'magit-dash-gh-pr-dashboard-code-review #'magit-dash-pr-dashboard-code-review)

;;;###autoload
(defun magit-dash-pr-dashboard-diff-review (&optional entry)
  "Open a native `diff-review' session for the pull request at point or ENTRY.
Deprecation note: `c r' used to open `code-review' and now opens
`diff-review' like `c v'; `code-review' stays on `c b' when installed.
`c r' remains bound for now but will be removed in a future release."
  (interactive)
  (require 'magit-dash-review)
  (let* ((ent (or entry (magit-dash-pr-dashboard--entry-at-point)))
         (repo (and (listp ent) (plist-get ent :repo)))
         (local-path (and repo (magit-dash-pr-dashboard--find-local-path repo))))
    (unless ent
      (user-error "No pull request entry at point"))
    (magit-dash-review-pr ent (or local-path default-directory))))

;;;###autoload
(defalias 'magit-dash-gh-pr-dashboard-diff-review #'magit-dash-pr-dashboard-diff-review)

(defun magit-dash-pr-dashboard--format-filters (filters &optional hide-failing)
  "Return a concise label describing active predicates in FILTERS.
Returns \"open\" when only the default open-state filter is active.
Includes \"no-fail\" when HIDE-FAILING or `:hide-failing' is non-nil."
  (let* ((state (or (plist-get filters :state) "open"))
         (kv-parts
          (seq-keep (lambda (spec)
                      (when-let* ((val (plist-get filters (car spec))))
                        (format "%s:%s" (cdr spec) val)))
                    '((:author . "author")
                      (:repo . "repo")
                      (:org . "org")
                      (:review-requested . "req")
                      (:review . "review")
                      (:stack . "stack")
                      (:ci . "ci")
                      (:pending-reviews . "pending"))))
         (parts (delq nil
                      (append
                       (unless (equal state "open")
                         (list (format "state:%s" state)))
                       kv-parts
                       (list
                        (when (plist-get filters :conflicts) "conflicts")
                        (when (or hide-failing (plist-get filters :hide-failing))
                          "no-fail"))))))
    (if parts
        (string-join parts " ")
      "open")))

(defvar-local magit-dash-pr-dashboard--view-name nil
  "Optional human-readable label for the current PR dashboard buffer.")

(defun magit-dash-pr-dashboard--update-mode-line ()
  "Reflect active PR dashboard filters in `mode-line-process'."
  (let ((summary (magit-dash-pr-dashboard--format-filters
                  magit-dash-pr-dashboard--filters
                  magit-dash-pr-dashboard--hide-failing)))
    (setq-local mode-line-process
                (cond
                 ((equal summary "open")
                  " [a: create all worktrees, ?: menu]")
                 ((and (null magit-dash-pr-dashboard--view-name)
                       (string-search summary (buffer-name)))
                  nil)
                 (t (format " [%s]" summary))))
    (force-mode-line-update)))

(defun magit-dash-pr-dashboard--apply-current-filters ()
  "Re-filter `--all-entries' with active filters and redraw without fetching."
  (setq tabulated-list-entries
        (magit-dash-pr-dashboard--apply-filters
         magit-dash-pr-dashboard--all-entries
         magit-dash-pr-dashboard--filters))
  (magit-dash-pr-dashboard--update-mode-line)
  (magit-dash-pr-dashboard--print))

(defun magit-dash-pr-dashboard--read-author (filters)
  "Prompt for a PR author username using cached authors scoped to FILTERS.
Returns the trimmed input string (empty string means clear the filter)."
  (let* ((known (magit-dash-pr-dashboard--known-authors
                 (plist-get filters :repo) (plist-get filters :org)))
         (candidates (cons "@me" (seq-remove (lambda (a) (equal a "@me")) known))))
    (string-trim
     (completing-read "Author (@me or username, empty to clear): "
                      candidates nil nil nil
                      'magit-dash-pr-author-history
                      (or (plist-get filters :author) "")))))

(defun magit-dash-pr-dashboard-filter-by-author (&optional author)
  "Filter the PR dashboard to pull requests authored by AUTHOR.
When called interactively, completes against `@me' and cached authors for
the active repository or organization.  Empty input clears `:author'."
  (interactive)
  (let* ((current magit-dash-pr-dashboard--filters)
         (chosen (string-trim (or author (magit-dash-pr-dashboard--read-author current))))
         (new-val (unless (string-empty-p chosen) chosen)))
    (if dashux-mode
        (if new-val
            (dashux-add-clause (list 'author '+ new-val))
          (let ((state (dashux--snapshot)))
            (setf (dashux-state-clauses state)
                  (seq-remove (lambda (clause) (eq 'author (car clause)))
                              (dashux-state-clauses state)))
            (dashux--commit-state state)))
    (setq magit-dash-pr-dashboard--filters
          (plist-put (copy-sequence current) :author new-val))
    (magit-dash-pr-dashboard--update-mode-line)
    (magit-dash-pr-dashboard-refresh))))

(defun magit-dash-pr-dashboard-set-filter ()
  "Choose a composable filter for this PR dashboard."
  (interactive)
  (if dashux-mode
      (dashux-filter)
    (magit-dash-pr-dashboard--set-legacy-filter)))

(defun magit-dash-pr-dashboard--set-legacy-filter ()
  "Interactively set or clear one PR dashboard filter dimension.
Client-side dimensions (`:review', `:stack', `:ci', `:pending-reviews')
re-filter cached rows immediately without re-querying GitHub."
  (interactive)
  (let* ((current magit-dash-pr-dashboard--filters)
         (field (completing-read
                 "Filter field: "
                 '("state" "author" "repo" "org" "review-requested"
                   "review" "stack" "ci" "pending-reviews")
                 nil t))
         (value (pcase field
                  ("state"
                   (completing-read "State: " '("open" "closed") nil t))
                  ("author"
                   (magit-dash-pr-dashboard--read-author current))
                  ("repo"
                   (read-string "Repo (OWNER/NAME, empty to clear): "
                                (or (plist-get current :repo) "")))
                  ("org"
                   (read-string "Org (empty to clear): "
                                (or (plist-get current :org) "")))
                  ("review-requested"
                   (read-string "Review requested (@me, login, any, none, empty to clear): "
                                (or (plist-get current :review-requested) "")))
                  ("review"
                   (completing-read "Review status (empty to clear): "
                                    '("" "approved" "pending" "changes-requested")
                                    nil t nil nil (or (plist-get current :review) "")))
                  ("stack"
                   (completing-read "Branch target (empty to clear): "
                                    '("" "stacked" "main")
                                    nil t nil nil (or (plist-get current :stack) "")))
                  ("ci"
                   (completing-read "CI status (empty to clear): "
                                    '("" "passing" "failing" "pending" "not-failing" "none")
                                    nil t nil nil (or (plist-get current :ci) "")))
                  ("pending-reviews"
                   (let* ((cur (plist-get current :pending-reviews))
                          (raw (string-trim
                                (read-string
                                 "Pending reviews (e.g. 0, >=1, 2+, <2, empty to clear): "
                                 (if cur
                                     (format "%s" cur)
                                   "")))))
                     (when (and (not (string-empty-p raw))
                                (not (magit-dash-pr-dashboard--parse-count-spec raw)))
                       (user-error "Invalid pending-reviews filter: %s (expected N, =N, >N, >=N, <N, <=N, or N+)"
                                   raw))
                     raw))))
         (key (intern (format ":%s" field)))
         (new-val (unless (string-empty-p value) value)))
    (setq magit-dash-pr-dashboard--filters
          (plist-put (copy-sequence current) key new-val))
    (if (and magit-dash-pr-dashboard--all-entries
             (memq key '(:review :stack :ci :pending-reviews)))
        (magit-dash-pr-dashboard--apply-current-filters)
      (magit-dash-pr-dashboard-refresh))))

(defun magit-dash-pr-dashboard--read-saved-filter-name (prompt)
  "Prompt with PROMPT for a saved filter name from `magit-dash-pr-saved-filters'.
Signals `user-error' when no saved filters exist."
  (unless magit-dash-pr-saved-filters
    (user-error "No saved PR filters"))
  (let ((names (seq-map #'car magit-dash-pr-saved-filters)))
    (annotated-completing-read
     (seq-map (lambda (name)
                (cons name (magit-dash-pr-dashboard--format-filters
                            (alist-get name magit-dash-pr-saved-filters nil nil #'equal))))
              names)
     :prompt prompt :require-match t :history 'magit-dash-pr-saved-filter-history)))

(defun magit-dash-pr-dashboard-save-filter (&optional name)
  "Save the current PR dashboard filters under NAME.
Stores the filter plist (including `:hide-failing') in
`magit-dash-pr-saved-filters', replacing any existing entry with NAME."
  (interactive)
  (let* ((existing (seq-map #'car magit-dash-pr-saved-filters))
         (chosen (string-trim
                  (or name
                      (completing-read "Save filter as: " existing nil nil nil
                                       'magit-dash-pr-saved-filter-history))))
         (snapshot (plist-put (copy-sequence magit-dash-pr-dashboard--filters)
                              :hide-failing
                              (and magit-dash-pr-dashboard--hide-failing t))))
    (when (string-empty-p chosen)
      (user-error "Filter name cannot be empty"))
    (setf (alist-get chosen magit-dash-pr-saved-filters nil nil #'equal) snapshot)
    (logx-info :cat 'magit-dash.pr
               :msg (format "PR dashboard: saved filter %S (%s)"
                            chosen (magit-dash-pr-dashboard--format-filters snapshot))
               :filter chosen
               :echo t)
    snapshot))

(defun magit-dash-pr-dashboard-apply-saved-filter (&optional name)
  "Apply saved PR dashboard filter NAME to the current buffer and refresh.
Restores both `magit-dash-pr-dashboard--filters' and `--hide-failing'."
  (interactive)
  (let* ((chosen (or name (magit-dash-pr-dashboard--read-saved-filter-name
                           "Apply saved filter: ")))
         (entry (assoc chosen magit-dash-pr-saved-filters)))
    (unless entry
      (user-error "No saved PR filter named %S" chosen))
    (if (bound-and-true-p dashux-mode)
        (progn
          (magit-dash-pr--migrate-views)
          (dashux-jump
           (seq-find (lambda (record)
                       (and (eq 'magit-dash-pr (dashux-record-mode record))
                            (equal chosen (dashux-record-name record))))
                     dashux-saved-views)))
      (let* ((saved (copy-sequence (cdr entry)))
           (hide-failing (and (plist-get saved :hide-failing) t)))
      (setq saved (plist-put saved :hide-failing nil))
      (setq magit-dash-pr-dashboard--filters saved)
      (setq magit-dash-pr-dashboard--hide-failing hide-failing)
      (magit-dash-pr-dashboard--update-mode-line)
        (magit-dash-pr-dashboard-refresh)))))

(defun magit-dash-pr-dashboard-delete-saved-filter (&optional name)
  "Remove saved PR dashboard filter NAME from `magit-dash-pr-saved-filters'."
  (interactive)
  (let* ((chosen (or name (magit-dash-pr-dashboard--read-saved-filter-name
                           "Delete saved filter: ")))
         (entry (assoc chosen magit-dash-pr-saved-filters)))
    (unless entry
      (user-error "No saved PR filter named %S" chosen))
    (setq magit-dash-pr-saved-filters
          (seq-remove (lambda (pair) (equal (car pair) chosen))
                      magit-dash-pr-saved-filters))
    (logx-info :cat 'magit-dash.pr
               :msg (format "PR dashboard: deleted saved filter %S" chosen)
               :filter chosen
               :echo t)))

(defvar magit-dash-pr-view-history nil
  "History list for PR dashboard view selection.")

(defun magit-dash-pr-dashboard--resolve-view-spec (&optional view-key prompt)
  "Resolve VIEW-KEY (or prompt with PROMPT) into a (FILTERS . LABEL) cons.
Supports built-in presets (`all', `my-prs', `needs-review', `author',
`repo', `conflicts', `closed') and entries from `magit-dash-pr-saved-filters'."
  (let* ((prompt (or prompt "PR view: "))
         (saved-candidates
          (seq-map (lambda (pair)
                     (cons (car pair)
                           (concat "[saved] "
                                   (magit-dash-pr-dashboard--format-filters (cdr pair)))))
                   magit-dash-pr-saved-filters))
         (candidates
          (append
           '(("@me" . "Authored by me (@me)")
             ("this-repo" . "Current or selected repository")
             ("this-org" . "Current or selected owner")
             ("repo-set" . "A bounded repository set")
             ("my-prs" . "Authored by me (@me)")
             ("needs-review" . "Review requested (@me)")
             ("author" . "Filtered by author username…")
             ("repo" . "Filtered by repository…")
             ("conflicts" . "PRs with merge conflicts")
             ("closed" . "Closed / Merged pull requests"))
           saved-candidates))
         (choice (or view-key
                     (annotated-completing-read candidates :prompt prompt
                                                :require-match t
                                                :history 'magit-dash-pr-view-history)))
         (key (cond
               ((assoc choice magit-dash-pr-saved-filters) choice)
               ((string-match "\\`\\([^ ]+\\)" choice) (match-string 1 choice))
               (t choice))))
    (if-let* ((saved (assoc key magit-dash-pr-saved-filters)))
        (cons (copy-sequence (cdr saved)) key)
      (pcase key
        ((or "this-repo" "this-org" "repo-set")
         (let ((scope (magit-dash-pr--read-scope key)))
           (cons (magit-dash-pr--scope-filters scope)
                 (magit-dash-pr--scope-label scope))))
        ((or "@me" "my-prs")
         (cons (list :state "open" :author "@me" :repo nil :org nil) "my-prs"))
        ("needs-review"
         (cons (list :state "open" :author nil :repo nil :org nil :review-requested "@me")
               "needs-review"))
        ("author"
         (let ((author (magit-dash-pr-dashboard--read-author
                        (and (boundp 'magit-dash-pr-dashboard--filters)
                             magit-dash-pr-dashboard--filters))))
           (cons (list :state "open"
                       :author (unless (string-empty-p author) author)
                       :repo nil :org nil)
                 (unless (string-empty-p author) (concat "author:" author)))))
        ("repo"
         (let* ((repo-list (when (boundp 'magit-dash-repo-list)
                             (seq-filter #'magit-dash-repo-upstream-repo magit-dash-repo-list)))
                (choices (when repo-list
                           (seq-map #'magit-dash-repo-upstream-repo repo-list)))
                (selected (if choices
                              (completing-read "Select repository: " choices nil t)
                            (read-string "Repository (OWNER/NAME): "))))
           (cons (list :state "open" :author nil :repo selected :org nil)
                 (concat "repo:" selected))))
        ("conflicts"
         (cons (list :state "open" :conflicts t :author "@me" :repo nil :org nil)
               "conflicts"))
        ("closed"
         (cons (list :state "closed" :author "@me" :repo nil :org nil)
               "closed"))
        (_ (user-error "Unknown PR view: %S" key))))))

(defun magit-dash-pr-dashboard-switch-view (&optional view-key)
  "Switch the current PR dashboard buffer to preset or saved view VIEW-KEY.
Interactively prompts with built-in views and `magit-dash-pr-saved-filters'."
  (interactive)
  (let* ((spec (magit-dash-pr-dashboard--resolve-view-spec view-key "Switch PR view: "))
         (filters (car spec))
         (hide-failing (and (plist-get filters :hide-failing) t)))
    (setq filters (plist-put filters :hide-failing nil))
    (setq magit-dash-pr-dashboard--filters filters)
    (setq magit-dash-pr-dashboard--hide-failing hide-failing)
    (magit-dash-pr-dashboard--update-mode-line)
    (magit-dash-pr-dashboard-refresh)))

(defun magit-dash-pr-dashboard-quit ()
  "Quit the PR dashboard.
Deletes the window (restoring window layout if split beneath) and
buries the buffer."
  (interactive)
  (let ((buf (current-buffer))
        (win (selected-window)))
    (if (> (length (window-list)) 1)
        (progn
          (bury-buffer buf)
          (delete-window win))
      (bury-buffer buf))))

(defun magit-dash-pr-dashboard-toggle-hide-failing ()
  "Toggle hiding of pull requests whose CI is failing, then refresh."
  (interactive)
  (if dashux-mode
      (if (member '(ci - "failing") (dashux-state-clauses dashux--current))
          (dashux--commit-state (dashux-remove-clause (dashux--snapshot) '(ci - "failing")))
        (dashux-add-clause '(ci - "failing")))
    (setq magit-dash-pr-dashboard--hide-failing
        (not magit-dash-pr-dashboard--hide-failing))
  (logx-echo "PR dashboard: failing CI %s"
             (if magit-dash-pr-dashboard--hide-failing "hidden" "shown"))
  (if magit-dash-pr-dashboard--all-entries
      (magit-dash-pr-dashboard--apply-current-filters)
    (magit-dash-pr-dashboard-refresh))))

(defun magit-dash-pr-dashboard-fetch-more ()
  "Double the number of PRs requested from GitHub and refresh."
  (interactive)
  (setq magit-dash-pr-dashboard--limit
        (* 2 (or magit-dash-pr-dashboard--limit magit-dash-pr-fetch-limit)))
  (logx-echo "PR dashboard: fetching up to %d PRs" magit-dash-pr-dashboard--limit)
  (magit-dash-pr-dashboard-refresh))

(defun magit-dash-pr-dashboard-clear-filters ()
  "Reset all dashboard filters to their defaults (open PRs) and refresh."
  (interactive)
  (if dashux-mode
      (dashux-reset-to-base)
    (setq-local magit-dash-pr-dashboard--filters
                (magit-dash-pr--scope-filters magit-dash-pr-default-scope))
    (setq magit-dash-pr-dashboard--hide-failing nil)
    (magit-dash-pr-dashboard--update-mode-line)
    (magit-dash-pr-dashboard-refresh)))

(defconst magit-dash-pr-buffer-name "*magit-dash-pr*"
  "Default buffer name for the unfiltered pull request dashboard.")

(defun magit-dash-pr--buffer-name (&optional filters label)
  "Return the PR dashboard buffer name for FILTERS and optional LABEL.
Returns `magit-dash-pr-buffer-name' for the default unfiltered open view,
or `*pr: TAG*' for named or filtered views so multiple views can be kept
open simultaneously.  TAG is the label or filter summary, trimmed to 30
columns; the mode line shows the filter summary only when the name does not
already carry it."
  (let ((tag (cond
              ((and (stringp label) (not (string-empty-p (string-trim label))))
               (string-trim label))
              (filters
               (let ((summary (magit-dash-pr-dashboard--format-filters filters)))
                 (unless (equal summary "open")
                   summary)))
              (t nil))))
    (if tag
        (format "*pr: %s*" (truncate-string-to-width tag 30 nil nil "…"))
      magit-dash-pr-buffer-name)))

(defun magit-dash-pr-dashboard--buffers ()
  "Return all live `magit-dash-pr-dashboard-mode' buffers."
  (seq-filter (lambda (buf)
                (and (buffer-live-p buf)
                     (with-current-buffer buf
                       (derived-mode-p 'magit-dash-pr-dashboard-mode))))
              (buffer-list)))

(defun magit-dash-pr--resolve-dashboard-default-directory (repo-slug &optional context-dir)
  "Resolve `default-directory' for repository-scoped PR dashboard of REPO-SLUG.
If CONTEXT-DIR is within a worktree of that repository, return it.
Otherwise return the repository main checkout root (or first linked worktree)."
  (when repo-slug
    (when-let* ((repo-path (magit-dash-pr-dashboard--find-local-path repo-slug)))
      (let* ((repo-dir (file-name-as-directory (expand-file-name repo-path)))
             (ctx (and context-dir (file-name-as-directory (expand-file-name context-dir))))
             (wts (ignore-errors (magit-dash-pr--git-worktrees repo-dir))))
        (or
         ;; If opened from within a worktree of that repo, use that worktree
         (and ctx
              (seq-some
               (lambda (wt)
                 (when-let* ((path (alist-get 'path wt)))
                   (let ((wt-dir (file-name-as-directory (expand-file-name path))))
                     (and (file-directory-p wt-dir)
                          (string-prefix-p wt-dir ctx)
                          wt-dir))))
               wts))
         ;; Main checkout if available
         (and (file-directory-p repo-dir) repo-dir)
         ;; First linked worktree if main checkout unavailable
         (seq-some
          (lambda (wt)
            (when-let* ((path (alist-get 'path wt)))
              (let ((wt-dir (file-name-as-directory (expand-file-name path))))
                (and (file-directory-p wt-dir) wt-dir))))
          wts))))))

;;;###autoload
(defun magit-dash-pr (&optional repo)
  "Open the GitHub pull request dashboard buffer.
When opened from a repository dashboard window, splits the window beneath.
Aggregates all open PRs by default across repositories, or for REPO
when provided."
  (interactive)
  (magit-dash-gh--check-gh)
  (let* ((orig-buf (current-buffer))
         (orig-dir default-directory)
         (orig-win (selected-window))
         (from-dash (with-current-buffer orig-buf (derived-mode-p 'magit-dash-mode)))
         (buf (get-buffer-create
               (magit-dash-pr--buffer-name
                (when repo (list :state "open" :repo repo))))))
    (with-current-buffer buf
      (magit-dash-pr-dashboard-mode)
      (when repo
        (setq magit-dash-pr-dashboard--filters
              (plist-put (copy-sequence magit-dash-pr-dashboard--filters) :repo repo))
        (when-let* ((resolved-dir (magit-dash-pr--resolve-dashboard-default-directory repo orig-dir)))
          (setq-local default-directory resolved-dir)
          (setq-local magit-dash-pr-dashboard--parent-directory resolved-dir)))
      (magit-dash-pr--adopt-view)
      (magit-dash-pr-dashboard-refresh))
    (if (and from-dash (window-live-p orig-win))
        (let ((pr-win (or (get-buffer-window buf)
                          (split-window orig-win (max 10 (/ (window-total-height orig-win) 2)) 'below))))
          (set-window-buffer pr-win buf)
          (select-window pr-win))
      (pop-to-buffer buf))))

;;;###autoload
(defalias 'magit-dash-pr-dashboard-open #'magit-dash-pr)

(defun magit-dash-pr-dashboard--open-with-filters (filters &optional label)
  "Open a PR dashboard buffer showing pull requests matching FILTERS.
Uses a view-specific buffer name derived from LABEL or FILTERS so multiple
PR views can remain open simultaneously."
  (magit-dash-gh--check-gh)
  (let* ((orig-dir default-directory)
         (clean (copy-sequence filters))
         (hide-failing (and (plist-get clean :hide-failing) t))
         (buf-name (magit-dash-pr--buffer-name clean label))
         (buf (get-buffer-create buf-name)))
    (setq clean (plist-put clean :hide-failing nil))
    (with-current-buffer buf
      (unless (derived-mode-p 'magit-dash-pr-dashboard-mode)
        (magit-dash-pr-dashboard-mode))
      (setq-local magit-dash-pr-dashboard--view-name label)
      (setq-local magit-dash-pr-dashboard--filters clean)
      (setq-local magit-dash-pr-dashboard--hide-failing hide-failing)
      (magit-dash-pr--adopt-view label)
      (magit-dash-pr-dashboard--update-mode-line)
      (when-let* ((repo (plist-get clean :repo))
                  (resolved-dir (magit-dash-pr--resolve-dashboard-default-directory repo orig-dir)))
        (setq-local default-directory resolved-dir)
        (setq-local magit-dash-pr-dashboard--parent-directory resolved-dir))
      (magit-dash-pr-dashboard-refresh))
    (pop-to-buffer buf)))

;;;###autoload
(defun magit-dash-pr-dashboard-open-view (&optional view-key)
  "Open PR dashboard view VIEW-KEY in its own dedicated buffer.
Prompts for a built-in view or saved filter when VIEW-KEY is nil, leaving
existing PR dashboard buffers open for side-by-side comparison."
  (interactive)
  (let ((spec (magit-dash-pr-dashboard--resolve-view-spec view-key "Open PR view: ")))
    (magit-dash-pr-dashboard--open-with-filters (car spec) (cdr spec))))

;;;###autoload
(defun magit-dash-pr-dashboard-switch-buffer ()
  "Switch to an open `magit-dash-pr-dashboard-mode' buffer.
Annotates each buffer with its visible PR count and active filter summary."
  (interactive)
  (let ((bufs (magit-dash-pr-dashboard--buffers)))
    (unless bufs
      (user-error "No PR dashboard buffers are open"))
    (let* ((names (seq-map #'buffer-name bufs))
           (annotate (lambda (name)
                       (if-let* ((b (get-buffer name)))
                           (with-current-buffer b
                             (format "  (%d PRs, %s)"
                                     (length tabulated-list-entries)
                                     (magit-dash-pr-dashboard--format-filters
                                      magit-dash-pr-dashboard--filters
                                      magit-dash-pr-dashboard--hide-failing)))
                         "")))
           (chosen (annotated-completing-read
                    (seq-map (lambda (name) (cons name (funcall annotate name))) names)
                    :prompt "PR dashboard buffer: " :require-match t)))
      (pop-to-buffer (get-buffer chosen)))))

(defun magit-dash-pr-dashboard-clone-view (&optional name)
  "Clone the current PR dashboard's filters into a new buffer named NAME.
Preserves `--hide-failing' so the cloned buffer starts identically while
allowing independent filter adjustments."
  (interactive)
  (unless (derived-mode-p 'magit-dash-pr-dashboard-mode)
    (user-error "Not in a PR dashboard buffer"))
  (let ((buffer (dashux-clone)))
    (when name
      (with-current-buffer buffer
        (setf (dashux-state-name dashux--current) name)
        (setq dashux--base (dashux-copy-state dashux--current))
        (dashux--sync-buffer-name)))
    buffer))

(defun magit-dash-pr-dashboard--current-repo-slug ()
  "Return the OWNER/NAME slug for the repo at point or `default-directory'.
Signals `user-error' when no GitHub repository can be determined."
  (let* ((repo-dir (if (magit-dash--repo-at-point-p)
                       (magit-dash-repo-path (magit-dash--repo-at-point))
                     (or (magit-toplevel) (user-error "Not inside a git repository"))))
         (default-directory repo-dir)
         (info (magit-dash-gh--repo-info))
         (owner (plist-get info :owner))
         (repo  (plist-get info :repo)))
    (unless (and owner repo)
      (user-error "Could not determine GitHub repository for %s" repo-dir))
    (format "%s/%s" owner repo)))

;;;###autoload
(defun magit-dash-pr-dash-all ()
  "Open the PR dashboard showing all open pull requests across repositories."
  (interactive)
  (magit-dash-pr-dashboard--open-with-filters
   (list :state "open" :author "@me" :repo nil :org nil)))

;;;###autoload
(defun magit-dash-pr-dash-mine ()
  "Open the PR dashboard showing your open pull requests across repositories."
  (interactive)
  (magit-dash-pr-dashboard--open-with-filters
   (list :state "open" :author "@me" :repo nil :org nil)))

;;;###autoload
(defun magit-dash-pr-dash-here ()
  "Open the PR dashboard showing open pull requests for the repo at point."
  (interactive)
  (magit-dash-pr-dashboard--open-with-filters
   (list :state "open" :author nil
         :repo (magit-dash-pr-dashboard--current-repo-slug) :org nil)))

;;;###autoload
(defun magit-dash-pr-dash-mine-here ()
  "Open the PR dashboard showing your open pull requests for the repo at point."
  (interactive)
  (magit-dash-pr-dashboard--open-with-filters
   (list :state "open" :author "@me"
         :repo (magit-dash-pr-dashboard--current-repo-slug) :org nil)))

;;;###autoload
(defun magit-dash-pr-dash-conflicts ()
  "Open the PR dashboard showing pull requests with merge conflicts."
  (interactive)
  (magit-dash-pr-dashboard--open-with-filters
   (list :state "open" :conflicts t :author "@me" :repo nil :org nil)))

(defun magit-dash-pr--git-worktrees (repo-dir)
  "Return a list of alists ((path . PATH) (branch . BRANCH) (head . HEAD)).
Checked for REPO-DIR."
  (magit-dash-gh--git-worktrees repo-dir))

(defvar magit-dash-pr--account-logins (make-hash-table :test #'equal)
  "Cache of gh account login by (USER . HOST), or (:default . HOST).
A value is a login string, or a (:pending . TIME) / (:failed . TIME) marker
for a lookup in flight or recently failed.")

(defvar magit-dash-pr--repo-hosts (make-hash-table :test #'equal)
  "Cache of the git remote host by repository directory.")

(defconst magit-dash-pr--login-timeout 20
  "Seconds a default-login lookup may run before it is killed and marked failed.")

(defconst magit-dash-pr--login-retry-seconds 300
  "Seconds a pending or failed default-login lookup suppresses a new one.")

(defun magit-dash-pr-reset-account-logins ()
  "Forget all cached gh logins and remote hosts.
Call this after switching the active `gh auth' account or changing a
repository's configured account, since the default login is cached per host."
  (interactive)
  (clrhash magit-dash-pr--account-logins)
  (clrhash magit-dash-pr--repo-hosts)
  (magit-dash-gh-reset-token-cache))

(defun magit-dash-pr--repo-host (repo)
  "Return the host of REPO's origin remote, or \"github.com\".
The \"github.com\" fallback is not cached when the git lookup fails, so a
later call can still find the real host."
  (let ((dir (cond
              ((and (fboundp 'magit-dash-repo-p) (magit-dash-repo-p repo))
               (magit-dash-repo-path repo))
              ((stringp repo) repo))))
    (if (not (and (stringp dir) (file-directory-p dir)))
        (or (and (fboundp 'magit-dash-repo-p)
                 (magit-dash-repo-p repo)
                 (fboundp 'magit-dash-repo-gh-host)
                 (magit-dash-repo-gh-host repo))
            "github.com")
      (let ((key (directory-file-name (expand-file-name dir))))
        (or (map-elt magit-dash-pr--repo-hosts key)
            (when-let* ((url (ignore-errors
                               (with-temp-buffer
                                 (let ((default-directory key))
                                   (when (zerop (call-process
                                                 "git" nil (list (current-buffer) nil) nil
                                                 "config" "--get" "remote.origin.url"))
                                     (string-trim (buffer-string)))))))
                        ((string-match
                          "\\`\\(?:[[:alpha:]+]+://\\)?\\(?:[^@/]+@\\)?\\([^:/]+\\)[:/]"
                          url)))
              (setf (map-elt magit-dash-pr--repo-hosts key) (match-string 1 url)))
            (and (fboundp 'magit-dash-repo-p)
                 (magit-dash-repo-p repo)
                 (fboundp 'magit-dash-repo-gh-host)
                 (magit-dash-repo-gh-host repo))
            "github.com")))))

(defun magit-dash-pr--account-login (repo)
  "Return the gh login in use for REPO, or nil when not known yet.
Never blocks: a configured account supplies its own login, otherwise the
cached login for the default account on REPO's host is used.  When that is
not cached and REPO is an existing directory, one asynchronous lookup primes
the cache; a pending or failed lookup is not retried for
`magit-dash-pr--login-retry-seconds'."
  (let* ((dir (cond
               ((and (fboundp 'magit-dash-repo-p) (magit-dash-repo-p repo))
                (magit-dash-repo-path repo))
               ((stringp repo) repo)))
         (account (magit-dash-gh--repo-account repo))
         (host (or (plist-get account :host) (magit-dash-pr--repo-host repo)))
         (key (if account
                  (cons (plist-get account :user) host)
                (cons :default host)))
         (cached (map-elt magit-dash-pr--account-logins key)))
    (cond
     ((stringp cached)
      cached)
     (account
      (setf (map-elt magit-dash-pr--account-logins key)
            (plist-get account :user)))
     ((and (stringp dir) (file-directory-p dir)
           (or (null cached)
               (> (float-time (time-since (cdr cached)))
                  magit-dash-pr--login-retry-seconds)))
      (setf (map-elt magit-dash-pr--account-logins key)
            (cons :pending (current-time)))
      (let* ((settled nil)
             (handle (list nil))
             (timer nil)
             (settle (lambda (value)
                       (unless settled
                         (setq settled t)
                         (when (timerp timer)
                           (cancel-timer timer))
                         (setf (map-elt magit-dash-pr--account-logins key) value)))))
        (setq timer (run-with-timer
                     magit-dash-pr--login-timeout nil
                     (lambda ()
                       (unless settled
                         (funcall settle (cons :failed (current-time)))
                         (magit-dash-gh--handle-cancel handle)))))
        (condition-case nil
            (magit-dash-gh--run-process
             (list "api" "user" "--hostname" host "--jq" ".login") dir
             (lambda (output)
               (let ((login (string-trim output)))
                 (funcall settle (if (string-empty-p login)
                                     (cons :failed (current-time))
                                   login))))
             (lambda (&rest _)
               (funcall settle (cons :failed (current-time))))
             nil (lambda () settled) handle)
          (error
           (funcall settle (cons :failed (current-time))))))
      nil))))

(defun magit-dash-pr--entries-prime-dirs (entries &optional fallback-dir)
  "Return unique local repository directories to prime for ENTRIES.
Includes FALLBACK-DIR when it is an existing directory."
  (let ((dirs (seq-keep (lambda (entry)
                          (let ((item (if (and (consp entry) (listp (car entry)))
                                          (car entry)
                                        entry)))
                            (or (plist-get item :repo-dir)
                                (when-let* ((repo (plist-get item :repo)))
                                  (magit-dash-pr-dashboard--find-local-path repo)))))
                        entries)))
    (when (and (stringp fallback-dir) (file-directory-p fallback-dir))
      (push fallback-dir dirs))
    (seq-uniq (delq nil dirs))))

(defun magit-dash-pr--prime-account-logins (&optional dirs)
  "Start gh login and token priming for DIRS, once per account/host.
DIRS defaults to `magit-dash-repo-list' paths, the current repository
directory (including unregistered repos), and any dashboard entry dirs.
Lookups already cached or in flight are not repeated, so this is cheap to
call on every refresh and lets own PRs be named pr-N from first use."
  (let ((targets
         (or dirs
             (append
              (delq nil (list (ignore-errors (magit-dash-gh--repo-dir))))
              (and (boundp 'magit-dash-repo-list)
                   (seq-map #'magit-dash-repo-path magit-dash-repo-list))
              (when (bound-and-true-p tabulated-list-entries)
                (magit-dash-pr--entries-prime-dirs tabulated-list-entries))))))
    (seq-do (lambda (target)
              (magit-dash-pr--account-login target)
              (when-let* ((account (magit-dash-gh--repo-account target))
                          ((fboundp 'magit-dash-gh--prime-account-token-async)))
                (magit-dash-gh--prime-account-token-async
                 (plist-get account :user)
                 (plist-get account :host))))
            (seq-uniq (delq nil targets)))))

(defun magit-dash-pr-own-p (author-login repo)
  "Return non-nil when AUTHOR-LOGIN is the gh account login in use for REPO.
An unknown AUTHOR-LOGIN or account login counts as not own."
  (when-let* (((stringp author-login))
              ((not (string-empty-p author-login)))
              (login (magit-dash-pr--account-login repo)))
    (string-equal-ignore-case author-login login)))

(defun magit-dash-pr-worktree-name (number own-p)
  "Return the worktree directory name for PR NUMBER: pr-N when OWN-P, else cr-N."
  (format (if own-p "pr-%d" "cr-%d") number))

(defun magit-dash-pr--entry-worktree-name (entry repo-dir)
  "Return the worktree name for PR ENTRY in REPO-DIR, by author ownership."
  (when (and (stringp repo-dir) (file-directory-p repo-dir))
    (magit-dash-pr--prime-account-logins (list repo-dir)))
  (magit-dash-pr-worktree-name
   (plist-get entry :number)
   (magit-dash-pr-own-p
    (or (map-nested-elt (plist-get entry :pr) '(author login))
        (plist-get entry :author))
    repo-dir)))

(defun magit-dash-pr--compute-worktree-path (repo-dir name &optional entry)
  "Compute projected worktree path for NAME under REPO-DIR.
Uses `magit-dash-pr-worktree-path-format'.  Primes REPO-DIR's account
login asynchronously when REPO-DIR exists."
  (let* ((repo-dir (expand-file-name repo-dir))
         (repo-base (file-name-nondirectory (directory-file-name repo-dir)))
         (parent (file-name-directory (directory-file-name repo-dir)))
         (fmt magit-dash-pr-worktree-path-format))
    (when (file-directory-p repo-dir)
      (magit-dash-pr--prime-account-logins (list repo-dir)))
    (cond
     ((functionp fmt)
      (funcall fmt repo-dir name entry))
     ((eq fmt 'dot-wt)
      (expand-file-name (concat ".wt/" name) repo-dir))
     ((stringp fmt)
      (let ((s fmt))
        (setq s (replace-regexp-in-string "%r" (directory-file-name repo-dir) s t t))
        (setq s (replace-regexp-in-string "%b" repo-base s t t))
        (setq s (replace-regexp-in-string "%n" name s t t))
        (expand-file-name s repo-dir)))
     ;; default 'sibling
     (t
      (expand-file-name (format "%s-%s" repo-base name) parent)))))

(defun magit-dash-pr--fork-pr-p (pr &optional repo-slug)
  "Return non-nil when PR alist is a cross-repository (fork) PR.
Checks `isCrossRepository' and, when REPO-SLUG (owner/name) is provided,
whether `headRepositoryOwner.login' differs from the base repo owner."
  (when pr
    (or (eq (map-elt pr 'isCrossRepository) t)
        (when-let* ((head-owner (or (map-nested-elt pr '(headRepositoryOwner login))
                                    (let ((o (map-elt pr 'headRepositoryOwner)))
                                      (and (stringp o) o))))
                    (base-owner (and (stringp repo-slug)
                                     (string-match "\\`\\([^/]+\\)/" repo-slug)
                                     (match-string 1 repo-slug))))
          (not (string-equal-ignore-case head-owner base-owner))))))

(defun magit-dash-pr--find-existing-worktree (repo-dir pr-num &optional branch-name preferred-name)
  "Find existing worktree directory for PR-NUM and BRANCH-NAME under REPO-DIR.
Either the pr-N or cr-N name is accepted.  When both exist, the one named
PREFERRED-NAME wins, otherwise pr-N before cr-N.  The main checkout is never
returned, and BRANCH-NAME is ignored when it is generic (main, master,
patch-1 ...; see `magit-dash-pr--generic-branch-p'), because a fork PR from
such a branch says nothing about which worktree is its checkout."
  (when repo-dir
    (let* ((repo-dir (expand-file-name repo-dir))
           (main-dir (if (file-directory-p repo-dir)
                         (expand-file-name (magit-dash-worktree-main-dir repo-dir))
                       repo-dir))
           (repo-base (file-name-nondirectory (directory-file-name main-dir)))
           (parent (file-name-directory (directory-file-name main-dir)))
           (pr-names (let ((names (list (format "pr-%d" pr-num) (format "cr-%d" pr-num))))
                       (if (member preferred-name names)
                           (cons preferred-name (remove preferred-name names))
                         names)))
           (branch-name (and (not (magit-dash-pr--generic-branch-p branch-name main-dir))
                             branch-name))
           (git-wts (seq-filter
                     (lambda (wt)
                       (when-let* ((path (alist-get 'path wt)))
                         (and (file-directory-p path)
                              (not (magit-dash-pr--path-equal-p path repo-dir))
                              (not (magit-dash-pr--path-equal-p path main-dir)))))
                     (ignore-errors (magit-dash-pr--git-worktrees main-dir)))))
      (or
       ;; 1. Git worktrees named for the PR, in preference order
       (seq-some
        (lambda (n)
          (seq-some
           (lambda (wt)
             (let* ((path (alist-get 'path wt))
                    (clean (directory-file-name path))
                    (br (alist-get 'branch wt)))
               (when (or (member br (list n (concat "wt/" n)))
                         (string-suffix-p (concat "/.wt/" n) clean)
                         (string-suffix-p (concat "/" repo-base "-" n) clean))
                 path)))
           git-wts))
        pr-names)
       ;; 2. Git worktrees by head branch name
       (when branch-name
         (seq-some
          (lambda (wt)
            (let* ((path (alist-get 'path wt))
                   (clean (directory-file-name path))
                   (br (alist-get 'branch wt)))
              (when (or (member br (list branch-name (concat "wt/" branch-name)))
                        (string-suffix-p (concat "/.wt/" branch-name) clean)
                        (string-suffix-p (concat "/" repo-base "-" branch-name) clean))
                path)))
          git-wts))
       ;; 3. Candidate directories on disk, only if registered in git worktree list
       (seq-some
        (lambda (dir)
          (when (and dir (file-directory-p dir))
            (when-let* ((wt (seq-find
                             (lambda (wt)
                               (magit-dash-pr--path-equal-p (alist-get 'path wt) dir))
                             git-wts)))
              (alist-get 'path wt))))
        (append
         (seq-map (lambda (n) (expand-file-name (concat ".wt/" n) main-dir)) pr-names)
         (seq-map (lambda (n) (expand-file-name (format "%s-%s" repo-base n) parent)) pr-names)
         (when branch-name
           (list (expand-file-name (concat ".wt/" branch-name) main-dir)
                 (expand-file-name (format "%s-%s" repo-base branch-name) parent)))))))))

(defun magit-dash-pr--worktree-acceptable-p (repo-dir path pr-num &optional entry)
  "Return non-nil when PATH is the pr-N or cr-N worktree location for PR-NUM.
ENTRY is passed to `magit-dash-pr--compute-worktree-path', so a function
valued `magit-dash-pr-worktree-path-format' sees the same entry it does
when the worktree is created."
  (seq-some
   (lambda (own-p)
     (magit-dash-pr--path-equal-p
      path
      (magit-dash-pr--compute-worktree-path
       repo-dir (magit-dash-pr-worktree-name pr-num own-p) entry)))
   '(t nil)))

(defun magit-dash-pr--checkout-slugs (path)
  "Return the lowercased owner/name slugs of every git remote of checkout PATH."
  (when (and path (file-directory-p path))
    (let ((result (with-temp-buffer
                    (setq default-directory (file-name-as-directory (expand-file-name path)))
                    (list (call-process "git" nil (list (current-buffer) nil) nil
                                        "config" "--get-regexp" "\\`remote\\..*\\.url\\'")
                          (buffer-string)))))
      (when (zerop (car result))
        (thread-last
          (split-string (cadr result) "\n" t)
          (seq-keep (lambda (line)
                      (when-let* ((url (cadr (split-string line " " t)))
                                  (pair (magit-dash-gh--owner-repo-from-url url)))
                        (downcase (format "%s/%s" (car pair) (cdr pair)))))))))))

(defun magit-dash-pr--checkout-matches-slug-p (path slug name)
  "Return non-nil when checkout PATH may be the repository SLUG (owner/name).
When PATH has remotes, one of them must be SLUG exactly.  A checkout whose
owner cannot be told (no remote) is accepted only when its directory name is
NAME."
  (let ((slugs (magit-dash-pr--checkout-slugs path)))
    (if slugs
        (member (downcase slug) slugs)
      (string-equal-ignore-case
       (file-name-nondirectory (directory-file-name (expand-file-name path)))
       name))))

(defun magit-dash-pr-dashboard--find-local-path (repo-slug)
  "Return a local checkout path for REPO-SLUG (owner/name), or nil.
The match is on the full owner/name: a checkout of me/proj is never returned
for upstream/proj unless one of its remotes is upstream/proj.  A checkout
listed in `magit-dash-repo-list' matches by its configured repo URL or its
remotes; one whose owner cannot be told (no URL, no remote) matches by name.
The current repository is the fallback, matched the same way."
  (when (and repo-slug (stringp repo-slug))
    (let* ((slug-clean (string-trim repo-slug))
           (qualified (string-match-p "/" slug-clean))
           (repo-name (if (string-match ".*/\\([^/]+\\)$" slug-clean)
                          (match-string 1 slug-clean)
                        slug-clean)))
      (or
       (when (bound-and-true-p magit-dash-repo-list)
         (seq-some
          (lambda (r)
            (when (magit-dash-repo-p r)
              (let* ((rpath (magit-dash-repo-path r))
                     (rrepo (magit-dash-repo-repo r))
                     (rpair (and rrepo (magit-dash-gh--owner-repo-from-url rrepo)))
                     (rslug (and rpair (format "%s/%s" (car rpair) (cdr rpair)))))
                (when (cond
                       (rslug (string-equal-ignore-case rslug slug-clean))
                       (qualified (and rpath
                                       (or (magit-dash-pr--checkout-matches-slug-p
                                            rpath slug-clean repo-name)
                                           (and (null (magit-dash-pr--checkout-slugs rpath))
                                                (string-equal-ignore-case
                                                 (or (magit-dash-repo-name r) "") repo-name)))))
                       (t (or (string-equal-ignore-case (or (magit-dash-repo-name r) "") repo-name)
                              (and rpath (string-equal-ignore-case
                                          (file-name-nondirectory (directory-file-name (expand-file-name rpath)))
                                          repo-name)))))
                  rpath))))
          magit-dash-repo-list))
       (when-let* ((top (and (stringp default-directory)
                             (file-directory-p default-directory)
                             (or (magit-toplevel)
                                 (ignore-errors (magit-dash-gh--repo-dir))))))
         (let ((top-slug (ignore-errors (magit-dash-pr-dashboard--current-repo-slug))))
           (when (cond
                  (qualified (or (and top-slug (string-equal-ignore-case top-slug slug-clean))
                                 (magit-dash-pr--checkout-matches-slug-p top slug-clean repo-name)))
                  (t (string-equal-ignore-case
                      (file-name-nondirectory (directory-file-name (expand-file-name top)))
                      repo-name)))
             top)))))))

(defun magit-dash-pr-dashboard--worktree-path (entry)
  "Return existing or projected worktree path for PR ENTRY."
  (let* ((pr-num (plist-get entry :number))
         (repo (plist-get entry :repo))
         (pr-data (plist-get entry :pr))
         (branch-name (unless (magit-dash-pr--fork-pr-p pr-data repo)
                        (or (and pr-data (map-elt pr-data 'headRefName))
                            (plist-get entry :head-ref))))
         (local-path (or (plist-get entry :repo-dir)
                         (magit-dash-pr-dashboard--find-local-path repo))))
    (when local-path
      (let* ((repo-dir (expand-file-name
                        (if (file-directory-p local-path)
                            (magit-dash-worktree-main-dir local-path)
                          local-path)))
             (name (magit-dash-pr--entry-worktree-name entry repo-dir)))
        (or (magit-dash-pr--find-existing-worktree repo-dir pr-num branch-name name)
            (magit-dash-pr--compute-worktree-path repo-dir name entry))))))

(defun magit-dash-pr-dashboard--worktree-exists-p (entry)
  "Return non-nil if a local worktree directory exists for PR ENTRY."
  (when-let* ((wt-dir (magit-dash-pr-dashboard--worktree-path entry)))
    (file-directory-p wt-dir)))

(defun magit-dash-pr-dashboard--action-directory (entry)
  "Return ENTRY's existing worktree directory, falling back to its repository."
  (let ((worktree (magit-dash-pr-dashboard--worktree-path entry)))
    (file-name-as-directory
     (or (and worktree (file-directory-p worktree) worktree)
         (magit-dash-pr-dashboard--find-local-path (plist-get entry :repo))
         (user-error "No registered local checkout for %s" (plist-get entry :repo))))))

(defun magit-dash-pr-dashboard--update-directory ()
  "Set `default-directory' from the PR row under point."
  (let ((row-dir (when-let* ((entry (tabulated-list-get-id)))
                   (condition-case nil
                       (magit-dash-pr-dashboard--action-directory entry)
                     ((user-error file-missing) nil)))))
    (setq-local default-directory
                (or (seq-find (lambda (dir)
                                (and (stringp dir) (file-directory-p dir)))
                              (list row-dir
                                    magit-dash-pr-dashboard--parent-directory
                                    default-directory
                                    "~/"))
                    "/"))))

(defun magit-dash-pr-dashboard-open-eat (&optional entry)
  "Open Eat in ENTRY's worktree or parent repository."
  (interactive)
  (let ((default-directory
         (magit-dash-pr-dashboard--action-directory
          (or entry (magit-dash-pr-dashboard--entry-at-point)))))
    (unless (fboundp 'eat) (user-error "Eat is unavailable"))
    (eat nil t)))

(defun magit-dash-pr-dashboard-open-agent-shell (&optional entry)
  "Open an agent shell in ENTRY's worktree or parent repository."
  (interactive)
  (let ((default-directory
         (magit-dash-pr-dashboard--action-directory
          (or entry (magit-dash-pr-dashboard--entry-at-point)))))
    (unless (fboundp 'agent-shell) (user-error "Agent-shell is unavailable"))
    (agent-shell)))

(defun magit-dash-pr-dashboard-fix-ci (&optional entry)
  "Dispatch the fix-ci workflow for ENTRY's head branch."
  (interactive)
  (require 'magit-dash-gh-ci)
  (let* ((entry (or entry (magit-dash-pr-dashboard--entry-at-point)))
         (directory (magit-dash-pr-dashboard--action-directory entry))
         (branch (or (map-elt (plist-get entry :pr) 'headRefName)
                     (plist-get entry :head-ref))))
    (unless (and (stringp branch) (not (string-empty-p branch)))
      (user-error "Refresh this PR to fetch its head branch before fixing CI"))
    (magit-dash-ci--dispatch-prompt
     'fix-ci (list :repo (plist-get entry :repo) :branch branch :root directory)
     directory)))

(defun magit-dash-pr-dashboard-open-dired (&optional entry)
  "Open Dired in the worktree for the pull request at point (or ENTRY).
If the worktree does not exist yet, creates it first."
  (interactive)
  (let* ((entry (or entry (magit-dash-pr-dashboard--entry-at-point)))
         (wt-dir (magit-dash-pr-dashboard--worktree-path entry)))
    (if (and wt-dir (file-directory-p wt-dir))
        (dired wt-dir)
      (magit-dash-pr-dashboard-open-worktree entry)
      (when-let* ((dir (magit-dash-pr-dashboard--worktree-path entry)))
        (when (file-directory-p dir)
          (dired dir))))))

(defun magit-dash-pr--resolve-remote-branch (repo pr-num &optional pr-data dir)
  "Resolve the head branch for PR-NUM in REPO from PR-DATA or GitHub."
  (or (and pr-data (map-elt pr-data 'headRefName))
      (when (executable-find "gh")
        (ignore-errors
          (let* ((result (magit-dash-gh--call-process
                          (list "pr" "view" (number-to-string pr-num) "-R" repo
                                "--json" "headRefName,isCrossRepository,headRepositoryOwner")
                          (or dir default-directory)))
                 (parsed (and (zerop (car result))
                              (json-parse-string (cdr result) :object-type 'alist)))
                 (name (and parsed (map-elt parsed 'headRefName))))
            (and (stringp name) (not (string-empty-p name)) name))))
      (format "pr-%d" pr-num)))

(defun magit-dash-pr--pr-merged-p (pr &optional repo pr-num dir)
  "Return non-nil if PR alist (or PR-NUM in REPO) is merged."
  (let* ((state-raw (and pr (map-elt pr 'state)))
         (state (if (stringp state-raw) (upcase state-raw) ""))
         (merged-at (and pr (map-elt pr 'mergedAt))))
    (cond
     ((or (string= state "MERGED")
          (and (stringp merged-at) (not (string-empty-p merged-at)))) t)
     ((string= state "OPEN") nil)
     ((and (or pr-num (map-elt pr 'number)) repo (executable-find "gh"))
      (when-let* ((data (magit-dash-pr--fetch-pr
                         repo (or pr-num (map-elt pr 'number))
                         (or dir default-directory))))
        (magit-dash-pr--pr-merged-p data)))
     (t nil))))

(defconst magit-dash-pr--worktree-pr-fields
  "number,title,headRefName,headRefOid,state,mergedAt,isCrossRepository,headRepositoryOwner"
  "JSON fields requested when fetching PRs for worktree operations.")

(defun magit-dash-pr--fetch-repo-prs (repo &optional state dir)
  "Fetch PRs for REPO and STATE in DIR, or return nil on error."
  (when (executable-find "gh")
    (ignore-errors
      (let ((result (magit-dash-gh--call-process
                     (list "pr" "list" "-R" repo "--state" (or state "open")
                           "--limit" "100" "--json"
                           magit-dash-pr--worktree-pr-fields)
                     (or dir default-directory))))
        (when (zerop (car result))
          (json-parse-string (cdr result) :object-type 'alist :array-type 'list))))))

(defun magit-dash-pr--fetch-pr (repo number dir)
  "Fetch PR NUMBER in REPO using DIR, or return nil on failure."
  (when (executable-find "gh")
    (ignore-errors
      (let ((result (magit-dash-gh--call-process
                     (list "pr" "view" (number-to-string number) "-R" repo "--json"
                           magit-dash-pr--worktree-pr-fields)
                     dir)))
        (when (zerop (car result))
          (json-parse-string (cdr result) :object-type 'alist))))))

(defconst magit-dash-pr--generic-branches
  '("main" "master" "trunk" "develop" "dev" "default")
  "Branch names too common to identify a pull request's checkout.")

(defun magit-dash-pr--generic-branch-p (branch &optional repo-dir)
  "Return non-nil when BRANCH (optional `wt/' prefix) is too generic.
That is a name in `magit-dash-pr--generic-branches', GitHub's default
patch-N, or the origin default branch of REPO-DIR."
  (when (stringp branch)
    (let ((short (string-remove-prefix "wt/" branch)))
      (and (or (member short magit-dash-pr--generic-branches)
               (string-match-p "\\`patch-[0-9]+\\'" short)
               (when-let* ((repo-dir)
                           (head (magit-dash-gh--git-string
                                  repo-dir "symbolic-ref" "--short"
                                  "refs/remotes/origin/HEAD")))
                 (equal short (string-remove-prefix "origin/" head))))
           t))))

(defun magit-dash-pr--worktree-pr-branch (wt)
  "Return the PR head branch name for git worktree WT, or nil.
Prefers the remote tracking branch (remote prefix stripped), then falls
back to the local branch name (without any `wt/' prefix)."
  (let* ((path (alist-get 'path wt))
         (local (alist-get 'branch wt))
         (upstream (when (and path local (file-directory-p path))
                     (ignore-errors
                      (let ((default-directory path))
                       (with-temp-buffer
                         (when (zerop (call-process
                                       "git" nil (list (current-buffer) nil) nil
                                       "rev-parse" "--abbrev-ref" "--symbolic-full-name"
                                       (concat local "@{upstream}")))
                           (let ((ref (string-trim (buffer-string))))
                             (when (string-match "\\`[^/]+/\\(.+\\)\\'" ref)
                               (match-string 1 ref))))))))))
    (or upstream
        (and local (string-remove-prefix "wt/" local)))))

(defun magit-dash-pr--fetch-prs-for-branch (repo branch dir)
  "Fetch all PRs in REPO whose head branch is BRANCH using DIR, or nil."
  (when (and branch (executable-find "gh"))
    (ignore-errors
      (let ((result (magit-dash-gh--call-process
                     (list "pr" "list" "-R" repo "--head" branch "--state" "all"
                           "--limit" "30" "--json"
                           magit-dash-pr--worktree-pr-fields)
                     dir)))
        (when (zerop (car result))
          (json-parse-string (cdr result) :object-type 'alist :array-type 'list))))))

(defun magit-dash-pr--match-worktree-by-branch (wt prs repo dir &optional no-fetch)
  "Return the PR for worktree WT chosen by its head branch name, or nil.
Looks in PRS first, then asks GitHub for PRs on that branch in REPO from DIR
unless NO-FETCH is non-nil.  An open PR wins; otherwise the first PR."
  (when-let* ((branch (magit-dash-pr--worktree-pr-branch wt))
              ((not (magit-dash-pr--generic-branch-p branch dir))))
    (let ((candidates
           (or (seq-filter (lambda (pr) (equal (map-elt pr 'headRefName) branch)) prs)
               (and (not no-fetch)
                    (magit-dash-pr--fetch-prs-for-branch repo branch dir)))))
      (or (seq-find (lambda (pr)
                      (let ((st (map-elt pr 'state)))
                        (and (stringp st) (string-equal (upcase st) "OPEN"))))
                    candidates)
          (car candidates)))))

(defconst magit-dash-pr--worktree-number-regexp
  "\\(?:\\`\\|-\\)\\(?:pr\\|cr\\)-\\(?:[[:alnum:]]+-\\)*\\([0-9]+\\)\\'"
  "Regexp extracting a PR number from a worktree directory name.")

(defun magit-dash-pr--worktree-named-for-p (wt-name number)
  "Return non-nil when WT-NAME is pr-NUMBER or cr-NUMBER, optionally prefixed."
  (seq-some
   (lambda (prefix)
     (string-match-p (format "\\(?:\\`\\|-\\)%s-%d\\'" prefix number) wt-name))
   '("pr" "cr")))

(defun magit-dash-pr--worktree-branch-matches-pr-p (wt pr &optional repo-dir number repo-slug)
  "Return non-nil when worktree WT is on PR's checkout branch.
Its local branch (without a `wt/' prefix) must be pr-N or cr-N for PR's
number (NUMBER overrides it), or PR's head branch, or track that head branch
upstream.  Generic branch names only match non-fork PRs, and the main
checkout of REPO-DIR never matches.  Fork PRs
\(checked via `magit-dash-pr--fork-pr-p' with REPO-SLUG) require pr-N or cr-N."
  (let* ((branch (alist-get 'branch wt))
         (num (or number (map-elt pr 'number)))
         (head (map-elt pr 'headRefName))
         (wt-path (alist-get 'path wt))
         (wt-name (and wt-path (file-name-nondirectory (directory-file-name wt-path))))
         (short (and branch (string-remove-prefix "wt/" branch)))
         (pr-tags (when num (list (format "pr-%d" num) (format "cr-%d" num))))
         (main-dir (and repo-dir (file-directory-p repo-dir)
                        (expand-file-name (magit-dash-worktree-main-dir repo-dir))))
         (fork-p (magit-dash-pr--fork-pr-p pr repo-slug)))
    (and branch
         (not (and repo-dir (magit-dash-pr--path-equal-p wt-path repo-dir)))
         (not (and main-dir (magit-dash-pr--path-equal-p wt-path main-dir)))
         (or (not fork-p)
             (and pr-tags (member short pr-tags))
             (and num wt-name (magit-dash-pr--worktree-named-for-p wt-name num)))
         (or (and pr-tags (member short pr-tags))
             (and head
                  (or (not fork-p)
                      (and (not (magit-dash-pr--generic-branch-p head (or main-dir repo-dir)))
                           (not (magit-dash-pr--generic-branch-p branch (or main-dir repo-dir)))))
                  (or (equal short head)
                      (equal (magit-dash-pr--worktree-pr-branch wt) head))))
         t)))

(defun magit-dash-pr--worktree-corroborates-pr-p (wt pr number)
  "Return non-nil when worktree WT is credibly the checkout of PR (NUMBER).
See `magit-dash-pr--worktree-branch-matches-pr-p': the branch must agree."
  (magit-dash-pr--worktree-branch-matches-pr-p wt pr nil number))

(defun magit-dash-pr--match-worktree-corroborated (wt prs slug repo-dir &optional no-fetch)
  "Return the PR in PRS (or fetched for SLUG) matching worktree WT.
Candidates come from the branch, name and number tiers in turn, and every
candidate from every tier must pass
`magit-dash-pr--worktree-branch-matches-pr-p', so a directory name alone
never selects a PR.  When NO-FETCH is non-nil, avoid GitHub lookups."
  (let* ((wt-name (file-name-nondirectory (directory-file-name (alist-get 'path wt))))
         (number (when (string-match magit-dash-pr--worktree-number-regexp wt-name)
                   (string-to-number (match-string 1 wt-name))))
         (open-prs (seq-filter (lambda (pr)
                                 (equal (upcase (or (map-elt pr 'state) "")) "OPEN"))
                               prs)))
    (seq-some
     (lambda (tier)
       (when-let* ((pr (funcall tier))
                   ((magit-dash-pr--worktree-branch-matches-pr-p wt pr repo-dir nil slug)))
         pr))
     (list (lambda () (magit-dash-pr--match-worktree-by-branch wt prs slug repo-dir no-fetch))
           (lambda () (magit-dash-pr--match-worktree-to-pr wt open-prs))
           (lambda ()
             (when number
               (or (seq-find (lambda (pr) (equal (map-elt pr 'number) number)) prs)
                   (and (not no-fetch)
                        (magit-dash-pr--fetch-pr slug number repo-dir)))))
           (lambda () (magit-dash-pr--match-worktree-to-pr wt prs))))))

(cl-defun magit-dash-pr--discover-worktrees
    (repo-dir &key slug (with-prs t) prs (no-fetch nil)
              (include-main nil) (include-missing nil)
              (check-dirty t) (check-git-merged nil)
              (ignore-pr-errors nil))
  "Discover git worktrees of REPO-DIR and match them to pull requests.
Returns a list of plists, one per selected worktree, with keys
`:worktree', `:wt', `:repo-dir', `:slug', `:branch', `:head',
`:is-main', `:exists', `:dirty', `:pr', `:pr-number', `:pr-state',
and `:pr-merged'.

SLUG overrides the GitHub `owner/name' slug.  When WITH-PRS is nil,
no PR lookups or matching are performed.  PRS may supply pre-fetched
PR alists.  NO-FETCH avoids per-worktree GitHub fallbacks.
INCLUDE-MAIN and INCLUDE-MISSING control whether the main checkout
and non-existent worktree directories are retained.  CHECK-DIRTY
populates `:dirty' via `magit-dash-worktree-dirty-many';
CHECK-GIT-MERGED populates `:pr-merged' for branches merged into the
default branch; IGNORE-PR-ERRORS suppresses PR fetch errors."
  (let* ((repo-dir (expand-file-name repo-dir))
         (slug (or slug
                   (ignore-errors
                     (let ((default-directory repo-dir))
                       (magit-dash-pr-dashboard--current-repo-slug)))
                   (file-name-nondirectory (directory-file-name repo-dir))))
         (all-wts (magit-dash-pr--git-worktrees repo-dir))
         (selected
          (seq-keep
           (lambda (wt)
             (when-let* ((wt-path (alist-get 'path wt)))
               (let ((main-p (magit-dash-pr--path-equal-p wt-path repo-dir))
                     (exists-p (file-directory-p wt-path)))
                 (when (and (or include-main (not main-p))
                            (or include-missing exists-p))
                   (list :wt wt
                         :path wt-path
                         :main-p main-p
                         :exists-p exists-p)))))
           all-wts))
         (prs (when with-prs
                (or prs
                    (if ignore-pr-errors
                        (ignore-errors (magit-dash-pr--fetch-repo-prs slug "all" repo-dir))
                      (magit-dash-pr--fetch-repo-prs slug "all" repo-dir)))))
         (dirty-alist
          (when check-dirty
            (magit-dash-worktree-dirty-many
             (seq-keep (lambda (item)
                         (unless (plist-get item :main-p)
                           (plist-get item :path)))
                       selected))))
         (git-merged
          (when-let* ((check-git-merged)
                      (def-branch (ignore-errors
                                    (let ((default-directory repo-dir))
                                      (magit-dash-gh--default-branch)))))
            (magit-dash-gh--git-merged-branches def-branch repo-dir))))
    (seq-map
     (lambda (item)
       (let* ((wt (plist-get item :wt))
              (wt-path (plist-get item :path))
              (main-p (plist-get item :main-p))
              (exists-p (plist-get item :exists-p))
              (wt-branch (alist-get 'branch wt))
              (wt-head (alist-get 'head wt))
              (dirty (and check-dirty (not main-p)
                          (not (null (cdr (assoc wt-path dirty-alist))))))
              (matched-pr (and with-prs (not main-p)
                               (or prs (not no-fetch))
                               (magit-dash-pr--match-worktree-corroborated
                                wt prs slug repo-dir no-fetch)))
              (pr-num (and matched-pr (map-elt matched-pr 'number)))
              (pr-state (and matched-pr (map-elt matched-pr 'state)))
              (pr-merged
               (or (and matched-pr
                        (if no-fetch
                            (magit-dash-pr--pr-merged-p matched-pr)
                          (magit-dash-pr--pr-merged-p matched-pr slug pr-num repo-dir)))
                   (and check-git-merged wt-branch git-merged
                        (not (null (member wt-branch git-merged)))))))
         (list :worktree wt-path
               :wt wt
               :repo-dir repo-dir
               :slug slug
               :branch wt-branch
               :head wt-head
               :is-main main-p
               :exists exists-p
               :dirty dirty
               :pr matched-pr
               :pr-number pr-num
               :pr-state pr-state
               :pr-merged pr-merged)))
     selected)))

(defun magit-dash-pr--find-corroborated-worktree (repo-dir number pr &optional repo-slug preferred-name)
  "Return the git worktree alist for PR (NUMBER) in REPO-DIR, or nil.
Uses `magit-dash-pr--find-existing-worktree', then requires that the path be
a linked worktree of REPO-DIR on PR's branch.  REPO-SLUG and PREFERRED-NAME
control fork detection and pr-N vs cr-N preference."
  (let ((main-dir (if (and repo-dir (file-directory-p repo-dir))
                      (expand-file-name (magit-dash-worktree-main-dir repo-dir))
                    repo-dir)))
    (when-let* ((branch-hint (unless (magit-dash-pr--fork-pr-p pr repo-slug)
                               (map-elt pr 'headRefName)))
                (path (magit-dash-pr--find-existing-worktree
                       main-dir number branch-hint preferred-name))
                (wt (seq-find (lambda (wt)
                                (magit-dash-pr--path-equal-p (alist-get 'path wt) path))
                              (magit-dash-pr--git-worktrees main-dir)))
                ((magit-dash-pr--worktree-branch-matches-pr-p
                  wt pr main-dir number repo-slug)))
      wt)))

(defun magit-dash-pr--match-worktree-to-pr (wt prs)
  "Match git worktree WT to a pull request in PRS alist list.
Matches by branch name (headRefName, pr-NUM, wt/...) or worktree directory name.
Returns matching PR alist or nil."
  (let ((wt-branch (alist-get 'branch wt))
        (wt-path (alist-get 'path wt)))
    (when (and wt-path (file-directory-p wt-path))
      (let ((wt-name (file-name-nondirectory (directory-file-name wt-path))))
        (seq-some
         (lambda (pr)
           (let* ((num (map-elt pr 'number))
                  (head (map-elt pr 'headRefName))
                  (pr-tags (when num (list (format "pr-%d" num) (format "cr-%d" num)))))
             (when (or (and head (or (equal wt-branch head)
                                     (equal wt-branch (concat "wt/" head))
                                     (equal wt-name head)
                                     (string-suffix-p (concat "-" head) wt-name)))
                       (seq-some (lambda (tag)
                                   (or (equal wt-branch tag)
                                       (equal wt-branch (concat "wt/" tag))))
                                 pr-tags)
                       (and num (magit-dash-pr--worktree-named-for-p wt-name num)))
               pr)))
         prs)))))

(defun magit-dash-pr--path-equal-p (path-a path-b)
  "Return non-nil if PATH-A and PATH-B refer to the same location."
  (when (and path-a path-b)
    (let ((exp-a (directory-file-name (expand-file-name path-a)))
          (exp-b (directory-file-name (expand-file-name path-b)))
          (true-a (ignore-errors (directory-file-name (file-truename path-a))))
          (true-b (ignore-errors (directory-file-name (file-truename path-b)))))
      (or (string= exp-a exp-b)
          (and true-a true-b (string= true-a true-b))
          (ignore-errors (file-equal-p path-a path-b))))))

(defun magit-dash-pr--move-worktree (repo-dir old-path new-path)
  "Move git worktree from OLD-PATH to NEW-PATH in REPO-DIR.
Returns NEW-PATH on success, nil on failure."
  (let* ((repo-dir (expand-file-name repo-dir))
         (old-path (expand-file-name old-path))
         (new-path (expand-file-name new-path))
         (parent (file-name-directory (directory-file-name new-path))))
    (when (file-exists-p new-path)
      (user-error "Destination worktree path already exists: %s" new-path))
    (when parent
      (make-directory parent t))
    (let ((exit-code (magit-dash-gh--git-exit repo-dir "worktree" "move" old-path new-path)))
      (if (zerop exit-code)
          (progn
            (magit-dash-worktree-symlink-worktree new-path repo-dir)
            (magit-dash-review-json-relocate-worktree repo-dir old-path new-path)
            new-path)
        (logx-error :cat 'magit-dash.pr
                    :msg (format "magit-gh: failed to move worktree %s -> %s (exit %d)"
                                 old-path new-path exit-code)
                    :from old-path
                    :to new-path
                    :exit-code exit-code
                    :echo t)
        nil))))

;;;###autoload
(defun magit-dash-pr-delete-worktree (wt-path &optional repo-dir pushed-oid risks-confirmed)
  "Safely remove the worktree at WT-PATH for REPO-DIR.
Refuses to delete if WT-PATH contains uncommitted changes.  Also refuses,
unless the user confirms (or RISKS-CONFIRMED is non-nil because the caller
already asked), when `magit-dash-worktree-risks' reports unpublished commits
\(none when HEAD is PUSHED-OID) or ignored files that are not build output.
Preserves the underlying branch until branch pruning."
  (let* ((wt-path (expand-file-name wt-path))
         (repo-dir (expand-file-name
                    (or repo-dir (magit-dash-worktree-main-dir wt-path)))))
    (when (magit-dash-worktree-uncommitted-changes-p wt-path)
      (user-error "Cannot delete worktree %s: contains uncommitted changes" wt-path))
    (when-let* ((risks (magit-dash-worktree-risks wt-path pushed-oid))
                ((not risks-confirmed))
                ((not (magit-dash-worktree-confirm-risks wt-path risks))))
      (user-error "Not deleting worktree %s: %s" wt-path (string-join risks "; ")))
    (let ((exit-code (magit-dash-gh--git-exit repo-dir "worktree" "remove" wt-path)))
      (if (zerop exit-code)
          (progn
            (magit-dash-gh--git-exit repo-dir "worktree" "prune")
            (logx-info :cat 'magit-dash.pr
                       :msg (format "magit-gh: deleted worktree at %s (branch preserved)" wt-path)
                       :path wt-path
                       :echo t)
            t)
        (user-error "Failed to remove worktree %s (git exit %d)" wt-path exit-code)))))

(defun magit-dash-pr--create-worktree-for-entry (entry &optional switch)
  "Create a git worktree for single PR ENTRY plist.
Same-repository PRs reuse their head branch and track it on origin,
preserving existing local commits.  Worktree names remain pr-N or cr-N.
When SWITCH is non-nil, switches to the worktree's magit status buffer."
  (let* ((pr-num (plist-get entry :number))
         (repo (plist-get entry :repo))
         (raw-pr (plist-get entry :pr))
         (local-path (or (plist-get entry :repo-dir)
                         (magit-dash-pr-dashboard--find-local-path repo)
                         (let ((prompt-path (read-directory-name (format "Local repository path for %s: " repo))))
                           (if (and prompt-path (file-directory-p prompt-path))
                               (expand-file-name prompt-path)
                             (user-error "No registered local checkout for %s" repo)))))
         (repo-dir (expand-file-name
                    (if (file-directory-p local-path)
                        (magit-dash-worktree-main-dir local-path)
                      local-path)))
         (pr-data (progn
                    (when (file-directory-p repo-dir)
                      (magit-dash-pr--prime-account-logins (list repo-dir)))
                    (or (and (map-elt raw-pr 'headRefName) raw-pr)
                        (and repo pr-num (magit-dash-pr--fetch-pr repo pr-num repo-dir))
                        raw-pr)))
         (repo-base (file-name-nondirectory (directory-file-name repo-dir)))
         (branch-name (magit-dash-pr--resolve-remote-branch repo pr-num pr-data repo-dir))
         (same-repo-p (and (map-elt pr-data 'headRefName)
                           (not (magit-dash-pr--fork-pr-p pr-data repo))))
         (target-name (magit-dash-pr--entry-worktree-name entry repo-dir))
         (corroborate-pr (or pr-data
                             (and branch-name
                                  (list (cons 'number pr-num)
                                        (cons 'headRefName branch-name)))))
         (existing (if corroborate-pr
                       (alist-get 'path (magit-dash-pr--find-corroborated-worktree
                                         repo-dir pr-num corroborate-pr repo target-name))
                     (magit-dash-pr--find-existing-worktree
                      repo-dir pr-num nil target-name)))
         (local-branch (if (and (not same-repo-p)
                                (or (magit-dash-pr--generic-branch-p branch-name repo-dir)
                                    (magit-dash-gh--git-ok-p
                                     repo-dir "rev-parse" "--verify" "--quiet"
                                     (concat "refs/heads/" branch-name))))
                           target-name
                         branch-name))
         (target-path (magit-dash-pr--compute-worktree-path repo-dir target-name entry))
         (wt-dir (or existing target-path)))
    ;; A pr-N or cr-N checkout is accepted as is; only offer to rename
    ;; worktrees whose name is not a PR name at all.
    (when (and existing
               (not (magit-dash-pr--worktree-acceptable-p repo-dir existing pr-num entry)))
      (if (y-or-n-p (format "Worktree '%s' does not match PR #%d format ('%s'). Rename it? "
                            (file-name-nondirectory (directory-file-name existing))
                            pr-num
                            (file-name-nondirectory (directory-file-name target-path))))
          (when (magit-dash-pr--move-worktree repo-dir existing target-path)
            (setq wt-dir target-path))
        (setq wt-dir existing)))
    (cond
     (existing
      (if switch
          (progn
            (logx-echo "magit-gh: opening existing worktree at %s" wt-dir)
            (magit-status-setup-buffer wt-dir))
        (logx-echo "magit-gh: worktree for PR #%d already exists at %s" pr-num wt-dir)
        wt-dir))
     ((and wt-dir (file-directory-p wt-dir))
      (user-error "Cannot create worktree for PR #%d: %s already exists" pr-num wt-dir))
     (t
      (logx-echo "magit-gh: fetching PR #%d (%s) in %s..." pr-num branch-name repo-base)
      (let ((default-directory repo-dir))
        (let ((refspec (if same-repo-p
                           (format "refs/heads/%s:refs/remotes/origin/%s"
                                   branch-name branch-name)
                         (format "pull/%d/head:%s" pr-num local-branch))))
          (unless (= 0 (magit-call-git "fetch" "origin" refspec))
            (user-error "Failed to fetch PR #%d into %s" pr-num local-branch)))
        (when same-repo-p
          (let* ((upstream (concat "origin/" branch-name))
                 (exit-code
                  (if (magit-dash-gh--git-ok-p
                       repo-dir "rev-parse" "--verify" "--quiet"
                       (concat "refs/heads/" local-branch))
                      (magit-call-git "branch" (concat "--set-upstream-to=" upstream)
                                      local-branch)
                    (magit-call-git "branch" "--track" local-branch upstream))))
            (unless (zerop exit-code)
              (user-error "Failed to track %s with %s" upstream local-branch))))
        (let ((parent (file-name-directory (directory-file-name wt-dir))))
          (when parent
            (ignore-errors (make-directory parent t))))
        (let ((exit-code (magit-call-git "worktree" "add" wt-dir local-branch)))
          (if (= exit-code 0)
              (progn
                (magit-dash-worktree-symlink-worktree wt-dir repo-dir)
                (logx-info :cat 'magit-dash.pr
                           :msg (format "magit-gh: %s worktree for PR #%d at %s"
                                        (if switch "opened" "created") pr-num wt-dir)
                           :pr pr-num
                           :path wt-dir
                           :echo t)
                (when (derived-mode-p 'magit-dash-pr-dashboard-mode)
                  (magit-dash-pr-dashboard--rebuild-entries))
                (if switch
                    (magit-status-setup-buffer wt-dir)
                  wt-dir))
            (user-error "Failed to create worktree at %s (exit %d)" wt-dir exit-code))))))))

;;;###autoload
(defun magit-dash-pr-dashboard-create-worktree (&optional entry switch)
  "Create a git worktree for the pull request at point (or ENTRY), or marked PRs.
If PRs are marked in the dashboard and ENTRY is nil, creates worktrees for all
marked PRs and clears marks.
When SWITCH is non-nil, switches to the worktree's magit status buffer."
  (interactive)
  (let ((marked (and (null entry)
                     (derived-mode-p 'magit-dash-pr-dashboard-mode)
                     (magit-dash-pr-dashboard--marked-or-at-point-entries))))
    (if marked
        (let* ((to-create (seq-filter
                           (lambda (e)
                             (let* ((repo (plist-get e :repo))
                                    (num (plist-get e :number))
                                    (pr (or (plist-get e :pr)
                                            (when-let* ((hr (plist-get e :head-ref)))
                                              (list (cons 'number num)
                                                    (cons 'headRefName hr)))))
                                    (path (magit-dash-pr-dashboard--find-local-path repo)))
                               (not (and path
                                         (if pr
                                             (magit-dash-pr--find-corroborated-worktree
                                              path num pr repo)
                                           (magit-dash-pr--find-existing-worktree path num))))))
                           marked))
               (skipped (- (length marked) (length to-create)))
               (created 0)
               (failed 0))
          (seq-do (lambda (m-entry)
                    (condition-case err
                        (progn
                          (magit-dash-pr--create-worktree-for-entry m-entry nil)
                          (setq created (1+ created)))
                      (error
                       (logx-error :cat 'magit-dash.pr
                                   :msg (format "magit-gh: failed to create worktree for PR #%d: %s"
                                                (plist-get m-entry :number) (error-message-string err))
                                   :pr (plist-get m-entry :number)
                                   :error (error-message-string err)
                                   :echo t)
                       (setq failed (1+ failed)))))
                  to-create)
          (setq magit-dash-pr-dashboard--marked-entries nil)
          (magit-dash-pr-dashboard--rebuild-entries)
          (logx-info :cat 'magit-dash.pr
                     :msg (format "magit-gh: created %d worktree(s) for marked PRs (%d already existed, %d failed)"
                                  created skipped failed)
                     :created created
                     :skipped skipped
                     :failed failed
                     :echo t))
      (magit-dash-pr--create-worktree-for-entry
       (or entry (magit-dash-pr-dashboard--entry-at-point))
       switch))))

;;;###autoload
(defun magit-dash-pr-dashboard-open-worktree (&optional entry)
  "Create and open a git worktree for the pull request at point (or ENTRY).
If a worktree for this PR already exists, switches to its magit status buffer.
Otherwise, fetches the remote PR branch into a local branch mirroring its remote
name, creates the worktree directory, and opens its magit status buffer."
  (interactive)
  (magit-dash-pr--create-worktree-for-entry
   (or entry (magit-dash-pr-dashboard--entry-at-point))
   t))

;;;###autoload
(defalias 'magit-dash-pr-create-worktree #'magit-dash-pr-dashboard-create-worktree)

(defun magit-dash-pr--confirm-delete (path prompt-p label risks)
  "Return non-nil when the worktree at PATH may be deleted.
LABEL describes the worktree and its closed PR.  With RISKS (see
`magit-dash-worktree-risks') the answer must be an explicit yes to a prompt
that lists them, and without PROMPT-P it is always nil: a risky worktree is
never deleted unattended."
  (cond
   (risks
    (and prompt-p (magit-dash-worktree-confirm-risks path risks)))
   (prompt-p
    (y-or-n-p (format "%s has no uncommitted changes. Delete worktree? (branch preserved) "
                      label)))
   (t t)))

;;;###autoload
(defun magit-dash-pr-review-worktrees (&optional repo-dir prompt-p prs merged-only)
  "Review existing worktrees in REPO-DIR against GitHub pull requests.
Prompts to rename worktrees that do not match the configured PR naming format,
and prompts to delete worktrees for merged PRs.  A worktree is skipped when it
has uncommitted changes, and deleted only after an explicit yes when it has
unpublished commits or non-build ignored files (never without PROMPT-P).
A worktree matches a PR only when its branch does too.
Leaves branches intact until branch pruning.
PROMPT-P specifies whether to prompt for actions (defaults to interactive).
PRS can be an existing list of PR alists to avoid refetching.
When MERGED-ONLY is non-nil, only checks and cleans worktrees for merged PRs.
Returns a plist with :renamed, :deleted, :matching, and :skipped counts."
  (interactive (list nil t nil nil))
  (let* ((prompt-p (if (called-interactively-p 'interactive) t prompt-p))
         (repo-dir (expand-file-name
                    (magit-dash-worktree-main-dir
                     (or repo-dir (magit-dash-worktree-main-dir) default-directory))))
         (slug (or (ignore-errors
                     (let ((default-directory repo-dir))
                       (magit-dash-pr-dashboard--current-repo-slug)))
                   (file-name-nondirectory (directory-file-name repo-dir))))
         (prs (or prs (magit-dash-pr--fetch-repo-prs slug "all" repo-dir)))
         (git-wts (magit-dash-pr--git-worktrees repo-dir))
         (counts (list :renamed 0 :deleted 0 :matching 0 :skipped 0)))
    (seq-do
     (lambda (wt)
       (let* ((wt-path (alist-get 'path wt)))
         (unless (or (null wt-path)
                     (magit-dash-pr--path-equal-p wt-path repo-dir)
                     (not (file-directory-p wt-path)))
           (let* ((wt-name (file-name-nondirectory (directory-file-name wt-path)))
                  (number (when (string-match magit-dash-pr--worktree-number-regexp wt-name)
                            (string-to-number (match-string 1 wt-name))))
                  (matched (magit-dash-pr--match-worktree-corroborated wt prs slug repo-dir)))
             (when (and (null matched) number)
               (logx-notice :cat 'magit-dash.pr
                            :msg (format "magit-gh: could not find PR #%d for worktree %s; skipping" number wt-name)
                            :pr number
                            :worktree wt-name)
               (plist-put counts :skipped (1+ (plist-get counts :skipped))))
             (when matched
               (let* ((pr-num (map-elt matched 'number))
                      (state-raw (map-elt matched 'state))
                      (state (if (stringp state-raw) (upcase state-raw) ""))
                      (merged-p (magit-dash-pr--pr-merged-p matched slug pr-num repo-dir))
                      (closed-p (or merged-p (string= state "CLOSED"))))
                 (cond
                  ;; Case 1: PR has merged or closed
                  (closed-p
                   (let* ((pr-label (if pr-num (format "PR #%d" pr-num) "PR"))
                          (status-desc (if merged-p "merged" "closed"))
                          (head-oid (map-elt matched 'headRefOid))
                          (dirty (magit-dash-worktree-uncommitted-changes-p wt-path))
                          (risks (and (not dirty)
                                      (magit-dash-worktree-risks wt-path head-oid))))
                     (cond
                      (dirty
                       (logx-notice :cat 'magit-dash.pr
                                    :msg (format "magit-gh: worktree %s (%s %s) has uncommitted changes; skipping"
                                                 wt-name pr-label status-desc)
                                    :worktree wt-name)
                       (plist-put counts :skipped (1+ (plist-get counts :skipped))))
                      ((magit-dash-pr--confirm-delete
                        wt-path prompt-p
                        (format "%s is %s and worktree '%s' (branch '%s')"
                                pr-label status-desc wt-name (or (alist-get 'branch wt) "detached"))
                        risks)
                       (magit-dash-pr-delete-worktree wt-path repo-dir head-oid (and risks t))
                       (plist-put counts :deleted (1+ (plist-get counts :deleted))))
                      (t
                       (when risks
                         (logx-notice :cat 'magit-dash.pr
                                      :msg (format "magit-gh: worktree %s (%s %s) has %s; skipping"
                                                   wt-name pr-label status-desc (string-join risks "; "))
                                      :worktree wt-name))
                       (plist-put counts :skipped (1+ (plist-get counts :skipped)))))))
                  ;; Case 2: PR is open - check path match (skipped when merged-only)
                  ((and (not merged-only) (string= state "OPEN") pr-num)
                   (let* ((entry (list :number pr-num :pr matched))
                          (target-path (magit-dash-pr--compute-worktree-path
                                        repo-dir
                                        (magit-dash-pr--entry-worktree-name entry repo-dir)
                                        entry)))
                     (cond
                      ((or (magit-dash-pr--path-equal-p wt-path target-path)
                           (magit-dash-pr--worktree-acceptable-p repo-dir wt-path pr-num entry))
                       (plist-put counts :matching (1+ (plist-get counts :matching))))
                      ((or (not prompt-p)
                           (y-or-n-p (format "Worktree '%s' does not match PR #%d format ('%s'). Rename it to match? "
                                             wt-name pr-num
                                             (file-name-nondirectory (directory-file-name target-path)))))
                       (if (magit-dash-pr--move-worktree repo-dir wt-path target-path)
                           (plist-put counts :renamed (1+ (plist-get counts :renamed)))
                         (plist-put counts :skipped (1+ (plist-get counts :skipped)))))
                      (t
                       (plist-put counts :skipped (1+ (plist-get counts :skipped))))))))))))))
     git-wts)
    (logx-info :cat 'magit-dash.pr
               :msg (if merged-only
                        (format "magit-gh: clean merged worktrees for %s — %d deleted, %d skipped"
                                slug (plist-get counts :deleted) (plist-get counts :skipped))
                      (format "magit-gh: reviewed worktrees for %s — %d renamed, %d deleted, %d matching, %d skipped"
                              slug
                              (plist-get counts :renamed)
                              (plist-get counts :deleted)
                              (plist-get counts :matching)
                              (plist-get counts :skipped)))
               :repo slug
               :deleted (plist-get counts :deleted)
               :skipped (plist-get counts :skipped)
               :echo t)
    counts))

;;;###autoload
(defun magit-dash-pr-clean-merged-worktrees (&optional repo-dir prompt-p)
  "Delete worktrees for merged PRs in REPO-DIR when clean.
Refuses to delete any worktree with uncommitted changes, and never deletes
one with unpublished commits or non-build ignored files without PROMPT-P and
an explicit yes.  Leaves local branches intact until branch pruning.
PROMPT-P specifies whether to prompt before deleting each clean worktree."
  (interactive (list nil t))
  (let ((counts (magit-dash-pr-review-worktrees repo-dir prompt-p nil t)))
    (list :deleted (plist-get counts :deleted)
          :skipped (plist-get counts :skipped))))

(defun magit-dash-pr--clean-worktree-for-entry (entry &optional prompt-p)
  "Clean worktree for single PR ENTRY plist if it exists and is safe to delete.
The worktree must be on the PR's branch.  Returns `:deleted', `:skipped', or
`:none'.  Unpublished commits or non-build ignored files need PROMPT-P and an
explicit yes."
  (let* ((pr-num (plist-get entry :number))
         (repo (plist-get entry :repo))
         (raw-pr (plist-get entry :pr))
         (local-path (or (plist-get entry :repo-dir)
                         (magit-dash-pr-dashboard--find-local-path repo)))
         (repo-dir (and local-path (expand-file-name (magit-dash-worktree-main-dir local-path))))
         (entry-state (upcase (or (plist-get entry :state)
                                  (and raw-pr (map-elt raw-pr 'state))
                                  "")))
         (fetched (when (and repo pr-num repo-dir
                             (not (map-elt raw-pr 'headRefOid))
                             (not (string= entry-state "OPEN"))
                             (or (null raw-pr) (file-directory-p repo-dir)))
                    (magit-dash-pr--fetch-pr repo pr-num repo-dir)))
         (pr-data (if fetched
                      (append fetched raw-pr)
                    raw-pr))
         (branch-name (or (and pr-data (map-elt pr-data 'headRefName))
                          (plist-get entry :head-ref)))
         (wt (and repo-dir
                  (magit-dash-pr--find-corroborated-worktree
                   repo-dir pr-num
                   (or pr-data (list (cons 'number pr-num) (cons 'headRefName branch-name))))))
         (wt-path (alist-get 'path wt)))
    (if (not (and wt-path (file-directory-p wt-path)))
        :none
      (let* ((wt-name (file-name-nondirectory (directory-file-name wt-path)))
             (state-raw (or (plist-get entry :state) (and pr-data (map-elt pr-data 'state))))
             (state (if (stringp state-raw) (upcase state-raw) ""))
             (merged-p (magit-dash-pr--pr-merged-p pr-data repo pr-num repo-dir))
             (closed-p (or merged-p (string= state "CLOSED")))
             (head-oid (and pr-data (map-elt pr-data 'headRefOid)))
             (dirty (and closed-p (magit-dash-worktree-uncommitted-changes-p wt-path)))
             (risks (and closed-p (not dirty)
                         (magit-dash-worktree-risks wt-path head-oid))))
        (cond
         ((not closed-p) :skipped)
         (dirty
          (logx-notice :cat 'magit-dash.pr
                       :msg (format "magit-gh: worktree %s (PR #%d) has uncommitted changes; skipping"
                                    wt-name pr-num)
                       :worktree wt-name
                       :pr pr-num)
          :skipped)
         ((magit-dash-pr--confirm-delete
           wt-path prompt-p
           (format "PR #%d is %s and worktree '%s' (branch '%s')"
                   pr-num (if merged-p "merged" "closed") wt-name
                   (or branch-name "detached"))
           risks)
          (magit-dash-pr-delete-worktree wt-path repo-dir head-oid (and risks t))
          :deleted)
         (t
          (when risks
            (logx-notice :cat 'magit-dash.pr
                         :msg (format "magit-gh: worktree %s (PR #%d) has %s; skipping"
                                      wt-name pr-num (string-join risks "; "))
                         :worktree wt-name
                         :pr pr-num))
          :skipped))))))

;;;###autoload
(defun magit-dash-pr-create-all-worktrees (&optional repo-dir)
  "Plan worktrees for all of your open PRs in REPO-DIR.
Without REPO-DIR, use the repository of the current PR dashboard."
  (interactive)
  (if repo-dir
      (magit-dash-pr-worktrees-plan repo-dir)
    (magit-dash-pr-dashboard-create-all-worktrees)))

(defun magit-dash-pr-dashboard--repo-path-at-point ()
  "Return registered local repository path for PR at point.
Signals `user-error' when not found."
  (let* ((entry (magit-dash-pr-dashboard--entry-at-point))
         (repo (plist-get entry :repo)))
    (or (magit-dash-pr-dashboard--find-local-path repo)
        (user-error "No registered local checkout for %s" repo))))

(defun magit-dash-pr-dashboard-review-worktrees ()
  "Review worktrees for the pull request / repository at point in dashboard."
  (interactive)
  (magit-dash-pr-review-worktrees (magit-dash-pr-dashboard--repo-path-at-point) t)
  (magit-dash-pr-dashboard--rebuild-entries))

(defun magit-dash-pr-dashboard-clean-merged-worktrees ()
  "Plan deleting worktrees of marked PRs, or of every merged PR in the repo.
The plan opens in a `hitl-plan' review buffer; nothing is deleted until you
execute it there."
  (interactive)
  (if-let* ((marked (and (derived-mode-p 'magit-dash-pr-dashboard-mode)
                         (magit-dash-pr-dashboard--marked-or-at-point-entries))))
      (let ((targets (seq-keep #'magit-dash-worktree-clean-entry-target marked)))
        (setq magit-dash-pr-dashboard--marked-entries nil)
        (magit-dash-pr-dashboard--rebuild-entries)
        (magit-dash-worktree-clean-plan-targets targets "Delete worktrees of marked PRs"))
    (magit-dash-worktree-clean-plan (magit-dash-pr-dashboard--repo-path-at-point))))

(defun magit-dash-pr-dashboard-create-all-worktrees ()
  "Plan worktrees for all of your open PRs in the dashboard's repository.
The repository is the view's repo filter, else that of the PR at point."
  (interactive)
  (unless (derived-mode-p 'magit-dash-pr-dashboard-mode)
    (user-error "Open a PR dashboard and run this command in its buffer"))
  (magit-dash-pr-worktrees-plan
   (or (when-let* ((repo (plist-get magit-dash-pr-dashboard--filters :repo)))
         (magit-dash-pr-dashboard--find-local-path repo))
       (magit-dash-pr-dashboard--repo-path-at-point))))

(defun magit-dash-pr-dashboard-fetch-ci ()
  "Fetch GitHub Actions CI logs for the pull request at point."
  (interactive)
  (require 'magit-dash-gh-actions)
  (let ((entry (magit-dash-pr-dashboard--entry-at-point))
        (path (magit-dash-pr-dashboard--repo-path-at-point)))
    (magit-dash-gh-actions-fetch-for-pr (plist-get entry :number) path)))

(transient-define-prefix magit-dash-pr-dashboard-menu ()
  "Actions for the PR dashboard.
Key groups mirror `magit-dash-menu': w worktree, c CI, v view, f filter, m mark."
  [["Pull Request"
    ("b"   "Open in browser"          magit-dash-pr-dashboard-open-browser)
    ("cv"  "Open in diff-review"      magit-dash-pr-dashboard-diff-review)
    ("cr"  "Review (diff-review)"     magit-dash-pr-dashboard-diff-review)
    ("cb"  "Open in code-review"      magit-dash-pr-dashboard-code-review
     :if magit-dash-pr-code-review-available-p)]
   ["Mark / Bulk"
    ("mt"  "Toggle mark"              magit-dash-pr-dashboard-toggle-mark)
    ("mu"  "Unmark"                   magit-dash-pr-dashboard-unmark)
    ("mc"  "Unmark all"               magit-dash-pr-dashboard-unmark-all)
    ("ma"  "Mark all"                 magit-dash-pr-dashboard-mark-all)]
   ["Worktree"
    ("wa"  "Create worktree(s)"       magit-dash-pr-dashboard-create-worktree)
    ("wl"  "Create all worktrees"     magit-dash-pr-dashboard-create-all-worktrees)
    ("wr"  "Review / rename"          magit-dash-pr-dashboard-review-worktrees)
    ("wd"  "Clean merged"             magit-dash-pr-dashboard-clean-merged-worktrees)
    ("wo"  "Open Magit in worktree"   magit-dash-pr-dashboard-open-worktree)
    ("wi"  "Open Dired in worktree"   magit-dash-pr-dashboard-open-dired)]
   ["Shells"
    ("we"  "Open Eat"                 magit-dash-pr-dashboard-open-eat)
    ("ws"  "Open agent shell"         magit-dash-pr-dashboard-open-agent-shell)]
   ["Chain"
    ("wc"  "Plan chain merge (from PR)" magit-dash-chain-plan)
    ("wm"  "Resume chain"             magit-dash-chain-resume)
    ("wh"  "Open chain plan"          magit-dash-chain-open)
    ("wp"  "Push merged chain"        magit-dash-chain-push-plan)]
   ["CI"
    ("cf"  "Fetch CI logs"            magit-dash-pr-dashboard-fetch-ci)
    ("cx"  "Fix branch CI"            magit-dash-pr-dashboard-fix-ci)]
   ["PR status (Org)"
    ("os"  (lambda () (if (magit-dash-pr-dashboard--marked-or-at-point-entries)
                          "Sync marked"
                        "Sync this view"))
     magit-dash-pr-status-sync-here)
    ("oo"  "Sync view to Org"         magit-dash-pr-status-sync)
    ("of"  "Visit Org file"           magit-dash-pr-status-visit-file)
    ("ot"  "Start timer"              magit-dash-pr-status-start-timer)
    ("ox"  "Stop timer"               magit-dash-pr-status-stop-timer)]]
  [["View"
    ("vs"  "Switch view…"             magit-dash-pr-dashboard-switch-view)
    ("vo"  "Open view in new buffer…" magit-dash-pr-dashboard-open-view)
    ("vb"  "Switch PR buffer…"        magit-dash-pr-dashboard-switch-buffer)
    ("vc"  "Clone view to buffer…"    magit-dash-pr-dashboard-clone-view)
    ("tc"  "Toggle column…"           magit-dash-pr-toggle-column)
    ("to"  "Toggle Org column"        magit-dash-pr-toggle-org)]
   ["Filter"
    ("ff"  "Set filter…"              magit-dash-pr-dashboard-set-filter)
    ("fa"  "Filter by author…"        magit-dash-pr-dashboard-filter-by-author)
    ("fx"  (lambda ()
             (if magit-dash-pr-dashboard--hide-failing
                 "Show failing CI"
               "Hide failing CI"))
     magit-dash-pr-dashboard-toggle-hide-failing)
    ("fc"  "Clear all filters"        magit-dash-pr-dashboard-clear-filters)
    ("fs"  "Save filter…"             magit-dash-pr-dashboard-save-filter)
    ("fl"  "Load saved filter…"       magit-dash-pr-dashboard-apply-saved-filter)
    ("fd"  "Delete saved filter…"     magit-dash-pr-dashboard-delete-saved-filter)]
   ["Dashboard"
    ("fm"  "Fetch more PRs"           magit-dash-pr-dashboard-fetch-more)
    ("r"   "Refresh PR(s) at point/marked" magit-dash-pr-dashboard-refresh-entries)
    ("g"   "Refresh all (re-query)"   magit-dash-pr-dashboard-refresh)
    ("y"   "Prune PR cache"           magit-dash-pr-cache-prune)
    ("q"   "Quit"                     magit-dash-pr-dashboard-quit)]])

(transient-define-prefix magit-dash-pr-views-menu ()
  "Jump to a pull request dashboard view or sync PR tasks to Org."
  [["Pull Requests"
    ("m" "All repos — my PRs"    magit-dash-pr-dash-mine)
    ("h" "This repo — open PRs"  magit-dash-pr-dash-here)
    ("n" "This repo — my PRs"    magit-dash-pr-dash-mine-here)
    ("c" "Merge conflicts"       magit-dash-pr-dash-conflicts)]
   ["PR status (Org)"
    ("os" "Sync this view"       magit-dash-pr-status-sync-here
     :inapt-if-not (lambda () (derived-mode-p 'magit-dash-mode 'magit-dash-pr-dashboard-mode)))
    ("oo" (lambda () (if (derived-mode-p 'magit-dash-pr-dashboard-mode)
                         "Sync view to Org"
                       "Sync PRs to Org…"))
     magit-dash-pr-status-sync)
    ("of" "Visit Org file"       magit-dash-pr-status-visit-file)
    ("ot" "Start timer"          magit-dash-pr-status-start-timer)
    ("ox" "Stop timer"           magit-dash-pr-status-stop-timer)]])

;;;; In-memory PR tracking

;; Tracking metadata is computed against a session-local snapshot cache.
;; Attaching never mutates the cache; callers commit explicitly once they
;; have consumed the deltas.

(defvar magit-dash-pr--tracking-cache (make-hash-table :test #'equal)
  "Map \"repo#number\" to the previous snapshot plist of that PR.
A snapshot has `:bucket', `:threads-open', `:approvals', `:failing' (a
list of check names) and `:last-seen' (a timestamp string).")

(defun magit-dash-pr--tracking-key (pr)
  "Return the tracking cache key \"repo#number\" for PR."
  (format "%s#%s" (or (plist-get pr :repo) "") (plist-get pr :number)))

(defun magit-dash-pr--tracking-timestamp ()
  "Return the current time as an Org-style inactive timestamp string."
  (format-time-string "[%Y-%m-%d %a %H:%M]"))

(defun magit-dash-pr--failing-names (pr)
  "Return the sorted names of the failing checks of PR."
  (sort (seq-map (lambda (f)
                   (if (consp f)
                       (car f)
                     f))
                 (plist-get pr :failing))
        #'string<))

(defun magit-dash-pr--tracking-snapshot (pr)
  "Return the snapshot plist of PR for the tracking cache."
  (list :bucket (plist-get pr :bucket)
        :threads-open (or (plist-get pr :threads-open) 0)
        :approvals (or (plist-get pr :approvals) 0)
        :failing (magit-dash-pr--failing-names pr)
        :last-seen (magit-dash-pr--tracking-timestamp)))

(defun magit-dash-pr--delta (pr previous)
  "Return (TYPE . REASON) describing how PR changed since snapshot PREVIOUS."
  (let ((bucket (plist-get pr :bucket))
        (failing (magit-dash-pr--failing-names pr))
        (threads (or (plist-get pr :threads-open) 0)))
    (cond
     ((null previous) (cons 'new "newly seen"))
     ((not (eq bucket (plist-get previous :bucket)))
      (cons 'bucket-changed
            (format "%s -> %s" (plist-get previous :bucket) bucket)))
     ((not (equal failing (plist-get previous :failing)))
      (cons 'ci-changed
            (format "failing checks %d -> %d"
                    (length (plist-get previous :failing)) (length failing))))
     ((/= threads (plist-get previous :threads-open))
      (cons 'threads-changed
            (format "open threads %d -> %d"
                    (plist-get previous :threads-open) threads)))
     (t (cons 'unchanged "no change")))))

(defun magit-dash-pr--action-summary (pr)
  "Return a short next-action string for PR."
  (let* ((threads (or (plist-get pr :threads-open) 0))
         (changes (or (plist-get pr :changes-requested) 0))
         (names (magit-dash-pr--failing-names pr))
         (missing (max 0 (- (or (plist-get pr :required) 1)
                            (or (plist-get pr :approvals) 0)))))
    (pcase (plist-get pr :bucket)
      ('fix-ci (concat "fix failing CI: " (string-join names ", ")))
      ('threads
       (string-join
        (delq nil
              (list (when (> threads 0)
                      (format "address %d open review thread%s" threads
                              (if (= threads 1) "" "s")))
                    (when (> changes 0)
                      (format "changes requested by %d reviewer%s" changes
                              (if (= changes 1) "" "s")))))
        "; "))
      ('reviews (format "needs %d review%s" (max missing 1)
                        (if (= (max missing 1) 1) "" "s")))
      ('blocked "check merge blockers")
      ('ready "ready to merge")
      (_ "check merge blockers"))))

(defun magit-dash-pr-attach-tracking (pr)
  "Return a copy of PR with a `:tracking' plist computed against the cache.
The tracking plist holds `:last-seen', `:previous-bucket', `:delta-type'
\(`new', `bucket-changed', `ci-changed', `threads-changed' or
`unchanged'), `:delta-reason', `:action-summary', `:failing-checks'
\(names), `:threads-open', `:approvals', `:stack-parent' and `:ticket'.
The cache is not modified; see `magit-dash-pr-commit-tracking'."
  (let* ((previous (map-elt magit-dash-pr--tracking-cache
                            (magit-dash-pr--tracking-key pr)))
         (delta (magit-dash-pr--delta pr previous)))
    (plist-put
     (copy-sequence pr) :tracking
     (list :last-seen (magit-dash-pr--tracking-timestamp)
           :previous-bucket (plist-get previous :bucket)
           :delta-type (car delta)
           :delta-reason (cdr delta)
           :action-summary (magit-dash-pr--action-summary pr)
           :failing-checks (magit-dash-pr--failing-names pr)
           :threads-open (or (plist-get pr :threads-open) 0)
           :approvals (or (plist-get pr :approvals) 0)
           :stack-parent (plist-get pr :stack-parent)
           :ticket (plist-get pr :ticket)))))

(defun magit-dash-pr-commit-tracking (prs)
  "Record a snapshot of each PR in PRS in the tracking cache.
Return PRS.  Call this after consuming `magit-dash-pr-attach-tracking'
deltas so the next collection compares against this state."
  (seq-do (lambda (pr)
            (setf (map-elt magit-dash-pr--tracking-cache
                           (magit-dash-pr--tracking-key pr))
                  (magit-dash-pr--tracking-snapshot pr)))
          prs)
  prs)

(defun magit-dash-pr-tracking-fingerprint (prs)
  "Return a stable md5 hex string over the volatile fields of PRS.
Covers repo, number, bucket, state, failing checks, open threads and
approvals, independent of the order of PRS."
  (let ((rows (seq-map
               (lambda (pr)
                 (format "%s#%s|%s|%s|%s|%s|%s"
                         (or (plist-get pr :repo) "") (plist-get pr :number)
                         (plist-get pr :bucket) (plist-get pr :state)
                         (string-join (magit-dash-pr--failing-names pr) ",")
                         (or (plist-get pr :threads-open) 0)
                         (or (plist-get pr :approvals) 0)))
               prs)))
    (secure-hash 'md5 (string-join (sort rows #'string<) "\n"))))

(defun magit-dash-pr--adopt-view (&optional name)
  "Establish current legacy filters as an opened base view named NAME."
  (setq dashux--current (magit-dash-pr--view-state magit-dash-pr-dashboard--filters name))
  (unless (seq-some (lambda (key) (plist-get magit-dash-pr-dashboard--filters key))
                    '(:repo :org :author :repos))
    (unless (and (stringp (plist-get magit-dash-pr-dashboard--filters :review-requested))
                 (not (member (plist-get magit-dash-pr-dashboard--filters :review-requested)
                              '("any" "none" ""))))
      (setq magit-dash-pr-dashboard--filters
            (plist-put (copy-sequence magit-dash-pr-dashboard--filters) :author "@me"))))
  (setq dashux--base (dashux-copy-state dashux--current))
  (dashux--sync-buffer-name)
  (setq tabulated-list-format (magit-dash-pr-dashboard--build-format))
  (tabulated-list-init-header))

(defun magit-dash-pr--view-state (filters &optional name)
  "Convert legacy FILTERS into bounded printable view state named NAME."
  (let* ((repo (plist-get filters :repo))
         (org (plist-get filters :org))
         (repos (plist-get filters :repos))
         (author (plist-get filters :author))
         (scope (cond
                 (repos (list :type 'repo-set :repos repos :name name))
                 (repo (list :type 'repo :value repo))
                 (org (list :type 'org :value org))
                 ((and (plist-get filters :review-requested)
                       (not (member (plist-get filters :review-requested) '("any" "none" ""))))
                  (list :type 'me-reviews :value (plist-get filters :review-requested)))
                 (author (list :type 'me :value author))
                 (t '(:type me))))
         (clauses
          (seq-keep (lambda (attribute)
                      (when-let* ((value (plist-get filters (intern (concat ":" (symbol-name attribute))))))
                        (unless (and (eq attribute 'author)
                                     (eq (plist-get scope :type) 'me))
                          (list attribute '+ value))))
                    '(author ci review stack pending-reviews review-requested))))
    (when (plist-get filters :conflicts) (push '(conflicts + true) clauses))
    (when (plist-get filters :hide-failing) (push '(ci - "failing") clauses))
    (when (plist-get filters :state)
      (setq scope (plist-put scope :state (plist-get filters :state))))
    (dashux-state-create :name name :scope scope :clauses clauses)))

(defun magit-dash-pr--view-match-p (entry attribute value)
  "Return whether ENTRY matches ATTRIBUTE VALUE using cached metadata only."
  (let* ((magit-dash-pr--cached-login-only t)
         (id (car entry))
         (pr (plist-get id :pr)))
    (pcase attribute
      ('repo (equal value (plist-get id :repo)))
      ('org (equal value (car (split-string (plist-get id :repo) "/"))))
      ('author
       (equal (if (equal value "@me")
                  (magit-dash-pr-dashboard--resolve-me-login (plist-get id :repo))
                value)
              (map-elt (map-elt pr 'author) 'login)))
      ('draft (eq (eq value 'true) (and (map-elt pr 'isDraft) t)))
      ('state (equal value (downcase (or (map-elt pr 'state) "open"))))
      ('conflicts
       (eq (eq value 'true)
           (and (magit-dash-pr-dashboard--entry-matches-filter-p entry '(:conflicts t)) t)))
      (_ (let ((magit-dash-pr-dashboard--hide-failing nil))
           (magit-dash-pr-dashboard--entry-matches-filter-p
            entry (list (intern (concat ":" (symbol-name attribute))) value)))))))

(defun magit-dash-pr--view-render (state)
  "Render cached rows with STATE and enrich newly visible rows as needed."
  (let* ((before (seq-map #'car tabulated-list-entries))
         (filters (magit-dash-pr--scope-filters (dashux-state-scope state)))
         (changed (not (equal filters
                              (magit-dash-pr--scope-filters
                               (dashux-state-scope
                                (magit-dash-pr--view-state magit-dash-pr-dashboard--filters)))))))
    (setq magit-dash-pr-dashboard--filters filters)
    (if changed
        (progn
          (setq magit-dash-pr-dashboard--all-entries nil)
          (setq tabulated-list-entries nil)
          (setq magit-dash-pr-dashboard--statuses nil)
          (setq magit-dash-pr-dashboard--local-state nil)
          (setq magit-dash-pr-dashboard--comparisons nil)
          (magit-dash-pr-dashboard-refresh))
      (magit-dash-pr-dashboard--apply-current-filters)
      (when-let* ((new (seq-filter (lambda (entry) (not (member (car entry) before)))
                                   tabulated-list-entries)))
        (let ((dir default-directory))
          (magit-dash-pr-dashboard--enrich-ci
           (current-buffer) (or (plist-get filters :state) "open") dir new)
          (magit-dash-pr-dashboard--collect-statuses (current-buffer) dir new))))))

(defun magit-dash-pr--migrate-views ()
  "Import legacy saved filters once per name, preserving bounded scopes."
  (seq-do
   (lambda (entry)
     (unless (seq-some (lambda (record)
                        (and (eq 'magit-dash-pr (dashux-record-mode record))
                             (equal (car entry) (dashux-record-name record))))
                      dashux-saved-views)
       (push (dashux-record-create :name (car entry) :mode 'magit-dash-pr
                                   :state (magit-dash-pr--view-state (cdr entry) (car entry)))
             dashux-saved-views)
       (unless (seq-some (lambda (key) (plist-get (cdr entry) key))
                         '(:repo :org :author :review-requested))
         (logx-info :cat 'magit-dash.pr
                    :msg (format "Migrated unscoped PR view %s to @me" (car entry))
                    :view (car entry)))))
   magit-dash-pr-saved-filters))

(dashux-register-backend
 (dashux-backend-create
  :id 'magit-dash-pr :mode 'magit-dash-pr-dashboard-mode
  :format-buffer-name (lambda (tag) (format "*pr: %s*" (or tag "@me")))
  :items-fn (lambda () magit-dash-pr-dashboard--all-entries)
  :attributes
  (seq-map
   (lambda (spec)
     (let ((name (car spec))
           (values (cdr spec)))
       (dashux-attribute-create
        :name name :label (symbol-name name) :cardinality 'single
        :values-fn
        (lambda (items)
          (seq-map #'list
                   (or values
                       (thread-last items
                         (seq-map
                          (lambda (entry)
                            (pcase name
                              ('repo (plist-get (car entry) :repo))
                              ('org (car (split-string (plist-get (car entry) :repo) "/")))
                              ('author (map-elt (map-elt (plist-get (car entry) :pr) 'author) 'login)))))
                         (seq-filter #'identity)
                         seq-uniq))))
        :prompt-fn (when (eq name 'pending-reviews)
                     (lambda (_) (read-string "Pending reviews (N, >=N, N+): ")))
        :match-fn (lambda (entry value) (magit-dash-pr--view-match-p entry name value)))))
   '((author) (repo) (org) (ci "passing" "failing" "pending" "none")
     (review "approved" "pending" "changes-requested")
     (review-requested "@me" "any" "none") (stack "stacked" "main")
     (draft true false) (conflicts true false) (state "open" "closed") (pending-reviews)))
  :default-state-fn (lambda () (magit-dash-pr--view-state magit-dash-pr-dashboard--filters))
  :apply-fn #'magit-dash-pr--view-render
  :capture-extra-fn (lambda () (list :columns magit-dash-pr-columns
                                    :show-org magit-dash-pr-show-org
                                    :hide-failing magit-dash-pr-dashboard--hide-failing
                                    :sort tabulated-list-sort-key
                                    :limit magit-dash-pr-dashboard--limit))
  :restore-extra-fn
  (lambda (extra)
    (setq magit-dash-pr-dashboard--hide-failing (plist-get extra :hide-failing))
    (when (plist-member extra :show-org)
      (setq-local magit-dash-pr-show-org (plist-get extra :show-org)))
    (when (plist-member extra :columns)
      (setq-local magit-dash-pr-columns (plist-get extra :columns)))
    (when (plist-member extra :sort) (setq tabulated-list-sort-key (plist-get extra :sort)))
    (when (plist-member extra :limit)
      (setq magit-dash-pr-dashboard--limit (plist-get extra :limit))))
  :scope-prompt-fn #'magit-dash-pr--read-scope
  :scope-format-fn #'magit-dash-pr--scope-label
  :clone-fn
  (lambda (source target _state)
    (with-current-buffer target
      (seq-do (lambda (variable)
                (set (make-local-variable variable)
                     (dashux-copy-cache (buffer-local-value variable source))))
              '(magit-dash-pr-dashboard--all-entries magit-dash-pr-dashboard--statuses
                magit-dash-pr-dashboard--local-state magit-dash-pr-dashboard--comparisons
                magit-dash-pr-dashboard--limit magit-dash-pr-dashboard--marked-entries
                magit-dash-pr-dashboard--filters tabulated-list-entries
                magit-dash-pr-dashboard--parent-directory default-directory))))
  :open-buffer-fn
  (lambda (_state)
    (let ((buffer (generate-new-buffer "*pr: new*")))
      (with-current-buffer buffer (magit-dash-pr-dashboard-mode))
      buffer))))

(provide 'magit-dash-pr)

;;; magit-dash-pr.el ends here
