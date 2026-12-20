;;; stax-plan.el --- Plan gate, execution, and review loop for stax -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Keywords: tools, convenience
;; URL: https://github.com/tychoish/stax.el

;; This file is not part of GNU Emacs.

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

;; Denote plan parking, review-gate signoff and revision dispatch,
;; execution start via `agent-shell-workflow' trains and
;; `agent-shell-queue', diff-review follow-up extraction, and commit
;; policy checks for stax.
;;
;; All integrations with `denote-workflow-plan', `agent-shell-queue',
;; `agent-shell-workflow', `agent-shell', and `diff-review' are
;; optional and guarded via `declare-function' and `fboundp'.

;;; Code:

(require 'annotated-completing-read)
(require 'cl-lib)
(require 'map)
(require 'org)
(require 'seq)
(require 'stax-adapters)
(require 'stax-model)
(require 'stax-store)
(require 'subr-x)
(require 'transient)

(declare-function stax-effective-stack-id "stax-ui" (&optional tree))
(declare-function stax-dashboard--item-at-point "stax-ui" ())
(declare-function stax-dashboard-refresh-if-visible "stax-ui" ())

(declare-function denote-mcp-plan-unresolved-questions "denote-workflow-plan" (file))
(declare-function denote-mcp-plan-question-summary "denote-workflow-plan" (file))
(declare-function denote-mcp-plan-accept-default-questions "denote-workflow-plan" (file &optional include-optional))
(declare-function denote-mcp-plan-set-execution-status "denote-workflow-plan" (file status))
(declare-function denote-mcp-plan-next-tasks "denote-workflow-plan" (file))
(declare-function denote-mcp-plan-resolve-target "denote-workflow-plan" (&optional identifier))

(declare-function agent-shell--resolved-agent-configs "agent-shell" ())

(declare-function agent-shell-queue-add "agent-shell-queue-core" (prompt buf &optional background delay-before delay-after from-id))
(declare-function agent-shell-queue-add-directory "agent-shell-queue-core" (prompt dir &optional background delay-before delay-after))
(declare-function agent-shell-queue-add-unassigned "agent-shell-queue-core" (prompt &optional background delay-before delay-after))
(declare-function agent-shell-queue-item-id "agent-shell-queue-core" (item))

(declare-function agent-shell-workflow-train-instantiate-denote-plan "agent-shell-workflow-train" (plan-id next-tasks &rest _))
(declare-function agent-shell-workflow-review-read-diff-review-file "agent-shell-workflow-review" (review-file &optional repo-root))
(declare-function agent-shell-workflow-review-submit-diff-file "agent-shell-workflow-review" (review-file request-id &rest _))

(defvar agent-shell-agent-configs)
(defvar diff-review--data)
(defvar diff-review--root)
(defvar diff-review--review)

(defgroup stax-plan nil
  "Plan review gate, execution start, and review loop integration."
  :group 'stax
  :prefix "stax-plan-")

(defcustom stax-plan-stream-routes nil
  "Alist mapping stream, tag, or repo patterns to child stack titles.
Each element has the form `(PATTERN . STACK-TITLE)' where PATTERN is a
regular expression matched against a stream name, Denote filetags, or a
repository directory."
  :type '(alist :key-type string :value-type string)
  :group 'stax-plan)

(defvar stax-plan--seen-review-comments (make-hash-table :test #'equal)
  "Hash table of deduplicated review comment keys already enqueued.")

(defvar stax-plan--enqueued-tasks (make-hash-table :test #'equal)
  "Map from ASQ item ID or `(PLAN-ID . TASK-ID)' to plan task metadata.")

(defvar-local stax-plan--review-plan-id nil
  "Optional Denote plan ID associated with the current diff-review buffer.")

(defvar-local stax-plan--review-request-id nil
  "Optional workflow review request ID for the current diff-review buffer.")

(defun stax-plan--match-route (candidate)
  "Return mapped stack title for CANDIDATE from `stax-plan-stream-routes'."
  (when (and (stringp candidate) (not (string-empty-p candidate)))
    (cdr (seq-find (lambda (pair)
                     (and (stringp (car pair))
                          (stringp (cdr pair))
                          (or (string-equal (car pair) candidate)
                              (string-match-p (car pair) candidate))))
                   stax-plan-stream-routes))))

(defun stax-plan-route-stack (tree &optional stream)
  "Return stack ID in TREE matching STREAM, creating a child if absent.
When STREAM is nil or blank, falls back to `stax-effective-stack-id'."
  (let ((trimmed (and (stringp stream) (string-trim stream))))
    (if (or (null trimmed) (string-empty-p trimmed))
        (if (fboundp 'stax-effective-stack-id)
            (stax-effective-stack-id tree)
          (stax-tree-root-id tree))
      (let* ((target-title (or (stax-plan--match-route trimmed) trimmed))
             (stacks (stax-tree-all-stacks tree))
             (existing (or (seq-find (lambda (s)
                                       (string-equal (stax-stack-title s) target-title))
                                     stacks)
                           (seq-find (lambda (s)
                                       (string-equal (downcase (stax-stack-title s))
                                                     (downcase target-title)))
                                     stacks))))
        (if existing
            (stax-stack-id existing)
          (stax-stack-id
           (stax-create-child-stack tree (stax-tree-root-id tree) target-title)))))))

(defun stax-plan--read-metadata (file)
  "Read Denote plan metadata plist from FILE."
  (let ((abs-file (expand-file-name file)))
    (unless (file-readable-p abs-file)
      (user-error "Plan file not readable: %s" abs-file))
    (with-temp-buffer
      (insert-file-contents abs-file)
      (let ((read-prop
             (lambda (regexp)
               (goto-char (point-min))
               (when (re-search-forward regexp nil t)
                 (string-trim (match-string 1)))))
            (base (file-name-nondirectory abs-file)))
        (let* ((ident (or (funcall read-prop "^#\\+identifier:[ \t]*\\(.*\\)$")
                          (when (string-match "\\`\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)" base)
                            (match-string 1 base))
                          (file-name-base abs-file)))
               (title (or (funcall read-prop "^#\\+title:[ \t]*\\(.*\\)$")
                          (file-name-base abs-file)))
               (exec-status (funcall read-prop "^#\\+execution_status:[ \t]*\\(.*\\)$"))
               (signature (funcall read-prop "^#\\+signature:[ \t]*\\(.*\\)$"))
               (raw-tags (funcall read-prop "^#\\+filetags:[ \t]*\\(.*\\)$"))
               (tags (when (and raw-tags (not (string-empty-p raw-tags)))
                       (split-string raw-tags ":" t "[ \t]+"))))
          (list :file abs-file
                :plan-id ident
                :title title
                :execution-status exec-status
                :signature signature
                :tags tags))))))

(defun stax-plan--unresolved-questions (file)
  "Return list of unresolved QUESTION plists in FILE."
  (if (fboundp 'denote-mcp-plan-unresolved-questions)
      (denote-mcp-plan-unresolved-questions file)
    (with-current-buffer (find-file-noselect file)
      (save-excursion
        (save-restriction
          (widen)
          (let ((questions nil))
            (org-map-entries
             (lambda ()
               (when (or (equal (org-get-todo-state) "QUESTION")
                         (looking-at-p "^\\*+ +QUESTION\\(?:[ \t]\\|$\\)"))
                 (let* ((tags (org-get-tags nil t))
                        (opt-raw (org-entry-get (point) "OPTIONAL"))
                        (opt-val (and opt-raw (string-trim opt-raw)))
                        (def-raw (org-entry-get (point) "DEFAULT"))
                        (def-val (and def-raw (string-trim def-raw)))
                        (heading (replace-regexp-in-string
                                  "\\`QUESTION[ \t]*" ""
                                  (org-get-heading t t t t))))
                   (push (list :title heading
                               :id (or (org-entry-get (point) "CUSTOM_ID")
                                       (org-entry-get (point) "ID"))
                               :optional (or (and (member "optional" tags) t)
                                             (and opt-val
                                                  (not (string-empty-p opt-val))
                                                  (not (member (downcase opt-val)
                                                               '("nil" "no" "false")))))
                               :default (when (and def-val
                                                   (not (string-empty-p def-val)))
                                          def-val)
                               :tagged-question (and (member "question" tags) t)
                               :line (line-number-at-pos (point) t))
                         questions))))
             nil 'file)
            (nreverse questions)))))))

(defun stax-plan--question-summary (file)
  "Return unresolved question summary plist for FILE."
  (if (fboundp 'denote-mcp-plan-question-summary)
      (denote-mcp-plan-question-summary file)
    (let* ((questions (stax-plan--unresolved-questions file))
           (opt-count (length (seq-filter (lambda (q) (plist-get q :optional))
                                          questions)))
           (def-count (length (seq-filter (lambda (q) (plist-get q :default))
                                          questions)))
           (req-count (length (seq-filter
                               (lambda (q)
                                 (and (not (plist-get q :optional))
                                      (not (plist-get q :default))))
                               questions))))
      (list :total (length questions)
            :required req-count
            :optional opt-count
            :with-default def-count
            :questions questions))))

(defun stax-plan--set-execution-status (file status)
  "Update `#+execution_status:' in FILE to STATUS and save."
  (if (fboundp 'denote-mcp-plan-set-execution-status)
      (denote-mcp-plan-set-execution-status file status)
    (with-current-buffer (find-file-noselect file)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (if (re-search-forward "^#\\+execution_status:.*$" nil t)
              (replace-match (concat "#+execution_status: " status))
            (user-error "No #+execution_status: directive in %s" file))
          (goto-char (point-min))
          (cond
           ((string= status "in-progress")
            (when (re-search-forward "^#\\+started:[ \t]*$" nil t)
              (replace-match (concat "#+started: "
                                     (format-time-string "[%Y-%m-%d %a %H:%M]")))))
           ((string= status "complete")
            (when (re-search-forward "^#\\+finished:[ \t]*$" nil t)
              (replace-match (concat "#+finished: "
                                     (format-time-string "[%Y-%m-%d %a %H:%M]"))))))))
      (when (buffer-modified-p)
        (let ((save-silently t))
          (save-buffer)))
      (buffer-file-name))))

(defun stax-plan--find-entry-by-plan (tree &optional file plan-id repo-root stack-id)
  "Find an existing `stax-entry' in TREE matching FILE, PLAN-ID, or REPO-ROOT.
When STACK-ID is non-nil, restrict search to that stack."
  (let* ((abs-file (when file (expand-file-name file)))
         (abs-root (when repo-root
                     (directory-file-name (expand-file-name repo-root))))
         (entries (if stack-id
                      (stax-stack-entries tree stack-id t)
                    (stax-tree-all-entries tree))))
    (or (when abs-file
          (seq-find (lambda (e)
                      (when-let* ((ef (plist-get (stax-entry-target e) :file)))
                        (equal (expand-file-name ef) abs-file)))
                    entries))
        (when (and plan-id (not (string-empty-p plan-id)))
          (seq-find (lambda (e)
                      (equal (plist-get (stax-entry-target e) :plan-id) plan-id))
                    entries))
        (when abs-root
          (seq-find (lambda (e)
                      (when-let* ((ed (plist-get (stax-entry-target e) :directory)))
                        (equal (directory-file-name (expand-file-name ed))
                               abs-root)))
                    entries)))))

(cl-defun stax-plan-park (plan-file &key stream stage annotation status repo-root range)
  "Park or update PLAN-FILE on a stream-routed stack in stax.
STREAM routes via `stax-plan-route-stack'; STAGE, ANNOTATION, STATUS,
REPO-ROOT, and RANGE populate entry target metadata and annotation."
  (let* ((meta (stax-plan--read-metadata plan-file))
         (abs-file (plist-get meta :file))
         (plan-id (plist-get meta :plan-id))
         (title (plist-get meta :title))
         (exec-status (plist-get meta :execution-status))
         (tags (plist-get meta :tags))
         (qsum (stax-plan--question-summary abs-file))
         (q-total (or (plist-get qsum :total) 0))
         (q-req (or (plist-get qsum :required) 0))
         (q-opt (or (plist-get qsum :optional) 0))
         (eff-stream (or (and (stringp stream)
                              (not (string-empty-p (string-trim stream)))
                              (string-trim stream))
                         (seq-some #'stax-plan--match-route tags)
                         (when repo-root
                           (stax-plan--match-route (expand-file-name repo-root)))))
         (stage-badge (when (and (stringp stage) (not (string-empty-p stage)))
                        (if (string-prefix-p "[" stage)
                            stage
                          (format "[%s]" stage))))
         (q-badge (when (> q-total 0)
                    (if (> q-req 0)
                        (format "%dq (%d req)" q-total q-req)
                      (format "%dq" q-total))))
         (eff-note (or (and (stringp annotation)
                            (not (string-empty-p annotation))
                            annotation)
                       (let ((parts (delq nil
                                          (list stage-badge
                                                q-badge
                                                (when (and (stringp range)
                                                           (not (string-empty-p range)))
                                                  range)))))
                         (if parts
                             (string-join parts " ")
                           (if (and exec-status (not (string-empty-p exec-status)))
                               (format "[%s]" exec-status)
                             "")))))
         (eff-status (or status 'active)))
    (with-stax-mutation tr
      (let* ((sid (stax-plan-route-stack tr eff-stream))
             (existing (stax-plan--find-entry-by-plan tr abs-file plan-id nil sid))
             (old-target (when existing (stax-entry-target existing)))
             (new-target
              (append
               (list :file abs-file
                     :buffer-name (file-name-nondirectory abs-file)
                     :directory (or (when repo-root (expand-file-name repo-root))
                                    (plist-get old-target :directory)
                                    (file-name-directory abs-file))
                     :plan-id plan-id
                     :plan-signature (plist-get meta :signature)
                     :plan-title title
                     :execution-status exec-status
                     :question-count q-total
                     :required-questions q-req
                     :optional-questions q-opt)
               (when stage (list :stage stage))
               (when range (list :review-range range))
               (when eff-stream (list :stream eff-stream))
               (when-let* ((pt (plist-get old-target :point)))
                 (list :point pt))
               (when-let* ((req-id (plist-get old-target :review-request-id)))
                 (list :review-request-id req-id))
               (when-let* ((rfile (plist-get old-target :review-file)))
                 (list :review-file rfile)))))
        (if existing
            (let ((eid (stax-entry-id existing)))
              (setf (stax-entry-label existing) title)
              (setf (stax-entry-target existing) new-target)
              (setf (stax-entry-last-attended existing) (stax-now))
              (stax-annotate-entry-in-tree tr eid eff-note)
              (stax-set-entry-status tr eid eff-status)
              existing)
          (stax-add-entry tr sid title
                          :annotation eff-note
                          :target new-target
                          :status eff-status))))))

(defun stax-plan--plan-file-p (file)
  "Return non-nil when FILE looks like a Denote plan note."
  (when (and (stringp file)
             (file-readable-p file)
             (string-match-p "\\.org\\'" file))
    (with-temp-buffer
      (insert-file-contents file nil 0 2048)
      (goto-char (point-min))
      (re-search-forward "^#\\+execution_status:" nil t))))

(defun stax-plan--resolve-plan-file (&optional plan-file)
  "Resolve PLAN-FILE from explicit arg, dashboard point, current buffer, or picker."
  (cond
   ((and (stringp plan-file) (file-exists-p plan-file))
    (expand-file-name plan-file))
   ((and plan-file (fboundp 'denote-mcp-plan-resolve-target))
    (denote-mcp-plan-resolve-target plan-file))
   (plan-file
    (user-error "Plan file does not exist: %s" plan-file))
   ((and (derived-mode-p 'stax-dashboard-mode)
         (fboundp 'stax-dashboard--item-at-point)
         (when-let* ((item (stax-dashboard--item-at-point))
                     (eid (and (eq (plist-get item :kind) 'entry)
                               (plist-get item :id)))
                     (entry (stax-get-entry (stax-ensure-loaded) eid))
                     (file (plist-get (stax-entry-target entry) :file)))
           (and (file-exists-p file) (expand-file-name file)))))
   ((when-let* ((buf-file (buffer-file-name (current-buffer))))
      (when (stax-plan--plan-file-p buf-file)
        (expand-file-name buf-file))))
   (t
    (let* ((tr (stax-ensure-loaded))
           (plan-entries
            (seq-filter (lambda (e)
                          (when-let* ((f (plist-get (stax-entry-target e) :file)))
                            (and (file-exists-p f)
                                 (or (plist-get (stax-entry-target e) :plan-id)
                                     (stax-plan--plan-file-p f)))))
                        (stax-tree-all-entries tr))))
      (cond
       (plan-entries
        (let* ((triples (seq-map
                         (lambda (e)
                           (let ((file (plist-get (stax-entry-target e) :file)))
                             (cons (stax-entry-label e)
                                   (cons (or (stax-entry-annotation e) "")
                                         (expand-file-name file)))))
                         plan-entries))
               (picked (annotated-completing-read
                        triples
                        :prompt "Plan: "
                        :require-match t
                        :category 'stax-plan
                        :or-nil t)))
          (or picked
              (user-error "No plan selected"))))
       ((fboundp 'denote-mcp-plan-resolve-target)
        (denote-mcp-plan-resolve-target nil))
       (t
        (user-error "No plan file found")))))))

(defun stax-plan--accept-default-questions (file &optional include-optional)
  "Resolve defaulted QUESTION headings in FILE.
When INCLUDE-OPTIONAL is non-nil, also accept optional questions."
  (if (fboundp 'denote-mcp-plan-accept-default-questions)
      (denote-mcp-plan-accept-default-questions file include-optional)
    (with-current-buffer (find-file-noselect file)
      (save-excursion
        (save-restriction
          (widen)
          (let ((accepted 0)
                (remaining 0))
            (org-map-entries
             (lambda ()
               (when (or (equal (org-get-todo-state) "QUESTION")
                         (looking-at-p "^\\*+ +QUESTION\\(?:[ \t]\\|$\\)"))
                 (let* ((tags (org-get-tags nil t))
                        (opt-raw (org-entry-get (point) "OPTIONAL"))
                        (opt-val (and opt-raw (string-trim opt-raw)))
                        (optional-p (or (and (member "optional" tags) t)
                                        (and opt-val
                                             (not (string-empty-p opt-val))
                                             (not (member (downcase opt-val)
                                                          '("nil" "no" "false"))))))
                        (def-raw (org-entry-get (point) "DEFAULT"))
                        (def-val (and def-raw (not (string-empty-p (string-trim def-raw)))
                                      (string-trim def-raw)))
                        (note (cond
                               (def-val (format "Accepted default: %s" def-val))
                               ((and include-optional optional-p)
                                "Optional question deferred/accepted")
                               (t nil))))
                   (if (null note)
                       (setq remaining (1+ remaining))
                     (save-excursion
                       (if (member "ANSWERED" (and (boundp 'org-todo-keywords-1)
                                                   org-todo-keywords-1))
                           (let ((mark-active nil))
                             (org-todo "ANSWERED"))
                         (beginning-of-line)
                         (when (looking-at "^\\(\\*+ +\\)QUESTION\\b")
                           (replace-match "\\1ANSWERED")))
                       (save-restriction
                         (org-narrow-to-subtree)
                         (let ((log-entry (format "- State \"ANSWERED\" from \"QUESTION\" %s \\\\\n  %s\n"
                                                  (format-time-string "[%Y-%m-%d %a %H:%M]")
                                                  note))
                               (sec-end (save-excursion
                                          (forward-line 1)
                                          (if (re-search-forward "^\\*+ " nil t)
                                              (match-beginning 0)
                                            (point-max)))))
                           (goto-char (point-min))
                           (if (re-search-forward "^:LOGBOOK:[ \t]*\n" sec-end t)
                               (insert log-entry)
                             (org-end-of-meta-data nil)
                             (unless (bolp)
                               (insert "\n"))
                             (insert ":LOGBOOK:\n" log-entry ":END:\n")))))
                     (setq accepted (1+ accepted))))))
             nil 'file)
            (when (buffer-modified-p)
              (let ((save-silently t))
                (save-buffer)))
            (list :accepted accepted
                  :remaining remaining
                  :file (buffer-file-name))))))))

;;;###autoload
(defun stax-plan-signoff (&optional plan-file force accept-defaults)
  "Human review-gate signoff for PLAN-FILE.
Refuses unsaved buffers unless interactively saved first.  When
ACCEPT-DEFAULTS is non-nil (or offered interactively when no required
questions remain), accepts optional/defaulted questions.  Refuses with
`user-error' if required unresolved questions remain unless FORCE is
non-nil (`\\[universal-argument]').  Sets `#+execution_status: approved',
records a LOGBOOK note, and updates the stax entry.

This command is interactive-only and must never be exposed via MCP."
  (interactive (list nil current-prefix-arg nil))
  (let* ((abs-file (stax-plan--resolve-plan-file plan-file))
         (interactive-p (called-interactively-p 'any)))
    (when-let* ((buf (find-buffer-visiting abs-file)))
      (when (buffer-modified-p buf)
        (if (and interactive-p
                 (y-or-n-p (format "Save modified buffer %s before signoff? "
                                   (buffer-name buf))))
            (with-current-buffer buf
              (save-buffer))
          (user-error "Plan buffer %s has unsaved edits; save before signing off"
                      (buffer-name buf)))))
    (let* ((meta (stax-plan--read-metadata abs-file))
           (prev-status (or (plist-get meta :execution-status) "proposed"))
           (summary (stax-plan--question-summary abs-file))
           (opt-count (or (plist-get summary :optional) 0))
           (def-count (or (plist-get summary :with-default) 0))
           (req-before (or (plist-get summary :required) 0)))
      (cond
       (accept-defaults
        (stax-plan--accept-default-questions abs-file t))
       ((and interactive-p
             (zerop req-before)
             (or (> opt-count 0) (> def-count 0))
             (y-or-n-p (format "Accept %d optional/defaulted question(s) before signoff? "
                               (+ opt-count def-count))))
        (stax-plan--accept-default-questions abs-file t)))
      (let* ((remaining (stax-plan--unresolved-questions abs-file))
             (required-list (seq-filter (lambda (q)
                                          (and (not (plist-get q :optional))
                                               (not (plist-get q :default))))
                                        remaining))
             (req-count (length required-list)))
        (when (and (> req-count 0) (not force))
          (user-error "Cannot sign off %s: %d required unresolved question(s) remain"
                      (file-name-nondirectory abs-file) req-count))
        (stax-plan--set-execution-status abs-file "approved")
        (let ((actor (or (and (stringp user-login-name)
                              (not (string-empty-p user-login-name))
                              user-login-name)
                         "human"))
              (log-note (if (> req-count 0)
                            (format "Signed off by %s (force override: %d required question(s) unresolved)"
                                    (or user-login-name "human") req-count)
                          (format "Signed off by %s" (or user-login-name "human")))))
          (with-current-buffer (find-file-noselect abs-file)
            (save-excursion
              (save-restriction
                (widen)
                (goto-char (point-min))
                (let ((heading-pos (or (and (re-search-forward "^\\* Execution Plan\\b" nil t)
                                            (line-beginning-position))
                                       (progn
                                         (goto-char (point-min))
                                         (and (re-search-forward "^\\* " nil t)
                                              (line-beginning-position)))))
                      (entry-text (format "- State \"approved\" from %S %s \\\\\n  %s\n"
                                          prev-status
                                          (format-time-string "[%Y-%m-%d %a %H:%M]")
                                          log-note)))
                  (if heading-pos
                      (progn
                        (goto-char heading-pos)
                        (org-narrow-to-subtree)
                        (let ((sec-end (save-excursion
                                         (forward-line 1)
                                         (if (re-search-forward "^\\*+ " nil t)
                                             (match-beginning 0)
                                           (point-max)))))
                          (goto-char (point-min))
                          (if (re-search-forward "^:LOGBOOK:[ \t]*\n" sec-end t)
                              (insert entry-text)
                            (org-end-of-meta-data nil)
                            (unless (bolp)
                              (insert "\n"))
                            (insert ":LOGBOOK:\n" entry-text ":END:\n"))))
                    (goto-char (point-max))
                    (unless (bolp)
                      (insert "\n"))
                    (insert ":LOGBOOK:\n" entry-text ":END:\n")))
                (when (buffer-modified-p)
                  (let ((save-silently t))
                    (save-buffer)))))
            (ignore actor)))
        (let ((entry (stax-plan-park abs-file
                                     :annotation "[approved]"
                                     :status 'finished)))
          (when interactive-p
            (message "stax: signed off %s" (file-name-nondirectory abs-file)))
          entry)))))

(defun stax-plan--enqueue-asq (prompt &optional buffer dir)
  "Enqueue PROMPT into `agent-shell-queue' targeting BUFFER or DIR.
Signals `user-error' if `agent-shell-queue' is unavailable."
  (cond
   ((and buffer (buffer-live-p buffer) (fboundp 'agent-shell-queue-add))
    (agent-shell-queue-add prompt buffer))
   ((and (stringp dir)
         (not (string-empty-p dir))
         (fboundp 'agent-shell-queue-add-directory))
    (agent-shell-queue-add-directory prompt (expand-file-name dir)))
   ((fboundp 'agent-shell-queue-add-unassigned)
    (agent-shell-queue-add-unassigned prompt))
   ((fboundp 'agent-shell-queue-add-directory)
    (agent-shell-queue-add-directory prompt default-directory))
   (t
    (user-error "Package `agent-shell-queue' is not available"))))

;;;###autoload
(defun stax-plan-revise (&optional plan-file feedback-buf)
  "Enqueue a bounded revision task for PLAN-FILE into `agent-shell-queue'.
FEEDBACK-BUF may be a buffer or string carrying revision feedback; when
nil and called interactively, prompts for a short feedback note."
  (interactive)
  (let* ((abs-file (stax-plan--resolve-plan-file plan-file))
         (meta (stax-plan--read-metadata abs-file))
         (plan-id (plist-get meta :plan-id))
         (feedback (cond
                    ((bufferp feedback-buf)
                     (with-current-buffer feedback-buf
                       (string-trim (buffer-substring-no-properties
                                     (point-min) (point-max)))))
                    ((stringp feedback-buf)
                     (string-trim feedback-buf))
                    ((called-interactively-p 'any)
                     (string-trim (read-string "Revision feedback (optional): ")))
                    (t "")))
         (prompt (string-join
                  (delq nil
                        (list (format "Revise Denote plan %s (%s) using the `planning` skill (`feedback.md`)."
                                      plan-id abs-file)
                              (format "Scope constraint: edit ONLY plan %s (%s) and preserve all existing task :CUSTOM_ID: properties."
                                      plan-id abs-file)
                              (when (not (string-empty-p feedback))
                                (format "Feedback:\n%s" feedback))))
                  "\n"))
         (target-buf (when (and (bufferp feedback-buf)
                                (with-current-buffer feedback-buf
                                  (derived-mode-p 'agent-shell-mode)))
                       feedback-buf))
         (entry (stax-plan--find-entry-by-plan (stax-ensure-loaded) abs-file plan-id))
         (dir (or (when entry (plist-get (stax-entry-target entry) :directory))
                  (file-name-directory abs-file)))
         (item (stax-plan--enqueue-asq prompt target-buf dir)))
    (stax-plan-park abs-file :stage "revise" :status 'active)
    (when (called-interactively-p 'any)
      (message "stax: queued revision for plan %s" plan-id))
    (list :plan-id plan-id :file abs-file :prompt prompt :item item)))

(defun stax-plan--resolve-profile (&optional profile interactive-p)
  "Resolve an `agent-shell' profile name from PROFILE or configured agents.
When INTERACTIVE-P is non-nil and no agent configs exist, prompts."
  (cond
   ((and (stringp profile) (not (string-empty-p (string-trim profile))))
    (string-trim profile))
   ((and profile (symbolp profile))
    (symbol-name profile))
   (t
    (let* ((configs (cond
                     ((fboundp 'agent-shell--resolved-agent-configs)
                      (agent-shell--resolved-agent-configs))
                     ((boundp 'agent-shell-agent-configs)
                      (if (functionp agent-shell-agent-configs)
                          (funcall agent-shell-agent-configs)
                        agent-shell-agent-configs))
                     (t nil)))
           (triples
            (delq nil
                  (seq-map
                   (lambda (cfg)
                     (let* ((ident (cond
                                    ((listp cfg)
                                     (or (map-elt cfg :identifier)
                                         (map-elt cfg :name)
                                         (map-elt cfg :buffer-name)))
                                    ((symbolp cfg) cfg)
                                    ((stringp cfg) cfg)))
                            (name (cond
                                   ((symbolp ident) (symbol-name ident))
                                   ((stringp ident) ident)))
                            (desc (or (and (listp cfg) (map-elt cfg :buffer-name))
                                      "agent-shell profile")))
                       (when (and name (not (string-empty-p name)))
                         (cons name (cons desc name)))))
                   configs))))
      (cond
       (triples
        (or (if (fboundp 'annotated-completing-read)
                (annotated-completing-read
                 triples
                 :prompt "Agent profile: "
                 :require-match t
                 :category 'stax-agent-profile
                 :or-nil t)
              (completing-read "Agent profile: "
                               (seq-map #'car triples) nil t))
            (user-error "No agent profile selected")))
       (interactive-p
        (let ((typed (string-trim (read-string "Agent profile: " "claude-code"))))
          (if (string-empty-p typed)
              (user-error "Agent profile must be non-empty")
            typed)))
       (t
        "default"))))))

(defun stax-plan--next-tasks (file)
  "Return Execution Plan rounds and ready tasks plist for FILE."
  (if (fboundp 'denote-mcp-plan-next-tasks)
      (denote-mcp-plan-next-tasks file)
    (with-current-buffer (find-file-noselect file)
      (save-excursion
        (save-restriction
          (widen)
          (let ((status (make-hash-table :test #'equal))
                (title (make-hash-table :test #'equal))
                (deps (make-hash-table :test #'equal))
                (order nil))
            (org-map-entries
             (lambda ()
               (when-let* ((id (or (org-entry-get (point) "CUSTOM_ID")
                                   (org-entry-get (point) "ID"))))
                 (setf (map-elt status id) (or (org-get-todo-state) ""))
                 (setf (map-elt title id) (org-get-heading t t t t))))
             nil 'file)
            (goto-char (point-min))
            (when (re-search-forward "^\\* Execution Plan[ \t]*$" nil t)
              (let ((sub-end (save-excursion
                               (or (and (re-search-forward "^\\* [^*]" nil t)
                                        (match-beginning 0))
                                   (point-max)))))
                (when (re-search-forward "^[ \t]*|" sub-end t)
                  (beginning-of-line)
                  (forward-line 2)
                  (while (and (< (point) sub-end)
                              (looking-at-p "^[ \t]*|"))
                    (let* ((cells (split-string
                                   (buffer-substring-no-properties
                                    (line-beginning-position)
                                    (line-end-position))
                                   "|"))
                           (task (nth 1 cells))
                           (dep (or (nth 2 cells) "")))
                      (when (and task (string-match "#\\([^]]+\\)\\]" task))
                        (let ((id (match-string 1 task))
                              (ds nil)
                              (start 0))
                          (while (string-match "#\\([^]]+\\)\\]" dep start)
                            (push (match-string 1 dep) ds)
                            (setq start (match-end 0)))
                          (push id order)
                          (setf (map-elt deps id) (nreverse ds)))))
                    (forward-line 1)))))
            (setq order (nreverse order))
            (let ((round (make-hash-table :test #'equal))
                  (done-kws (if (and (boundp 'org-done-keywords) org-done-keywords)
                                org-done-keywords
                              '("DONE")))
                  (changed t)
                  (passes 0)
                  (max-passes (max 1 (length order))))
              (while (and changed (< passes max-passes))
                (setq changed nil)
                (setq passes (1+ passes))
                (seq-do
                 (lambda (id)
                   (let* ((dep-rounds (seq-map (lambda (d)
                                                 (or (map-elt round d) 0))
                                               (map-elt deps id)))
                          (next-r (1+ (apply #'max 0 dep-rounds))))
                     (unless (equal (map-elt round id) next-r)
                       (setf (map-elt round id) next-r)
                       (setq changed t))))
                 order))
              (let ((rounds-map (make-hash-table :test #'eql))
                    (ready nil)
                    (counts nil))
                (seq-do
                 (lambda (id)
                   (let ((r (or (map-elt round id) 1))
                         (st (or (map-elt status id) "")))
                     (setf (map-elt rounds-map r)
                           (append (map-elt rounds-map r) (list id)))
                     (if-let* ((cell (assoc st counts)))
                         (setcdr cell (1+ (cdr cell)))
                       (push (cons st 1) counts))
                     (when (and (equal st "TODO")
                                (seq-every-p (lambda (d)
                                               (member (map-elt status d) done-kws))
                                             (map-elt deps id)))
                       (push (list :id id
                                   :title (or (map-elt title id) "")
                                   :status st)
                             ready))))
                 order)
                (let ((rounds (thread-last (map-keys rounds-map)
                                           (seq-sort #'<)
                                           (seq-map (lambda (r)
                                                      (list :round r
                                                            :ids (map-elt rounds-map r)))))))
                  (list :ready (nreverse ready)
                        :rounds rounds
                        :counts counts))))))))))

;;;###autoload
(defun stax-plan-start (&optional plan-file profile)
  "Start execution of approved PLAN-FILE using agent PROFILE.
Verifies `#+execution_status:' is \"approved\", instantiates a workflow
train when `agent-shell-workflow-train-instantiate-denote-plan' is
bound, enqueues round-1 ready tasks into `agent-shell-queue', sets
`#+execution_status: in-progress', and parks the entry as `[running:
PROFILE]'."
  (interactive)
  (let* ((abs-file (stax-plan--resolve-plan-file plan-file))
         (meta (stax-plan--read-metadata abs-file))
         (plan-id (plist-get meta :plan-id))
         (exec-status (or (plist-get meta :execution-status) "")))
    (unless (string-equal (downcase (string-trim exec-status)) "approved")
      (user-error "Plan %s must be approved before starting (current status: %s)"
                  plan-id (if (string-empty-p exec-status) "unset" exec-status)))
    (let* ((interactive-p (called-interactively-p 'any))
           (eff-profile (stax-plan--resolve-profile profile interactive-p))
           (next-tasks (stax-plan--next-tasks abs-file))
           (ready (seq-into (plist-get next-tasks :ready) 'list))
           (first-round-ids (plist-get (car (plist-get next-tasks :rounds)) :ids))
           (round-one-tasks (if first-round-ids
                                (seq-filter (lambda (task)
                                              (member (plist-get task :id)
                                                      first-round-ids))
                                            ready)
                              ready))
           (existing (stax-plan--find-entry-by-plan (stax-ensure-loaded) abs-file plan-id))
           (worktree (or (when existing
                           (plist-get (stax-entry-target existing) :directory))
                         (file-name-directory abs-file))))
      (unless round-one-tasks
        (user-error "Plan %s has no round-1 ready tasks" plan-id))
      (let* ((train (when (fboundp 'agent-shell-workflow-train-instantiate-denote-plan)
                      (agent-shell-workflow-train-instantiate-denote-plan
                       plan-id next-tasks
                       :profile eff-profile
                       :worktree worktree)))
             (enqueued
              (seq-map
               (lambda (task)
                 (let* ((tid (plist-get task :id))
                        (ttitle (plist-get task :title))
                        (prompt (format "Execute bounded task %s%s from Denote plan %s (%s) with profile %s. Read only the plan, this task, and cited files; update task state and LOGBOOK; stop."
                                        tid
                                        (if (and (stringp ttitle)
                                                 (not (string-empty-p ttitle)))
                                            (format " (%s)" ttitle)
                                          "")
                                        plan-id abs-file eff-profile))
                        (item (stax-plan--enqueue-asq prompt nil worktree))
                        (item-id (or (and (fboundp 'agent-shell-queue-item-id)
                                          (ignore-errors (agent-shell-queue-item-id item)))
                                     (and (listp item) (plist-get item :id)))))
                   (setf (map-elt stax-plan--enqueued-tasks
                                  (or item-id (cons plan-id tid)))
                         (list :plan-id plan-id
                               :task-id tid
                               :profile eff-profile
                               :item-id item-id))
                   (list :plan-id plan-id :task-id tid :item-id item-id :item item)))
               round-one-tasks)))
        (stax-plan--set-execution-status abs-file "in-progress")
        (let ((entry (stax-plan-park abs-file
                                     :repo-root worktree
                                     :annotation (format "[running: %s]" eff-profile)
                                     :status 'active)))
          (with-stax-mutation _tr
            (setf (stax-entry-target entry)
                  (append (stax-entry-target entry)
                          (list :profile eff-profile
                                :enqueued-tasks
                                (seq-map (lambda (e)
                                           (list :plan-id (plist-get e :plan-id)
                                                 :task-id (plist-get e :task-id)
                                                 :item-id (plist-get e :item-id)))
                                         enqueued)))))
          (when interactive-p
            (message "stax: started plan %s (%d task(s)) with %s"
                     plan-id (length enqueued) eff-profile))
          (list :plan-id plan-id
                :profile eff-profile
                :train train
                :enqueued enqueued
                :entry entry))))))

;;;###autoload
(defun stax-plan-park-for-review (plan-file repo-root &optional range)
  "Mark PLAN-FILE `in-review' and park it on the stream-routed stack.
REPO-ROOT records the repository directory; RANGE defaults to
\"HEAD~1..HEAD\"."
  (let* ((abs-file (expand-file-name plan-file))
         (abs-repo (expand-file-name repo-root))
         (eff-range (if (and (stringp range) (not (string-empty-p (string-trim range))))
                        (string-trim range)
                      "HEAD~1..HEAD")))
    (stax-plan--set-execution-status abs-file "in-review")
    (stax-plan-park abs-file
                    :repo-root abs-repo
                    :stage "review"
                    :range eff-range
                    :annotation (format "[review] %s" eff-range)
                    :status 'active)))

(defun stax-plan--read-diff-review (review-file)
  "Read diff-review/1 JSON from REVIEW-FILE."
  (if (fboundp 'agent-shell-workflow-review-read-diff-review-file)
      (agent-shell-workflow-review-read-diff-review-file review-file)
    (unless (and (stringp review-file) (file-readable-p review-file))
      (user-error "Diff review file not readable: %S" review-file))
    (let* ((data (with-temp-buffer
                   (insert-file-contents review-file)
                   (json-parse-buffer :object-type 'hash-table
                                      :array-type 'array
                                      :null-object nil
                                      :false-object :false)))
           (fmt (map-elt data "format")))
      (when (and fmt (not (equal fmt "diff-review/1")))
        (user-error "Unsupported diff review format %S (expected diff-review/1)" fmt))
      (let* ((raw-verdict (map-elt data "verdict"))
             (verdict (when (hash-table-p raw-verdict)
                        (list :state (map-elt raw-verdict "state")
                              :head (map-elt raw-verdict "head")
                              :by (map-elt raw-verdict "by")
                              :at (map-elt raw-verdict "at"))))
             (findings
              (thread-last (seq-into (or (map-elt data "comments") []) 'list)
                           (seq-filter (lambda (comment)
                                         (not (eq (map-elt comment "resolved") t))))
                           (seq-map
                            (lambda (comment)
                              (let* ((path (map-elt comment "path"))
                                     (lines (when-let* ((raw-lines (map-elt comment "lines")))
                                              (seq-into raw-lines 'list)))
                                     (body (map-elt comment "body")))
                                (list :id (map-elt comment "id")
                                      :path path
                                      :lines lines
                                      :body body
                                      :author (map-elt comment "author")
                                      :at (map-elt comment "at")
                                      :digest (secure-hash
                                               'sha256
                                               (prin1-to-string (list path lines body)))
                                      :hunk nil)))))))
        (list :format (or fmt "diff-review/1")
              :review-file (expand-file-name review-file)
              :root (map-elt data "root")
              :base (map-elt data "base")
              :head (map-elt data "head")
              :verdict verdict
              :request-id (or (map-elt data "request_id")
                              (map-elt data "request-id"))
              :comments findings)))))

(defun stax-plan-diff-review-to-asq (review-file plan-id &optional buffer)
  "Enqueue bounded ASQ follow-ups for new unresolved comments in REVIEW-FILE.
PLAN-ID identifies the plan in deduplication keys `(PLAN-ID PATH LINES
DIGEST)' stored in `stax-plan--seen-review-comments'.  Optional BUFFER
targets a live `agent-shell' buffer.  Returns newly enqueued keys/IDs."
  (let* ((parsed (stax-plan--read-diff-review review-file))
         (root (plist-get parsed :root))
         (comments (plist-get parsed :comments))
         (enqueued nil))
    (seq-do
     (lambda (comment)
       (let* ((path (plist-get comment :path))
              (lines (plist-get comment :lines))
              (body (or (plist-get comment :body) ""))
              (hunk (plist-get comment :hunk))
              (digest (or (plist-get comment :digest)
                          (secure-hash 'sha256
                                       (prin1-to-string (list path lines body)))))
              (key (list plan-id path lines digest)))
         (unless (map-elt stax-plan--seen-review-comments key)
           (let* ((prompt (string-join
                           (delq nil
                                 (list (format "Address diff-review finding for plan %s."
                                               (or plan-id "unknown"))
                                       (format "File: %s%s"
                                               (or path "<unknown>")
                                               (if lines
                                                   (format " (lines %S)" lines)
                                                 ""))
                                       (format "Comment: %s" body)
                                       (when (and (stringp hunk)
                                                  (not (string-empty-p hunk)))
                                         (format "Diff hunk:\n%s" hunk))))
                           "\n"))
                  (item (stax-plan--enqueue-asq prompt buffer root))
                  (item-id (or (and (fboundp 'agent-shell-queue-item-id)
                                    (ignore-errors (agent-shell-queue-item-id item)))
                               (and (listp item) (plist-get item :id)))))
             (setf (map-elt stax-plan--seen-review-comments key) t)
             (push (or item-id key) enqueued)))))
     comments)
    (nreverse enqueued)))

(defun stax-plan--review-context-entry (review-file &optional plan-id root)
  "Find matching stax entry for REVIEW-FILE, PLAN-ID, or ROOT."
  (let ((tr (stax-ensure-loaded))
        (abs-file (expand-file-name review-file)))
    (or (stax-plan--find-entry-by-plan tr nil plan-id root)
        (seq-find (lambda (e)
                    (when-let* ((rf (plist-get (stax-entry-target e) :review-file)))
                      (equal (expand-file-name rf) abs-file)))
                  (stax-tree-all-entries tr)))))

;;;###autoload
(defun stax-plan-submit-review (&optional review-file plan-id)
  "Submit diff review REVIEW-FILE for PLAN-FILE/PLAN-ID.
Works explicitly on a `diff-review' buffer or JSON file, including
worktree reviews.  Extracts unresolved findings into ASQ follow-ups,
submits `agent-shell-workflow-review-submit-diff-file' when a request ID
is linked, or marks the stax entry `[review-approved]' when the verdict
is \"approved\" with zero unresolved comments."
  (interactive)
  (let* ((buf-file (or (buffer-file-name (current-buffer))
                       (when (and (boundp 'diff-review--review)
                                  (buffer-live-p diff-review--review))
                         (buffer-file-name diff-review--review))))
         (abs-review (cond
                      ((and (stringp review-file) (file-readable-p review-file))
                       (expand-file-name review-file))
                      (review-file
                       (user-error "Diff review file not readable: %s" review-file))
                      ((and (stringp buf-file) (file-readable-p buf-file))
                       (expand-file-name buf-file))
                      ((called-interactively-p 'any)
                       (expand-file-name
                        (read-file-name "Diff review JSON file: " nil nil t)))
                      (t
                       (user-error "No diff review buffer or file resolved"))))
         (parsed (stax-plan--read-diff-review abs-review))
         (root (plist-get parsed :root))
         (review-buf (find-buffer-visiting abs-review))
         (buf-plan-id (or (and (buffer-live-p review-buf)
                               (buffer-local-value 'stax-plan--review-plan-id
                                                   review-buf))
                          stax-plan--review-plan-id))
         (entry (stax-plan--review-context-entry abs-review
                                                 (or plan-id buf-plan-id)
                                                 root))
         (eff-plan-id (or plan-id
                          buf-plan-id
                          (when entry
                            (plist-get (stax-entry-target entry) :plan-id))
                          "unknown"))
         (request-id (or (and (buffer-live-p review-buf)
                              (buffer-local-value 'stax-plan--review-request-id
                                                  review-buf))
                         stax-plan--review-request-id
                         (plist-get parsed :request-id)
                         (when entry
                           (plist-get (stax-entry-target entry)
                                      :review-request-id))))
         (verdict-state (plist-get (plist-get parsed :verdict) :state))
         (comments (plist-get parsed :comments))
         (enqueued (stax-plan-diff-review-to-asq abs-review eff-plan-id))
         (submit-res (when (and request-id
                                (fboundp 'agent-shell-workflow-review-submit-diff-file))
                       (agent-shell-workflow-review-submit-diff-file
                        abs-review request-id
                        :repo-root root
                        :provenance 'interactive-human)))
         (approved-p (and (equal verdict-state "approved")
                          (null comments))))
    (when entry
      (with-stax-mutation tr
        (let ((eid (stax-entry-id entry)))
          (cond
           (approved-p
            (stax-annotate-entry-in-tree tr eid "[review-approved]")
            (stax-set-entry-status tr eid 'finished))
           ((or (equal verdict-state "changes") comments)
            (stax-annotate-entry-in-tree
             tr eid (format "[review-changes] %dc" (length comments)))
            (stax-set-entry-status tr eid 'active))))))
    (when (called-interactively-p 'any)
      (message "stax: submitted review %s (%d new ASQ item(s))"
               (file-name-nondirectory abs-review) (length enqueued)))
    (list :review-file abs-review
          :plan-id eff-plan-id
          :verdict verdict-state
          :enqueued enqueued
          :request-result submit-res
          :approved approved-p)))

(defun stax-plan--on-diff-review-verdict (&rest _args)
  "After `diff-review--set-verdict', submit linked plan review if present."
  (when (and stax--adapters-active buffer-file-name)
    (let* ((root (and (boundp 'diff-review--root) diff-review--root))
           (entry (stax-plan--review-context-entry
                   buffer-file-name stax-plan--review-plan-id root))
           (plan-id (or stax-plan--review-plan-id
                        (when entry
                          (plist-get (stax-entry-target entry) :plan-id)))))
      (when plan-id
        (stax-plan-submit-review buffer-file-name plan-id)))))

(defun stax-plan--git-output (dir &rest args)
  "Run read-only `git -C DIR ARGS...' and return trimmed stdout or nil."
  (with-temp-buffer
    (when (zerop (apply #'call-process "git" nil t nil "-C" dir args))
      (string-trim (buffer-string)))))

(defun stax-plan-check-commit-policy (repo-dir)
  "Check git commit worktree policy for REPO-DIR without running `git commit'.
Returns `(:ok BOOL :branch BRANCH :linked-worktree BOOL :remote URL ...)'."
  (let ((dir (expand-file-name repo-dir)))
    (if (not (file-directory-p dir))
        (list :ok nil
              :reason (format "Repository directory does not exist: %s" dir)
              :repo-dir dir)
      (let* ((branch (stax-plan--git-output dir "rev-parse" "--abbrev-ref" "HEAD"))
             (raw-git-dir (stax-plan--git-output dir "rev-parse" "--git-dir"))
             (raw-common-dir (stax-plan--git-output dir "rev-parse" "--git-common-dir"))
             (origin-url (or (stax-plan--git-output dir "remote" "get-url" "origin")
                             "")))
        (if (or (null branch) (null raw-git-dir) (null raw-common-dir))
            (list :ok nil
                  :reason (format "Not a git repository: %s" dir)
                  :repo-dir dir)
          (let* ((git-dir (file-truename (expand-file-name raw-git-dir dir)))
                 (common-dir (file-truename (expand-file-name raw-common-dir dir)))
                 (linked-p (not (equal git-dir common-dir)))
                 (on-main-p (member branch '("main" "master")))
                 (lower-url (downcase origin-url))
                 (casaphq-p (string-match-p "casaphq" lower-url))
                 (allowed-direct-p
                  (or (string-match-p "\\.emacs\\.d" lower-url)
                      (string-match-p "/\\.emacs\\.d/?\\'" dir)
                      (string-match-p "\\bgaren\\b" lower-url)
                      (string-equal (file-name-nondirectory
                                     (directory-file-name dir))
                                    "garen"))))
            (if (and casaphq-p on-main-p (not linked-p) (not allowed-direct-p))
                (list :ok nil
                      :reason (format "Commit blocked: casaphq repository on %s requires a linked worktree"
                                      branch)
                      :branch branch
                      :linked-worktree nil
                      :remote origin-url
                      :repo-dir dir)
              (list :ok t
                    :branch branch
                    :linked-worktree linked-p
                    :remote origin-url
                    :repo-dir dir))))))))

(defun stax-plan-assert-commit-policy (repo-dir)
  "Assert git commit policy for REPO-DIR or signal `user-error'."
  (let ((res (stax-plan-check-commit-policy repo-dir)))
    (unless (plist-get res :ok)
      (user-error "%s" (plist-get res :reason)))
    res))

;;;###autoload
(defun stax-plan-check-commit-policy-command (&optional repo-dir)
  "Interactively check commit worktree policy for REPO-DIR."
  (interactive)
  (let* ((dir (or repo-dir default-directory))
         (res (stax-plan-check-commit-policy dir)))
    (if (plist-get res :ok)
        (message "stax: commit policy ok (%s, worktree=%s)"
                 (plist-get res :branch)
                 (if (plist-get res :linked-worktree) "linked" "primary"))
      (user-error "%s" (plist-get res :reason)))
    res))

;;;###autoload
(transient-define-prefix stax-plan-dispatch ()
  "Dispatch menu for stax plan review gate, execution, and diff review."
  [["Review Gate & Execution"
    ("s" "Sign off plan" stax-plan-signoff)
    ("r" "Revise plan via ASQ" stax-plan-revise)
    ("g" "Start approved plan" stax-plan-start)]
   ["Diff Review & Policy"
    ("v" "Submit diff review" stax-plan-submit-review)
    ("c" "Check commit policy" stax-plan-check-commit-policy-command)]])

(provide 'stax-plan)
;;; stax-plan.el ends here
