;;; denote-workflow-notes.el --- Plan, report and tracker notes for denote-mcp -*- lexical-binding: t; -*-

;; Author: Sam Kleinman <sam@tychoish.com>
;; Maintainer: Sam Kleinman <sam@tychoish.com>
;; Keywords: tools, mcp, denote, notes

;;; Commentary:
;;
;; Typed agent notes -- plans, reports and trackers -- on the
;; `denote-workflow' service.  This file registers typed creation and
;; the lifecycle tools that work
;; on plans and trackers alike: `denote_update_note', `denote_next_tasks'
;; and `denote_close_note'.
;;
;; The mutation helpers live in denote-workflow-common.el (frontmatter, drawers,
;; questions), denote-workflow-plan.el (plans) and denote-workflow-tracker.el
;; (trackers).  A plan or tracker also gets a standing TODO in agentic.org
;; when `orgx-mcp' is available.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'denote)
(require 'mcpkit)
(require 'denote-workflow)
(require 'denote-workflow-common)
(require 'denote-workflow-plan)
(require 'denote-workflow-tracker)

(declare-function orgx-mcp-capture-run "orgx-mcp" (target heading &optional body-str clock-in-p))
(declare-function orgx-mcp-capture-target "orgx-mcp" (keys))
(declare-function orgx-capture-register-templates "orgx-capture" ())
(declare-function orgx-mcp-close-task "orgx-mcp" (file))
(declare-function orgx-mcp--target-file "orgx-mcp" (target))

(defconst denote-mcp-notes-types
  '((plan :tags ("agent" "plan") :template plan :capture t)
    (report :tags ("agent" "report") :template nil :capture nil)
    (tracker :tags ("agent" "tracker") :template tracker :capture t))
  "Typed notes: tags, denote template symbol, and whether to capture a TODO.")

(mcpkit-register-tool 'denote_create_typed_note 'denote-workflow
  :description "Create a typed plan, report, or tracker note."
  :input-schema '(:type "object"
                  :properties (:title (:type "string" :description "Title of the note")
                               :keywords (:type "array" :items (:type "string") :description "List of tag strings")
                               :sequence (:type "string" :description "Optional Folgezettel sequence (e.g. '3a1')")
                               :content (:type "string" :description "Initial note content body")
                               :file_type (:type "string" :enum ["org" "markdown" "text"] :description "File type (default org)")
                               :date (:type "string" :description "Optional date string YYYY-MM-DD")
                               :type (:type "string" :enum ["plan" "report" "tracker"]
                                            :description "Typed agent note: sets tags and template, and captures a standing TODO to agentic.org for plans and trackers")
                               :capture (:type "boolean" :description "Typed notes only: override agenda capture; omitted preserves the type default")
                               :sequence_or_parent (:type "string" :description "Typed notes only: parent signature (next child) or an unused exact signature"))
                  :required ["title" "type"])
  (denote-mcp-notes-create args))

(defun denote-mcp-notes--capture (id title)
  "Capture a TODO linking denote ID (titled TITLE) to the active-plan index.
Return t, or an error string when capture is unavailable or fails."
  (condition-case err
      (progn
        (require 'orgx-mcp)
        (orgx-capture-register-templates)
        (orgx-mcp-capture-run
         (orgx-mcp-capture-target '("artt" "art" "att" "at"))
         (format "TODO [[denote:%s][%s]]" id title))
        t)
    (error (error-message-string err))))

;;;###autoload
(defun denote-mcp-notes-create (args)
  "Create a typed note from the `denote_create_note' tool ARGS plist.
ARGS has :type (plan, report or tracker), :title and optional :content,
:file_type and :sequence_or_parent (a parent signature gets its next
child, an unused signature is assigned as given)."
  (let* ((type (intern (plist-get args :type)))
         (spec (or (alist-get type denote-mcp-notes-types)
                   (user-error "Unknown note type %S (plan, report or tracker)" type)))
         (tags (plist-get spec :tags))
         (capture (if (plist-member args :capture)
                      (eq (plist-get args :capture) t)
                    (plist-get spec :capture)))
         (title (plist-get args :title))
         (content (plist-get args :content))
         (ft-str (plist-get args :file_type))
         (ft (if (and ft-str (string-prefix-p "markdown" ft-str)) 'markdown-yaml 'org))
         (denote-directory (denote-mcp-get-directory))
         (captured nil) file-path id)
    (denote-mcp-mutating
     (save-window-excursion
       (denote title tags ft nil nil (plist-get spec :template))
       (when (eq ft 'org) (denote-mcp-common--normalize-frontmatter))
       (goto-char (point-max))
       (unless (bolp) (insert "\n"))
       (when content (insert content))
       (when (eq ft 'org) (denote-mcp-common--normalize-property-drawers))
       (save-buffer)
       (setq file-path (denote-mcp-common--place-in-sequence
                        (buffer-file-name) (plist-get args :sequence_or_parent) tags))
       (setq denote-mcp-common--last-created-file file-path
             denote-mcp-tracker--last-created-file
             (if (eq type 'tracker) file-path denote-mcp-tracker--last-created-file)
             id (and (string-match "\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)"
                                   (file-name-nondirectory file-path))
                     (match-string 1 (file-name-nondirectory file-path))))
       (when capture
         (setq captured (denote-mcp-notes--capture (or id (file-name-base file-path)) title)))))
    (append (list :status "ok" :path file-path :id (or id "") :title title :type (symbol-name type))
            (when capture
              (list :todo_captured (if (eq captured t) t :json-false)
                    :todo_error (if (stringp captured) captured :null))))))

(defun denote-mcp-notes--file (target)
  "Resolve TARGET (path, denote ID or slug) to an existing note file."
  (or (denote-mcp--find-file target)
      (user-error "Note not found: %s" target)))

(defmacro denote-mcp-notes--with-clean-org (file &rest body)
  "Run BODY on Org FILE without overwriting unsaved or stale buffers."
  (declare (indent 1))
  `(let ((visiting (get-file-buffer ,file)))
     (when (and visiting
                (or (buffer-modified-p visiting)
                    (not (verify-visited-file-modtime visiting))))
       (user-error "Save or reconcile the modified note first: %s" ,file))
     (denote-mcp-mutating
      (with-current-buffer (find-file-noselect ,file)
        (unless (derived-mode-p 'org-mode)
          (user-error "Workflow tools support Org notes"))
        (save-restriction
          (widen)
          ,@body)))))

(defun denote-mcp-notes--add-tasks (file tasks)
  "Add tracker TASKS (plists) to FILE; return the generated :ID: strings."
  (mapcar
   (lambda (task)
     (let ((id (denote-mcp-tracker-next-id file (plist-get task :id_hint)))
           (severity (plist-get task :severity)))
       (denote-mcp-tracker-add-task
        file (plist-get task :category) id (plist-get task :title)
        (or (plist-get task :status) "TODO") (or (plist-get task :priority) "B")
        (when severity (list (cons "SEVERITY" severity)))
        (plist-get task :body))
       id))
   tasks))

(mcpkit-register-tool 'denote_update_note 'denote-workflow
  :description "Apply any combination of tracker task additions, task status changes, result journal entries, notes, decisions, question answers and an execution status to a plan OR tracker note in ONE call. Additions run first and return their generated :ID:s. Status changes re-derive a plan's Execution Plan table from the headings. Returns remaining open task counts; when every task of a plan is done and mark_executed is true the note is tagged x (renamed) automatically. Trackers are never auto-tagged."
  :input-schema '(:type "object"
                  :properties (:note (:type "string" :description "Plan or tracker file path, denote ID, or slug")
                               :add_tasks (:type "array" :description "Tracker only: tasks to add"
                                           :items (:type "object"
                                                   :properties (:category (:type "string" :description "Category heading under * Tasks (created if absent)")
                                                                :id_hint (:type "string" :description "Free text slugified into a unique :ID:")
                                                                :title (:type "string")
                                                                :status (:type "string" :description "TODO keyword, default TODO")
                                                                :priority (:type "string" :description "A, B or C; default B")
                                                                :severity (:type "string")
                                                                :body (:type "string"))
                                                   :required ["category" "id_hint" "title"]))
                               :results (:type "array" :description "Tracker only: journal entries under a task"
                                         :items (:type "object"
                                                 :properties (:id (:type "string" :description "Task :ID:")
                                                              :text (:type "string")
                                                              :label (:type "string" :description "Result (default) or Status"))
                                                 :required ["id" "text"]))
                               :transitions (:type "array" :description "Task status changes"
                                             :items (:type "object"
                                                     :properties (:id (:type "string" :description "Task :CUSTOM_ID: (plans) or :ID: (trackers)")
                                                                  :status (:type "string" :description "TODO keyword: INPROGRESS, DONE, BLOCKED, CANCELED, ..."))
                                                     :required ["id" "status"]))
                               :notes (:type "array" :description "Paragraphs to add under a heading"
                                       :items (:type "object"
                                               :properties (:heading (:type "string" :description "Regexp matching the heading line, e.g. \"^\\\\*\\\\* Assumptions\"")
                                                            :text (:type "string"))
                                               :required ["heading" "text"]))
                               :decisions (:type "array" :description "Design decisions to record"
                                           :items (:type "object"
                                                   :properties (:title (:type "string")
                                                                :text (:type "string")
                                                                :status (:type "string" :description "Default ACCEPTED")
                                                                :under (:type "string" :description "Heading regexp; default is the * Decisions section"))
                                                   :required ["title" "text"]))
                               :answers (:type "array" :description "Questions to answer"
                                         :items (:type "object"
                                                 :properties (:question_title (:type "string")
                                                              :answer_text (:type "string")
                                                              :new_state (:type "string" :description "Default ANSWERED"))
                                                 :required ["question_title" "answer_text"]))
                               :execution_status (:type "string" :description "proposed, in-progress, complete, blocked or abandoned. Marking complete needs user confirmation first; prefer denote_close_note.")
                               :mark_executed (:type "boolean" :description "Tag x when all plan tasks are done (default false)"))
                  :required ["note"])
  (let* ((file (denote-mcp-notes--file (plist-get args :note)))
         (added (denote-mcp-notes--add-tasks file (denote-mcp--list (plist-get args :add_tasks)))))
    (dolist (r (denote-mcp--list (plist-get args :results)))
      (denote-mcp-tracker-append-result file (plist-get r :id) (plist-get r :text) (plist-get r :label)))
    (let ((result
           (denote-mcp-plan-update
            file
            :transitions (mapcar (lambda (tr) (cons (plist-get tr :id) (plist-get tr :status)))
                                 (denote-mcp--list (plist-get args :transitions)))
            :notes (mapcar (lambda (n) (cons (plist-get n :heading) (plist-get n :text)))
                           (denote-mcp--list (plist-get args :notes)))
            :decisions (mapcar (lambda (d) (list (plist-get d :title) (plist-get d :text)
                                                 (plist-get d :status) (plist-get d :under)))
                               (denote-mcp--list (plist-get args :decisions)))
            :answers (mapcar (lambda (a) (list (plist-get a :question_title)
                                               (plist-get a :answer_text)
                                               (plist-get a :new_state)))
                             (denote-mcp--list (plist-get args :answers)))
            :execution-status (plist-get args :execution_status)
            :mark-executed (eq (plist-get args :mark_executed) t))))
      (list :status "ok"
            :file (plist-get result :file)
            :added_ids (vconcat added)
            :applied (plist-get result :applied)
            :total (plist-get result :total)
            :open (plist-get result :open)
            :all_done (if (plist-get result :all-done) t :json-false)
            :marked_executed (if (plist-get result :marked) t :json-false)))))

(mcpkit-register-tool 'denote_next_tasks 'denote-workflow
  :description "Read an Org plan's Execution Plan: TODO tasks whose dependencies are done, dependency groups and status counts. Not a tracker query; resume active tasks separately."
  :input-schema '(:type "object"
			:properties (:note (:type "string" :description "Plan file path, denote ID, or slug"))
			:required ["note"])
  (let* ((file (denote-mcp-notes--file (plist-get args :note)))
         (r (denote-mcp-plan-next-tasks file)))
    (list :status "ok" :file file
          :ready (vconcat (plist-get r :ready))
          :rounds (vconcat (mapcar (lambda (rd) (list :round (plist-get rd :round)
                                                      :ids (vconcat (plist-get rd :ids))))
                                   (plist-get r :rounds)))
          :counts (mapcar (lambda (c) (list :status (car c) :n (cdr c)))
                          (plist-get r :counts)))))

;;;###autoload
(defun denote-mcp-notes-plan-close-status (note)
  "Return close-readiness status plist for Denote plan NOTE.
Keys: `:ready' (non-nil when all tasks are DONE and status is not
`complete'), `:file', `:id', `:execution-status', `:open-count', and
`:question-count'.  Does not modify NOTE."
  (let* ((file (denote-mcp-notes--file note))
         (identity (denote-mcp--note-from-path file))
         (exec-status (with-current-buffer (find-file-noselect file)
                        (save-excursion
                          (goto-char (point-min))
                          (when (re-search-forward
                                 "^#\\+execution_status:[ \t]*\\(.*?\\)[ \t]*$"
                                 nil t)
                            (string-trim (match-string-no-properties 1))))))
         (next (denote-mcp-plan-next-tasks file))
         (counts (plist-get next :counts))
         (open-count 0)
         (question-count (length (denote-mcp-plan-unresolved-questions file))))
    (dolist (pair counts)
      (unless (member (car pair) '("DONE" "CANCELED" "CANCELLED"))
        (setq open-count (+ open-count (cdr pair)))))
    (list :ready (and (not (equal exec-status "complete"))
                      (not (null counts))
                      (= open-count 0))
          :file file
          :id (and identity (denote-mcp--note-id identity))
          :execution-status exec-status
          :open-count open-count
          :question-count question-count)))

;;;###autoload
(cl-defun denote-mcp-notes-close
    (note &key confirmed (resolve-questions t) (close-agenda t) (mark-executed t))
  "Close Denote plan or tracker NOTE and return structured effect results.
Requires CONFIRMED to be t.  RESOLVE-QUESTIONS sweeps remaining
QUESTION headings when non-nil; nil errors if any remain unresolved.
CLOSE-AGENDA closes the matching `agentic.org' TODO when non-nil.
MARK-EXECUTED tags the note `x' and renames the file when non-nil."
  (unless (eq confirmed t)
    (user-error
     "Closing a note needs explicit user confirmation; pass confirmed true only after asking"))
  (let* ((file (denote-mcp-notes--file note))
         (identity (denote-mcp--note-from-path file))
         (effects nil)
         (failed nil))
    (denote-mcp-notes--with-clean-org file
      (when (not resolve-questions)
        (org-map-entries
         (lambda ()
           (when (member (org-get-todo-state) '("QUESTION" "IGNORED"))
             (user-error "Answer unresolved questions before closeout")))
         nil 'file))
      (dolist (spec `((resolve_questions . ,resolve-questions)
                      (execution_status . t)
                      (close_agenda . ,close-agenda)
                      (mark_executed . ,mark-executed)))
        (let ((effect (car spec))
              (enabled (cdr spec)))
          (cond
           ((not enabled)
            (push (list :effect (symbol-name effect) :status "skipped") effects))
           (failed
            (push (list :effect (symbol-name effect) :status "pending") effects))
           (t
            (condition-case error-data
                (progn
                  (pcase effect
                    ('resolve_questions (denote-mcp-plan-sweep-open-questions file))
                    ('execution_status (denote-mcp-plan-set-execution-status file "complete"))
                    ('close_agenda
                     (unless (fboundp 'orgx-mcp-close-task)
                       (error "Agenda close capability unavailable"))
                     (let ((agenda (orgx-mcp--target-file
                                    (orgx-mcp-capture-target '("artt" "art" "att" "at")))))
                       (denote-mcp-notes--with-clean-org agenda
                         (orgx-mcp-close-task file))))
                    ('mark_executed
                     (setq file (or (plist-get (denote-mcp--mark-executed file) :path) file))))
                  (push (list :effect (symbol-name effect) :status "applied") effects))
              (error
               (setq failed t
                     file (or (buffer-file-name) file))
               (push (list :effect (symbol-name effect) :status "failed"
                           :error (error-message-string error-data))
                     effects))))))))
    (list :status (if failed "partial" "ok") :file file :path file
          :id (and identity (denote-mcp--note-id identity))
          :effects (vconcat (nreverse effects)))))

(defun denote-mcp-notes--open-candidates ()
  "Return an alist of (LABEL . FILE) for plans and trackers not yet executed."
  (let (alist)
    (dolist (type '("plan" "tracker"))
      (dolist (note (denote-mcp--find-notes :tags (list "agent" type)
                                            :sort 'recent))
        (unless (seq-contains-p (denote-mcp--note-keywords note) "x")
          (let ((file (denote-mcp--note-path note)))
            (push (cons (format "%s: %s (%s)" type
                                (plist-get (denote-mcp--summary note) :title)
                                (denote-mcp--note-id note))
                        file)
                  alist)))))
    (nreverse alist)))

(defun denote-mcp-notes--read-closable ()
  "Prompt for a plan or tracker file to close.
Default to the current buffer's file when it is a plan or tracker."
  (let* ((candidates (or (denote-mcp-notes--open-candidates)
                         (user-error "No open plans or trackers")))
         (current (and buffer-file-name
                       (rassoc (expand-file-name buffer-file-name) candidates)))
         (choice (completing-read "Close plan or tracker: " candidates nil t
                                  nil nil (car current))))
    (cdr (assoc choice candidates))))

;;;###autoload
(defun denote-mcp-notes-close-plan (note &optional sweep-p)
  "Interactively close the plan or tracker NOTE after confirmation.
This is the stateless counterpart of `agent-shell-queue-close-active-plan':
NOTE is chosen explicitly rather than read from buffer state.  With
prefix argument SWEEP-P, sweep unresolved questions to ANSWERED;
otherwise unresolved questions block the closeout.  Return the
`denote-mcp-notes-close' result plist."
  (interactive (list (denote-mcp-notes--read-closable) current-prefix-arg))
  (unless (y-or-n-p (format "Close %s (tag x, rename, close agenda task)? "
                            (file-name-nondirectory (denote-mcp-notes--file note))))
    (user-error "Closeout cancelled"))
  (let ((res (denote-mcp-notes-close note :confirmed t
                                     :resolve-questions (and sweep-p t))))
    (message "Closed %s: %s" (plist-get res :path) (plist-get res :status))
    res))

(mcpkit-register-tool 'denote_close_note 'denote-workflow
  :description "Close a plan or tracker note: answer remaining questions, set execution_status complete, close its agentic.org TODO, tag it x (renames the file). Irreversible-ish and user-visible: only call after the user explicitly confirmed completion, and pass confirmed true."
  :input-schema '(:type "object"
			:properties (:note (:type "string" :description "Plan or tracker file path, denote ID, or slug")
					   :confirmed (:type "boolean" :description "Must be true: the user confirmed this closeout")
					   :resolve_questions (:type "boolean" :description "Sweep remaining questions (legacy default true); false requires substantive answers first")
					   :close_agenda (:type "boolean" :description "Close matching agenda task (default true)")
					   :mark_executed (:type "boolean" :description "Tag x and rename (default true)"))
			:required ["note" "confirmed"])
  (let ((resolve-q (if (plist-member args :resolve_questions)
                       (eq (plist-get args :resolve_questions) t)
                     t))
        (close-ag (if (plist-member args :close_agenda)
                      (eq (plist-get args :close_agenda) t)
                    t))
        (mark-ex (if (plist-member args :mark_executed)
                     (eq (plist-get args :mark_executed) t)
                   t)))
    (denote-mcp-notes-close (plist-get args :note)
                            :confirmed (plist-get args :confirmed)
                            :resolve-questions resolve-q
                            :close-agenda close-ag
                            :mark-executed mark-ex)))

(mcpkit-register-tool 'denote_tracker_list 'denote-workflow
  :description "List Org tracker tasks by stable ID, with optional exact status and category filters. This is not dependency readiness."
  :input-schema '(:type "object"
			:properties (:note (:type "string")
					   :status (:type "string")
					   :category (:type "string"))
			:required ["note"])
  (let ((file (denote-mcp-notes--file (plist-get args :note))))
    (denote-mcp-silently
     (with-current-buffer (find-file-noselect file)
       (unless (derived-mode-p 'org-mode)
         (user-error "Tracker tools support Org notes"))
       (save-restriction
         (widen)
         (let (tasks-position)
           (org-map-entries
            (lambda ()
              (when (and (= (org-current-level) 1)
                         (equal (org-get-heading t t t t) "Tasks"))
		(when tasks-position
                  (user-error "Multiple Tasks sections in tracker"))
		(setq tasks-position (point))))
            nil 'file)
           (when tasks-position
             (goto-char tasks-position)
             (org-narrow-to-subtree))
           (list :status "ok" :path file
                 :tasks (if tasks-position
                            (vconcat (denote-mcp-tracker-list
                                      file (plist-get args :status)
                                      (plist-get args :category)))
                          []))))))))

(mcpkit-register-tool 'denote_tracker_edit 'denote-workflow
  :description "Retitle and/or move an Org tracker task by stable ID, preserving its history. Returns canonical identity and path."
  :input-schema '(:type "object"
			:properties (:note (:type "string") :id (:type "string")
					   :title (:type "string") :category (:type "string"))
			:required ["note" "id"])
  (let* ((file (denote-mcp-notes--file (plist-get args :note)))
         (id (plist-get args :id)))
    (unless (or (plist-get args :title) (plist-get args :category))
      (user-error "Supply title or category"))
    (denote-mcp-notes--with-clean-org file
				      (atomic-change-group
					(cl-letf (((symbol-function 'save-buffer) #'ignore))
						 (when (plist-get args :title)
						   (denote-mcp-tracker-retitle file id (plist-get args :title)))
						 (when (plist-get args :category)
						   (denote-mcp-tracker-move file id (plist-get args :category)))))
				      (save-buffer))
    (list :status "ok" :path file :id id)))

(provide 'denote-workflow-notes)
;;; denote-workflow-notes.el ends here
