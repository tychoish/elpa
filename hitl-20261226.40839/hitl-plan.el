;;; hitl-plan.el --- Resumable, reviewable bulk action plans -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, convenience, agent, ai
;; URL: https://github.com/tychoish/hitl

;; This file is not part of GNU Emacs.

;;; Commentary:

;; hitl-plan is a domain-agnostic engine for resumable bulk action plans.
;; A plan is a set of targets crossed with an ordered list of operations,
;; and each (target, operation) pair is a step with its own status: that
;; per-step status is what lets a plan be reviewed, partially executed,
;; interrupted with C-g, persisted to disk, and resumed later.
;;
;; The engine has four building blocks:
;; - Domains (`hitl-plan-register-domain') describe how to capture, resolve,
;;   format, and visit targets, and may supply a batch :driver.
;; - Operations (`hitl-plan-register-op') are registered per domain, and the
;;   domain `t' acts as a fallback for domain-neutral operations.
;; - Each plan is saved atomically as one `.eld' file in
;;   `hitl-plan-directory'.
;; - `hitl-plan-execute' runs a plan through the built-in quit-safe per-step
;;   iterator, or through the domain's :driver, which iterates natively and
;;   calls `hitl-plan-run-step' for each target.
;;
;; A step interrupted mid-apply stays pending and is applied again on
;; resume, so operations should be idempotent.  A plan whose steps all
;; failed still ends `complete', so inspect the step statuses for the
;; outcome.
;;
;; The built-in `file-target' domain handles (:file :line :pos :snippet)
;; targets, so the engine works without any other package.
;;
;; Operation :apply functions receive the operation's args.  When the
;; resolved target is a marker, the apply function runs with that marker's
;; buffer current and point at the marker.  The engine dynamically binds
;; `hitl-plan-current-plan', `hitl-plan-current-step', `hitl-plan-current-op'
;; and `hitl-plan-current-target' for any resolved value.
;;
;; Optional domain slots (keywords of `hitl-plan-register-domain'):
;; - :directory, a string or a function of no arguments returning one, is the
;;   domain's plan store.  `hitl-plan-create' uses it when no :directory is
;;   given, and `hitl-plan-list' and `hitl-plan-get' use it when a domain is
;;   given without a directory.  A plan's own `directory' slot is
;;   authoritative for saving, reloading and refreshing.
;; - :migrate-plist, (lambda (PLIST)) returning PLIST, upgrades legacy saved
;;   data.  `hitl-plan-from-plist' applies it before building the struct when
;;   the data's :domain names the domain, or when the data has no :domain and
;;   a legacy domain is supplied: via the LEGACY-DOMAIN argument of
;;   `hitl-plan-from-plist' and `hitl-plan-load', or else, in
;;   `hitl-plan-load', the registered domain whose store (:directory) is the
;;   file's directory, falling back to `file-target'.
;; - :after-steps-added, (lambda (PLAN NEW-STEPS)), runs in `hitl-plan-create'
;;   (with all created steps) once the steps are built and before the first
;;   save, and in `hitl-plan-add-op' (with only the newly added steps) after
;;   they are appended and before the save, so it may adjust steps.  It is
;;   not called when there are no new steps.

;;; Code:

(require 'cl-lib)
(require 'compile)
(require 'logx)
(require 'map)
(require 'seq)
(require 'subr-x)

(declare-function hitl-plan-ui-refresh-plan "hitl-plan-ui" (plan))
(declare-function hitl-plan-decide-register "hitl-plan-decide" ())
(declare-function hitl-plan-decide-policy "hitl-plan-decide" (step))
(declare-function hitl-plan-decide-resolve "hitl-plan-decide" (target policy))

(defgroup hitl-plan nil
  "Resumable bulk action plans."
  :group 'tools
  :prefix "hitl-plan-")

(defcustom hitl-plan-directory (locate-user-emacs-file "hitl-plans/")
  "Directory where saved `hitl-plan' files (`.eld') are stored."
  :type 'directory
  :group 'hitl-plan)

(defcustom hitl-plan-log-notes 'ignore
  "Default note-logging mode for new plans.
`ignore' records no notes, `one' uses a single plan note for every step,
and `each' uses a note stored on each step."
  :type '(choice (const :tag "Ignore notes" ignore)
                 (const :tag "One note for all steps" one)
                 (const :tag "Note per step" each))
  :group 'hitl-plan)

(defcustom hitl-plan-save-buffers t
  "When non-nil, save each file buffer touched by an executed plan."
  :type 'boolean
  :group 'hitl-plan)

(defcustom hitl-plan-step-functions nil
  "Abnormal hook run after each step succeeds.
Each function receives the `hitl-plan-step' and its `hitl-plan'.  When the
target resolved to a marker, point is at that marker in its buffer."
  :type 'hook
  :group 'hitl-plan)

(defcustom hitl-plan-after-apply-functions nil
  "Abnormal hook run once per touched file after a plan executes.
Each function receives FILE, the list of `hitl-plan-step's newly done in it
during this execution, and the `hitl-plan'.  FILE's buffer is current
when FILE exists, and is saved afterwards if `hitl-plan-save-buffers'.
Steps are grouped by the `:file' of their target, so this assumes plist
targets; steps whose target has no `:file' are passed together with FILE
nil and no buffer is made current or saved.  A domain whose targets are
not file plists can leave `hitl-plan-save-buffers' nil and ignore FILE."
  :type 'hook
  :group 'hitl-plan)

(defcustom hitl-plan-agent-may-apply nil
  "When non-nil, unattended callers may execute plans without user approval.
This covers the MCP `plan_execute' tool and queued `hitl-plan' items for
plans created over MCP (see `hitl-plan-origin-mcp-p').  Otherwise such plans
are only reviewed by the user, who executes them in the review buffer
\(after an explicit confirmation) or by queueing them interactively."
  :type 'boolean
  :group 'hitl-plan)

(defcustom hitl-plan-status-include-ops nil
  "When non-nil, include the `:ops' array in `hitl-plan-summary' output."
  :type 'boolean
  :group 'hitl-plan)

(defcustom hitl-plan-notify-functions nil
  "Hook functions run when a plan reaches a terminal or blocked state.
Each function is called with (PLAN STATE &optional STEP), where STATE is
`complete', `failed', `blocked', or `paused'."
  :type 'hook
  :group 'hitl-plan)

(defvar hitl-plan-restricted nil
  "Non-nil while code runs on behalf of an MCP-origin (untrusted) plan.
Bound by `hitl-plan-execute' and by the MCP plan creation functions.  Domains
and operations consult `hitl-plan-restricted-p' to refuse risky actions, such
as touching files outside an allow-list.")

(defconst hitl-plan-format-version 1
  "Format version for saved `.eld' plan files.")

;;; Data Model

(cl-defstruct (hitl-plan (:constructor hitl-plan--make)
                         (:copier nil))
  "A saved, resumable bulk action plan.
STATUS is one of `draft', `running', `paused', `complete', or `discarded'.
LOG-NOTES is one of `ignore', `one', or `each'.
EXECUTION is `bulk' for operation batches, or `steps' for ordered workflows."
  id domain created updated description scope ops
  (log-notes hitl-plan-log-notes) note steps (status 'draft)
  directory metadata (execution 'bulk))

(cl-defstruct (hitl-plan-op (:constructor hitl-plan-op--make)
                            (:copier nil))
  "One operation in a `hitl-plan'."
  name args)

(cl-defstruct (hitl-plan-step (:constructor hitl-plan-step--make)
                              (:copier nil))
  "One target and operation pairing in a `hitl-plan'.
OP is the `hitl-plan-op' (the same object held in the plan's ops).
STATUS is one of `pending', `active', `done', `failed', `skipped', or a
domain-chosen terminal status such as `missing' (see `hitl-plan-domain'
UNRESOLVED-STATUS).  Ordered plans also use `waiting' and `ready'.
REQUEST and RESPONSE hold suspension data.  HISTORY records transitions,
including prior failures.  DURATION records elapsed seconds and META
holds optional domain-specific step telemetry."
  id target op (status 'pending) note message request response history
  duration meta)

(cl-defstruct (hitl-plan-op-spec (:constructor hitl-plan-op-spec--make)
                                 (:copier nil))
  "Registered operation specification."
  domain name key label read-args apply describe from-json schema validate
  queueable order-last extra resume alternatives)

(cl-defstruct (hitl-plan-domain (:constructor hitl-plan-domain--make)
                                (:predicate hitl-plan-domain-struct-p)
                                (:copier nil))
  "Registered target domain.
DRIVER is (lambda (PLAN OP PENDING-STEPS RESOLVED-ALIST)); see
`hitl-plan-execute'.
UNRESOLVED-STATUS (symbol, default `failed') and UNRESOLVED-MESSAGE (string
or (lambda (PLAN STEP)) returning one; default \"target no longer
resolves\") describe how steps whose target cannot be resolved are
marked.  ACCEPT-BUFFER is an optional predicate on a buffer, used by
integrations such as agent-shell-queue-plan.
DIRECTORY (string or function of no arguments) is the domain's default plan
store; MIGRATE-PLIST is (lambda (PLIST)) returning upgraded legacy saved
data; AFTER-STEPS-ADDED is (lambda (PLAN NEW-STEPS)) run by `hitl-plan-create'
and `hitl-plan-add-op' after steps are added and before the save.
SANITIZE-TARGET is (lambda (TARGET)) returning a trustworthy replacement for
a caller-supplied TARGET, or signalling an error; the MCP tools apply it to
explicit targets so an agent cannot show one thing and act on another.
ASYNC-P, YIELD-DELAY, CONCURRENCY, CANCEL-STEP, and FORMAT-SUMMARY
configure cooperative asynchronous execution and live progress display."
  name label resolve-target capture-target format-target visit-target
  build-batch rebuild-batch lock-batch unlock-batch driver inject-note
  unresolved-status unresolved-message accept-buffer
  directory migrate-plist after-steps-added sanitize-target
  target-directory regenerate recover-step after-reset step-alternatives
  async-p yield-delay concurrency cancel-step format-summary)

(defvar hitl-plan--store (make-hash-table :test #'equal)
  "In-memory cache of `hitl-plan' objects keyed by ID.
The cache is keyed by ID alone, so plan IDs are assumed to be unique
across every store (directory): loading a same-ID plan from another
directory replaces the cached one, and `hitl-plan-create' refuses an
explicit ID that is already cached or saved in its target directory.")

(defvar hitl-plan-current-plan nil
  "The `hitl-plan' whose step is running, while a step applies.")

(defvar hitl-plan-current-step nil
  "The `hitl-plan-step' being applied.")

(defvar hitl-plan-current-op nil
  "The `hitl-plan-op' being applied.")

(defvar hitl-plan-current-target nil
  "The resolved target (marker or domain context) being applied.")

(defvar hitl-plan-batch-buffer nil
  "Buffer returned by the domain's batch rebuild during a :driver call.")

(defvar hitl-plan--active-plans nil
  "Dynamically bound list of (ID . DIRECTORY) keys currently executing.")

(defvar hitl-plan--async-sessions (make-hash-table :test #'equal)
  "Active cooperative async plan sessions keyed by (ID . DIRECTORY).")

(defun hitl-plan--session-key (plan)
  "Return the active session key for PLAN."
  (cons (hitl-plan-id plan) (hitl-plan--directory plan)))

(defun hitl-plan-async-session (plan)
  "Return the active async session for PLAN, or nil."
  (when (hitl-plan-p plan)
    (map-elt hitl-plan--async-sessions (hitl-plan--session-key plan))))

(defun hitl-plan-async-running-p (plan)
  "Return non-nil when PLAN has an active asynchronous execution session."
  (not (null (hitl-plan-async-session plan))))

(defun hitl-plan--active-p (plan)
  "Return non-nil when PLAN's ID and store are executing in this Emacs."
  (or (member (hitl-plan--session-key plan) hitl-plan--active-plans)
      (hitl-plan-async-running-p plan)))

;;; Trust Origin

(defun hitl-plan-origin-mcp-p (plan)
  "Return non-nil if PLAN was created over MCP (metadata `:origin' is `mcp').
Such plans are untrusted: they are subject to the restrictions of
`hitl-plan-restricted-p' and need user approval to run unattended."
  (and (hitl-plan-p plan)
       (eq (plist-get (hitl-plan-metadata plan) :origin) 'mcp)))

(defun hitl-plan-restricted-p ()
  "Return non-nil when running on behalf of an MCP-origin plan.
True when `hitl-plan-restricted' is set or `hitl-plan-current-plan' is an
MCP-origin plan."
  (or hitl-plan-restricted
      (hitl-plan-origin-mcp-p hitl-plan-current-plan)))

(defun hitl-plan-approved-p (plan)
  "Return non-nil if PLAN may run unattended (queue dispatch, MCP execute).
That holds for plans not created over MCP, when `hitl-plan-agent-may-apply'
is non-nil, and for plans carrying the `:approved' metadata marker a user
sets by queueing the plan interactively (see
`agent-shell-queue-plan-enqueue')."
  (or (not (hitl-plan-origin-mcp-p plan))
      hitl-plan-agent-may-apply
      (plist-get (hitl-plan-metadata plan) :approved)))

;;; Domain Registry

(defvar hitl-plan--domain-registry (make-hash-table :test #'eq)
  "Hash table mapping domain names to `hitl-plan-domain' structs.")

(cl-defun hitl-plan-register-domain
    (name &key label resolve-target capture-target format-target visit-target
          build-batch rebuild-batch lock-batch unlock-batch driver inject-note
          unresolved-status unresolved-message accept-buffer
          directory migrate-plist after-steps-added sanitize-target
          target-directory regenerate recover-step after-reset
          step-alternatives async-p yield-delay concurrency cancel-step
          format-summary)
  "Register (or replace) target domain NAME and return its struct.
The keyword arguments LABEL (default: the symbol name), RESOLVE-TARGET,
CAPTURE-TARGET, FORMAT-TARGET, VISIT-TARGET, BUILD-BATCH, REBUILD-BATCH,
LOCK-BATCH, UNLOCK-BATCH, DRIVER, INJECT-NOTE, UNRESOLVED-STATUS,
UNRESOLVED-MESSAGE, ACCEPT-BUFFER, DIRECTORY, MIGRATE-PLIST,
AFTER-STEPS-ADDED and SANITIZE-TARGET populate the like-named
`hitl-plan-domain' slots.
TARGET-DIRECTORY takes a target and returns its working directory.
REGENERATE takes a plan and returns fresh targets for its operations.
RECOVER-STEP takes a plan and failed step and dispatches a recovery action.
AFTER-RESET takes a plan and its reset steps to clear domain-specific state.
STEP-ALTERNATIVES takes a plan and step and returns candidate ops.
ASYNC-P enables cooperative timer-driven execution by default; YIELD-DELAY
sets default inter-step seconds and CONCURRENCY sets default concurrent
in-flight steps.  CANCEL-STEP takes (PLAN STEP) to abort an active step.
FORMAT-SUMMARY takes PLAN and returns extra summary lines or pairs.
Domains are kept in registration order (re-registering keeps a
domain's place), which breaks ties whenever several domains match, for
example two domains sharing one :directory store."
  (declare (indent 1))
  (unless (and name (symbolp name))
    (user-error "Domain name must be a symbol: %S" name))
  (puthash name
           (hitl-plan-domain--make
            :name name :label (or label (symbol-name name))
            :resolve-target resolve-target :capture-target capture-target
            :format-target format-target :visit-target visit-target
            :build-batch build-batch :rebuild-batch rebuild-batch
            :lock-batch lock-batch :unlock-batch unlock-batch
            :driver driver :inject-note inject-note
            :unresolved-status unresolved-status
            :unresolved-message unresolved-message
            :accept-buffer accept-buffer :directory directory
            :migrate-plist migrate-plist :after-steps-added after-steps-added
            :sanitize-target sanitize-target
            :target-directory target-directory :regenerate regenerate
            :recover-step recover-step :after-reset after-reset
            :step-alternatives step-alternatives
            :async-p async-p :yield-delay yield-delay
            :concurrency concurrency :cancel-step cancel-step
            :format-summary format-summary)
           hitl-plan--domain-registry))

(defun hitl-plan-in-domain-p (plan name)
  "Return non-nil if PLAN belongs to domain NAME (symbol or string).
Convenient for filtering `hitl-plan-step-functions' and
`hitl-plan-after-apply-functions', which run for every domain."
  (let ((dom (hitl-plan-domain plan)))
    (eq dom (if (stringp name) (intern name) name))))

(defun hitl-plan-get-domain (name)
  "Return the `hitl-plan-domain' registered as NAME (symbol or string), or nil."
  (gethash (if (stringp name) (intern name) name) hitl-plan--domain-registry))

(defun hitl-plan-domain-store (domain)
  "Return the default plan directory of DOMAIN, or nil.
DOMAIN is a name (symbol or string) or a `hitl-plan-domain'.  The domain's
:directory slot may be a string or a function of no arguments."
  (when-let* ((dom (if (hitl-plan-domain-struct-p domain)
                       domain
                     (and domain (hitl-plan-get-domain domain))))
              (dir (hitl-plan-domain-directory dom))
              (dir (if (functionp dir) (funcall dir) dir)))
    (and (stringp dir) dir)))

(defun hitl-plan-registered-domains ()
  "Return all registered `hitl-plan-domain' structs, in registration order."
  (let (domains)
    (maphash (lambda (_name dom) (push dom domains)) hitl-plan--domain-registry)
    (nreverse domains)))

;;; Operation Registry

(defvar hitl-plan--op-registry (make-hash-table :test #'equal)
  "Hash table mapping (DOMAIN . NAME) to `hitl-plan-op-spec' structs.")

(cl-defun hitl-plan-register-op
    (domain name &key key label queueable read-args validate apply describe
            from-json schema order-last extra resume alternatives)
  "Register operation NAME under DOMAIN (a symbol, or t for any domain).
KEY is an optional character that must be unique within DOMAIN.  APPLY is
called with the operation's args (and may return `hitl-plan-skip' to mark
the step skipped); READ-ARGS interactively returns an arg
list; VALIDATE is called with the args and returns a problem string or nil;
DESCRIBE receives the args and returns a string; FROM-JSON maps a JSON
alist to an arg list; SCHEMA documents arguments; QUEUEABLE marks
operations safe to run without prompting; ORDER-LAST runs the operation
after all others; EXTRA is an arbitrary plist of domain metadata, read
with `hitl-plan-op-spec-extra'.  RESUME receives a saved response followed
by the operation's args when a suspended ordered step resumes; APPLY is
not called again.  ALTERNATIVES receives (PLAN STEP) and returns candidate
replacement ops for step editing.  Returns the `hitl-plan-op-spec'."
  (declare (indent 2))
  (unless (and domain (symbolp domain))
    (user-error "Domain must be a symbol: %S" domain))
  (unless (and name (symbolp name))
    (user-error "Operation name must be a symbol: %S" name))
  (when key
    (dolist (other (hitl-plan--domain-specs domain))
      (when (and (eql (hitl-plan-op-spec-key other) key)
                 (not (eq (hitl-plan-op-spec-name other) name)))
        (error "Operation %s key `%c' collides with operation %s in domain %s"
               name key (hitl-plan-op-spec-name other) domain))))
  (puthash (cons domain name)
           (hitl-plan-op-spec--make
            :domain domain :name name :key key
            :label (or label (symbol-name name))
            :read-args read-args :apply apply :describe describe
            :from-json from-json :schema schema :validate validate
            :queueable queueable :order-last order-last :extra extra
            :resume resume :alternatives alternatives)
           hitl-plan--op-registry))

(defun hitl-plan--domain-specs (domain)
  "Return specs registered exactly under DOMAIN."
  (let (specs)
    (maphash (lambda (k spec) (when (eq (car k) domain) (push spec specs)))
             hitl-plan--op-registry)
    specs))

(defun hitl-plan-get-op (domain name)
  "Return the `hitl-plan-op-spec' NAME in DOMAIN, falling back to domain t."
  (let ((name (if (stringp name) (intern name) name)))
    (when (and (eq name 'decide)
               (not (map-elt hitl-plan--op-registry (cons t name))))
      (require 'hitl-plan-decide)
      (hitl-plan-decide-register))
    (or (gethash (cons domain name) hitl-plan--op-registry)
        (gethash (cons t name) hitl-plan--op-registry))))

(defun hitl-plan-registered-ops (&optional domain)
  "Return registered `hitl-plan-op-spec's.
With DOMAIN, return that domain's operations plus domain-t operations not
shadowed by it.  Without DOMAIN, return every registered operation."
  (if (null domain)
      (hash-table-values hitl-plan--op-registry)
    (let ((own (hitl-plan--domain-specs domain)))
      (append own
              (seq-remove (lambda (spec)
                            (seq-find (lambda (o) (eq (hitl-plan-op-spec-name o)
                                                      (hitl-plan-op-spec-name spec)))
                                      own))
                          (hitl-plan--domain-specs t))))))

(defun hitl-plan-op-for-key (domain key)
  "Return the `hitl-plan-op-spec' in DOMAIN (or fallback t) bound to KEY."
  (seq-find (lambda (spec) (eql (hitl-plan-op-spec-key spec) key))
            (hitl-plan-registered-ops domain)))

(defun hitl-plan--op-name (op)
  "Return the operation name symbol of OP (struct or symbol)."
  (if (hitl-plan-op-p op) (hitl-plan-op-name op) op))

;; Unattended callers (MCP, queues) may only run `:queueable' operations.
(defun hitl-plan-queueable-spec (domain name)
  "Return the spec of op NAME in DOMAIN.
Signal `user-error' if there is no such operation or it is not queueable."
  (let ((spec (hitl-plan-get-op domain name)))
    (unless spec
      (user-error "Unknown operation `%s' in domain %s" name domain))
    (unless (hitl-plan-op-spec-queueable spec)
      (user-error "Operation `%s' is not queueable" name))
    spec))

(defun hitl-plan-check-unattended (plan)
  "Signal `user-error' unless PLAN can run without prompting.
That requires log-notes other than `each' and only queueable operations."
  (when (eq (hitl-plan-log-notes plan) 'each)
    (user-error "Cannot run unattended with `each' log-notes mode"))
  (dolist (op (hitl-plan-ops plan))
    (hitl-plan-queueable-spec (hitl-plan-domain plan) (hitl-plan-op-name op))))

(defun hitl-plan-order-ops (domain ops)
  "Order OPS of DOMAIN so operations registered `:order-last' come last.
OPS may be `hitl-plan-op' structs or symbols; relative order is kept."
  (let (normal last)
    (dolist (op ops)
      (let ((spec (hitl-plan-get-op domain (hitl-plan--op-name op))))
        (if (and spec (hitl-plan-op-spec-order-last spec))
            (push op last)
          (push op normal))))
    (append (nreverse normal) (nreverse last))))

(defun hitl-plan-describe-op (domain op)
  "Return a human-readable description of OP (struct or symbol) in DOMAIN."
  (let* ((name (hitl-plan--op-name op))
         (args (when (hitl-plan-op-p op) (hitl-plan-op-args op)))
         (spec (hitl-plan-get-op domain name)))
    (if (and spec (hitl-plan-op-spec-describe spec))
        (condition-case nil
            (apply (hitl-plan-op-spec-describe spec) args)
          (error (format "%s %S" name args)))
      (if args
          (let ((print-escape-newlines t)
                (print-escape-control-characters t))
            (format "%s %s" name (mapconcat (lambda (a) (format "%S" a)) args " ")))
        (format "%s" name)))))

;;; Built-in file-target Domain

(defun hitl-plan-file-target-capture ()
  "Return a target plist for the line at point in the current file buffer."
  (let ((snippet (string-trim (buffer-substring-no-properties
                               (line-beginning-position) (line-end-position)))))
    (list :file (buffer-file-name (buffer-base-buffer))
          :line (line-number-at-pos nil t)
          :pos (line-beginning-position)
          :snippet (unless (string-empty-p snippet) snippet))))

(defun hitl-plan-file-target-resolve (target)
  "Resolve file TARGET plist to a marker at the start of its line, or nil.
With :snippet, the line containing the snippet closest to :pos (or :line)
wins; without it, :line then :pos is used directly."
  (let ((file (plist-get target :file))
        (line (plist-get target :line))
        (pos (plist-get target :pos))
        (snippet (let ((sn (plist-get target :snippet)))
                   (and (stringp sn) (not (string-empty-p sn)) sn))))
    (when (and (stringp file) (file-exists-p file)
               (not (and (hitl-plan-restricted-p) (file-remote-p file))))
      (with-current-buffer (let ((enable-local-variables
                                  (if (hitl-plan-restricted-p) nil enable-local-variables))
                                 (enable-dir-local-variables
                                  (and (not (hitl-plan-restricted-p))
                                       enable-dir-local-variables)))
                             (find-file-noselect file))
        (save-excursion
          (save-restriction
            (widen)
            (cond
             (snippet
              (let ((hint (or pos
                              (and line (progn (goto-char (point-min))
                                               (forward-line (1- line))
                                               (point)))
                              1))
                    best)
                (goto-char (point-min))
                (while (search-forward snippet nil t)
                  (let ((bol (line-beginning-position)))
                    (when (or (null best)
                              (< (abs (- bol hint)) (abs (- best hint))))
                      (setq best bol))
                    (forward-line 1)))
                (when best
                  (goto-char best)
                  (point-marker))))
             (line
              (goto-char (point-min))
              (when (zerop (forward-line (1- line)))
                (point-marker)))
             ((and pos (<= (point-min) pos) (<= pos (point-max)))
              (goto-char pos)
              (goto-char (line-beginning-position))
              (point-marker)))))))))

(defun hitl-plan-file-target-format (target)
  "Return (FILE-COLUMN . LABEL-COLUMN) strings describing TARGET."
  (cons (if-let* ((file (plist-get target :file)))
            (file-name-nondirectory file)
          "")
        (or (plist-get target :snippet)
            (when-let* ((line (plist-get target :line)))
              (format "line %d" line))
            "")))

(defun hitl-plan-file-target-visit (target &optional other-window)
  "Visit TARGET, in another window when OTHER-WINDOW is non-nil."
  (when-let* ((m (hitl-plan-file-target-resolve target)))
    (if other-window
        (switch-to-buffer-other-window (marker-buffer m))
      (switch-to-buffer (marker-buffer m)))
    (goto-char m)
    (set-marker m nil)))

(defun hitl-plan-compile (command &optional directory)
  "Run shell COMMAND via `compile' in a per-plan compilation buffer.
DIRECTORY overrides the working directory; otherwise use the current
step's directory or `default-directory'."
  (let* ((plan-id (and hitl-plan-current-plan
                       (hitl-plan-id hitl-plan-current-plan)))
         (default-directory
          (file-name-as-directory
           (expand-file-name
            (or directory
                (and hitl-plan-current-plan hitl-plan-current-step
                     (hitl-plan-step-directory hitl-plan-current-plan
                                               hitl-plan-current-step))
                default-directory))))
         (compilation-buffer-name-function
          (lambda (_mode)
            (if plan-id
                (format "*hitl-compile: %s*" plan-id)
              "*compilation*"))))
    (compile command)))

(hitl-plan-register-domain 'file-target
  :label "File target"
  :resolve-target #'hitl-plan-file-target-resolve
  :capture-target #'hitl-plan-file-target-capture
  :format-target #'hitl-plan-file-target-format
  :visit-target #'hitl-plan-file-target-visit)

(hitl-plan-register-op 'file-target 'compile
  :label "compile"
  :queueable t
  :validate (lambda (&optional command)
              (unless (and (stringp command)
                           (not (string-empty-p (string-trim command))))
                "command must be a non-empty string"))
  :apply (lambda (command) (hitl-plan-compile command))
  :describe (lambda (command) (format "compile: %s" command))
  :from-json (lambda (args) (list (map-elt args :command)))
  :schema '((:name "command" :type "string" :description "Shell command")))

(hitl-plan-register-op 'file-target 'gate
  :label "gate"
  :queueable t
  :validate (lambda (&optional prompt)
              (unless (or (null prompt) (stringp prompt))
                "prompt must be a string"))
  :apply (lambda (&optional prompt)
           (hitl-plan-suspend
            (list :kind 'gate :prompt (or prompt "Confirm to continue"))))
  :resume (lambda (approved &optional _prompt)
            (unless approved
              (hitl-plan-skip "Gate declined")))
  :describe (lambda (&optional prompt)
              (if (and prompt (not (string-empty-p prompt)))
                  (format "gate: %s" prompt)
                "gate"))
  :from-json (lambda (args)
               (when-let* ((p (map-elt args :prompt)))
                 (list p)))
  :schema '((:name "prompt" :type "string"
             :description "Optional confirmation prompt")))

;;; Persistence

(defun hitl-plan--directory (&optional plan)
  "Return the storage directory for PLAN (default `hitl-plan-directory')."
  (file-name-as-directory
   (expand-file-name (or (and plan (hitl-plan-directory plan))
                         hitl-plan-directory))))

(defun hitl-plan-file (id &optional directory)
  "Return the absolute `.eld' path of plan ID in DIRECTORY or the default."
  (expand-file-name (format "%s.eld" id)
                    (or directory (hitl-plan--directory))))

(defun hitl-plan--now ()
  "Return the current time as an ISO-8601 string."
  (format-time-string "%Y-%m-%dT%H:%M:%S%z"))

(defun hitl-plan-to-plist (plan)
  "Convert PLAN into a printable plist.
Signal an error if a step's operation is not one of the plan's ops, since
the file would not load back."
  (let ((ops (hitl-plan-ops plan)))
    (list :version hitl-plan-format-version
          :id (hitl-plan-id plan)
          :domain (hitl-plan-domain plan)
          :description (hitl-plan-description plan)
          :created (hitl-plan-created plan)
          :updated (hitl-plan-updated plan)
          :status (hitl-plan-status plan)
          :execution (hitl-plan-execution plan)
          :scope (hitl-plan-scope plan)
          :log-notes (hitl-plan-log-notes plan)
          :note (hitl-plan-note plan)
          :metadata (hitl-plan-metadata plan)
          :ops (mapcar (lambda (op) (list :name (hitl-plan-op-name op)
                                          :args (hitl-plan-op-args op)))
                       ops)
          :steps (mapcar (lambda (step)
                           (append
                            (list :id (hitl-plan-step-id step)
                                  :target (hitl-plan-step-target step)
                                  :op-index (or (seq-position ops (hitl-plan-step-op step) #'eq)
                                                (error "Step %S of plan %s has no operation in the plan"
                                                       (hitl-plan-step-id step)
                                                       (hitl-plan-id plan)))
                                  :status (hitl-plan-step-status step)
                                  :message (hitl-plan-step-message step)
                                  :request (hitl-plan-step-request step)
                                  :response (hitl-plan-step-response step)
                                  :history (hitl-plan-step-history step)
                                  :note (hitl-plan-step-note step))
                            (when (hitl-plan-step-duration step)
                              (list :duration (hitl-plan-step-duration step)))
                            (when (hitl-plan-step-meta step)
                              (list :meta (hitl-plan-step-meta step)))))
                         (hitl-plan-steps plan)))))

(defun hitl-plan-from-plist (data &optional legacy-domain)
  "Reconstruct a `hitl-plan' from plist DATA.
When DATA's domain (or, if DATA has no `:domain', LEGACY-DOMAIN) names a
domain with a :migrate-plist function, DATA is passed through it first.
Data still lacking a domain afterwards belongs to LEGACY-DOMAIN when that
is registered, else `file-target'.
Signal an error for malformed data: non-list :ops or :steps, or a step
whose :op-index is missing or out of range."
  (let* ((data (let* ((name (or (plist-get data :domain) legacy-domain))
                      (dom (and name (hitl-plan-get-domain name)))
                      (fn (and dom (hitl-plan-domain-migrate-plist dom))))
                 (if fn (funcall fn data) data)))
         (raw-ops (plist-get data :ops))
         (raw-steps (plist-get data :steps))
         (_ (unless (and (proper-list-p raw-ops) (proper-list-p raw-steps))
              (error "Invalid plan structure: :ops and :steps must be lists")))
         (ops (mapcar (lambda (pl)
                        (unless (and (consp pl) (plistp pl)
                                     (symbolp (plist-get pl :name))
                                     (plist-get pl :name)
                                     (proper-list-p (plist-get pl :args)))
                          (error "Invalid plan operation: %S" pl))
                        (hitl-plan-op--make :name (plist-get pl :name)
                                            :args (plist-get pl :args)))
                      raw-ops))
         (steps (mapcar (lambda (pl)
                          (unless (and (consp pl) (plistp pl))
                            (error "Invalid plan step: %S" pl))
                          (let ((idx (plist-get pl :op-index)))
                            (unless (and (integerp idx) (<= 0 idx) (< idx (length ops)))
                              (error "Step %S has missing or invalid :op-index %S"
                                     (plist-get pl :id) idx))
                            (hitl-plan-step--make
                             :id (plist-get pl :id)
                             :target (plist-get pl :target)
                             :op (nth idx ops)
                             :status (or (plist-get pl :status) 'pending)
                             :message (plist-get pl :message)
                             :request (plist-get pl :request)
                             :response (plist-get pl :response)
                             :history (plist-get pl :history)
                             :note (plist-get pl :note)
                             :duration (plist-get pl :duration)
                             :meta (plist-get pl :meta))))
                        raw-steps)))
    (hitl-plan--make
     :id (plist-get data :id)
     :domain (or (plist-get data :domain)
                 (and legacy-domain (hitl-plan-get-domain legacy-domain)
                      legacy-domain)
                 'file-target)
     :description (plist-get data :description)
     :created (plist-get data :created)
     :updated (plist-get data :updated)
     :status (or (plist-get data :status) 'draft)
     :execution (or (plist-get data :execution) 'bulk)
     :scope (plist-get data :scope)
     :log-notes (or (plist-get data :log-notes) 'ignore)
     :note (plist-get data :note)
     :metadata (plist-get data :metadata)
     :ops ops
     :steps steps)))


(defun hitl-plan-save (plan)
  "Save PLAN atomically (temp file + rename) and cache it.  Return PLAN."
  (let* ((dir (hitl-plan--directory plan))
         (id (hitl-plan-id plan))
         (file (hitl-plan-file id dir))
         (print-length nil)
         (print-level nil)
         (print-circle t)
         temp)
    (make-directory dir t)
    (setf (hitl-plan-updated plan) (hitl-plan--now))
    (setq temp (make-temp-file (expand-file-name (format ".%s-" id) dir) nil ".tmp"))
    (unwind-protect
        (progn
          (with-temp-file temp
            (insert ";; -*- mode: lisp-data; -*-\n")
            (pp (hitl-plan-to-plist plan) (current-buffer)))
          (rename-file temp file t))
      (when (file-exists-p temp)
        (ignore-errors (delete-file temp))))
    (puthash id plan hitl-plan--store)
    plan))

(defun hitl-plan-load (id-or-file &optional directory legacy-domain)
  "Load and cache the plan stored under ID-OR-FILE.
An ID is looked up in DIRECTORY (default `hitl-plan-directory').
LEGACY-DOMAIN names the domain of files lacking `:domain'.  By default it
is the registered domain whose store (`hitl-plan-domain-store') is the
file's directory, else `file-target'; see `hitl-plan--domain-for-directory'.
Return nil (after a message) when the file is missing, unreadable, or
corrupt; never signals."
  (let ((file (if (and (stringp id-or-file)
                       (or (file-name-absolute-p id-or-file)
                           (string-suffix-p ".eld" id-or-file)))
                  (expand-file-name id-or-file)
                (hitl-plan-file id-or-file directory))))
    (when (file-exists-p file)
      (condition-case err
          (let ((data (with-temp-buffer
                        (insert-file-contents file)
                        (goto-char (point-min))
                        (read (current-buffer)))))
            (unless (and (consp data) (plistp data)
                         (equal (plist-get data :version) hitl-plan-format-version)
                         (stringp (plist-get data :id)))
              (error "Invalid plan structure or version"))
            (let ((plan (hitl-plan-from-plist
                         data
                         (or legacy-domain
                             (and (null (plist-get data :domain))
                                  (hitl-plan--domain-for-directory
                                   (file-name-directory file))))))
                  (dir (file-name-directory file)))
              (unless (equal (file-name-as-directory dir) (hitl-plan--directory))
                (setf (hitl-plan-directory plan) dir))
              (when (and (eq (hitl-plan-status plan) 'running)
                         (not (hitl-plan--active-p plan)))
                (setf (hitl-plan-status plan) 'paused))
              (puthash (hitl-plan-id plan) plan hitl-plan--store)
              plan))
        (error
         (message "hitl-plan: ignoring corrupt plan file %s: %s"
                  file (error-message-string err))
         nil)))))

(defun hitl-plan--domain-for-directory (directory)
  "Return the name of a registered domain whose store is DIRECTORY, or nil.
Paths are compared expanded and with a trailing slash.  Domains without a
:directory never match.  If several domains share the store, the first
registered one wins."
  (let ((want (file-name-as-directory (expand-file-name directory)))
        found)
    (dolist (dom (hitl-plan-registered-domains))
      (when-let* (((not found))
                  (store (hitl-plan-domain-store dom))
                  ((equal want (file-name-as-directory (expand-file-name store)))))
        (setq found (hitl-plan-domain-name dom))))
    found))

(defun hitl-plan--in-directory-p (plan directory)
  "Return non-nil if PLAN is stored in DIRECTORY (default directory if nil)."
  (equal (hitl-plan--directory plan)
         (file-name-as-directory
          (expand-file-name (or directory hitl-plan-directory)))))

(defun hitl-plan-get (id &optional directory domain)
  "Return the plan registered or saved under ID, or nil.
With DIRECTORY, only a plan stored in that directory matches; the cache
and the file lookup both respect it.  Without DIRECTORY but with DOMAIN,
the domain's :directory (see `hitl-plan-domain-store') is used, if any."
  (when id
    (let ((directory (or directory (hitl-plan-domain-store domain)))
          (cached (gethash id hitl-plan--store)))
      (if (and cached (or (null directory)
                          (hitl-plan--in-directory-p cached directory)))
          cached
        (hitl-plan-load (hitl-plan-file id directory) directory)))))

(defun hitl-plan-list (&optional statuses directory domain)
  "Return all cached and saved plans, optionally filtered.
STATUSES limits by plan status.  DIRECTORY, when given, restricts the
result to plans stored in it (and scans it for saved plans); otherwise the
default directory is scanned and every cached plan is included.  DOMAIN,
a symbol or string, restricts to plans of that domain; without DIRECTORY,
the domain's :directory (see `hitl-plan-domain-store') acts as DIRECTORY.
Corrupt files are skipped.  Sorted by creation time, then ID."
  (setq directory (or directory (hitl-plan-domain-store domain)))
  (let ((dir (file-name-as-directory
              (expand-file-name (or directory hitl-plan-directory)))))
    (when (file-directory-p dir)
      (dolist (file (directory-files dir t "\\`[^.].*\\.eld\\'"))
        (unless (let ((c (gethash (file-name-base file) hitl-plan--store)))
                  (and c (hitl-plan--in-directory-p c dir)))
          (hitl-plan-load file)))))
  (let ((all (sort (hash-table-values hitl-plan--store)
                   (lambda (a b)
                     (string< (format "%s%s" (hitl-plan-created a) (hitl-plan-id a))
                              (format "%s%s" (hitl-plan-created b) (hitl-plan-id b)))))))
    (when directory
      (setq all (seq-filter (lambda (p) (hitl-plan--in-directory-p p directory)) all)))
    (when domain
      (setq all (seq-filter (lambda (p) (hitl-plan-in-domain-p p domain)) all)))
    (if statuses
        (seq-filter (lambda (p) (memq (hitl-plan-status p) statuses)) all)
      all)))

(defun hitl-plan-discard (plan)
  "Mark PLAN `discarded', save it, and return it."
  (setf (hitl-plan-status plan) 'discarded)
  (hitl-plan-save plan))

;;; Plan Construction

(defun hitl-plan--next-id (&optional directory)
  "Return a fresh plan ID that collides with no cached or saved plan.
Saved plans are looked for in DIRECTORY (default `hitl-plan-directory')."
  (let (id)
    (while (progn
             (setq id (format "plan-%s-%04x"
                              (format-time-string "%Y%m%d-%H%M%S")
                              (random #x10000)))
             (or (gethash id hitl-plan--store)
                 (file-exists-p (hitl-plan-file id directory)))))
    id))

(defun hitl-plan--normalize-op (op)
  "Coerce OP (struct, (NAME . ARGS), plist with :name, or symbol) to a struct."
  (cond
   ((hitl-plan-op-p op) op)
   ((and (consp op) (plistp op) (plist-get op :name))
    (hitl-plan-op--make :name (plist-get op :name) :args (plist-get op :args)))
   ((consp op) (hitl-plan-op--make :name (car op) :args (cdr op)))
   ((and op (symbolp op)) (hitl-plan-op--make :name op))
   (t (error "Invalid operation spec: %S" op))))

(defun hitl-plan--make-step (id target op)
  "Return a pending step with ID for TARGET and OP."
  (if (eq (hitl-plan-op-name op) 'decide)
      (progn
        (require 'hitl-plan-decide)
        (let* ((step (hitl-plan-step--make :id id :target target :op op))
               (policy (hitl-plan-decide-policy step)))
          (hitl-plan-decide-resolve target policy)
          (setf (hitl-plan-step-meta step) (list :policy policy))
          step))
    (hitl-plan-step--make :id id :target target :op op)))

(cl-defun hitl-plan-create
    (&key (domain 'file-target) scope targets ops steps description
          (log-notes hitl-plan-log-notes) note (status 'draft) directory
          metadata (save t) id execution)
  "Create a `hitl-plan' of OPS crossed with TARGETS, or explicit STEPS.
DOMAIN defaults to `file-target'.  SCOPE, DESCRIPTION, LOG-NOTES, NOTE,
STATUS and METADATA populate the plan.  OPS entries may be
`hitl-plan-op's, (NAME . ARGS), or symbols.  STEPS, when non-nil, is a
list of `(:op OP :target TARGET)' plists for heterogeneous ordered
plans; EXECUTION defaults to `steps' when STEPS is given and `bulk'
otherwise.  When SAVE is non-nil the plan is persisted (in DIRECTORY,
else the domain's :directory, else `hitl-plan-directory').  ID, when
non-nil, is used instead of a generated plan ID; it is a `user-error' if
a plan with that ID is already cached or saved in the target directory
\(see `hitl-plan--store').  The domain's :after-steps-added function is
called with the plan and all created steps (when any) after the steps
are built and before the first save.  EXECUTION is `bulk' (operation
order, using domain drivers) or `steps' (strict step order, pausing at
failures and suspended steps).  Ordered execution does not use the
domain's batch driver."
  (let ((execution (or execution (if steps 'steps 'bulk))))
    (unless (memq execution '(bulk steps))
      (user-error "Unknown plan execution mode: %S" execution))
    (when (and steps (not (eq execution 'steps)))
      (user-error "Explicit steps require ordered execution"))
    (when (and steps (or ops targets))
      (user-error "Cannot specify both :steps and :ops/:targets"))
    (unless (hitl-plan-get-domain domain)
      (user-error "Unknown hitl-plan domain: %S" domain))
    (when (and id (or (map-elt hitl-plan--store id)
                      (file-exists-p
                       (hitl-plan-file
                        id (file-name-as-directory
                            (expand-file-name
                             (or directory (hitl-plan-domain-store domain)
                                 hitl-plan-directory)))))))
      (user-error "Plan %s already exists" id))
    (let* ((seen-ops nil)
           (step-id 0)
           (built-steps
            (if steps
                (seq-map
                 (lambda (entry)
                   (unless (and (plistp entry)
                                (plist-member entry :target)
                                (plist-get entry :op))
                     (user-error "Step needs :target and :op: %S" entry))
                   (let* ((raw-op (hitl-plan--normalize-op
                                   (plist-get entry :op)))
                          (op (or (seq-find (lambda (o) (equal o raw-op))
                                            seen-ops)
                                  (progn (push raw-op seen-ops) raw-op))))
                     (hitl-plan--make-step
                      (cl-incf step-id) (plist-get entry :target) op)))
                 steps)
              (let* ((raw-ops (seq-map #'hitl-plan--normalize-op ops))
                     (_ (when (and (not (eq execution 'steps))
                                   (seq-some (lambda (op)
                                               (eq (hitl-plan-op-name op)
                                                   'decide))
                                             raw-ops))
                          (user-error "Decisions require ordered execution")))
                     (ordered-ops (if (eq execution 'steps)
                                      raw-ops
                                    (hitl-plan-order-ops domain raw-ops))))
                (setq seen-ops (reverse ordered-ops))
                (seq-mapcat
                 (lambda (op)
                   (seq-map (lambda (target)
                              (hitl-plan--make-step
                               (cl-incf step-id) target op))
                            targets))
                 ordered-ops))))
           (norm-ops (nreverse seen-ops))
           (plan (hitl-plan--make
                  :id (or id (hitl-plan--next-id
                              (or directory (hitl-plan-domain-store domain))))
                  :domain domain
                  :created (hitl-plan--now) :description description
                  :scope scope :ops norm-ops :log-notes log-notes :note note
                  :steps built-steps :status status
                  :directory (or directory (hitl-plan-domain-store domain))
                  :metadata metadata :execution execution)))
      (when-let* ((hook (hitl-plan-domain-after-steps-added
                         (hitl-plan-get-domain domain)))
                  (built-steps built-steps))
        (funcall hook plan built-steps))
      (setf (map-elt hitl-plan--store (hitl-plan-id plan)) plan)
      (when save (hitl-plan-save plan))
      plan)))

(defun hitl-plan-add-op (plan op &optional targets)
  "Add OP to PLAN for TARGETS (default: PLAN's unique existing targets).
Re-orders operations (`:order-last' last), reopens a complete plan if new
steps are pending, saves, and returns PLAN.  The domain's
:after-steps-added function is called with PLAN and only the new steps
\(when any) after they are appended and before the save.  Ordered plans
append through `hitl-plan-insert-steps', preserving existing step order."
  (if (eq (hitl-plan-execution plan) 'steps)
      (progn
        (hitl-plan-insert-steps
         plan nil
         (seq-map (lambda (target) (list :op op :target target))
                  (or targets
                      (seq-uniq (seq-map #'hitl-plan-step-target
                                        (hitl-plan-steps plan)) #'equal))))
        plan)
    (let* ((op (hitl-plan--normalize-op op))
           (targets (or targets
                        (seq-uniq (seq-map #'hitl-plan-step-target
                                           (hitl-plan-steps plan)) #'equal)))
           (max-id (seq-reduce (lambda (value step)
                                (max value (hitl-plan-step-id step)))
                              (hitl-plan-steps plan) 0))
           (new-steps (seq-map (lambda (target)
                                 (setq max-id (1+ max-id))
                                 (hitl-plan--make-step max-id target op))
                               targets))
           (all-ops (hitl-plan-order-ops (hitl-plan-domain plan)
                                         (append (hitl-plan-ops plan) (list op))))
           (all-steps (append (hitl-plan-steps plan) new-steps)))
      (setf (hitl-plan-ops plan) all-ops)
      (setf (hitl-plan-steps plan)
            (seq-mapcat
             (lambda (operation)
               (seq-filter (lambda (step) (eq (hitl-plan-step-op step) operation))
                           all-steps))
             all-ops))
      (when-let* ((new-steps new-steps)
                  (hook (hitl-plan-domain-after-steps-added
                         (hitl-plan-get-domain (hitl-plan-domain plan)))))
        (funcall hook plan new-steps))
      (when (and (eq (hitl-plan-status plan) 'complete)
                 (seq-some (lambda (step) (eq (hitl-plan-step-status step) 'pending))
                           new-steps))
        (setf (hitl-plan-status plan) 'paused))
      (hitl-plan-save plan))))

(defun hitl-plan--normalize-alternative (domain entry)
  "Normalize alternative ENTRY in DOMAIN to (:label :annotation :op)."
  (let* ((plist-p (and (consp entry) (plistp entry) (plist-member entry :op)))
         (raw-op (cond (plist-p (plist-get entry :op))
                       ((and (consp entry) (not (symbolp (car entry))))
                        (cdr entry))
                       (t entry)))
         (op (hitl-plan--normalize-op raw-op))
         (desc (hitl-plan-describe-op domain op))
         (label (or (and plist-p (plist-get entry :label))
                    (and (consp entry) (stringp (car entry)) (car entry))
                    desc))
         (annotation (or (and plist-p (plist-get entry :annotation))
                         (unless (equal label desc) desc))))
    (list :label label :annotation annotation :op op)))

(defun hitl-plan-step-alternatives (plan step)
  "Return deduplicated alternative ops for STEP of PLAN.
Each element is a plist (:label STRING :annotation STRING-OR-NIL :op OP)
produced from the step operation's :alternatives callback and the domain's
:step-alternatives callback."
  (let* ((dom-name (hitl-plan-domain plan))
         (domain (hitl-plan-get-domain dom-name))
         (op (hitl-plan-step-op step))
         (spec (and op (hitl-plan-get-op dom-name (hitl-plan-op-name op))))
         (op-fn (and spec (hitl-plan-op-spec-alternatives spec)))
         (dom-fn (and domain (hitl-plan-domain-step-alternatives domain)))
         (raw (append (and op-fn (funcall op-fn plan step))
                      (and dom-fn (funcall dom-fn plan step))))
         (seen nil)
         (result nil))
    (dolist (entry raw)
      (let* ((norm (hitl-plan--normalize-alternative dom-name entry))
             (cand-op (plist-get norm :op))
             (key (cons (hitl-plan-op-name cand-op) (hitl-plan-op-args cand-op))))
        (unless (member key seen)
          (push key seen)
          (push norm result))))
    (nreverse result)))

(defvar hitl-plan-step-operation-changed-functions nil
  "Hook called with (PLAN STEPS) after changing operations, before saving.
Domains may initialize metadata and trusted decision steps for the new ops.")

(defun hitl-plan-set-step-op (plan step new-op &optional matching)
  "Replace STEP's operation in PLAN with NEW-OP, save, and return PLAN.
When MATCHING is non-nil (a predicate on a step), update every editable
step matching it (pending, failed, or missing, plus STEP itself).  Prunes
unused ops from PLAN, reopens a complete plan if pending steps exist, and
resets failed, missing, or skipped edited steps to pending."
  (when (memq (hitl-plan-status plan) '(running discarded))
    (user-error "Cannot edit a %s plan" (hitl-plan-status plan)))
  (when (and (not matching) (eq (hitl-plan-step-status step) 'done))
    (user-error "Cannot edit a completed step"))
  (let* ((dom-name (hitl-plan-domain plan))
         (norm (hitl-plan--normalize-op new-op))
         (spec (or (hitl-plan-get-op dom-name (hitl-plan-op-name norm))
                   (user-error "Unknown operation: %s" (hitl-plan-op-name norm))))
         (validate (hitl-plan-op-spec-validate spec)))
    (when-let* ((problem (and validate (apply validate (hitl-plan-op-args norm)))))
      (user-error "%s" problem))
    (let* ((existing (seq-find (lambda (o)
                                 (and (eq (hitl-plan-op-name o) (hitl-plan-op-name norm))
                                      (equal (hitl-plan-op-args o) (hitl-plan-op-args norm))))
                               (hitl-plan-ops plan)))
           (target-op (or existing norm))
           (targets (if matching
                        (seq-filter
                         (lambda (s)
                           (and (not (eq (hitl-plan-step-status s) 'done))
                                (or (eq s step)
                                    (and (memq (hitl-plan-step-status s) '(pending failed missing))
                                         (funcall matching s)))))
                         (hitl-plan-steps plan))
                      (list step))))
      (unless targets
        (user-error "No editable steps matched"))
      (dolist (s targets)
        (setf (hitl-plan-step-op s) target-op)
        (when (memq (hitl-plan-step-status s) '(failed missing skipped))
          (setf (hitl-plan-step-status s) 'pending
                (hitl-plan-step-message s) nil)))
      (let* ((used (seq-filter (lambda (o)
                                 (seq-some (lambda (s) (eq (hitl-plan-step-op s) o))
                                           (hitl-plan-steps plan)))
                               (if existing
                                   (hitl-plan-ops plan)
                                 (append (hitl-plan-ops plan) (list target-op)))))
             (ordered (if (eq (hitl-plan-execution plan) 'steps)
                          used
                        (hitl-plan-order-ops dom-name used))))
        (setf (hitl-plan-ops plan) ordered))
      (when (and (eq (hitl-plan-status plan) 'complete)
                 (seq-some (lambda (s) (eq (hitl-plan-step-status s) 'pending))
                           (hitl-plan-steps plan)))
        (setf (hitl-plan-status plan) 'paused))
      (run-hook-with-args 'hitl-plan-step-operation-changed-functions plan targets)
      (hitl-plan-save plan))))

(defun hitl-plan-reset (plan &optional statuses)
  "Reset PLAN steps to pending and save, returning PLAN.
Only steps in STATUSES are reset when non-nil.  Otherwise reset all steps,
including successful ones: applying them again may repeat side effects.
Domain-specific state is cleared by the domain's :after-reset callback.
Running and discarded plans cannot be reset.  Agent approval is revoked."
  (when (memq (hitl-plan-status plan) '(running discarded))
    (user-error "Cannot reset a %s plan" (hitl-plan-status plan)))
  (let ((steps (seq-filter
                (lambda (step)
                  (or (null statuses) (memq (hitl-plan-step-status step) statuses)))
                (hitl-plan-steps plan))))
    (when steps
      (seq-do (lambda (step)
                (setf (hitl-plan-step-status step) 'pending
                      (hitl-plan-step-message step) nil
                      (hitl-plan-step-request step) nil
                      (hitl-plan-step-response step) nil
                      (hitl-plan-step-duration step) nil)
                (hitl-plan--record-event plan step 'reset))
              steps)
      (setf (hitl-plan-status plan) 'draft
            (hitl-plan-metadata plan)
            (plist-put (hitl-plan-metadata plan) :approved nil))
      (when-let* ((callback (hitl-plan-domain-after-reset
                            (hitl-plan-get-domain (hitl-plan-domain plan)))))
        (funcall callback plan steps))
      (hitl-plan-save plan)))
  plan)

(defun hitl-plan-regenerate (plan)
  "Rebuild PLAN from fresh domain targets, reset its steps and save it.
The domain's :regenerate callback receives PLAN and returns a target list.
Operations, identity, scope and origin are retained.  Old step progress is
discarded, so execution may repeat side effects.  A plan made by
`hitl-plan-create-collecting' is instead reset to its collect step alone,
so collecting again finds fresh work.  Return PLAN."
  (when (memq (hitl-plan-status plan) '(running discarded))
    (user-error "Cannot regenerate a %s plan" (hitl-plan-status plan)))
  (if-let* (((eq (hitl-plan-execution plan) 'steps))
            (collect (seq-find (lambda (step)
                                 (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'collect))
                               (hitl-plan-steps plan))))
      (hitl-plan--regenerate-collecting plan collect)
    (hitl-plan--regenerate-from-domain plan)))

(defun hitl-plan--regenerate-collecting (plan collect)
  "Reset PLAN to its COLLECT step alone, so the next run collects afresh.
Return PLAN, saved."
  (let ((op (hitl-plan-step-op collect)))
    (setf (hitl-plan-steps plan)
          (list (hitl-plan--make-step 1 (hitl-plan-step-target collect) op))
          (hitl-plan-ops plan) (list op)
          (hitl-plan-status plan) 'draft
          (hitl-plan-metadata plan)
          (plist-put (hitl-plan-metadata plan) :approved nil))
    (hitl-plan-save plan)))

(defun hitl-plan--regenerate-from-domain (plan)
  "Rebuild PLAN's steps from its domain's `:regenerate' targets; return PLAN."
  (let* ((domain (hitl-plan-get-domain (hitl-plan-domain plan)))
         (callback (hitl-plan-domain-regenerate domain)))
    (unless callback
      (user-error "Domain %s cannot regenerate plans" (hitl-plan-domain plan)))
    (let ((targets (funcall callback plan))
          (step-id 0))
      (unless (proper-list-p targets)
        (error "Regenerated targets must be a list"))
      (setf (hitl-plan-steps plan)
            (seq-mapcat
             (lambda (op)
               (seq-map (lambda (target)
                          (setq step-id (1+ step-id))
                          (hitl-plan--make-step step-id target op))
                        targets))
             (hitl-plan-ops plan))
            (hitl-plan-status plan) 'draft
            (hitl-plan-metadata plan)
            (plist-put (hitl-plan-metadata plan) :approved nil))
      (when-let* ((hook (hitl-plan-domain-after-steps-added domain))
                  (steps (hitl-plan-steps plan)))
        (funcall hook plan steps))
      (when-let* ((hook (hitl-plan-domain-after-reset domain)))
        (funcall hook plan (hitl-plan-steps plan)))
      (hitl-plan-save plan))))

(defun hitl-plan-step-directory (plan step)
  "Return the working directory of STEP in PLAN, or nil.
Use the domain's :target-directory callback, falling back to a plist
target's :directory or the parent directory of its :file."
  (let* ((target (hitl-plan-step-target step))
         (domain (hitl-plan-get-domain (hitl-plan-domain plan)))
         (callback (and domain (hitl-plan-domain-target-directory domain)))
         (directory
          (or (and callback (funcall callback target))
              (and (consp target) (plistp target)
                   (or (plist-get target :directory)
                       (when-let* ((file (plist-get target :file)))
                         (file-name-directory (expand-file-name file))))))))
    (when (stringp directory)
      (file-name-as-directory (expand-file-name directory)))))

;;; Execution

(define-error 'hitl-plan-suspension "Plan step suspended")

(defun hitl-plan--flow-step (plan step-id)
  "Validate ordered PLAN and return its step identified by STEP-ID."
  (unless (and (hitl-plan-p plan) (eq (hitl-plan-execution plan) 'steps))
    (user-error "This operation requires an ordered plan"))
  (when (eq (hitl-plan-status plan) 'discarded)
    (user-error "Plan %s is discarded" (hitl-plan-id plan)))
  (when (and (hitl-plan--active-p plan)
             (not (eq plan hitl-plan-current-plan)))
    (user-error "Plan %s is running" (hitl-plan-id plan)))
  (or (seq-find (lambda (step) (equal (hitl-plan-step-id step) step-id))
                (hitl-plan-steps plan))
      (user-error "Unknown step %S in plan %s" step-id (hitl-plan-id plan))))

(defun hitl-plan--record-event (plan step event &optional phase answerer)
  "Append an EVENT snapshot for PHASE to ordered PLAN's STEP history.
Optional ANSWERER records who supplied a resolution."
  (when (eq (hitl-plan-execution plan) 'steps)
    (let ((entry (list :event event :time (hitl-plan--now) :phase phase
                       :request (hitl-plan--check-data
                                 (hitl-plan-step-request step))
                       :response (hitl-plan--check-data
                                  (hitl-plan-step-response step))
                       :message (hitl-plan-step-message step))))
      (when answerer
        (setq entry (plist-put entry :answerer (format "%s" answerer))))
      (setf (hitl-plan-step-history step)
            (append (hitl-plan-step-history step) (list entry))))))

(defun hitl-plan--notify (plan state &optional step)
  "Emit a notification for PLAN entering STATE (optionally at STEP).
Runs `hitl-plan-notify-functions' safely and logs via `logx-info'."
  (let ((msg (format "hitl plan %s: %s%s"
                     (hitl-plan-id plan) state
                     (if step
                         (format " (step %s: %s)"
                                 (hitl-plan-step-id step)
                                 (or (hitl-plan-step-message step)
                                     (hitl-plan-step-status step)))
                       ""))))
    (logx-info :cat 'hitl-plan :msg msg)
    (dolist (fn hitl-plan-notify-functions)
      (condition-case err
          (funcall fn plan state step)
        (error
         (logx-error :cat 'hitl-plan
                     :msg (format "notify hook error for %s: %s"
                                  (hitl-plan-id plan)
                                  (error-message-string err))))))))

(defun hitl-plan--save-transition (plan)
  "Save PLAN unless its executing handler will save the transition.
Mutations within a handler are saved together with its resulting status."
  (unless (eq plan hitl-plan-current-plan)
    (hitl-plan-save plan))
  plan)

(defun hitl-plan--check-data (value)
  "Return a readable copy of VALUE, rejecting unsavable suspension data."
  (condition-case nil
      (let ((print-circle t)
            (print-length nil)
            (print-level nil))
        (read (prin1-to-string value)))
    (error (user-error "Plan suspension data must be readable Lisp data"))))

(defun hitl-plan-suspend (request)
  "Suspend the current ordered step with data-only REQUEST.
Call from an operation's APPLY or RESUME function.  This does not return.
REQUEST describes a confirmation, choice, external task, or other event.
The executor saves it and stops before the next step.  Resolve the wait
with `hitl-plan-resolve-step'; a later execution calls the operation's
registered RESUME function, never APPLY.  Handlers must be registered
again after restarting Emacs; no executable code is saved in the plan."
  (unless (and hitl-plan-current-plan hitl-plan-current-step
               (eq (hitl-plan-execution hitl-plan-current-plan) 'steps))
    (user-error "Only an executing ordered step can suspend"))
  (unless (hitl-plan-op-spec-resume
           (hitl-plan-get-op (hitl-plan-domain hitl-plan-current-plan)
                             (hitl-plan-op-name hitl-plan-current-op)))
    (user-error "Operation %s has no resume handler"
                (hitl-plan-op-name hitl-plan-current-op)))
  (hitl-plan--check-data request)
  (signal 'hitl-plan-suspension (list request)))

(defun hitl-plan-resolve-step (plan step-id response &optional answerer)
  "Record RESPONSE for waiting STEP-ID of ordered PLAN and save PLAN.
The step becomes `ready'.  No handler or subsequent work is executed.
A nil RESPONSE is a valid answer; resolving a step twice is an error.
Optional ANSWERER records who supplied the answer (defaults to
`user-login-name' or `mcp' when restricted)."
  (let ((step (hitl-plan--flow-step plan step-id))
        (who (format "%s" (or answerer
                              (if (hitl-plan-restricted-p)
                                  "mcp"
                                (or user-login-name "user")))))
        (now (hitl-plan--now)))
    (unless (eq (hitl-plan-step-status step) 'waiting)
      (user-error "Step %s is not waiting" step-id))
    (hitl-plan--check-data response)
    (when (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
      (require 'hitl-plan-decide)
      (when (hitl-plan-restricted-p)
        (user-error "Decision answers require human interaction"))
      (hitl-plan-decide-resolve (hitl-plan-step-target step) (cons 'set response)))
    (setf (hitl-plan-step-response step) response
          (hitl-plan-step-status step) 'ready
          (hitl-plan-step-meta step)
          (thread-first (copy-sequence (hitl-plan-step-meta step))
                        (plist-put :answered-by who)
                        (plist-put :answered-at now)))
    (hitl-plan--record-event plan step 'resolved nil who)
    (hitl-plan--save-transition plan)))

(defun hitl-plan-insert-steps (plan before steps)
  "Insert STEPS before step ID BEFORE in ordered PLAN, then save PLAN.
Nil BEFORE appends.  Each entry is a plist with :op (accepted by
`hitl-plan-create') and :target.  Return the newly created step objects.
IDs are fresh and stable; execution follows the resulting step order,
including insertions made by running handlers.  Domain batch drivers and
:order-last do not reorder these steps.  Completed plans reopen paused.
The domain's :after-steps-added callback runs for the new steps.
Restricted callers may not mutate the executable structure of a plan."
  (unless (and (hitl-plan-p plan) (eq (hitl-plan-execution plan) 'steps))
    (user-error "Insertion requires an ordered plan"))
  (when (or (hitl-plan-restricted-p) (hitl-plan-origin-mcp-p plan))
    (user-error "Restricted plans cannot insert executable steps"))
  (when (or (eq (hitl-plan-status plan) 'discarded)
            (and (hitl-plan--active-p plan)
                 (not (eq plan hitl-plan-current-plan))))
    (user-error "Cannot insert into a %s plan" (hitl-plan-status plan)))
  (unless (proper-list-p steps)
    (user-error "Steps must be a list"))
  (let* ((anchor (and before (hitl-plan--flow-step plan before)))
         (max-id (seq-reduce (lambda (value step)
                              (max value (hitl-plan-step-id step)))
                            (hitl-plan-steps plan) 0))
         (new-steps
          (seq-map
           (lambda (entry)
             (unless (and (plistp entry) (plist-member entry :target)
                          (plist-get entry :op))
               (user-error "Step needs :target and :op: %S" entry))
             (let ((op (hitl-plan--normalize-op (plist-get entry :op))))
               (unless (hitl-plan-get-op (hitl-plan-domain plan)
                                         (hitl-plan-op-name op))
                 (user-error "Unknown operation: %s" (hitl-plan-op-name op)))
               (setq max-id (1+ max-id))
               (hitl-plan--make-step max-id (plist-get entry :target) op)))
           steps))
         (position (if anchor
                       (seq-position (hitl-plan-steps plan) anchor #'eq)
                     (length (hitl-plan-steps plan)))))
    (when new-steps
      (setf (hitl-plan-steps plan)
            (append (seq-take (hitl-plan-steps plan) position) new-steps
                    (nthcdr position (hitl-plan-steps plan)))
            (hitl-plan-ops plan)
            (seq-uniq (append (hitl-plan-ops plan)
                              (seq-map #'hitl-plan-step-op new-steps)) #'eq)
            (hitl-plan-metadata plan)
            (plist-put (hitl-plan-metadata plan) :approved nil))
      (when (eq (hitl-plan-status plan) 'complete)
        (setf (hitl-plan-status plan) 'paused))
      (when-let* ((callback (hitl-plan-domain-after-steps-added
                            (hitl-plan-get-domain (hitl-plan-domain plan)))))
        (funcall callback plan new-steps))
      (hitl-plan--save-transition plan))
    new-steps))

(defun hitl-plan-retry-step (plan step-id)
  "Retry failed STEP-ID of ordered PLAN, retaining its failure history.
A failed RESUME handler retries RESUME with its saved response, rather
than repeating APPLY.  The domain's unresolved status is also retryable.
Domain-specific :after-reset state is cleared."
  (let ((step (hitl-plan--flow-step plan step-id)))
    (unless (memq (hitl-plan-step-status step)
                  (list 'failed
                        (or (hitl-plan-domain-unresolved-status
                             (hitl-plan-get-domain (hitl-plan-domain plan)))
                            'failed)))
      (user-error "Step %s has not failed" step-id))
    (setf (hitl-plan-step-status step)
          (if (eq (plist-get (car (last (hitl-plan-step-history step)))
                              :phase) 'resume)
              'ready
            'pending)
          (hitl-plan-step-message step) nil)
    (hitl-plan--record-event plan step 'retry)
    (when-let* ((callback (hitl-plan-domain-after-reset
                          (hitl-plan-get-domain (hitl-plan-domain plan)))))
      (funcall callback plan (list step)))
    (hitl-plan--save-transition plan)))

(defun hitl-plan-skip-step (plan step-id &optional message)
  "Skip unfinished STEP-ID in ordered PLAN with optional MESSAGE.
Use this in a resume handler to deselect a branch.  Completed steps and
the step currently applying cannot be skipped.  History is retained."
  (let ((step (hitl-plan--flow-step plan step-id)))
    (when (or (memq (hitl-plan-step-status step) '(done skipped))
              (eq step hitl-plan-current-step))
      (user-error "Cannot skip step %s" step-id))
    (setf (hitl-plan-step-status step) 'skipped
          (hitl-plan-step-message step) message)
    (hitl-plan--record-event plan step 'skipped)
    (hitl-plan--save-transition plan)))

(defun hitl-plan-pause (plan)
  "Pause ordered PLAN after the current handler returns normally.
Unlike `hitl-plan-suspend', the current step completes.  A later explicit
execution continues at the next unfinished step."
  (unless (and (eq plan hitl-plan-current-plan)
               (eq (hitl-plan-execution plan) 'steps))
    (user-error "Only the executing ordered plan can pause"))
  (setf (hitl-plan-status plan) 'paused)
  plan)

(defun hitl-plan-skip (&optional reason)
  "Return a skip marker for an operation `:apply' function.
When `:apply' returns this marker, `hitl-plan-run-step' marks the step
`skipped' with REASON (a string, or nil) as its message instead of `done',
and skips `inject-note' and `hitl-plan-step-functions'."
  (cons :hitl-plan-skip reason))

(defun hitl-plan-skip-p (value)
  "Return non-nil if VALUE is a skip marker from `hitl-plan-skip'."
  (eq (car-safe value) :hitl-plan-skip))

(defun hitl-plan-async (&optional detail)
  "Return an async-in-flight marker for an operation `:apply' or `:resume'.
When `:apply' returns this marker, `hitl-plan-run-step' marks the step
`active' with optional DETAIL as its status message, deferring completion
until `hitl-plan-complete-step' is called."
  (cons :hitl-plan-async detail))

(defun hitl-plan-async-p (value)
  "Return non-nil if VALUE is an async marker from `hitl-plan-async'."
  (eq (car-safe value) :hitl-plan-async))

(defun hitl-plan-async-plan-p (plan)
  "Return non-nil when PLAN uses cooperative asynchronous execution by default."
  (when (hitl-plan-p plan)
    (let ((meta (hitl-plan-metadata plan))
          (dom (hitl-plan-get-domain (hitl-plan-domain plan))))
      (if (plist-member meta :async)
          (and (plist-get meta :async) t)
        (and dom (hitl-plan-domain-async-p dom) t)))))

(defun hitl-plan--unresolved (plan step)
  "Mark STEP of PLAN unresolvable using the domain's status and message."
  (let* ((domain (hitl-plan-get-domain (hitl-plan-domain plan)))
         (status (or (and domain (hitl-plan-domain-unresolved-status domain))
                     'failed))
         (msg (and domain (hitl-plan-domain-unresolved-message domain))))
    (setf (hitl-plan-step-status step) status
          (hitl-plan-step-message step)
          (cond ((functionp msg) (funcall msg plan step))
                ((stringp msg) msg)
                (t "target no longer resolves")))))

(defun hitl-plan--fail (step message)
  "Mark STEP failed with MESSAGE."
  (setf (hitl-plan-step-status step) 'failed
        (hitl-plan-step-message step) message))

(defun hitl-plan--call-at (resolved fn)
  "Call FN with RESOLVED's buffer current and point at it, when a live marker."
  (if (and (markerp resolved) (marker-buffer resolved)
           (buffer-live-p (marker-buffer resolved)))
      (with-current-buffer (marker-buffer resolved)
        (save-excursion
          (save-restriction
            (widen)
            (goto-char resolved)
            (funcall fn))))
    (funcall fn)))

(defun hitl-plan--resolve (plan step)
  "Resolve STEP's target through PLAN's domain, or nil."
  (if (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide)
      (hitl-plan-step-target step)
    (when-let* ((domain (hitl-plan-get-domain (hitl-plan-domain plan)))
                (resolver (hitl-plan-domain-resolve-target domain)))
      (condition-case nil
          (funcall resolver (hitl-plan-step-target step))
        (error nil)))))

(defun hitl-plan-run-step (plan step op &optional resolved)
  "Run pending or ready STEP of PLAN under OP, quit-safely, and save PLAN.
RESOLVED is the already-resolved target; when nil the domain resolves it.
Domain drivers call this for each target.  On success STEP becomes `done'
and `hitl-plan-step-functions' runs; if `:apply' returns a marker from
`hitl-plan-skip', STEP becomes `skipped' with its reason as message and
notes/hooks are skipped; errors mark it `failed'.  If \\[keyboard-quit]
interrupts the application the step stays `pending' and `quit-flag' is left
set for the caller.  Returns the step's resulting status, or nil when STEP
was not runnable.  A ready ordered step calls RESUME with its response
and the operation's args.  Suspension saves a `waiting' step.  Quitting
a ready step leaves it ready, so only RESUME is repeated."
  (when (or (eq (hitl-plan-step-status step) 'pending)
            (and (eq (hitl-plan-execution plan) 'steps)
                 (eq (hitl-plan-step-status step) 'ready)))
    (let* ((dom-name (hitl-plan-domain plan))
           (domain (hitl-plan-get-domain dom-name))
           (spec (hitl-plan-get-op dom-name (hitl-plan-op-name op)))
           (ours (null resolved))
           (resolved (or resolved (and spec (hitl-plan--resolve plan step))))
           (hitl-plan-current-plan plan)
           (hitl-plan-current-step step)
           (hitl-plan-current-op op)
           (hitl-plan-current-target resolved)
           (resuming (eq (hitl-plan-step-status step) 'ready))
           (inhibit-quit t)
           (completed nil)
           (apply-res nil))
      (cond
       ((null spec)
        (hitl-plan--fail step (format "Unknown operation: %s" (hitl-plan-op-name op))))
       ((null resolved)
        (hitl-plan--unresolved plan step))
       (t
        (condition-case err
            (progn
              (with-local-quit
                (hitl-plan--call-at
                 resolved
                 (lambda ()
                   (let ((args (hitl-plan-op-args op)))
                     (when-let* ((validate (hitl-plan-op-spec-validate spec))
                                 (problem (apply validate args)))
                       (error "%s" problem))
                     (setq apply-res
                           (if resuming
                               (progn
                                 (unless (hitl-plan-op-spec-resume spec)
                                   (error "Operation %s has no resume handler"
                                          (hitl-plan-op-name op)))
                                 (apply (hitl-plan-op-spec-resume spec)
                                        (hitl-plan-step-response step) args))
                             (apply (hitl-plan-op-spec-apply spec) args)))
                     (unless (or (hitl-plan-skip-p apply-res)
                                 (hitl-plan-async-p apply-res))
                       (when-let* ((inject (and domain (hitl-plan-domain-inject-note domain)))
                                   (text (pcase (hitl-plan-log-notes plan)
                                           ('one (hitl-plan-note plan))
                                           ('each (hitl-plan-step-note step))))
                                   ((not (string-empty-p text))))
                         (funcall inject text step plan))))))
                (setq completed t))
              (when completed
                (cond
                 ((hitl-plan-async-p apply-res)
                  (let ((detail (cdr apply-res)))
                    (setf (hitl-plan-step-status step) 'active
                          (hitl-plan-step-message step)
                          (cond ((null detail) nil)
                                ((stringp detail) (unless (string-empty-p detail) detail))
                                (t (format "%s" detail))))))
                 ((hitl-plan-skip-p apply-res)
                  (let ((reason (cdr apply-res)))
                    (setf (hitl-plan-step-status step) 'skipped
                          (hitl-plan-step-message step)
                          (cond ((null reason) nil)
                                ((stringp reason) (unless (string-empty-p reason) reason))
                                (t (format "%s" reason))))))
                 (t
                  (setf (hitl-plan-step-status step) 'done
                        (hitl-plan-step-message step) nil)
                  (condition-case herr
                      (hitl-plan--call-at
                       resolved
                       (lambda ()
                         (run-hook-with-args 'hitl-plan-step-functions step plan)))
                    (error
                     (setf (hitl-plan-step-message step)
                           (format "step hook error: %s" (error-message-string herr)))))))))
          (hitl-plan-suspension
           (setf (hitl-plan-step-status step) 'waiting
                 (hitl-plan-step-request step) (cadr err)
                 (hitl-plan-step-response step) nil
                 (hitl-plan-step-message step) nil))
          (error (hitl-plan--fail step (error-message-string err))))))
      (unless (memq (hitl-plan-step-status step) '(pending ready))
        (hitl-plan--record-event plan step (hitl-plan-step-status step)
                                 (if resuming 'resume 'apply)))
      (when (and ours (markerp resolved))
        (set-marker resolved nil))
      (hitl-plan-save plan)
      (hitl-plan-step-status step))))

(defun hitl-plan--pending-steps (plan op)
  "Return PLAN's pending steps belonging to OP."
  (seq-filter (lambda (s) (and (eq (hitl-plan-step-op s) op)
                               (eq (hitl-plan-step-status s) 'pending)))
              (hitl-plan-steps plan)))

(defun hitl-plan-rebuild-batch (plan op)
  "Resolve PLAN's pending steps for OP; return (BUFFER . ALIST).
ALIST maps each resolvable step to its resolved target.  Unresolvable
pending steps are marked via the domain's UNRESOLVED-STATUS and
UNRESOLVED-MESSAGE (default `failed', \"target no longer resolves\").
Uses the domain's :rebuild-batch (returning (BUFFER . ALIST)) when set,
otherwise :resolve-target per step with BUFFER nil."
  (let* ((domain (hitl-plan-get-domain (hitl-plan-domain plan)))
         (pending (hitl-plan--pending-steps plan op))
         (rebuild (and domain (hitl-plan-domain-rebuild-batch domain)))
         (batch (if rebuild
                    (let ((result (funcall rebuild plan)))
                      (cons (car result)
                            (seq-filter (lambda (cell) (memq (car cell) pending))
                                        (cdr result))))
                  (cons nil
                        (delq nil (mapcar (lambda (s)
                                            (when-let* ((r (hitl-plan--resolve plan s)))
                                              (cons s r)))
                                          pending))))))
    (dolist (s pending)
      (unless (assq s (cdr batch))
        (hitl-plan--unresolved plan s)))
    batch))

(defun hitl-plan--run-after-apply (plan before-done)
  "Run `hitl-plan-after-apply-functions' for steps of PLAN newly done.
BEFORE-DONE is the list of steps already done before this execution."
  (let ((fresh (seq-filter (lambda (s) (and (eq (hitl-plan-step-status s) 'done)
                                            (not (memq s before-done))))
                           (hitl-plan-steps plan))))
    (when (and fresh (or hitl-plan-after-apply-functions hitl-plan-save-buffers))
      (pcase-dolist (`(,file . ,steps)
                     (seq-group-by (lambda (s) (plist-get (hitl-plan-step-target s) :file))
                                   fresh))
        (condition-case err
            (if (and file (file-exists-p file))
                (with-current-buffer (let ((enable-local-variables
                                           (if (hitl-plan-restricted-p)
                                               nil enable-local-variables)))
                                      (find-file-noselect file))
                  (run-hook-with-args 'hitl-plan-after-apply-functions file steps plan)
                  (when (and hitl-plan-save-buffers buffer-file-name (buffer-modified-p))
                    (let ((inhibit-message t))
                      (save-buffer))))
              (run-hook-with-args 'hitl-plan-after-apply-functions file steps plan))
          (error (message "hitl-plan: after-apply hook failed for %s: %s"
                          file (error-message-string err))))))))

(defun hitl-plan--run-op (plan op domain &optional limit)
  "Run pending steps of OP in PLAN via DOMAIN.  Return non-nil if quit.
When LIMIT is a positive integer, run at most that many steps.
A quit inside the domain driver is absorbed (and returned as non-nil); one
inside the batch rebuild propagates to `hitl-plan-execute'."
  (let ((driver (and domain (hitl-plan-domain-driver domain))))
    (if driver
        (let* ((batch (hitl-plan-rebuild-batch plan op))
               (resolved (if limit
                             (seq-take (cdr batch) limit)
                           (cdr batch)))
               (quitted nil))
          (hitl-plan-save plan)
          (when resolved
            (condition-case nil
                (let ((hitl-plan-batch-buffer (car batch)))
                  (funcall driver plan op (mapcar #'car resolved) resolved))
              (quit (setq quitted t))))
          (when quit-flag
            (setq quit-flag nil quitted t))
          quitted)
      ;; Keep `inhibit-quit' bound across the loop so a C-g arriving during
      ;; a step is observed here, between steps, rather than signalled.
      (let ((quitted nil)
            (ran 0)
            (inhibit-quit t))
        (dolist (step (hitl-plan--pending-steps plan op))
          (unless (or quitted (and limit (>= ran limit)))
            (hitl-plan-run-step plan step op)
            (setq ran (1+ ran))
            (when quit-flag
              (setq quit-flag nil quitted t))))
        quitted))))

(defun hitl-plan--run-ordered (plan limit)
  "Run PLAN in step order, stopping at a blocker or after LIMIT attempts.
Return non-nil on quit.  Rescan after each step to honor inserted work."
  (let ((attempted 0)
        (quitted nil)
        (inhibit-quit t)
        step)
    (while (and (eq (hitl-plan-status plan) 'running)
                (or (null limit) (< attempted limit))
                (setq step (seq-find
                            (lambda (candidate)
                              (not (memq (hitl-plan-step-status candidate)
                                         '(done skipped))))
                            (hitl-plan-steps plan)))
                (memq (hitl-plan-step-status step) '(pending ready))
                (not quitted))
      (hitl-plan-run-step plan step (hitl-plan-step-op step))
      (setq attempted (1+ attempted))
      (when quit-flag
        (setq quit-flag nil)
        (setq quitted t)))
    quitted))

(defun hitl-plan-execute (plan &optional only-op limit)
  "Execute pending steps of PLAN (or only those of ONLY-OP), return PLAN.
When LIMIT is a positive integer, stop once that many pending steps have
been attempted (unresolvable steps count) and leave the plan `paused'
with the rest still pending, so it can be stepped by hand and resumed.
Operations run in `hitl-plan-order-ops' order.  If the plan's domain has a
:driver, it is called per operation with (PLAN OP PENDING-STEPS
RESOLVED-ALIST) and must call `hitl-plan-run-step' for each target;
`hitl-plan-batch-buffer' is bound to the batch buffer.  Otherwise the
built-in iterator runs each pending step quit-safely, saving the plan after
every step.  \\[keyboard-quit] between (or during) steps pauses the plan
cleanly; call again to resume.  Unresolvable steps are marked failed.  Runs
`hitl-plan-after-apply-functions' afterwards, except when a driver or
batch rebuild signals an error or a quit escapes the rebuild: the plan is
then paused and saved, the condition is re-signalled, and the hooks do
not run.  For ordered plans (`steps' execution), LIMIT counts apply or
resume attempts; failures and waits block subsequent steps.  ONLY-OP is
not supported, since it could bypass a gate.  Domain drivers are unused."
  (unless (memq (hitl-plan-execution plan) '(bulk steps))
    (user-error "Unknown plan execution mode: %S" (hitl-plan-execution plan)))
  (when (and limit (not (and (integerp limit) (> limit 0))))
    (user-error "Execution limit must be a positive integer"))
  (when (and only-op (eq (hitl-plan-execution plan) 'steps))
    (user-error "Cannot filter operations in an ordered plan"))
  (when (hitl-plan--active-p plan)
    (user-error "Plan %s is already running" (hitl-plan-id plan)))
  (pcase (hitl-plan-status plan)
    ('discarded (user-error "Plan %s is discarded" (hitl-plan-id plan)))
    ('complete (user-error "Plan %s is already complete" (hitl-plan-id plan))))
  (let* ((hitl-plan--active-plans
          (cons (cons (hitl-plan-id plan) (hitl-plan--directory plan))
                hitl-plan--active-plans))
         (hitl-plan-restricted (or hitl-plan-restricted (hitl-plan-origin-mcp-p plan)))
         (domain (hitl-plan-get-domain (hitl-plan-domain plan)))
         (before-done (seq-filter (lambda (s) (eq (hitl-plan-step-status s) 'done))
                                  (hitl-plan-steps plan)))
         (ops (if only-op
                  (list only-op)
                (hitl-plan-order-ops (hitl-plan-domain plan) (hitl-plan-ops plan))))
         (quitted nil)
         (pending-count (lambda ()
                          (length (seq-filter
                                   (lambda (s) (eq (hitl-plan-step-status s) 'pending))
                                   (hitl-plan-steps plan)))))
         (pending-before (funcall pending-count)))
    (setf (hitl-plan-status plan) 'running)
    (hitl-plan-save plan)
    ;; An error from a driver or batch rebuild, or a quit during the rebuild
    ;; (quits inside a driver are handled by `hitl-plan--run-op'), must not
    ;; leave the plan `running' on disk: pause it, save, and re-signal.
    (condition-case err
        (if (eq (hitl-plan-execution plan) 'steps)
            (setq quitted (hitl-plan--run-ordered plan limit))
          (seq-do
           (lambda (op)
             (let ((remaining (and limit
                                   (- limit (- pending-before (funcall pending-count))))))
               (unless (or quitted (and remaining (<= remaining 0)))
                 (setq quitted (hitl-plan--run-op plan op domain remaining)))))
           ops))
      ((error quit)
       (let ((inhibit-quit t))
         (setf (hitl-plan-status plan) 'paused)
         (hitl-plan-save plan))
       (signal (car err) (cdr err))))
    (when quitted
      (setf (hitl-plan-status plan) 'paused)
      (hitl-plan-save plan))
    (hitl-plan--run-after-apply plan before-done)
    (unless (or quitted (eq (hitl-plan-status plan) 'discarded))
      (setf (hitl-plan-status plan)
            (if (or (eq (hitl-plan-status plan) 'paused)
                    (seq-some
                     (lambda (step)
                       (if (eq (hitl-plan-execution plan) 'steps)
                           (not (memq (hitl-plan-step-status step) '(done skipped)))
                         (eq (hitl-plan-step-status step) 'pending)))
                     (hitl-plan-steps plan)))
                'paused
              'complete))
      (hitl-plan-save plan))
    (unless (eq (hitl-plan-status plan) 'discarded)
      (let* ((blocker (seq-find (lambda (s) (memq (hitl-plan-step-status s) '(waiting failed)))
                                (hitl-plan-steps plan)))
             (state (cond ((eq (hitl-plan-status plan) 'complete) 'complete)
                          ((and blocker (eq (hitl-plan-step-status blocker) 'waiting)) 'blocked)
                          ((and blocker (eq (hitl-plan-step-status blocker) 'failed)) 'failed)
                          (t 'paused))))
        (hitl-plan--notify plan state blocker)))
    plan))

(defun hitl-plan-execute-one (plan)
  "Hand-crank PLAN: execute exactly one pending step, then stay paused.
Returns PLAN.  Signals `user-error' when no step is pending.  Saved state
is the ordinary paused state, so `hitl-plan-execute' or another call
continues where this one stopped."
  (unless (seq-some (lambda (s) (memq (hitl-plan-step-status s) '(pending ready)))
                    (hitl-plan-steps plan))
    (user-error "Plan %s has no pending step" (hitl-plan-id plan)))
  (if (hitl-plan-async-plan-p plan)
      (hitl-plan-execute-async plan :limit 1)
    (hitl-plan-execute plan nil 1)))

;;; Cooperative Async Execution & Telemetry

(cl-defstruct (hitl-plan--async-session
               (:constructor hitl-plan--async-session-make)
               (:copier nil))
  "Runtime state for a cooperative asynchronous `hitl-plan' execution."
  plan key only-op limit (attempted 0) before-done
  yield-delay concurrency confirm-step pause-on-error
  paused cancelled timer heartbeat active-steps
  start-time end-time (active-time 0.0) span-start (wait-time 0.0)
  on-finish)

(defun hitl-plan--refresh-ui-safe (plan)
  "Refresh PLAN's review buffer if `hitl-plan-ui-refresh-plan' is loaded."
  (when (fboundp 'hitl-plan-ui-refresh-plan)
    (hitl-plan-ui-refresh-plan plan)))

(defun hitl-plan-async-paused-p (plan)
  "Return non-nil when PLAN has a paused async execution session."
  (when-let* ((session (hitl-plan-async-session plan)))
    (hitl-plan--async-session-paused session)))

(defun hitl-plan-async-stats (plan)
  "Return live or last recorded async timing/settings plist for PLAN."
  (if-let* ((session (hitl-plan-async-session plan)))
      (let* ((now (or (hitl-plan--async-session-end-time session) (float-time)))
             (wall (max 0.0 (- now (hitl-plan--async-session-start-time session))))
             (span (hitl-plan--async-session-span-start session))
             (active (+ (hitl-plan--async-session-active-time session)
                        (if span (max 0.0 (- now span)) 0.0)))
             (wait (max (hitl-plan--async-session-wait-time session)
                        (max 0.0 (- wall active)))))
        (list :running t
              :paused (hitl-plan--async-session-paused session)
              :wall-time wall
              :active-time active
              :wait-time wait
              :delay (hitl-plan--async-session-yield-delay session)
              :concurrency (hitl-plan--async-session-concurrency session)
              :confirm (hitl-plan--async-session-confirm-step session)
              :active-count (length (hitl-plan--async-session-active-steps session))))
    (plist-get (hitl-plan-metadata plan) :async-stats)))

(defun hitl-plan--async-save-stats (session)
  "Persist timing and settings telemetry from SESSION onto its plan's metadata."
  (let* ((plan (hitl-plan--async-session-plan session))
         (now (or (hitl-plan--async-session-end-time session) (float-time)))
         (wall (max 0.0 (- now (hitl-plan--async-session-start-time session))))
         (span (hitl-plan--async-session-span-start session))
         (active (+ (hitl-plan--async-session-active-time session)
                    (if span (max 0.0 (- now span)) 0.0)))
         (wait (max (hitl-plan--async-session-wait-time session)
                    (max 0.0 (- wall active))))
         (stats (list :running nil
                      :paused nil
                      :wall-time wall
                      :active-time active
                      :wait-time wait
                      :delay (hitl-plan--async-session-yield-delay session)
                      :concurrency (hitl-plan--async-session-concurrency session)
                      :confirm (hitl-plan--async-session-confirm-step session)
                      :active-count 0)))
    (setf (hitl-plan-metadata plan)
          (plist-put (copy-sequence (hitl-plan-metadata plan)) :async-stats stats))))

(defun hitl-plan--async-next-step (session)
  "Return the next runnable step for SESSION, or nil if none is ready."
  (let* ((plan (hitl-plan--async-session-plan session))
         (limit (hitl-plan--async-session-limit session))
         (attempted (hitl-plan--async-session-attempted session))
         (active (hitl-plan--async-session-active-steps session))
         (concurrency (hitl-plan--async-session-concurrency session)))
    (unless (or (hitl-plan--async-session-paused session)
                (hitl-plan--async-session-cancelled session)
                (and limit (>= attempted limit))
                (>= (length active) concurrency))
      (if (eq (hitl-plan-execution plan) 'steps)
          (when (null active)
            (let ((head (seq-find
                         (lambda (candidate)
                           (not (memq (hitl-plan-step-status candidate)
                                      '(done skipped))))
                         (hitl-plan-steps plan))))
              (when (and head (memq (hitl-plan-step-status head) '(pending ready)))
                head)))
        (let* ((only-op (hitl-plan--async-session-only-op session))
               (ops (if only-op
                        (list only-op)
                      (hitl-plan-order-ops (hitl-plan-domain plan)
                                           (hitl-plan-ops plan))))
               (steps (hitl-plan-steps plan))
               found blocked)
          (dolist (op ops)
            (unless (or found blocked)
              (let* ((op-steps (seq-filter (lambda (s) (eq (hitl-plan-step-op s) op)) steps))
                     (pending (seq-find (lambda (s) (eq (hitl-plan-step-status s) 'pending)) op-steps))
                     (in-flight (seq-some (lambda (s) (eq (hitl-plan-step-status s) 'active)) op-steps)))
                (cond
                 (pending (setq found pending))
                 ;; Wait for active steps of an earlier op before starting a later op (e.g. :order-last).
                 (in-flight (setq blocked t))))))
          found)))))

(defun hitl-plan--async-more-work-p (session)
  "Return non-nil when SESSION still has runnable or active steps."
  (let* ((limit (hitl-plan--async-session-limit session))
         (attempted (hitl-plan--async-session-attempted session)))
    (or (hitl-plan--async-session-active-steps session)
        (and (not (hitl-plan--async-session-paused session))
             (not (hitl-plan--async-session-cancelled session))
             (or (null limit) (< attempted limit))
             (hitl-plan--async-next-step session)))))

(defun hitl-plan--async-finish (session)
  "Finalize async SESSION, update PLAN status, run hooks, and invoke callback."
  (let* ((plan (hitl-plan--async-session-plan session))
         (key (hitl-plan--async-session-key session))
         (now (float-time)))
    (when-let* ((timer (hitl-plan--async-session-timer session)))
      (cancel-timer timer)
      (setf (hitl-plan--async-session-timer session) nil))
    (when-let* ((hb (hitl-plan--async-session-heartbeat session)))
      (cancel-timer hb)
      (setf (hitl-plan--async-session-heartbeat session) nil))
    (when-let* ((span (hitl-plan--async-session-span-start session)))
      (cl-incf (hitl-plan--async-session-active-time session) (max 0.0 (- now span)))
      (setf (hitl-plan--async-session-span-start session) nil))
    (setf (hitl-plan--async-session-end-time session) now)
    (map-delete hitl-plan--async-sessions key)
    (let ((hitl-plan-restricted (or hitl-plan-restricted (hitl-plan-origin-mcp-p plan))))
      (hitl-plan--run-after-apply plan (hitl-plan--async-session-before-done session)))
    (unless (eq (hitl-plan-status plan) 'discarded)
      (setf (hitl-plan-status plan)
            (if (or (hitl-plan--async-session-paused session)
                    (hitl-plan--async-session-cancelled session)
                    (seq-some
                     (lambda (step)
                       (if (eq (hitl-plan-execution plan) 'steps)
                           (not (memq (hitl-plan-step-status step) '(done skipped)))
                         (memq (hitl-plan-step-status step) '(pending active))))
                     (hitl-plan-steps plan)))
                'paused
              'complete))
      (hitl-plan--async-save-stats session)
      (hitl-plan-save plan)
      (let* ((blocker (seq-find (lambda (s) (memq (hitl-plan-step-status s) '(waiting failed)))
                                (hitl-plan-steps plan)))
             (state (cond ((eq (hitl-plan-status plan) 'complete) 'complete)
                          ((and blocker (eq (hitl-plan-step-status blocker) 'waiting)) 'blocked)
                          ((and blocker (eq (hitl-plan-step-status blocker) 'failed)) 'failed)
                          (t 'paused))))
        (hitl-plan--notify plan state blocker)))
    (hitl-plan--refresh-ui-safe plan)
    (when-let* ((cb (hitl-plan--async-session-on-finish session)))
      (funcall cb plan))))

(defun hitl-plan--async-schedule (session &optional delay-override)
  "Schedule the next tick for async SESSION after DELAY-OVERRIDE or yield delay."
  (unless (or (hitl-plan--async-session-timer session)
              (hitl-plan--async-session-paused session)
              (hitl-plan--async-session-cancelled session))
    (let ((delay (max 0.0 (or delay-override
                              (hitl-plan--async-session-yield-delay session)
                              0.005))))
      (setf (hitl-plan--async-session-timer session)
            (run-at-time delay nil #'hitl-plan--async-tick session)))))

(defun hitl-plan--async-tick (session)
  "Run one cooperative step tick for async SESSION."
  (setf (hitl-plan--async-session-timer session) nil)
  (let ((plan (hitl-plan--async-session-plan session)))
    (cond
     ((not (eq session (hitl-plan-async-session plan))) nil)
     ((or (hitl-plan--async-session-paused session)
          (hitl-plan--async-session-cancelled session))
      (when (null (hitl-plan--async-session-active-steps session))
        (hitl-plan--async-finish session)))
     (t
      (let ((step (hitl-plan--async-next-step session)))
        (if (null step)
            (when (null (hitl-plan--async-session-active-steps session))
              (hitl-plan--async-finish session))
          (let* ((t0 (float-time))
                 (hitl-plan-restricted
                  (or hitl-plan-restricted (hitl-plan-origin-mcp-p plan)))
                 (status nil))
            (unless (hitl-plan--async-session-span-start session)
              (setf (hitl-plan--async-session-span-start session) t0))
            (cl-incf (hitl-plan--async-session-attempted session))
            (setq status (hitl-plan-run-step plan step (hitl-plan-step-op step)))
            (let ((now (float-time)))
              (if (eq status 'active)
                  (push (cons (hitl-plan-step-id step) t0)
                        (hitl-plan--async-session-active-steps session))
                (setf (hitl-plan-step-duration step) (max 0.0 (- now t0)))
                (hitl-plan-save plan)
                (when (null (hitl-plan--async-session-active-steps session))
                  (when-let* ((span (hitl-plan--async-session-span-start session)))
                    (cl-incf (hitl-plan--async-session-active-time session)
                             (max 0.0 (- now span)))
                    (setf (hitl-plan--async-session-span-start session) nil)))
                (when (and (eq status 'failed)
                           (hitl-plan--async-session-pause-on-error session))
                  (setf (hitl-plan--async-session-paused session) t))))
            (hitl-plan--refresh-ui-safe plan)
            (cond
             ((hitl-plan--async-more-work-p session)
              (hitl-plan--async-schedule session (when (eq status 'active) 0.0)))
             ((null (hitl-plan--async-session-active-steps session))
              (hitl-plan--async-finish session))))))))))

(defun hitl-plan--find-step (plan step-id)
  "Return the step with STEP-ID in PLAN, or signal `user-error'."
  (or (seq-find (lambda (step) (eql (hitl-plan-step-id step) step-id))
                (hitl-plan-steps plan))
      (user-error "Plan %s has no step %S" (hitl-plan-id plan) step-id)))

(defun hitl-plan-complete-step (plan step-id status &optional message meta request)
  "Complete in-flight async STEP-ID of PLAN with STATUS and optional metadata.
MESSAGE, META, and REQUEST provide completion details.  STATUS is one of
`done', `failed', `skipped', or `waiting'.  Returns the updated step or
nil when STEP-ID is no longer `active'."
  (let ((step (hitl-plan--find-step plan step-id)))
    (when (eq (hitl-plan-step-status step) 'active)
      (let* ((session (hitl-plan-async-session plan))
             (dom-name (hitl-plan-domain plan))
             (domain (hitl-plan-get-domain dom-name))
             (op (hitl-plan-step-op step))
             (now (float-time))
             (active-entry (and session (assq step-id (hitl-plan--async-session-active-steps session))))
             (t0 (or (cdr active-entry) (plist-get (hitl-plan-step-meta step) :start-time)))
             (resolved (hitl-plan--resolve plan step))
             (hitl-plan-current-plan plan)
             (hitl-plan-current-step step)
             (hitl-plan-current-op op)
             (hitl-plan-current-target resolved)
             (hitl-plan-restricted (or hitl-plan-restricted (hitl-plan-origin-mcp-p plan))))
        (when t0
          (setf (hitl-plan-step-duration step) (max 0.0 (- now t0))))
        (when meta
          (setf (hitl-plan-step-meta step)
                (let ((merged (copy-sequence (hitl-plan-step-meta step))))
                  (while meta
                    (let ((k (pop meta))
                          (v (pop meta)))
                      (setq merged (plist-put merged k v))))
                  merged)))
        (setf (hitl-plan-step-status step) status
              (hitl-plan-step-message step)
              (when (and message (not (string-empty-p (format "%s" message))))
                (format "%s" message)))
        (when (eq status 'waiting)
          (setf (hitl-plan-step-request step) request
                (hitl-plan-step-response step) nil))
        (when (eq status 'done)
          (when-let* ((inject (and domain (hitl-plan-domain-inject-note domain)))
                      (text (pcase (hitl-plan-log-notes plan)
                              ('one (hitl-plan-note plan))
                              ('each (hitl-plan-step-note step))))
                      ((not (string-empty-p text))))
            (hitl-plan--call-at resolved (lambda () (funcall inject text step plan))))
          (condition-case herr
              (hitl-plan--call-at
               resolved
               (lambda ()
                 (run-hook-with-args 'hitl-plan-step-functions step plan)))
            (error
             (setf (hitl-plan-step-message step)
                   (format "step hook error: %s" (error-message-string herr))))))
        (when (markerp resolved)
          (set-marker resolved nil))
        (hitl-plan--record-event plan step status 'async)
        (hitl-plan-save plan)
        (when session
          (setf (hitl-plan--async-session-active-steps session)
                (assq-delete-all step-id (hitl-plan--async-session-active-steps session)))
          (when (and (null (hitl-plan--async-session-active-steps session))
                     (hitl-plan--async-session-span-start session))
            (cl-incf (hitl-plan--async-session-active-time session)
                     (max 0.0 (- now (hitl-plan--async-session-span-start session))))
            (setf (hitl-plan--async-session-span-start session) nil))
          (when (and (eq status 'failed)
                     (hitl-plan--async-session-pause-on-error session))
            (setf (hitl-plan--async-session-paused session) t))
          (hitl-plan--refresh-ui-safe plan)
          (cond
           ((hitl-plan--async-more-work-p session)
            (hitl-plan--async-schedule session))
           ((null (hitl-plan--async-session-active-steps session))
            (hitl-plan--async-finish session))))
        (unless session
          (hitl-plan--refresh-ui-safe plan))
        step))))

(cl-defun hitl-plan-execute-async
    (plan &key only-op limit yield-delay concurrency confirm-step pause-on-error on-finish)
  "Execute pending steps of PLAN cooperatively on timers and return PLAN.
ONLY-OP, LIMIT, YIELD-DELAY, CONCURRENCY, CONFIRM-STEP, PAUSE-ON-ERROR,
and ON-FINISH configure execution.  Does not block Emacs between steps."
  (unless (memq (hitl-plan-execution plan) '(bulk steps))
    (user-error "Unknown plan execution mode: %S" (hitl-plan-execution plan)))
  (when (and limit (not (and (integerp limit) (> limit 0))))
    (user-error "Execution limit must be a positive integer"))
  (when (and only-op (eq (hitl-plan-execution plan) 'steps))
    (user-error "Cannot filter operations in an ordered plan"))
  (when (hitl-plan--active-p plan)
    (user-error "Plan %s is already running" (hitl-plan-id plan)))
  (pcase (hitl-plan-status plan)
    ('discarded (user-error "Plan %s is discarded" (hitl-plan-id plan)))
    ('complete (user-error "Plan %s is already complete" (hitl-plan-id plan))))
  (let* ((dom (hitl-plan-get-domain (hitl-plan-domain plan)))
         (meta (hitl-plan-metadata plan))
         (eff-delay (max 0.0 (float (or yield-delay
                                        (plist-get meta :yield-delay)
                                        (and dom (hitl-plan-domain-yield-delay dom))
                                        0.005))))
         (eff-conc (max 1 (truncate (or concurrency
                                        (plist-get meta :concurrency)
                                        (and dom (hitl-plan-domain-concurrency dom))
                                        1))))
         (eff-confirm (if confirm-step t (plist-get meta :confirm-step)))
         (eff-pause-err (if (plist-member meta :pause-on-error)
                            (plist-get meta :pause-on-error)
                          (or pause-on-error (eq (hitl-plan-execution plan) 'steps))))
         (key (hitl-plan--session-key plan))
         (before-done (seq-filter (lambda (s) (eq (hitl-plan-step-status s) 'done))
                                  (hitl-plan-steps plan)))
         (session (hitl-plan--async-session-make
                   :plan plan
                   :key key
                   :only-op only-op
                   :limit limit
                   :before-done before-done
                   :yield-delay eff-delay
                   :concurrency eff-conc
                   :confirm-step eff-confirm
                   :pause-on-error eff-pause-err
                   :start-time (float-time)
                   :on-finish on-finish)))
    (setf (hitl-plan-status plan) 'running
          (hitl-plan-metadata plan)
          (plist-put (hitl-plan-metadata plan) :confirm-step eff-confirm))
    (hitl-plan-save plan)
    (setf (map-elt hitl-plan--async-sessions key) session)
    (unless noninteractive
      (setf (hitl-plan--async-session-heartbeat session)
            (run-at-time 1 1
                         (lambda ()
                           (if (eq session (hitl-plan-async-session plan))
                               (hitl-plan--refresh-ui-safe plan)
                             (when-let* ((hb (hitl-plan--async-session-heartbeat session)))
                               (cancel-timer hb)
                               (setf (hitl-plan--async-session-heartbeat session) nil)))))))
    (hitl-plan--refresh-ui-safe plan)
    (hitl-plan--async-schedule session 0.0)
    plan))

(defun hitl-plan-async-pause (plan)
  "Pause an active cooperative async execution of PLAN."
  (let ((session (or (hitl-plan-async-session plan)
                     (user-error "Plan %s has no active async session" (hitl-plan-id plan)))))
    (when-let* ((timer (hitl-plan--async-session-timer session)))
      (cancel-timer timer)
      (setf (hitl-plan--async-session-timer session) nil))
    (setf (hitl-plan--async-session-paused session) t)
    (if (null (hitl-plan--async-session-active-steps session))
        (hitl-plan--async-finish session)
      (hitl-plan--refresh-ui-safe plan))
    plan))

(defun hitl-plan-async-resume (plan)
  "Resume a paused async execution session of PLAN."
  (let ((session (or (hitl-plan-async-session plan)
                     (user-error "Plan %s has no active async session" (hitl-plan-id plan)))))
    (setf (hitl-plan--async-session-paused session) nil)
    (hitl-plan--refresh-ui-safe plan)
    (cond
     ((hitl-plan--async-more-work-p session)
      (hitl-plan--async-schedule session 0.0))
     ((null (hitl-plan--async-session-active-steps session))
      (hitl-plan--async-finish session)))
    plan))

(defun hitl-plan-async-cancel (plan &optional reason)
  "Cancel an active async execution of PLAN with optional REASON."
  (when-let* ((session (hitl-plan-async-session plan)))
    (when-let* ((timer (hitl-plan--async-session-timer session)))
      (cancel-timer timer)
      (setf (hitl-plan--async-session-timer session) nil))
    (setf (hitl-plan--async-session-cancelled session) t
          (hitl-plan--async-session-paused session) nil)
    (let* ((dom (hitl-plan-get-domain (hitl-plan-domain plan)))
           (cancel-fn (and dom (hitl-plan-domain-cancel-step dom)))
           (msg (or reason "cancelled")))
      (dolist (entry (copy-sequence (hitl-plan--async-session-active-steps session)))
        (let ((step (hitl-plan--find-step plan (car entry))))
          (when cancel-fn
            (ignore-errors (funcall cancel-fn plan step)))
          (when (eq (hitl-plan-step-status step) 'active)
            (setf (hitl-plan-step-status step) 'failed
                  (hitl-plan-step-message step) msg)
            (hitl-plan--record-event plan step 'cancelled 'async))))
      (setf (hitl-plan--async-session-active-steps session) nil))
    (hitl-plan--async-finish session))
  plan)

(defun hitl-plan-async-set-yield-delay (plan delay)
  "Set inter-step yield DELAY in seconds for PLAN's async execution."
  (let ((new-delay (max 0.0 (float delay))))
    (setf (hitl-plan-metadata plan)
          (plist-put (copy-sequence (hitl-plan-metadata plan)) :yield-delay new-delay))
    (when-let* ((session (hitl-plan-async-session plan)))
      (setf (hitl-plan--async-session-yield-delay session) new-delay)
      (when-let* ((timer (hitl-plan--async-session-timer session)))
        (cancel-timer timer)
        (setf (hitl-plan--async-session-timer session) nil)
        (hitl-plan--async-schedule session new-delay)))
    (hitl-plan--refresh-ui-safe plan)
    new-delay))

(defun hitl-plan-async-set-concurrency (plan concurrency)
  "Set max CONCURRENCY for PLAN's async execution."
  (let ((new-conc (max 1 (truncate concurrency))))
    (setf (hitl-plan-metadata plan)
          (plist-put (copy-sequence (hitl-plan-metadata plan)) :concurrency new-conc))
    (when-let* ((session (hitl-plan-async-session plan)))
      (setf (hitl-plan--async-session-concurrency session) new-conc)
      (when (and (not (hitl-plan--async-session-paused session))
                 (not (hitl-plan--async-session-cancelled session))
                 (hitl-plan--async-next-step session))
        (hitl-plan--async-schedule session 0.0)))
    (hitl-plan--refresh-ui-safe plan)
    new-conc))

(defun hitl-plan-async-set-confirm (plan confirm-p)
  "Set intermediate confirmation CONFIRM-P for PLAN's async execution."
  (let ((flag (and confirm-p t)))
    (setf (hitl-plan-metadata plan)
          (plist-put (copy-sequence (hitl-plan-metadata plan)) :confirm-step flag))
    (when-let* ((session (hitl-plan-async-session plan)))
      (setf (hitl-plan--async-session-confirm-step session) flag))
    (hitl-plan--refresh-ui-safe plan)
    flag))

;;; Summary (JSON-ready, for MCP)

(defconst hitl-plan--known-counts '(pending done failed missing skipped)
  "Step statuses with their own key in `hitl-plan-summary' :counts.")

(defun hitl-plan-other-counts (plan)
  "Return an alist (STATUS . N) for step statuses of PLAN beyond the known ones.
Known statuses are pending, done, failed, missing and skipped; any other,
for example a domain-chosen terminal status, is counted here, sorted by name."
  (let (alist)
    (dolist (step (hitl-plan-steps plan))
      (let ((st (hitl-plan-step-status step)))
        (unless (memq st hitl-plan--known-counts)
          (if-let* ((cell (assq st alist)))
              (cl-incf (cdr cell))
            (push (cons st 1) alist)))))
    (sort alist (lambda (a b) (string< (format "%s" (car a)) (format "%s" (car b)))))))

(defun hitl-plan--step-summary (dom-name fmt step)
  "Return a JSON-ready plist summarizing STEP for DOM-NAME using FMT."
  (let* ((tgt (hitl-plan-step-target step))
         (cols (and fmt (ignore-errors (funcall fmt tgt))))
         (op (hitl-plan-step-op step))
         (meta (hitl-plan-step-meta step))
         (entry (list :id (hitl-plan-step-id step)
                      :op (if op (symbol-name (hitl-plan-op-name op)) :null)
                      :args (vconcat (and op (hitl-plan-op-args op)))
                      :file (or (plist-get tgt :file) (car cols) :null)
                      :label (or (cdr cols) :null)
                      :status (symbol-name (hitl-plan-step-status step))
                      :message (or (hitl-plan-step-message step) :null)
                      :note (or (hitl-plan-step-note step) :null))))
    (when (and op (eq (hitl-plan-op-name op) 'decide))
      (setq entry (append entry
                          (list :risky (if (plist-get tgt :risky) t :json-false)
                                :response (or (hitl-plan-step-response step) :null)
                                :answered_by (or (plist-get meta :answered-by) :null)
                                :answered_at (or (plist-get meta :answered-at) :null)))))
    (ignore dom-name)
    entry))

(defun hitl-plan-summary (plan &optional summary include-ops)
  "Return PLAN as a JSON-ready plist.
:counts has :total plus one key per common status (:pending :done :failed
:missing :skipped), and :other, a plist mapping each remaining status
present (as a keyword) to its count, so the counts always sum to :total.
When SUMMARY is non-nil, omit `:description', `:ops', and full `:steps',
returning only counts plus `:active', `:failed', and `:waiting' steps.
Include `:ops' in full mode when INCLUDE-OPS or
`hitl-plan-status-include-ops' is non-nil."
  (let* ((dom-name (hitl-plan-domain plan))
         (domain (hitl-plan-get-domain dom-name))
         (fmt (and domain (hitl-plan-domain-format-target domain)))
         (steps (hitl-plan-steps plan))
         (count (lambda (st) (seq-count (lambda (s) (eq (hitl-plan-step-status s) st))
                                        steps)))
         (counts (list :total (length steps)
                       :pending (funcall count 'pending)
                       :done (funcall count 'done)
                       :failed (funcall count 'failed)
                       :missing (funcall count 'missing)
                       :skipped (funcall count 'skipped)
                       :other (mapcan (lambda (c)
                                        (list (intern (format ":%s" (car c))) (cdr c)))
                                      (hitl-plan-other-counts plan)))))
    (if summary
        (let ((subset (lambda (st)
                        (vconcat
                         (mapcar (lambda (s) (hitl-plan--step-summary dom-name fmt s))
                                 (seq-filter (lambda (s) (eq (hitl-plan-step-status s) st))
                                             steps))))))
          (list :plan_id (hitl-plan-id plan)
                :domain (symbol-name dom-name)
                :execution (symbol-name (hitl-plan-execution plan))
                :status (symbol-name (hitl-plan-status plan))
                :updated (or (hitl-plan-updated plan) :null)
                :counts counts
                :active (funcall subset 'active)
                :failed (funcall subset 'failed)
                :waiting (funcall subset 'waiting)))
      (let ((out (list :plan_id (hitl-plan-id plan)
                       :domain (symbol-name dom-name)
                       :execution (symbol-name (hitl-plan-execution plan))
                       :description (or (hitl-plan-description plan) :null)
                       :created (or (hitl-plan-created plan) :null)
                       :updated (or (hitl-plan-updated plan) :null)
                       :status (symbol-name (hitl-plan-status plan))
                       :log_notes (symbol-name (or (hitl-plan-log-notes plan) 'ignore))
                       :note (or (hitl-plan-note plan) :null)
                       :counts counts)))
        (when (or include-ops hitl-plan-status-include-ops)
          (setq out (append out
                            (list :ops (vconcat
                                        (mapcar (lambda (op)
                                                  (list :name (symbol-name (hitl-plan-op-name op))
                                                        :args (vconcat (hitl-plan-op-args op))
                                                        :description (hitl-plan-describe-op dom-name op)))
                                                (hitl-plan-ops plan)))))))
        (append out
                (list :steps (vconcat
                              (mapcar (lambda (s) (hitl-plan--step-summary dom-name fmt s))
                                      steps))))))))

(provide 'hitl-plan)
;;; hitl-plan.el ends here
