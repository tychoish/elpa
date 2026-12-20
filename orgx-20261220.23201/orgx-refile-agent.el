;;; orgx-refile-agent.el --- Refile Org subtrees to agent-shell sessions -*- lexical-binding: t; -*-

;; Author: tychoish <tychoish@tychoish.com>
;; URL: https://github.com/tychoish/orgx
;; Keywords: org, convenience

;;; Commentary:
;; Adds agent-shell targets to `org-refile' (and so `org-agenda-refile').
;; The refile prompt lists one entry per live agent-shell session plus an
;; unassigned-queue entry.  Choosing one opens an agent-shell-queue capture
;; buffer seeded with the subtree, instead of moving it to an Org file.  What
;; happens to the original heading is `orgx-refile-agent-original-action'.
;;
;; Works from `org-agenda-refile' too.  Enable with `orgx-refile-agent-enable' (done by `orgx-setup').  The extra
;; targets are only added while `org-refile' itself runs, so other callers of
;; `org-refile-get-location' (bulk refile, denote capture) are unaffected.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-refile)
(require 'org-agenda)

(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-shell--new-shell "agent-shell")
(declare-function agent-shell-new-shell "agent-shell")
(declare-function agent-shell--auto-preferred-config "agent-shell")
(declare-function agent-shell-select-config "agent-shell")
(declare-function org-agenda-redo "org-agenda")
(declare-function org-agenda-bulk-unmark-all "org-agenda")
(declare-function org-get-at-bol "org-macs")
(defvar org-refile-keep)
(defvar org-agenda-bulk-marked-entries)
(defvar org-agenda-persistent-marks)
(declare-function agent-shell-queue--open-capture "agent-shell-queue-ui")
(declare-function agent-shell-queue-enqueue "agent-shell-queue-ui")
(declare-function agent-shell-queue-add "agent-shell-queue-core")
(declare-function agent-shell-queue-add-unassigned "agent-shell-queue-core")
(declare-function agent-shell-queue--send-next-for-buffer "agent-shell-queue-core")

(defgroup orgx-refile-agent nil
  "Refile Org subtrees to `agent-shell' sessions."
  :group 'orgx
  :prefix "orgx-refile-agent-")

(defcustom orgx-refile-agent-prefix "agent-shell:"
  "Prefix of the `agent-shell' entries in the refile target list."
  :type 'string
  :group 'orgx-refile-agent)

(defcustom orgx-refile-agent-original-action 'ask
  "What to do with the original heading after refiling it to an agent.
`ask' prompts each time; `keep' leaves it; `remove' cuts the subtree (it
stays in the kill ring); `mark' sets it to `orgx-refile-agent-mark-state'."
  :type '(choice (const ask) (const keep) (const remove) (const mark))
  :group 'orgx-refile-agent)

(defcustom orgx-refile-agent-mark-state "INPROGRESS"
  "TODO keyword set on the original heading by the `mark' action."
  :type 'string
  :group 'orgx-refile-agent)

(defconst orgx-refile-agent--file "agent-shell"
  "Pseudo file name carried by `agent-shell' refile targets.")

(defvar orgx-refile-agent--active nil
  "Non-nil while `org-refile' is running and agent targets should be offered.")

(defvar orgx-refile-agent--marker nil
  "Marker of the heading being refiled from the agenda, or nil.")

(defvar orgx-refile-agent--entries nil
  "Alist (NAME . BUFFER) of the agent targets offered by the current refile.
BUFFER is nil for the unassigned queue.")

(defvar orgx-refile-agent--batch-collector nil
  "Accumulator `(TARGET . ENTRIES)' when collecting `combine' batch items.
ENTRIES is a reversed list of `(ORIGIN-BUFFER . SUBTREE-TEXT)' pairs.")

(defvar orgx-refile-agent--batch-config nil
  "Cached agent config for `new-shell' batch runs, or nil.")

(defvar orgx-refile-agent--pending-combine nil
  "Pending `(ORIGIN-BUFFER . SUBTREE-TEXT)' items for timer-flushed batches.")

(defvar orgx-refile-agent--pending-combine-target nil
  "Target buffer or name for `orgx-refile-agent--pending-combine'.")

(defvar orgx-refile-agent--pending-combine-timer nil
  "Idle/zero-delay timer flushing `orgx-refile-agent--pending-combine'.")

(defconst orgx-refile-agent-modes '(combine enqueue new-shell)
  "Supported batch refile modes for `agent-shell' targets.")

(defun orgx-refile-agent--entry-alist ()
  "Return an alist (NAME . BUFFER) of `agent-shell' refile targets."
  (cons (cons (format "%s (unassigned queue)" orgx-refile-agent-prefix) nil)
        (when (fboundp 'agent-shell-buffers)
          (mapcar (lambda (buf)
                    (cons (format "%s %s" orgx-refile-agent-prefix (buffer-name buf)) buf))
                  (agent-shell-buffers)))))

(defun orgx-refile-agent--lookup (name)
  "Return the (NAME . BUFFER) entry in `orgx-refile-agent--entries' for NAME.
NAME may carry the suffixes `org-refile-get-location' adds."
  (let ((bare (thread-last name
                           (replace-regexp-in-string
                            (format " (%s)\\'" (regexp-quote orgx-refile-agent--file)) "")
                           (replace-regexp-in-string "/\\'" ""))))
    (assoc bare orgx-refile-agent--entries)))

(defun orgx-refile-agent--read-action ()
  "Return the action for the original heading, prompting for `ask'.
Always `keep' when refiling as a copy (`org-refile-keep')."
  (cond
   ((bound-and-true-p org-refile-keep) 'keep)
   ((eq orgx-refile-agent-original-action 'ask)
    (intern (completing-read
             "Original heading: "
             '("keep" "remove" "mark")
             nil t nil nil "keep")))
   (t orgx-refile-agent-original-action)))

(defun orgx-refile-agent--apply-action (action)
  "Apply ACTION (`keep', `remove', or `mark') to the heading at point."
  (pcase action
    ('remove (org-cut-subtree))
    ('mark (when (member orgx-refile-agent-mark-state org-todo-keywords-1)
             (org-todo orgx-refile-agent-mark-state)))))

(defun orgx-refile-agent--subtree-text ()
  "Return the subtree text at point without text properties."
  (org-back-to-heading t)
  (buffer-substring-no-properties
   (point) (save-excursion (org-end-of-subtree t) (point))))

(defun orgx-refile-agent--read-mode ()
  "Interactively read one of `orgx-refile-agent-modes' as a symbol."
  (let* ((choices '(("combine" . "Combine all headings into one capture buffer")
                    ("enqueue" . "Enqueue each heading separately to a shell")
                    ("new-shell" . "Create a new agent-shell per heading")))
         (completion-extra-properties
          (list :annotation-function
                (lambda (cand)
                  (when-let* ((desc (cdr (assoc cand choices))))
                    (format "  %s" desc))))))
    (intern (completing-read "Agent batch mode: " choices nil t nil nil "combine"))))

(defun orgx-refile-agent--read-target ()
  "Interactively read an `agent-shell' target entry `(NAME . BUFFER)'."
  (let* ((entries (orgx-refile-agent--entry-alist))
         (choice (completing-read "Agent target: " entries nil t)))
    (or (assoc choice entries)
        (user-error "Unknown agent target: %s" choice))))

(defun orgx-refile-agent--resolve-target (target)
  "Resolve TARGET (nil, buffer, or buffer name string) to a buffer or nil."
  (cond
   ((null target) nil)
   ((and (stringp target) (string-empty-p target)) nil)
   ((bufferp target)
    (unless (buffer-live-p target)
      (user-error "Target agent-shell buffer is no longer live"))
    target)
   ((stringp target)
    (or (get-buffer target)
        (user-error "Target agent-shell buffer %s not found" target)))
   (t (user-error "Invalid agent target: %S" target))))

(defun orgx-refile-agent--enqueue-text (text buffer)
  "Enqueue TEXT to `agent-shell' BUFFER, or unassigned queue when BUFFER is nil."
  (cond
   ((null buffer)
    (unless (fboundp 'agent-shell-queue-add-unassigned)
      (user-error "Agent-shell-queue is not available"))
    (agent-shell-queue-add-unassigned text))
   ((fboundp 'agent-shell-queue-add)
    (agent-shell-queue-add text buffer)
    (when (fboundp 'agent-shell-queue--send-next-for-buffer)
      (agent-shell-queue--send-next-for-buffer buffer)))
   ((fboundp 'agent-shell-queue-enqueue)
    (agent-shell-queue-enqueue text buffer))
   (t
    (user-error "Agent-shell-queue is not available"))))

(defun orgx-refile-agent--select-config ()
  "Resolve an `agent-shell' config once for a `new-shell' batch, or nil."
  (or (and (fboundp 'agent-shell--auto-preferred-config)
           (agent-shell--auto-preferred-config))
      (and (fboundp 'agent-shell-select-config)
           (agent-shell-select-config :prompt "Start new agent: "))))

(defun orgx-refile-agent--create-shell (&optional directory config)
  "Create and return a new `agent-shell' buffer in DIRECTORY using CONFIG."
  (let ((default-directory (or directory default-directory)))
    (cond
     ((fboundp 'agent-shell--new-shell)
      (agent-shell--new-shell :location default-directory
                              :config config
                              :no-display t))
     ((fboundp 'agent-shell-new-shell)
      (let ((res (agent-shell-new-shell)))
        (if (bufferp res)
            res
          (car (and (fboundp 'agent-shell-buffers) (agent-shell-buffers))))))
     (t (user-error "Agent-shell is not available")))))

(defun orgx-refile-agent--open-combined-capture (target entries)
  "Open one capture buffer for TARGET seeded with ENTRIES.
ENTRIES is a list of `(ORIGIN-BUFFER . TEXT)' in display order."
  (when entries
    (unless (fboundp 'agent-shell-queue--open-capture)
      (user-error "Agent-shell-queue is not available"))
    (let ((buf (orgx-refile-agent--resolve-target target))
          (origin (caar entries))
          (combined (mapconcat #'cdr entries "\n\n")))
      (agent-shell-queue--open-capture buf origin combined))))

(defun orgx-refile-agent--flush-pending-combine ()
  "Flush `orgx-refile-agent--pending-combine' into a single capture buffer."
  (let ((entries (nreverse orgx-refile-agent--pending-combine))
        (target orgx-refile-agent--pending-combine-target))
    (setq orgx-refile-agent--pending-combine nil
          orgx-refile-agent--pending-combine-target nil
          orgx-refile-agent--pending-combine-timer nil)
    (orgx-refile-agent--open-combined-capture target entries)))

(defun orgx-refile-agent-flush-batch-collector ()
  "Flush `orgx-refile-agent--batch-collector' if it holds combined items."
  (when (and (consp orgx-refile-agent--batch-collector)
             (cdr orgx-refile-agent--batch-collector))
    (let ((target (car orgx-refile-agent--batch-collector))
          (entries (nreverse (cdr orgx-refile-agent--batch-collector))))
      (setcdr orgx-refile-agent--batch-collector nil)
      (orgx-refile-agent--open-combined-capture target entries))))

(defun orgx-refile-agent--record-combine (target origin text)
  "Record `(ORIGIN . TEXT)' for TARGET in the active `combine' batch."
  (if (consp orgx-refile-agent--batch-collector)
      (progn
        (setcar orgx-refile-agent--batch-collector target)
        (push (cons origin text) (cdr orgx-refile-agent--batch-collector)))
    (setq orgx-refile-agent--pending-combine-target target)
    (push (cons origin text) orgx-refile-agent--pending-combine)
    (unless orgx-refile-agent--pending-combine-timer
      (setq orgx-refile-agent--pending-combine-timer
            (run-with-timer 0 nil #'orgx-refile-agent--flush-pending-combine)))))

(defun orgx-refile-agent-apply-step (mode &optional target action)
  "Apply batch MODE (`combine', `enqueue', or `new-shell') at point.
TARGET is a buffer or buffer name (nil for unassigned) for `combine' and
`enqueue'.  ACTION is `keep', `mark', or `remove' for the original heading."
  (let* ((origin (current-buffer))
         (text (orgx-refile-agent--subtree-text))
         (act (cond
               ((null action)
                (if (eq orgx-refile-agent-original-action 'ask)
                    'keep
                  orgx-refile-agent-original-action))
               ((eq action 'ask) (orgx-refile-agent--read-action))
               (t action))))
    (pcase mode
      ('combine
       (orgx-refile-agent--record-combine target origin text)
       (orgx-refile-agent--apply-action act))
      ('enqueue
       (orgx-refile-agent--enqueue-text
        text (orgx-refile-agent--resolve-target target))
       (orgx-refile-agent--apply-action act))
      ('new-shell
       (let ((cfg (or orgx-refile-agent--batch-config
                      (setq orgx-refile-agent--batch-config
                            (orgx-refile-agent--select-config))))
             (buf nil))
         (setq buf (orgx-refile-agent--create-shell default-directory cfg))
         (orgx-refile-agent--enqueue-text text buf)
         (orgx-refile-agent--apply-action act)))
      (_ (user-error "Unknown agent batch mode: %S" mode)))))

;;;###autoload
(defun orgx-refile-agent-send-batch (markers mode &optional target action config)
  "Refile MARKERS to `agent-shell' using batch MODE.
MODE is `combine' (one capture buffer), `enqueue' (queue each heading to
TARGET), or `new-shell' (create a shell per heading).  TARGET is a buffer,
buffer name, or nil for unassigned.  ACTION is `keep', `mark', or `remove'
\(defaults via `orgx-refile-agent-original-action').  CONFIG is an optional
`agent-shell' config for `new-shell'."
  (unless markers
    (user-error "No headings to refile"))
  (unless (memq mode orgx-refile-agent-modes)
    (user-error "Unknown agent batch mode: %S" mode))
  (let* ((act (or action (orgx-refile-agent--read-action)))
         (resolved-target (when (memq mode '(combine enqueue))
                            (orgx-refile-agent--resolve-target target)))
         (orgx-refile-agent--batch-config
          (when (eq mode 'new-shell)
            (or config (orgx-refile-agent--select-config))))
         (orgx-refile-agent--batch-collector
          (when (eq mode 'combine) (list resolved-target)))
         (processed 0))
    (dolist (m markers)
      (when (and (markerp m) (marker-buffer m) (buffer-live-p (marker-buffer m)))
        (org-with-point-at m
          (orgx-refile-agent-apply-step mode resolved-target act)
          (cl-incf processed))))
    (when (eq mode 'combine)
      (orgx-refile-agent-flush-batch-collector))
    processed))

;;;###autoload
(defun orgx-refile-agent-agenda-bulk (&optional mode)
  "Send marked agenda entries (or entry at point) to `agent-shell'.
Prompts for MODE (`combine', `enqueue', or `new-shell') when nil, target
session when applicable, and original-heading action."
  (interactive)
  (unless (derived-mode-p 'org-agenda-mode)
    (user-error "Must be called from an Org agenda buffer"))
  (let* ((markers (or (copy-sequence org-agenda-bulk-marked-entries)
                      (when-let* ((m (or (org-get-at-bol 'org-hd-marker)
                                         (org-get-at-bol 'org-marker))))
                        (list m))))
         (_ (unless markers
              (user-error "No agenda entries marked")))
         (chosen-mode (or mode (orgx-refile-agent--read-mode)))
         (target (when (memq chosen-mode '(combine enqueue))
                   (cdr (orgx-refile-agent--read-target))))
         (action (orgx-refile-agent--read-action))
         (count (orgx-refile-agent-send-batch markers chosen-mode target action)))
    (unless (eq action 'keep)
      (org-agenda-redo))
    (unless (bound-and-true-p org-agenda-persistent-marks)
      (org-agenda-bulk-unmark-all))
    (message "Sent %d entries (%s)" count chosen-mode)
    count))

(defun orgx-refile-agent-send (buffer)
  "Open a queue capture buffer for BUFFER seeded with the subtree at point.
BUFFER is an `agent-shell' buffer, or nil for the unassigned queue.  Then
apply `orgx-refile-agent-original-action' to the original heading."
  (unless (fboundp 'agent-shell-queue--open-capture)
    (user-error "Agent-shell-queue is not available"))
  (let* ((origin (current-buffer))
         (text (orgx-refile-agent--subtree-text))
         (action (orgx-refile-agent--read-action)))
    (agent-shell-queue--open-capture buffer origin text)
    (with-current-buffer origin
      (orgx-refile-agent--apply-action action))))

(defun orgx-refile-agent--ad-get-targets (targets)
  "Filter-return advice for `org-refile-get-targets': append agent TARGETS."
  (if (not orgx-refile-agent--active)
      targets
    (setq orgx-refile-agent--entries (orgx-refile-agent--entry-alist))
    (append targets
            (mapcar (lambda (e) (list (car e) orgx-refile-agent--file nil nil))
                    orgx-refile-agent--entries))))

(defun orgx-refile-agent--ad-get-location (location)
  "Filter-return advice for `org-refile-get-location'.
When LOCATION is an agent target, send the subtree and abort the refile."
  (if-let* (orgx-refile-agent--active
            ((equal (nth 1 location) orgx-refile-agent--file))
            (entry (orgx-refile-agent--lookup (car location))))
      (progn (if (markerp orgx-refile-agent--marker)
                 (org-with-point-at orgx-refile-agent--marker
                   (orgx-refile-agent-send (cdr entry)))
               (orgx-refile-agent-send (cdr entry)))
             (throw 'orgx-refile-agent-handled 'handled))
    location))

(defun orgx-refile-agent--call (fn)
  "Call FN; return `handled' if an agent target was chosen, else nil.
When handled, `org-refile-history' is restored so the agent entry doesn't
become the default for the next refile."
  (let ((saved org-refile-history))
    (when (eq (catch 'orgx-refile-agent-handled (funcall fn) nil) 'handled)
      (setq org-refile-history saved)
      'handled)))

(defun orgx-refile-agent--ad-refile (orig &optional arg default-buffer rfloc msg)
  "Around advice for `org-refile': offer agent targets when prompting.
ORIG is called with ARG, DEFAULT-BUFFER, RFLOC and MSG.  Targets are only
offered when the location is read interactively, and not for a jump or
with an active region (which may span several subtrees)."
  (let ((orgx-refile-agent--active (and (null rfloc)
                                        (not (equal arg '(4)))
                                        (not (org-region-active-p))))
        (orgx-refile-agent--marker nil))
    (orgx-refile-agent--call (lambda () (funcall orig arg default-buffer rfloc msg)))
    nil))

(defun orgx-refile-agent--ad-agenda-refile (orig &optional goto rfloc no-update)
  "Around advice for `org-agenda-refile': offer agent targets.
ORIG is called with GOTO, RFLOC and NO-UPDATE.  The agenda reads the refile
location itself, so the heading is found through its marker."
  (let ((orgx-refile-agent--active (and (null rfloc) (null goto)))
        (orgx-refile-agent--marker (org-get-at-bol 'org-hd-marker)))
    (when (and (orgx-refile-agent--call
                (lambda () (funcall orig goto rfloc no-update)))
               (not no-update))
      (org-agenda-redo))
    nil))

;;;###autoload
(defun orgx-refile-agent-enable ()
  "Offer `agent-shell' targets in `org-refile'."
  (advice-add 'org-refile :around #'orgx-refile-agent--ad-refile)
  (advice-add 'org-agenda-refile :around #'orgx-refile-agent--ad-agenda-refile)
  (advice-add 'org-refile-get-targets :filter-return #'orgx-refile-agent--ad-get-targets)
  (advice-add 'org-refile-get-location :filter-return #'orgx-refile-agent--ad-get-location))

;;;###autoload
(defun orgx-refile-agent-disable ()
  "Stop offering `agent-shell' targets in `org-refile'."
  (advice-remove 'org-refile #'orgx-refile-agent--ad-refile)
  (advice-remove 'org-agenda-refile #'orgx-refile-agent--ad-agenda-refile)
  (advice-remove 'org-refile-get-targets #'orgx-refile-agent--ad-get-targets)
  (advice-remove 'org-refile-get-location #'orgx-refile-agent--ad-get-location))

(provide 'orgx-refile-agent)
;;; orgx-refile-agent.el ends here
