;;; mailx-review.el --- Review and edit proposed mail classifications -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (logx "0.2.0") (hitl "0.1.0") (annotated-completing-read "0.1.0"))
;; Keywords: mail, convenience
;; URL: https://github.com/tychoish/mailx

;; This file is not part of GNU Emacs.

;;; Commentary:
;; `mailx-review' classifies unclassified mail without changing any of it and
;; lists each proposal in a tabulated buffer.  Proposals can be edited,
;; accepted, skipped, or promoted to a persistent rule.  Nothing is moved from
;; this buffer: accepted entries become a `mailx' hitl-plan that a human
;; reviews and applies, which is where exclusive Maildir access is asserted.

;;; Code:

(require 'logx)

(require 'map)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'mailx)
(require 'mailx-classify)
(require 'mailx-rules)
(require 'mailx-bulk)
(require 'mailx-views)

(declare-function annotated-completing-read "annotated-completing-read")
(declare-function hitl-plan-id "hitl-plan" (plan))
(declare-function hitl-plan-get "hitl-plan" (id &optional directory domain))
(declare-function hitl-plan-review "hitl-plan-ui" (plan-or-id &optional display))
(declare-function mu4e-context-current "mu4e-context")
(declare-function mu4e-context-name "mu4e-context")

(defvar crm-separator)
(defvar mu4e-labels-list)

(defgroup mailx-review nil
  "Review buffer for proposed mail classifications."
  :group 'mailx
  :prefix "mailx-review-")

(defcustom mailx-review-limit 100
  "Maximum number of messages `mailx-review' classifies at once."
  :type 'integer
  :group 'mailx-review)

(defcustom mailx-review-newest-first t
  "When non-nil, `mailx-review' classifies newest messages first."
  :type 'boolean
  :group 'mailx-review)

(defvar-local mailx-review--root nil
  "Mail root whose proposals the current review buffer shows.")

(defvar-local mailx-review--notices nil
  "Load notices for the current review buffer, a list of (SHORT . LONG).
SHORT appears in the mode line, LONG is messaged once when loading.")

(defvar-local mailx-review--show-tier t
  "When non-nil, show the Tier column in the current review buffer.")

(defvar-local mailx-review--tier-filter nil
  "When non-nil, show only entries matching this tier or `untiered'.")

(defvar-local mailx-review--entries nil
  "Review entries, in display order.
Each entry is a plist with :message :tier :folder :tags :source :status.
:status is one of `pending', `accepted', `skipped' or `planned'.
A planned entry also has :plan, the id of the hitl plan holding it.")

;;; Entries

(defun mailx-review--entry (message tier folder tags source)
  "Return a pending review entry for MESSAGE and its proposal.
TIER, FOLDER and TAGS are the proposed classification; SOURCE says where
the proposal came from."
  (list :message message :tier tier :folder folder :tags tags
        :source source :status 'pending))

(defun mailx-review--result-entry (result)
  "Return a review entry for a `mailx-classify-batch' RESULT."
  (let ((rule (map-elt (map-elt result :classification) :rule)))
    (mailx-review--entry (map-elt result :message)
                         (map-elt result :tier)
                         (map-elt result :folder)
                         (map-elt result :tags)
                         (cond
                          (rule (format "rule:%s" (mailx-rule-id rule)))
                          (t "heuristic")))))

(defun mailx-review--unresolved-entry (message)
  "Return an empty-proposal entry for MESSAGE, which no stage classified."
  (mailx-review--entry message nil (map-elt message :maildir) nil "none"))

(defun mailx-review--entry-id (entry)
  "Return the identifier of ENTRY, its message path."
  (map-elt (map-elt entry :message) :path))

(defun mailx-review--entry-at-point ()
  "Return the entry on the current line."
  (or (when-let* ((id (tabulated-list-get-id)))
        (seq-find (lambda (entry) (equal (mailx-review--entry-id entry) id))
                  mailx-review--entries))
      (user-error "No message on this line")))

(defun mailx-review--targets ()
  "Return the entries in the active region, else the one at point."
  (cond
   ((use-region-p)
    (let ((end (region-end))
          (ids nil))
      (save-excursion
        (goto-char (region-beginning))
        (while (and (< (point) end) (not (eobp)))
          (when-let* ((id (tabulated-list-get-id)))
            (push id ids))
          (forward-line 1)))
      (or (seq-filter (lambda (entry) (member (mailx-review--entry-id entry) ids))
                      mailx-review--entries)
          (user-error "No messages in region"))))
   (t (list (mailx-review--entry-at-point)))))

;;; Display

(defun mailx-review--table-format ()
  "Return `tabulated-list-format' for the current review buffer."
  (vconcat
   (delq nil
         (list '("State" 8 t)
               (when mailx-review--show-tier '("Tier" 8 t))
               '("Folder" 18 t)
               '("Tags" 16 nil)
               '("Source" 14 t)
               '("From" 26 t)
               '("Subject" 0 t)))))

(defun mailx-review--tier-column-visible-p ()
  "Return non-nil when the Tier column is shown in this review buffer."
  mailx-review--show-tier)

(defun mailx-review-toggle-tier-column ()
  "Toggle visibility of the Tier column in the current review buffer."
  (interactive)
  (setq mailx-review--show-tier (not mailx-review--show-tier))
  (setq tabulated-list-format (mailx-review--table-format))
  (tabulated-list-init-header)
  (mailx-review--render))

(defun mailx-review--visible-entries ()
  "Return review entries matching `mailx-review--tier-filter'."
  (cond
   ((null mailx-review--tier-filter) mailx-review--entries)
   ((eq mailx-review--tier-filter 'untiered)
    (seq-filter (lambda (entry) (null (map-elt entry :tier)))
                mailx-review--entries))
   (t
    (seq-filter (lambda (entry) (eq (map-elt entry :tier) mailx-review--tier-filter))
                mailx-review--entries))))

(defun mailx-review--row (entry)
  "Return the `tabulated-list-entries' row for ENTRY."
  (let ((message (map-elt entry :message))
        (tier (map-elt entry :tier)))
    (list (mailx-review--entry-id entry)
          (vconcat
           (delq nil
                 (list (symbol-name (map-elt entry :status))
                       (when mailx-review--show-tier
                         (if tier (symbol-name tier) "-"))
                       (or (map-elt entry :folder) "-")
                       (string-join (map-elt entry :tags) ",")
                       (map-elt entry :source)
                       (or (car (mailx--sender-addresses (map-elt message :from))) "")
                       (or (map-elt message :subject) "")))))))

(defun mailx-review--render ()
  "Redraw the review table, keeping point."
  (setq tabulated-list-entries
        (seq-map #'mailx-review--row (mailx-review--visible-entries)))
  (tabulated-list-print t))

(defconst mailx-review--stale-hint
  "run `mu4e-update-index' and press g to reload"
  "What to do when the mu index lists files that no longer exist.")

(defun mailx-review--load ()
  "Classify unclassified mail without changing it and fill the buffer.
Messages whose file is gone (the mu index is stale) are dropped and counted."
  (let* ((result (mailx-classify-batch
                  mailx-review--root
                  (list :dry-run t
                        :limit mailx-review-limit
                        :newest-first mailx-review-newest-first)))
         (stale 0)
         (live (lambda (message)
                 (or (file-exists-p (map-elt message :path))
                     (progn (setq stale (1+ stale)) nil)))))
    (setq mailx-review--entries
          (append (seq-map #'mailx-review--result-entry
                           (seq-filter (lambda (res) (funcall live (map-elt res :message)))
                                       (map-elt result :results)))
                  (seq-map #'mailx-review--unresolved-entry
                           (seq-filter live (map-elt result :unresolved)))))
    (mailx-review--render)
    (let ((correspondents (map-elt result :correspondents)))
      (setq mailx-review--notices
            (delq nil
                  (list
                   (cond
                    ((eq correspondents 'skipped-no-sent-query)
                     (cons "no sent query"
                           "mailx-sent-query is unset, so known correspondents are not detected and nothing is proposed as reply; set it to a mu query matching mail you sent"))
                    ((eq (car-safe correspondents) 'error)
                     (cons "correspondents failed"
                           (format "Refreshing correspondents failed: %s" (cdr correspondents)))))
                   (when (> stale 0)
                     (cons (format "%d stale" stale)
                           (format "Dropped %d messages whose files no longer exist; %s"
                                   stale mailx-review--stale-hint)))
                   (when (map-elt result :truncated)
                     (cons (format "%s %d"
                                   (if mailx-review-newest-first "newest" "first")
                                   (length mailx-review--entries))
                           (format "Showing the %s %d messages and more may remain; raise `mailx-review-limit' or press g after applying"
                                   (if mailx-review-newest-first "newest" "first")
                                   (length mailx-review--entries))))))))
    (setq mode-line-process
          (when mailx-review--notices
            (format " [%s]" (string-join (seq-map #'car mailx-review--notices) "; "))))
    (force-mode-line-update)
    (when mailx-review--notices
      (logx-warn :cat 'mailx.review
		 :msg (format "mailx: %s" (string-join (seq-map #'cdr mailx-review--notices) "; ")) :root mailx-review--root :notices mailx-review--notices))
    result))

(defun mailx-review--revert (&optional _ignore-auto _noconfirm)
  "Reclassify, asking first when that would discard review decisions."
  (when (and (seq-some (lambda (entry) (not (eq (map-elt entry :status) 'pending)))
                       mailx-review--entries)
             (not (yes-or-no-p "Discard accept/skip decisions and reclassify? ")))
    (user-error "Reclassification cancelled"))
  (mailx-review--load))

;;; Editing

(defun mailx-review--check-editable (entries)
  "Signal a `user-error' if any of ENTRIES is already in a plan."
  (when (seq-some (lambda (entry) (eq (map-elt entry :status) 'planned)) entries)
    (user-error "Entry is already in a plan")))

(defun mailx-review-edit (entries prop value)
  "Set PROP of ENTRIES to VALUE after validating it.
PROP is :tier, :folder or :tags.  An edited accepted entry returns to
pending so every accepted entry matches what was reviewed."
  (mailx-review--check-editable entries)
  (pcase prop
    (:folder (mailx-bulk-check-folder value))
    (:tier (unless (or (null value) (memq value mailx-attention-tiers))
             (user-error "Unknown attention tier: %S" value)))
    (:tags (mailx--validated-classification
            (list :tier (car mailx-attention-tiers) :tags value)))
    (_ (error "Cannot edit %S" prop)))
  (seq-do (lambda (entry)
            (map-put! entry prop value)
            (when (eq (map-elt entry :status) 'accepted)
              (map-put! entry :status 'pending)))
          entries)
  entries)

(defun mailx-review-set-tier ()
  "Set the proposed tier of the entry at point, or of the entries in the region."
  (interactive)
  (mailx-review-edit (mailx-review--targets) :tier (mailx-views-read-tier))
  (mailx-review--render))

(defun mailx-review-set-folder ()
  "Set the proposed folder of the entry at point, or of the entries in the region."
  (interactive)
  (let* ((entries (mailx-review--targets))
         (extra (delq nil (seq-map (lambda (entry) (map-elt entry :folder))
                                   mailx-review--entries)))
         (folder (mailx-read-folder "Folder" mailx-review--root
                                    (map-elt (car entries) :folder) extra)))
    (mailx-review-edit entries :folder folder)
    (mailx-review--render)))

(defun mailx-review--tag-candidates ()
  "Return known tag strings for completion in the review buffer."
  (let ((tags (append '("retain" "receipt" "unsubscribed")
                      (when (boundp 'mu4e-labels-list)
                        (copy-sequence mu4e-labels-list))
                      (seq-mapcat (lambda (entry) (copy-sequence (map-elt entry :tags)))
                                  mailx-review--entries))))
    (when mailx-review--root
      (condition-case nil
          (seq-do (lambda (rule)
                    (setq tags (append (mailx-rule-tags rule) tags)))
                  (mailx-rules-load mailx-review--root))
        (error nil)))
    (sort (delete-dups (seq-filter #'stringp tags)) #'string-lessp)))

(defun mailx-review-set-tags ()
  "Set the proposed tags of the entry at point, or of the entries in the region."
  (interactive)
  (let* ((entries (mailx-review--targets))
         (crm-separator "[ ,]+")
         (current (string-join (map-elt (car entries) :tags) ","))
         (tags (completing-read-multiple
                "Tags (comma or space separated): "
                (mailx-review--tag-candidates)
                nil nil current)))
    (mailx-review-edit entries :tags tags)
    (mailx-review--render)))

;;; Accepting

(defconst mailx-review--outcomes
  '(("accepted" . "Accept proposal for HITL plan")
    ("skipped" . "Skip without planning")
    ("pending" . "Reset to pending review"))
  "Review outcomes offered by `mailx-review-set-outcome'.")

(defun mailx-review-mark (entries status)
  "Set the review STATUS of ENTRIES to `accepted', `skipped', or `pending'.
Accepting requires every entry to have both a tier and a folder."
  (mailx-review--check-editable entries)
  (unless (memq status '(accepted skipped pending))
    (user-error "Unknown review outcome: %S" status))
  (when (and (eq status 'accepted)
             (seq-some (lambda (entry)
                         (not (and (map-elt entry :tier) (map-elt entry :folder))))
                       entries))
    (user-error "Set a tier and folder before accepting"))
  (seq-do (lambda (entry) (map-put! entry :status status)) entries)
  entries)

(defun mailx-review-set-outcome ()
  "Choose a review outcome for the entry at point or entries in the region."
  (interactive)
  (let ((choice (annotated-completing-read
                 mailx-review--outcomes
                 :prompt "Review outcome: " :require-match t)))
    (mailx-review-mark (mailx-review--targets) (intern choice))
    (mailx-review--render)
    (forward-line 1)))

(defun mailx-review-unmark ()
  "Reset the entry at point, or entries in the region, to `pending'."
  (interactive)
  (mailx-review-mark (mailx-review--targets) 'pending)
  (mailx-review--render)
  (forward-line 1))

(defun mailx-review-accept ()
  "Accept the proposal at point, or in the region, and move on."
  (interactive)
  (mailx-review-mark (mailx-review--targets) 'accepted)
  (mailx-review--render)
  (forward-line 1))

(defun mailx-review-skip ()
  "Skip the entry at point, or in the region, and move on."
  (interactive)
  (mailx-review-mark (mailx-review--targets) 'skipped)
  (mailx-review--render)
  (forward-line 1))

(defun mailx-review-accept-all ()
  "Accept every pending entry that already has a complete proposal."
  (interactive)
  (let ((ready (seq-filter (lambda (entry)
                             (and (eq (map-elt entry :status) 'pending)
                                  (map-elt entry :tier)
                                  (map-elt entry :folder)))
                           mailx-review--entries)))
    (unless ready
      (user-error "No pending entries have a complete proposal"))
    (mailx-review-mark ready 'accepted)
    (mailx-review--render)
    (logx-info :cat 'mailx.review
               :msg (format "Accepted %d entries" (length ready)))))

;;; Applying and promoting

(defun mailx-review--target (entry root)
  "Return the hitl target for ENTRY under ROOT."
  (let ((message (map-elt entry :message)))
    (unless (map-elt message :message-id)
      (user-error "Message has no Message-ID: %s" (or (map-elt message :subject) "")))
    (list :root root
          :context (when (fboundp 'mu4e-context-current)
                     (when-let* ((context (mu4e-context-current)))
                       (mu4e-context-name context)))
          :message-id (map-elt message :message-id)
          :subject (map-elt message :subject)
          :path (map-elt message :path))))

(defun mailx-review-create-plan (entries root)
  "Create a hitl plan applying the classification of each of ENTRIES under ROOT.
Entries sharing a tier, folder and tags share one `classify' operation."
  (let ((groups (seq-group-by (lambda (entry)
                                (list (map-elt entry :tier)
                                      (map-elt entry :tags)
                                      (map-elt entry :folder)))
                              entries)))
    (mailx-bulk-ensure-domain)
    (let ((plan (hitl-plan-create :domain 'mailx :description "mailx-review")))
      (seq-do (lambda (group)
                (hitl-plan-add-op plan
                                  (cons 'classify (car group))
                                  (seq-map (lambda (entry) (mailx-review--target entry root))
                                           (cdr group))))
              groups)
      plan)))

(defun mailx-review-apply ()
  "Turn the accepted entries into a hitl plan and open it for review."
  (interactive)
  (let ((accepted (seq-filter (lambda (entry) (eq (map-elt entry :status) 'accepted))
                              mailx-review--entries)))
    (unless accepted
      (user-error "No accepted entries; press a to accept proposals, or o on a planned row to reopen its plan"))
    (let* ((plan (mailx-review-create-plan accepted mailx-review--root))
           (id (hitl-plan-id plan)))
      (seq-do (lambda (entry)
                (map-put! entry :status 'planned)
                (map-put! entry :plan id))
              accepted)
      (mailx-review--render)
      (logx-info :cat 'mailx.review
		 :msg (format "Plan %s created with %d entries; press o to reopen it%s"
			      id (length accepted)
			      (if (mailx-bulk--mu4e-active-p mailx-review--root)
				  ""
				(format "; applying moves files directly, afterwards %s"
					mailx-review--stale-hint))) :root mailx-review--root :plan-id id :count (length accepted))
      (hitl-plan-review plan))))

(defun mailx-review-reopen-plan ()
  "Reopen the hitl plan of the planned entry at point for review."
  (interactive)
  (let ((id (map-elt (mailx-review--entry-at-point) :plan)))
    (unless id
      (user-error "Entry is not in a plan"))
    (hitl-plan-review (or (hitl-plan-get id nil 'mailx)
                          (user-error "Plan %s no longer exists" id)))))

(defun mailx-review-promote-entry (entry root &optional scope)
  "Offer to save a rule reproducing ENTRY's proposal under ROOT.
SCOPE is passed to `mailx-classify-propose-rule'.  Return the saved rule,
or nil when declined.  The confirmation shows how many messages the rule
would catch and names an existing rule that already matches this message,
since the first matching rule wins and the new one is appended last."
  (unless (map-elt entry :tier)
    (user-error "Set a tier before promoting to a rule"))
  (let* ((rule (mailx-classify-propose-rule
                (map-elt entry :message)
                (list :tier (map-elt entry :tier)
                      :folder (map-elt entry :folder)
                      :tags (map-elt entry :tags))
                scope))
         (existing (condition-case err
                       (mailx-rules-check-addition root rule)
                     (error (user-error "Cannot save rule %s: %s" (mailx-rule-id rule)
                                        (error-message-string err)))))
         (shadow (mailx-classify-by-rules (map-elt entry :message) existing)))
    (let ((preview (mailx-test-rule root rule)))
      (when (yes-or-no-p
             (format "Rule %s: match %S -> %s, %s; matches %d messages%s%s; append and save? "
                     (mailx-rule-id rule)
                     (mailx-rule-match rule) (mailx-rule-tier rule) (mailx-rule-folder rule)
                     (map-elt preview :count)
                     (if-let* ((subjects (map-elt preview :subjects)))
                         (format " (example subjects of matching messages: %s)" (string-join subjects "; "))
                       "")
                     (if shadow
                         (format "; shadowed by rule %s for this message: it wins first (%s, %s); appending will not override it"
                                 (mailx-rule-id shadow) (mailx-rule-tier shadow) (mailx-rule-folder shadow))
                       "")))
        (mailx-rules-add root rule)
        rule))))

(defun mailx-review-promote (&optional scope)
  "Save a rule reproducing the proposal at point.
The rule matches the message's list, else its sender or recipient address
\(see `mailx-classify-propose-rule').  With a prefix argument, choose
SCOPE: address, domain, list or to."
  (interactive
   (list (when current-prefix-arg
           (intern (completing-read "Rule scope: " '("address" "domain" "list" "to") nil t)))))
  (when-let* ((rule (mailx-review-promote-entry (mailx-review--entry-at-point)
                                                mailx-review--root scope)))
    (logx-info :cat 'mailx.review
               :msg (format "Saved mailx rule %s; press g to reclassify the other entries"
			    (mailx-rule-id rule)) :root mailx-review--root :rule-id (mailx-rule-id rule))))

(defun mailx-review-view ()
  "Show the raw message file at point."
  (interactive)
  (let ((path (mailx-review--entry-id (mailx-review--entry-at-point))))
    (unless (file-exists-p path)
      (user-error "File is gone and the mu index may be stale; %s" mailx-review--stale-hint))
    (view-file-other-window path)))

(defun mailx-review-promote-choose-scope ()
  "Save a rule reproducing the entry at point, choosing the match scope."
  (interactive)
  (let ((current-prefix-arg '(4)))
    (call-interactively #'mailx-review-promote)))

(defun mailx-review-set-limit (limit)
  "Set `mailx-review-limit' to LIMIT and reclassify the review buffer."
  (interactive (list (read-number "Review batch limit: " mailx-review-limit)))
  (unless (and (integerp limit) (> limit 0))
    (user-error "Review limit must be a positive integer"))
  (setq mailx-review-limit limit)
  (mailx-review--revert))

(defun mailx-review-toggle-newest-first ()
  "Toggle newest-first ordering and reclassify the review buffer."
  (interactive)
  (setq mailx-review-newest-first (not mailx-review-newest-first))
  (mailx-review--revert))

(defun mailx-review-filter-tier (&optional tier)
  "Filter displayed review entries to TIER, `untiered', or nil for all."
  (interactive
   (list (let* ((choices (append '(("all" . "Show all entries")
                                   ("untiered" . "Show entries without a tier"))
                                 (seq-map (lambda (item)
                                            (cons (symbol-name (car item)) (nth 1 item)))
                                          mailx-views--tiers)))
                (picked (annotated-completing-read
                         choices :prompt "Filter by tier: " :require-match t)))
           (unless (equal picked "all")
             (intern picked)))))
  (setq mailx-review--tier-filter tier)
  (mailx-review--render))

;;;###autoload
(transient-define-prefix mailx-review-menu ()
  "Transient menu for options and keybindings in `mailx-review-mode'."
  :info-manual "(mailx)Review Buffer"
  [["Decisions"
    ("a" "Accept" mailx-review-accept)
    ("s" "Skip" mailx-review-skip)
    ("u" "Reset to pending" mailx-review-unmark)
    ("d" "Choose outcome..." mailx-review-set-outcome)
    ("*" "Accept all ready" mailx-review-accept-all)]
   ["Edit Proposal"
    ("t" "Set tier..." mailx-review-set-tier)
    ("f" "Set folder..." mailx-review-set-folder)
    ("l" "Set tags..." mailx-review-set-tags)
    ("0" "Cycle tier" mailx-cycle-tier)]
   ["Quick Tier Toggle"
    ("1" "reply" mailx-toggle-tier-reply)
    ("2" "read" mailx-toggle-tier-read)
    ("3" "cursory" mailx-toggle-tier-cursory)
    ("4" "bulk" mailx-toggle-tier-bulk)
    ("5" "junk" mailx-toggle-tier-junk)]]
  [["Plan & Rules"
    ("x" "Apply accepted (plan)" mailx-review-apply)
    ("o" "Reopen plan" mailx-review-reopen-plan)
    ("c" "Promote to rule" mailx-review-promote)
    ("i" "Discover initial rules..." mailx-discover-rules)
    ("p s" "Promote (choose scope)..." mailx-review-promote-choose-scope)
    ("r f" "Open rules file" mailx-rules-find-file)
    ("r v" "Browse saved rules" mailx-rules-list)]
   ["View & Options"
    ("v" "View raw message" mailx-review-view)
    ("w t" mailx-views-toggle-tier-display
     :transient t
     :description (lambda ()
                    (format "Tier column [%s]"
                            (if (mailx-views-tier-display-visible-p) "ON" "OFF"))))
    ("w f" mailx-review-filter-tier
     :transient t
     :description (lambda ()
                    (format "Filter tier [%s]"
                            (or mailx-review--tier-filter "all"))))
    ("w s" mailx-review-toggle-newest-first
     :transient t
     :description (lambda ()
                    (format "Order [%s]"
                            (if mailx-review-newest-first "newest" "oldest"))))
    ("w n" mailx-review-set-limit
     :transient t
     :description (lambda () (format "Limit [%d]" mailx-review-limit)))]
   ["Help & Refresh"
    ("g" "Reclassify / refresh" revert-buffer)
    ("h" "Mode help" describe-mode)
    ("q" "Quit" quit-window)]])

;;; Mode

(defvar-keymap mailx-review-mode-map
  :doc "Keymap for `mailx-review-mode'."
  :parent tabulated-list-mode-map
  "n" #'next-line
  "p" #'previous-line
  "a" #'mailx-review-accept
  "s" #'mailx-review-skip
  "u" #'mailx-review-unmark
  "d" #'mailx-review-set-outcome
  "*" #'mailx-review-accept-all
  "t" #'mailx-review-set-tier
  "f" #'mailx-review-set-folder
  "l" #'mailx-review-set-tags
  "i" #'mailx-discover-rules
  "r v" #'mailx-rules-list
  "r f" #'mailx-rules-find-file
  "c" #'mailx-review-promote
  "x" #'mailx-review-apply
  "o" #'mailx-review-reopen-plan
  "v" #'mailx-review-view
  "m" #'mailx-review-menu
  "?" #'mailx-review-menu)

(define-derived-mode mailx-review-mode tabulated-list-mode "Mailx-Review"
  "Major mode for reviewing proposed mail classifications.
Nothing is moved from this buffer; accepted entries become a hitl plan.

\\{mailx-review-mode-map}"
  (setq tabulated-list-format (mailx-review--table-format))
  (setq tabulated-list-padding 1)
  (tabulated-list-init-header)
  (setq-local revert-buffer-function #'mailx-review--revert))

;;;###autoload
(defun mailx-review (&optional root)
  "Review proposed classifications for unclassified mail under ROOT.
ROOT defaults to the active maildir.  No message is changed."
  (interactive)
  (let* ((root (file-name-as-directory (expand-file-name (or root (mailx-current-maildir)))))
         (buffer (get-buffer-create (format "*mailx-review: %s*" (abbreviate-file-name root)))))
    (with-current-buffer buffer
      (mailx-review-mode)
      (setq mailx-review--root root)
      (mailx-review--load))
    (pop-to-buffer buffer)))

(provide 'mailx-review)
;;; mailx-review.el ends here
