;;; mailx-discover.el --- Guided discovery of classification rules -*- lexical-binding: t; -*-

;;; Commentary:
;; Teach mailx an initial ruleset from groups of unclassified messages.
;; Rules are previewed and saved individually; mail is never moved here.

;;; Code:

(require 'logx)

(require 'map)
(require 'seq)
(require 'subr-x)
(require 'mailx-review)

(defun mailx-discover--scope (message)
  "Return a conservative rule scope for MESSAGE, or nil without a sender."
  (cond
   ((and (stringp (map-elt message :list))
         (not (string-empty-p (map-elt message :list)))) 'list)
   ((mailx--sender-addresses (map-elt message :from)) 'address)))

(defun mailx-discover-groups (messages rules)
  "Group MESSAGES lacking a matching rule in RULES by list or exact sender.
Return (CONDITION . MESSAGES) groups, largest first.  Messages without a
list or sender are omitted; subject guesses would make poor initial rules."
  (sort
   (seq-group-by
    (lambda (message)
      (mailx-rule-match
       (mailx-classify-propose-rule message nil (mailx-discover--scope message))))
    (seq-filter (lambda (message)
                  (and (mailx-discover--scope message)
                       (not (mailx-classify-by-rules message rules))))
                messages))
   (lambda (left right) (> (length (cdr left)) (length (cdr right))))))

(defun mailx-discover--teach (root group)
  "Prompt for the classification of GROUP and offer to save a rule in ROOT."
  (let* ((sample (cadr group))
         (tier (mailx-views-read-tier))
         (folder (mailx-read-folder "Destination" root
                                   (or (map-elt sample :maildir) "/archive")))
         (entry (mailx-review--entry sample tier folder nil "discovery")))
    (mailx-bulk-check-folder folder)
    (mailx-review-promote-entry entry root (mailx-discover--scope sample))))

(defun mailx-discover--guide (root groups)
  "Guide classification of GROUPS under ROOT and return the number saved.
Finishing leaves previously confirmed rules saved.  C-g also preserves them."
  (let ((saved 0))
    (catch 'finished
      (seq-do
       (lambda (group)
         ;; A previous rule may already cover this group.
         (unless (mailx-classify-by-rules (cadr group) (mailx-rules-load root))
           (with-help-window "*mailx rule discovery*"
             (princ (format "Mail root: %s\n\n%d sampled messages match %S\n\n"
                            root (length (cdr group)) (car group)))
             (seq-do (lambda (message)
                       (princ (format "  %s\n" (or (map-elt message :subject) "(no subject)"))))
                     (seq-take (cdr group) 5))
             (princ "\nClassify this group to teach a rule, skip it, or finish.\n")
             (princ "Tiers: reply (needs response), read, cursory, bulk, junk.\n")
             (princ "Each rule gets a full-index match preview before saving.\n")
             (princ "Saved rules affect future classification; no mail is moved here.\n"))
           (pcase (completing-read "Rule discovery: " '("classify" "skip" "finish") nil t)
             ("finish" (throw 'finished saved))
             ("classify"
              (when (mailx-discover--teach root group)
                (setq saved (1+ saved)))))))
       groups))
    saved))

;;;###autoload
(defun mailx-discover-rules (&optional root query limit)
  "Discover rules from unclassified mail under ROOT, using QUERY and LIMIT.
Group by mailing list or exact sender, and prompt for tier and destination.
Every rule is previewed and confirmed before saving.  Skip groups or finish
at any time; C-g preserves rules already saved.  Existing rules are retained.
Afterward use `mailx-review' to preview classifications and stage an apply plan."
  (interactive
   (list nil (read-string "Discovery mu query: " mailx-unclassified-query)
         (read-number "Maximum messages to sample: " 200)))
  (setq root (or root (mailx-current-maildir)))
  (setq query (or query mailx-unclassified-query))
  (setq limit (or limit 200))
  (unless (and (integerp limit) (> limit 0))
    (user-error "Sample limit must be a positive integer"))
  (let* ((messages (mailx--mu-find root query limit))
         (groups (mailx-discover-groups messages (mailx-rules-load root)))
         (saved (mailx-discover--guide root groups)))
    (logx-info :cat 'mailx.discovery
               :msg (format "Discovery: saved %d rules from %d groups (%d sampled%s). Run mailx-review to preview and apply"
			    saved (length groups) (length messages)
			    (if (= (length messages) limit) "; sample limit reached, more may remain" "")))
    (when (and (> saved 0) (yes-or-no-p "Review classifications with the new rules now? "))
      (mailx-review root))
    saved))

(provide 'mailx-discover)
;;; mailx-discover.el ends here
