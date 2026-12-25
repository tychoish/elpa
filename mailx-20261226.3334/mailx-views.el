;;; mailx-views.el --- Attention-oriented mu4e views -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (logx "0.2.0") (annotated-completing-read "0.1.0"))
;; Keywords: mail, convenience
;; URL: https://github.com/tychoish/mailx

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Configurable attention bookmarks and a tier column for mu4e.
;; Call `mailx-views-setup' after mu4e has loaded.

;;; Code:

(require 'logx)

(require 'seq)
(require 'subr-x)
(require 'mailx-server)
(require 'mailx-classify)

(declare-function annotated-completing-read "annotated-completing-read")
(declare-function mailx-review--targets "mailx-review" ())
(declare-function mailx-review-edit "mailx-review" (entries prop value))
(declare-function mailx-review--render "mailx-review" ())
(declare-function mailx-review-toggle-tier-column "mailx-review" ())
(declare-function mailx-review--tier-column-visible-p "mailx-review" ())
(declare-function mu4e-message-at-point "mu4e-message" (&optional no-error))
(declare-function mu4e-message-field "mu4e-message")
(declare-function mu4e-running-p "mu4e-server" ())
(declare-function mu4e--server-add "mu4e-server" (path))
(declare-function mu4e-search "mu4e-search")
(declare-function mu4e-search-rerun "mu4e-search" ())
(declare-function mu4e-view-refresh "mu4e-view" ())

(defvar mu4e-bookmarks)
(defvar mu4e-header-info-custom)
(defvar mu4e-headers-fields)
(defvar mu4e-view-fields)
(defvar mu4e-headers-custom-markers)
(defvar mu4e--view-message)

(defgroup mailx-views nil
  "Attention-oriented mail views."
  :group 'mail)

(defconst mailx-views--tiers
  '((reply "Needs reply" ?1) (read "Should read" ?2)
    (cursory "Cursory review" ?3) (bulk "Bulk" ?4) (junk "Junk" ?5))
  "Tier symbols, display names and bookmark keys.")

(defcustom mailx-views-records-query "tag:retain OR tag:receipt"
  "Query for saved receipts and records."
  :type 'string :group 'mailx-views)

(defcustom mailx-views-extra-bookmarks nil
  "Additional mu4e bookmarks appended after the built-in attention bookmarks.
Each element is a bookmark plist with `:name', `:query' and `:key'."
  :type '(repeat plist) :group 'mailx-views)

(defun mailx-views-tier-query (tier)
  "Return a mu query for attention TIER."
  (unless (assq tier mailx-views--tiers)
    (user-error "Unknown attention tier: %s" tier))
  (format "tag:\"tier:%s\"" tier))

(defun mailx-views-bookmarks ()
  "Return the attention bookmarks for the current configuration."
  (append
   (list (list :name "Unclassified" :query mailx-unclassified-query :key ?u))
   (seq-map (lambda (tier)
              (list :name (nth 1 tier) :query (mailx-views-tier-query (car tier))
                    :key (nth 2 tier)))
            mailx-views--tiers)
   (list (list :name "Receipts and records" :query mailx-views-records-query :key ?r)
         (list :name "Today" :query "date:today..now" :key ?t)
         (list :name "Last 7 days" :query "date:7d..now" :key ?w))
   mailx-views-extra-bookmarks))

(defun mailx-views--tier (message)
  "Return the recognized attention tier in MESSAGE, or nil."
  (let ((tags (mu4e-message-field message :tags)))
    (seq-find (lambda (tier) (member (format "tier:%s" tier) tags))
              (seq-map #'car mailx-views--tiers))))

(defun mailx-views--tier-column (message)
  "Return the display badge for MESSAGE."
  (if-let* ((tier (mailx-views--tier message)))
      (capitalize (symbol-name tier))
    ""))

(defun mailx-views--matches-tier-p (message tier)
  "Return non-nil when MESSAGE has attention TIER."
  (eq (mailx-views--tier message) tier))

(defun mailx-views-read-tier (&optional allow-clear)
  "Read an attention tier with descriptions.
When ALLOW-CLEAR is non-nil, allow choosing \"none\" and return nil."
  (let* ((tiers (seq-map (lambda (tier)
                           (cons (symbol-name (car tier)) (nth 1 tier)))
                         mailx-views--tiers))
         (table (if allow-clear
                    (append tiers '(("none" . "Clear attention tier")))
                  tiers))
         (choice (annotated-completing-read
                  table :prompt "Attention tier: " :require-match t)))
    (unless (equal choice "none")
      (intern choice))))

(defun mailx-views--unread-count (tier)
  "Count unread messages for TIER in the active database, or return nil."
  (when-let* ((home (mailx-server-current-home)))
    (let ((stderr-file (make-temp-file "mailx-mu-stderr-")))
      (unwind-protect
          (condition-case nil
              (with-temp-buffer
                (let ((status (process-file "mu" nil (list t stderr-file) nil
                                            "find" (concat "--muhome=" home)
                                            "--fields=i" "--nocolor"
                                            (format "flag:unread AND %s"
                                                    (mailx-views-tier-query tier)))))
                  (cond
                   ((zerop status) (count-lines (point-min) (point-max)))
                   ((= status 2)
                    (let ((output (buffer-string)))
                      (with-temp-buffer
                        (insert-file-contents stderr-file)
                        (when (string-match-p
                               "no match\\(es\\|ing messages\\)"
                               (concat output "\n" (buffer-string)))
                          0)))))))
            (file-error nil))
        (delete-file stderr-file)))))

;;;###autoload
(defun mailx-jump-to-tier ()
  "Select an attention tier and search it in the current mu4e database."
  (interactive)
  (let* ((table (seq-map (lambda (tier)
                           (let ((count (mailx-views--unread-count (car tier))))
                             (cons (symbol-name (car tier))
                                   (format "%s; %s unread" (nth 1 tier)
                                           (if count count "count unavailable")))))
                         mailx-views--tiers))
         (choice (annotated-completing-read table :prompt "Attention tier: "
                                            :require-match t :or-nil t)))
    (when choice
      (mu4e-search (mailx-views-tier-query (intern choice))))))

;;;###autoload
(defun mailx-jump-unclassified ()
  "Search unclassified messages in the current mu4e database."
  (interactive)
  (mu4e-search mailx-unclassified-query))

(defun mailx-views--current-tier ()
  "Return the attention tier of the message or review entry at point."
  (cond
   ((derived-mode-p 'mailx-review-mode)
    (when-let* ((targets (ignore-errors (mailx-review--targets))))
      (map-elt (car targets) :tier)))
   ((fboundp 'mu4e-message-at-point)
    (when-let* ((msg (mu4e-message-at-point t)))
      (mailx-views--tier msg)))))

;;;###autoload
(defun mailx-set-tier (tier &optional msg)
  "Set the attention TIER of MSG or the entry at point.
Works in `mailx-review-mode', `mu4e-headers-mode', and `mu4e-view-mode'.
TIER may be nil to clear the tier."
  (interactive (list (mailx-views-read-tier t)))
  (cond
   ((and (null msg) (derived-mode-p 'mailx-review-mode))
    (mailx-review-edit (mailx-review--targets) :tier tier)
    (mailx-review--render))
   (t
    (let* ((target (or msg
                       (and (fboundp 'mu4e-message-at-point) (mu4e-message-at-point))
                       (user-error "No message at point")))
           (path (mu4e-message-field target :path)))
      (unless (and (stringp path) (file-exists-p path))
        (user-error "Message file is missing on disk"))
      (mailx-stamp-in-place path tier)
      (when (and (fboundp 'mu4e-running-p) (mu4e-running-p)
                 (fboundp 'mu4e--server-add))
        (mu4e--server-add path)))))
  (logx-info :cat 'mailx.views
             :msg (format "%s" (if tier (format "Tier set to %s" tier) "Tier cleared"))))

;;;###autoload
(defun mailx-toggle-tier (tier &optional msg)
  "Toggle attention TIER on MSG or the entry at point.
If the target already has TIER, clear it; otherwise set it to TIER."
  (interactive (list (mailx-views-read-tier)))
  (let* ((current (if msg (mailx-views--tier msg) (mailx-views--current-tier)))
         (next (if (eq current tier) nil tier)))
    (mailx-set-tier next msg)))

;;;###autoload
(defun mailx-cycle-tier (&optional msg)
  "Cycle through attention tiers on MSG or the entry at point."
  (interactive)
  (let* ((ring (append (seq-map #'car mailx-views--tiers) (list nil)))
         (current (if msg (mailx-views--tier msg) (mailx-views--current-tier)))
         (tail (cdr (memq current ring)))
         (next (if tail (car tail) (car ring))))
    (mailx-set-tier next msg)))

(defmacro mailx-views--define-tier-toggler (tier)
  "Define interactive `mailx-toggle-tier-TIER' command for TIER."
  (let ((fn (intern (format "mailx-toggle-tier-%s" tier))))
    `(defun ,fn ()
       ,(format "Toggle the `%s' attention tier on the message at point." tier)
       (interactive)
       (mailx-toggle-tier ',tier))))

(mailx-views--define-tier-toggler reply)
(mailx-views--define-tier-toggler read)
(mailx-views--define-tier-toggler cursory)
(mailx-views--define-tier-toggler bulk)
(mailx-views--define-tier-toggler junk)

(defun mailx-views-tier-display-visible-p ()
  "Return non-nil when the attention tier is visible in the current view."
  (cond
   ((derived-mode-p 'mailx-review-mode)
    (and (fboundp 'mailx-review--tier-column-visible-p)
         (mailx-review--tier-column-visible-p)))
   ((derived-mode-p 'mu4e-view-mode)
    (and (boundp 'mu4e-view-fields)
         (memq :mailx-tier mu4e-view-fields)))
   (t
    (and (boundp 'mu4e-headers-fields)
         (assq :mailx-tier mu4e-headers-fields)))))

;;;###autoload
(defun mailx-views-toggle-tier-display ()
  "Toggle visibility of the attention tier in the current view.
Supports `mailx-review-mode', `mu4e-headers-mode', and `mu4e-view-mode'."
  (interactive)
  (cond
   ((derived-mode-p 'mailx-review-mode)
    (mailx-review-toggle-tier-column))
   ((derived-mode-p 'mu4e-view-mode)
    (when (boundp 'mu4e-view-fields)
      (setq mu4e-view-fields
            (if (memq :mailx-tier mu4e-view-fields)
                (delq :mailx-tier mu4e-view-fields)
              (cons :mailx-tier mu4e-view-fields))))
    (when (and (bound-and-true-p mu4e--view-message)
               (fboundp 'mu4e-view-refresh))
      (mu4e-view-refresh)))
   (t
    (when (boundp 'mu4e-headers-fields)
      (setq mu4e-headers-fields
            (if (assq :mailx-tier mu4e-headers-fields)
                (seq-remove (lambda (elt) (eq (car elt) :mailx-tier))
                            mu4e-headers-fields)
              (cons '(:mailx-tier . 8) mu4e-headers-fields))))
    (when (and (derived-mode-p 'mu4e-headers-mode)
               (fboundp 'mu4e-search-rerun))
      (mu4e-search-rerun))))
  (logx-info :cat 'mailx.views
             :msg (format "Tier display %s"
			  (if (mailx-views-tier-display-visible-p) "shown" "hidden"))))

(defvar mailx-views--saved-bookmarks nil
  "Saved bookmarks prior to `mailx-views-setup'.")

(defvar mailx-views--saved-headers-fields nil
  "Saved headers fields prior to `mailx-views-setup'.")

(defvar mailx-views--saved-view-fields nil
  "Saved view fields prior to `mailx-views-setup'.")

(defvar mailx-views--saved-custom-markers nil
  "Saved custom markers prior to `mailx-views-setup'.")

(defvar mailx-views--saved-header-info nil
  "Saved header info for :mailx-tier prior to `mailx-views-setup'.")

;;;###autoload
(defun mailx-views-setup ()
  "Install attention bookmarks, tier column, and a custom tier marker."
  (setq mailx-views--saved-bookmarks
        (and (boundp 'mu4e-bookmarks) mu4e-bookmarks))
  (setq mailx-views--saved-headers-fields
        (and (boundp 'mu4e-headers-fields) mu4e-headers-fields))
  (setq mailx-views--saved-view-fields
        (and (boundp 'mu4e-view-fields) mu4e-view-fields))
  (setq mailx-views--saved-custom-markers
        (and (boundp 'mu4e-headers-custom-markers) mu4e-headers-custom-markers))
  (setq mailx-views--saved-header-info
        (and (boundp 'mu4e-header-info-custom)
             (alist-get :mailx-tier mu4e-header-info-custom)))
  (setq mu4e-bookmarks (mailx-views-bookmarks))
  (when (boundp 'mu4e-header-info-custom)
    (setf (alist-get :mailx-tier mu4e-header-info-custom)
          '(:name "Attention tier" :shortname "Tier" :help "Attention tier"
            :function mailx-views--tier-column)))
  (when (and (boundp 'mu4e-headers-fields)
             (not (assq :mailx-tier mu4e-headers-fields)))
    (setq mu4e-headers-fields (cons '(:mailx-tier . 8) mu4e-headers-fields)))
  (when (and (boundp 'mu4e-view-fields) (not (memq :mailx-tier mu4e-view-fields)))
    (setq mu4e-view-fields (append mu4e-view-fields '(:mailx-tier))))
  (when (boundp 'mu4e-headers-custom-markers)
    (setq mu4e-headers-custom-markers
          (cons '("Attention tier" mailx-views--matches-tier-p mailx-views-read-tier)
                (seq-remove (lambda (marker) (equal (car marker) "Attention tier"))
                            mu4e-headers-custom-markers)))))

;;;###autoload
(defun mailx-views-teardown ()
  "Remove attention bookmarks, tier column, and tier marker."
  (when mailx-views--saved-bookmarks
    (setq mu4e-bookmarks mailx-views--saved-bookmarks)
    (setq mailx-views--saved-bookmarks nil))
  (when (boundp 'mu4e-header-info-custom)
    (if mailx-views--saved-header-info
        (setf (alist-get :mailx-tier mu4e-header-info-custom) mailx-views--saved-header-info)
      (setq mu4e-header-info-custom
            (seq-remove (lambda (elt) (eq (car elt) :mailx-tier)) mu4e-header-info-custom))))
  (when (boundp 'mu4e-headers-fields)
    (if mailx-views--saved-headers-fields
        (setq mu4e-headers-fields mailx-views--saved-headers-fields)
      (setq mu4e-headers-fields
            (seq-remove (lambda (elt) (eq (car elt) :mailx-tier)) mu4e-headers-fields))))
  (when (boundp 'mu4e-view-fields)
    (if mailx-views--saved-view-fields
        (setq mu4e-view-fields mailx-views--saved-view-fields)
      (setq mu4e-view-fields (delq :mailx-tier mu4e-view-fields))))
  (when (boundp 'mu4e-headers-custom-markers)
    (setq mu4e-headers-custom-markers
          (seq-remove (lambda (marker) (equal (car marker) "Attention tier"))
                      mu4e-headers-custom-markers)))
  (setq mailx-views--saved-header-info nil
        mailx-views--saved-headers-fields nil
        mailx-views--saved-view-fields nil
        mailx-views--saved-custom-markers nil))

(provide 'mailx-views)
;;; mailx-views.el ends here
