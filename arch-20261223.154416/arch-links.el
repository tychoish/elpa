;;; arch-links.el --- Scoped symlink management for arch.el -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (hitl "0.1.0"))
;; Keywords: tools, files, arch
;; URL: https://github.com/tychoish/arch.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Emacs Lisp port of sardis's symlink configuration and discovery tools.
;; Maintains scoped mappings (system-name + path prefix) of symlink paths to
;; their target paths, detects unmanaged symlinks within a scope (with ignore
;; lists), reports link states, creates missing links, and generates
;; `hitl-plan' review/execution plans.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'hitl-plan)

(cl-defstruct (arch-link-def (:constructor arch-link-def-create))
  "A single managed symlink definition."
  name      ; human-readable label (optional; defaults to path)
  path      ; symlink location to manage
  target    ; expected target path
  update    ; non-nil to replace wrong-target symlinks
  sudo      ; non-nil to require sudo for filesystem changes
  system)   ; optional hostname restriction (nil matches all systems)

(cl-defstruct (arch-link-scope (:constructor arch-link-scope-create))
  "A group selected by system name and searched under a path prefix.
Explicitly declared links are managed at their declared paths."
  name           ; scope identifier string or symbol
  system         ; hostname string (nil matches all systems)
  prefix         ; directory tree prefix for selection and discovery
  links          ; list of `arch-link-def' structs or (PATH . TARGET) conses
  ignore-paths   ; path prefixes skipped during untracked discovery
  ignore-targets) ; target prefixes skipped during untracked discovery

(defcustom arch-links-scopes nil
  "List of `arch-link-scope' structs configuring managed symlinks."
  :type '(repeat sexp)
  :group 'arch)

(defcustom arch-links-ignore-path-prefixes nil
  "Global path prefixes ignored when searching for unmanaged symlinks."
  :type '(repeat string)
  :group 'arch)

(defcustom arch-links-ignore-target-prefixes nil
  "Global target prefixes ignored when searching for unmanaged symlinks."
  :type '(repeat string)
  :group 'arch)

;;;; Path expansion & normalization

(defun arch-links-expand-path (path &optional system)
  "Expand `{{hostname}}' using SYSTEM (default `system-name') and `~' in PATH."
  (let ((host (or system (system-name))))
    (expand-file-name
     (replace-regexp-in-string "{{hostname}}" host path t t))))

(defun arch-links--prefix-match-p (path prefixes)
  "Return non-nil when PATH starts with any expanded prefix in PREFIXES.
Matching compares strings and does not require a path component boundary."
  (seq-some (lambda (prefix)
              (string-prefix-p (arch-links-expand-path prefix) path))
            prefixes))

(defun arch-links--normalize-def (entry &optional system)
  "Normalize ENTRY (struct or (PATH . TARGET) cons) to an `arch-link-def'."
  (cond
   ((arch-link-def-p entry)
    (let ((path (arch-links-expand-path (arch-link-def-path entry) system))
          (target (arch-links-expand-path (arch-link-def-target entry) system)))
      (arch-link-def-create
       :name (or (arch-link-def-name entry) path)
       :path path
       :target target
       :update (arch-link-def-update entry)
       :sudo (arch-link-def-sudo entry)
       :system (arch-link-def-system entry))))
   ((and (consp entry) (stringp (car entry)) (stringp (cdr entry)))
    (let ((path (arch-links-expand-path (car entry) system))
          (target (arch-links-expand-path (cdr entry) system)))
      (arch-link-def-create :name path :path path :target target)))
   (t
    (user-error "Invalid symlink definition: %S" entry))))

(defun arch-links--scope-matches-p (scope system &optional prefix)
  "Return non-nil when SCOPE applies to SYSTEM and optional PREFIX."
  (let ((scope-sys (arch-link-scope-system scope))
        (scope-prefix (arch-link-scope-prefix scope)))
    (and (or (null scope-sys) (equal scope-sys system))
         (or (null prefix)
             (and scope-prefix
                  (string-prefix-p
                   (file-name-as-directory (arch-links-expand-path prefix system))
                   (file-name-as-directory (arch-links-expand-path scope-prefix system))))))))

(defun arch-links-active-scopes (&optional system prefix)
  "Return configured `arch-link-scope' entries matching SYSTEM and PREFIX."
  (let ((sys (or system (system-name))))
    (seq-filter (lambda (scope) (arch-links--scope-matches-p scope sys prefix))
                arch-links-scopes)))

;;;; Inspection & state reporting

(defun arch-links-check-link (def &optional system)
  "Inspect symlink DEF for SYSTEM and return a status plist.
Keys: `:name', `:path', `:target', `:actual', `:status', `:update', `:sudo'.
Status is one of `ok', `missing', `missing-target', `broken',
`wrong-target', or `conflict'."
  (let* ((norm (arch-links--normalize-def def system))
         (path (arch-link-def-path norm))
         (target (arch-link-def-target norm))
         (target-exists (file-exists-p target))
         (symlink-target (file-symlink-p path))
         (path-exists (or symlink-target (file-exists-p path)))
         (actual (when symlink-target
                   (expand-file-name symlink-target (file-name-directory path))))
         (status (cond
                  ((not path-exists)
                   (if target-exists 'missing 'missing-target))
                  ((not symlink-target)
                   'conflict)
                  ((not (file-exists-p path))
                   'broken)
                  ((equal (file-truename actual) (file-truename target))
                   'ok)
                  (t 'wrong-target))))
    (list :name (arch-link-def-name norm)
          :path path
          :target target
          :actual actual
          :status status
          :update (arch-link-def-update norm)
          :sudo (arch-link-def-sudo norm))))

(defun arch-links--collect-symlinks (dir ignore-paths ignore-targets)
  "Recursively collect symlink paths under DIR respecting ignore prefixes."
  (let ((result nil)
        (stack (list (expand-file-name dir))))
    (while stack
      (let ((cur (pop stack)))
        (unless (arch-links--prefix-match-p cur ignore-paths)
          (dolist (entry (condition-case nil
                             (directory-files cur t directory-files-no-dot-files-regexp t)
                           (file-error nil)))
            (unless (arch-links--prefix-match-p entry ignore-paths)
              (let ((sym (file-symlink-p entry)))
                (cond
                 (sym
                  (let ((resolved (expand-file-name sym (file-name-directory entry))))
                    (unless (arch-links--prefix-match-p resolved ignore-targets)
                      (push (cons entry resolved) result))))
                 ((file-directory-p entry)
                  (push entry stack)))))))))
    (nreverse result)))

(defun arch-links-find-untracked (scope &optional system)
  "Find symlinks under SCOPE's prefix not declared in SCOPE's links.
Respects both SCOPE and global ignore prefixes."
  (let* ((sys (or system (system-name)))
         (prefix (arch-link-scope-prefix scope))
         (managed (make-hash-table :test #'equal))
         (ignore-paths (append arch-links-ignore-path-prefixes
                               (arch-link-scope-ignore-paths scope)))
         (ignore-targets (append arch-links-ignore-target-prefixes
                                 (arch-link-scope-ignore-targets scope))))
    (unless prefix
      (user-error "Scope %S has no prefix directory" (arch-link-scope-name scope)))
    (seq-do (lambda (entry)
              (let ((norm (arch-links--normalize-def entry sys)))
                (setf (map-elt managed (arch-link-def-path norm)) t)))
            (arch-link-scope-links scope))
    (let ((found (arch-links--collect-symlinks
                  (arch-links-expand-path prefix sys)
                  ignore-paths ignore-targets))
          (untracked nil))
      (seq-do (lambda (pair)
                (let ((path (car pair))
                      (actual (cdr pair)))
                  (unless (map-elt managed path)
                    (push (list :name path
                                :path path
                                :target actual
                                :actual actual
                                :status (if (file-exists-p actual)
                                            'untracked
                                          'untracked-broken))
                          untracked))))
              found)
      (nreverse untracked))))

(defun arch-links-report (scope &optional system)
  "Return a combined status report list for managed and untracked links in SCOPE."
  (let* ((sys (or system (system-name)))
         (managed (seq-map (lambda (entry)
                             (arch-links-check-link entry sys))
                           (seq-filter (lambda (entry)
                                         (or (not (arch-link-def-p entry))
                                             (null (arch-link-def-system entry))
                                             (equal (arch-link-def-system entry) sys)))
                                       (arch-link-scope-links scope))))
         (untracked (when (arch-link-scope-prefix scope)
                      (arch-links-find-untracked scope sys))))
    (append managed untracked)))

;;;; Symlink mutation & HITL plan generation

(defun arch-links--apply-link (info &optional allow-update)
  "Create or update symlink described by status plist INFO.
Returns `created', `updated', or `skipped'.
Signal a user error when the reviewed path has changed."
  (let ((path (plist-get info :path))
        (target (plist-get info :target))
        (status (plist-get info :status))
        (sudo (plist-get info :sudo)))
    (when (or (eq status 'missing) (and allow-update (eq status 'wrong-target)))
      (let* ((link (file-symlink-p path))
             (actual (and link (expand-file-name link (file-name-directory path)))))
        (unless (file-exists-p target)
          (user-error "Symlink target no longer exists: %s" target))
        (cond
         ((and actual (equal (file-truename actual) (file-truename target)))
          (setq status 'ok))
         ((eq status 'missing)
          (when (or actual (file-exists-p path))
            (user-error "Symlink path is no longer missing: %s" path)))
         ((not (and actual (equal actual (plist-get info :actual))))
          (user-error "Symlink path changed since review: %s" path)))))
    (cond
     ((eq status 'missing)
      (if sudo
          (let ((exit (call-process "sudo" nil nil nil "ln" "-sT" "--" target path)))
            (unless (zerop exit)
              (error "sudo ln -sT failed (%d) for %s" exit path)))
        (make-directory (file-name-directory path) t)
        (make-symbolic-link target path))
      'created)
     ((and allow-update (eq status 'wrong-target))
      (if sudo
          (let ((exit (call-process "sudo" nil nil nil "ln" "-sfnT" "--" target path)))
            (unless (zerop exit)
              (error "sudo ln -sfnT failed (%d) for %s" exit path)))
        (delete-file path)
        (make-symbolic-link target path))
      'updated)
     (t 'skipped))))

(defun arch-links-create-missing (scope &optional system allow-update)
  "Create missing symlinks in SCOPE for SYSTEM.
When ALLOW-UPDATE is non-nil, replace `wrong-target' links flagged `:update'."
  (let ((results nil))
    (seq-do (lambda (info)
              (let ((status (plist-get info :status))
                    (can-update (and allow-update (plist-get info :update))))
                (when (or (eq status 'missing)
                          (and can-update (eq status 'wrong-target)))
                  (push (cons (plist-get info :path)
                              (arch-links--apply-link info can-update))
                        results))))
            (arch-links-report scope system))
    (nreverse results)))

(defun arch-links--format-target (target)
  "Format HITL target plist TARGET for display."
  (cons (symbol-name (plist-get target :status))
        (format "%s -> %s" (plist-get target :path) (plist-get target :target))))

(hitl-plan-register-domain 'arch-links
  :label "Managed Symlinks"
  :resolve-target #'identity
  :format-target #'arch-links--format-target)

(hitl-plan-register-op 'arch-links 'apply
  :key ?a
  :label "create or update symlink"
  :describe (lambda ()
              (if (eq (plist-get hitl-plan-current-target :status) 'missing)
                  "create"
                "update"))
  :apply (lambda ()
           (arch-links--apply-link
            hitl-plan-current-target
            (plist-get hitl-plan-current-target :update))))

;;;###autoload
(defun arch-links-plan (scope &optional system)
  "Generate a `hitl-plan' to create missing and update stale links in SCOPE."
  (let* ((sys (or system (system-name)))
         (report (arch-links-report scope sys))
         (actionable (seq-filter (lambda (info)
                                   (or (eq (plist-get info :status) 'missing)
                                       (and (eq (plist-get info :status) 'wrong-target)
                                            (plist-get info :update))))
                                 report)))
    (hitl-plan-create
     :domain 'arch-links
     :description (format "Manage symlinks for %s on %s (%d action(s))"
                          (arch-link-scope-name scope) sys (length actionable))
     :targets actionable
     :ops '(apply)
     :metadata (list :scope (arch-link-scope-name scope)
                     :system sys
                     :prefix (arch-link-scope-prefix scope)))))

(provide 'arch-links)
;;; arch-links.el ends here
