;;; diff-review-mcp.el --- MCP tool integration for diff-review -*- lexical-binding: t; -*-

;; Author: tycho garen
;; Keywords: vc, tools, mcp
;; URL: https://github.com/xiaoxinghu/diff-review

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Optional `mcpkit' integration for `diff-review'.  Exposes the
;; `open_review' tool on the `diff-review' MCP service (published as
;; `diff-review__open_review' under the default `namespace' policy).
;;
;; Nothing in `diff-review.el' loads this file.  Enable it via
;; `diff-review-mcp-start' or `mcpkit-provider-functions'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'mcpkit)
(require 'diff-review)

(defvar diff-review--root)
(defvar diff-review--base-name)
(defvar diff-review--head-name)

(defvar diff-review-mcp-service
  (or (mcpkit-get-service 'diff-review)
      (mcpkit-define-service 'diff-review
        :description "Open and manage `diff-review' sessions in Emacs."))
  "The `diff-review' `mcpkit-service' instance.")

(defun diff-review-mcp--nonempty (value)
  "Return trimmed VALUE when it is a non-empty string, else nil."
  (when (stringp value)
    (let ((trimmed (string-trim value)))
      (unless (string-empty-p trimmed)
        trimmed))))

(defun diff-review-mcp--resolve-root (root path)
  "Resolve git repository root from ROOT, PATH, or `default-directory'."
  (let* ((dir (cond
               (root (expand-file-name root))
               ((and path (file-directory-p path)) (expand-file-name path))
               (path (file-name-directory (expand-file-name path)))
               (t default-directory)))
         (top (and dir (file-directory-p dir) (diff-review--toplevel dir))))
    (or top (user-error "Not in a git repository: %s" dir))))

(defun diff-review-mcp--open-buffer (file root branch base head)
  "Open or create a review buffer for FILE, ROOT, BRANCH, BASE, or HEAD."
  (let ((enable-local-variables :safe)
        (large-file-warning-threshold nil)
        (vc-follow-symlinks t))
    (cond
     (file
      (let ((expanded (expand-file-name file))
            (expanded-root (and root (expand-file-name root))))
        (diff-review-find-file expanded expanded-root base head)))
     (branch
      (let* ((top (diff-review-mcp--resolve-root root nil))
             (default-directory top)
             (review-file (diff-review--branch-file top branch))
             (main-root (or (diff-review--main-worktree top) top)))
        (diff-review-find-file review-file main-root base branch)))
     (t
      (let* ((top (diff-review-mcp--resolve-root root nil))
             (default-directory top)
             (effective-base (or base (diff-review--default-base top)))
             (current-branch (diff-review--git-maybe
                              "symbolic-ref" "--short" "--quiet" "HEAD")))
        (cond
         (head
          (let ((review-file (diff-review--range-file top effective-base head)))
            (diff-review-find-file review-file top effective-base head)))
         ((and current-branch (not (equal current-branch effective-base)))
          (let ((review-file (diff-review--branch-file top current-branch))
                (main-root (or (diff-review--main-worktree top) top)))
            (diff-review-find-file review-file main-root effective-base current-branch)))
         (t
          (diff-review-branch
           (pcase (diff-review--other-branches top effective-base)
             (`(,only) only)
             (_ (user-error
                 "Specify file, branch, or head to open a review for %s"
                 top)))))))))))

(defun diff-review-mcp--open-review (args)
  "Open a `diff-review' buffer according to ARGS plist."
  (let* ((path (diff-review-mcp--nonempty (plist-get args :path)))
         (explicit-file (diff-review-mcp--nonempty (plist-get args :file)))
         (root (diff-review-mcp--nonempty (plist-get args :root)))
         (branch (diff-review-mcp--nonempty (plist-get args :branch)))
         (base (diff-review-mcp--nonempty (plist-get args :base)))
         (head (diff-review-mcp--nonempty (plist-get args :head)))
         (file (or explicit-file
                   (and path (not (file-directory-p path)) path)))
         (resolved-root (or root (and path (file-directory-p path) path)))
         (buf (diff-review-mcp--open-buffer file resolved-root branch base head)))
    (with-current-buffer buf
      (list :opened t
            :buffer (buffer-name buf)
            :file (buffer-file-name buf)
            :root (and (boundp 'diff-review--root) diff-review--root)
            :base (and (boundp 'diff-review--base-name) diff-review--base-name)
            :head (and (boundp 'diff-review--head-name) diff-review--head-name)))))

(mcpkit-register-tool open_review diff-review-mcp-service
  :blocking t
  :description "Open or create a diff-review buffer in Emacs for a review file, repository directory, branch, or commit range."
  :input-schema '(:type "object"
                  :properties (:file (:type "string"
                                      :description "Path to a review JSON file to open or create.")
                               :path (:type "string"
                                      :description "Path to a review JSON file or a git repository/worktree directory.")
                               :root (:type "string"
                                      :description "Git repository or worktree root directory.")
                               :branch (:type "string"
                                        :description "Branch name to review against base.")
                               :base (:type "string"
                                      :description "Base git revision (defaults to diff-review-default-base).")
                               :head (:type "string"
                                      :description "Head git revision to review instead of the worktree.")))
  (diff-review-mcp--open-review args))

;;;###autoload
(defun diff-review-mcp-start ()
  "Start and register the `diff-review' MCP service."
  (interactive)
  (mcpkit-start-service 'diff-review :on-collision 'namespace))

;;;###autoload
(defun diff-review-mcp-provider ()
  "Register and return the `diff-review' MCP service name."
  (unless (mcpkit-get-service 'diff-review)
    (mcpkit-register-service diff-review-mcp-service))
  '(diff-review))

;;;###autoload (add-hook 'mcpkit-provider-functions #'diff-review-mcp-provider)

(provide 'diff-review-mcp)
;;; diff-review-mcp.el ends here
