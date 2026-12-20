;;; builder-rust.el --- Rust project and workspace discovery for builder -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, rust, cargo

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Discovery and metadata primitives for Rust projects and Cargo workspaces.
;; Used by `builder-tasks' to populate first-class compilation candidates.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'f)
(require 'builder-core)

(defgroup builder-rust nil
  "Rust and Cargo development tools for builder."
  :group 'builder
  :prefix "builder-rust-")

(defcustom builder-rust-cargo-binary "cargo"
  "Path to the cargo executable."
  :type 'string
  :group 'builder-rust)

;;; Project and workspace discovery

(defun builder-rust-root (&optional dir)
  "Find the directory containing the root Cargo.toml for DIR.
Defaults to `default-directory'."
  (let ((search-dir (or dir default-directory)))
    (locate-dominating-file search-dir "Cargo.toml")))

(defun builder-rust-workspace-p (&optional dir)
  "Return non-nil if the Rust project for DIR is a Cargo workspace."
  (when-let* ((root (builder-rust-root dir))
              (manifest (f-join root "Cargo.toml")))
    (when (f-exists-p manifest)
      (with-temp-buffer
        (insert-file-contents manifest)
        (goto-char (point-min))
        (re-search-forward "^\\[workspace\\]" nil t)))))

(defun builder-rust--section-name ()
  "Extract the `name' string from the TOML section at point.
Assumes point is positioned right after the section header and
bounds the search to the next section header or `point-max'."
  (let ((section-end (save-excursion
                       (if (re-search-forward "^\\[" nil t)
                           (match-beginning 0)
                         (point-max)))))
    (when (re-search-forward "^name[ \t]*=[ \t]*\"\\([^\"]+\\)\""
                             section-end t)
      (match-string 1))))

(defun builder-rust--package-name (cargo-file)
  "Return the `[package]' name from CARGO-FILE, or nil if absent."
  (with-temp-buffer
    (insert-file-contents cargo-file)
    (goto-char (point-min))
    (when (re-search-forward "^\\[package\\]" nil t)
      (builder-rust--section-name))))

(defun builder-rust-packages (&optional dir)
  "Return a list of package names in the Rust workspace or project for DIR."
  (when-let* ((root (builder-rust-root dir)))
    (thread-last (directory-files-recursively root "\\`Cargo\\.toml\\'")
                 (seq-keep #'builder-rust--package-name)
                 seq-uniq)))

(defun builder-rust-binaries (&optional dir)
  "Return a list of binary names in the Rust project for DIR."
  (when-let* ((root (builder-rust-root dir)))
    (thread-last
     (directory-files-recursively root "\\`Cargo\\.toml\\'")
     (seq-mapcat
      (lambda (cargo-file)
        (let ((crate-dir (file-name-directory cargo-file))
              (bin-dir (expand-file-name "src/bin"
                                         (file-name-directory cargo-file)))
              binaries)
          ;; 1. Check [[bin]] in Cargo.toml
          (with-temp-buffer
            (insert-file-contents cargo-file)
            (goto-char (point-min))
            (while (re-search-forward "^\\[\\[bin\\]\\]" nil t)
              (when-let* ((name (builder-rust--section-name)))
                (push name binaries))))
          ;; 2. Check src/main.rs
          (when-let* ((_ (file-exists-p
                          (expand-file-name "src/main.rs" crate-dir)))
                      (pkg-name (builder-rust--package-name cargo-file)))
            (push pkg-name binaries))
          ;; 3. Check src/bin/*.rs
          (when (file-directory-p bin-dir)
            (dolist (rs-file (seq-filter #'file-regular-p
                                         (directory-files bin-dir t "\\.rs\\'")))
              (push (file-name-base rs-file) binaries)))
          (nreverse binaries))))
     seq-uniq)))

(provide 'builder-rust)
;;; builder-rust.el ends here
