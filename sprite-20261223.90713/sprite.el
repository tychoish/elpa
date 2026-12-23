;;; sprite.el --- Core instance identity and path resolution for sprite -*- lexical-binding: t; -*-

;; Author: Sam Kleinman
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (seq "2.24") (logx "0.2.0") (clix "0.1.0"))
;; URL: https://github.com/tychoish/sprite
;; Keywords: tools, daemon, processes

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This package is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; sprite.el provides core instance identity and state path resolution for
;; Emacs instances and subordinate "sprite" daemons.  It is designed to be
;; loaded early during Emacs startup (e.g. in early-init.el).
;;
;; For daemon management, evaluation, and lifecycle commands, see
;; `sprite-daemon' (autoloaded as needed).
;;

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'generator)
(require 'clix)

(declare-function gen-p "gen" (sequence))
(declare-function gen--next "gen" (sequence))

;; server.el variables; server.el is loaded by any running daemon but may be
;; absent in batch/test contexts.
(defvar server-use-tcp)
(defvar server-socket-dir)

;;;; Instance identity and state paths

(defconst sprite--conf-state-directory "state"
  "Name of the state subdirectory under `user-emacs-directory'.")

(defconst sprite--state-subdir "sprite"
  "Subdirectory name under the state path where sprite state lives.")

(defconst sprite--instances-directory "instances"
  "Subdirectory under `sprite-state-root' for directory-layout instances.")

(defconst sprite--workers-directory "workers"
  "Subdirectory under a controller root containing worker directories.")

(defconst sprite--instance-state-directory "state"
  "Subdirectory under an instance root for package state files.")

(defconst sprite--instance-daemon-directory "daemon"
  "Subdirectory under a worker root for daemon metadata and markers.")

(defconst sprite--instance-config-directory "config"
  "Subdirectory under a worker root for owned generated configuration.")

(defconst sprite--instance-root-env "SPRITE_INSTANCE_DIRECTORY"
  "Environment variable propagating a spawned worker's instance root.")

(defconst sprite--state-layout-env "SPRITE_STATE_LAYOUT"
  "Environment variable propagating `sprite-state-layout' to children.")

(defcustom sprite-state-layout 'flat
  "Storage layout for instance and worker state.
When `flat' (the default), state files live directly under
`sprite-state-root' with host and instance prefixes.
When `directory', each instance owns a dedicated directory hierarchy
under `state/instances/<host>/<controller[-user]>/'."
  :type '(choice (const :tag "Flat (host-instance prefixes)" flat)
                 (const :tag "Directory (per-instance directories)" directory))
  :group 'sprite)

(defvar sprite-instance-id nil
  "Name of the running Emacs instance.
Set by `sprite-set-up-instance-name' at startup.")

(defvar sprite--system-name-cached nil
  "Cached value of `system-name' for use in system contexts.")

(defvar sprite-cli-instance-id nil
  "CLI-specified instance name; set from --id command-line arguments.")

;;;###autoload
(register-clix-flag sprite-id
  :flag "--id"
  :doc "Specify Emacs instance ID for sprite."
  :var sprite-cli-instance-id)

(defvar sprite--established-instance-root nil
  "Established instance root directory for this process, or nil.")

(defvar sprite--established-state-layout nil
  "Established state layout symbol for this process, or nil.")

(defun sprite-resolve-instance-id ()
  "Return the current Emacs instance ID.
Resolution order: daemon name, `sprite-cli-instance-id',
`sprite-instance-id', then \"solo\"."
  (let ((daemon (daemonp)))
    (or (when (eq daemon t) "primary")
        (when (stringp daemon)
          (if (bound-and-true-p server-use-tcp)
              (setenv "EMACS_SERVER_FILE" daemon)
            (when (bound-and-true-p server-socket-dir)
              (setenv "EMACS_SOCKET_FILE" (expand-file-name daemon server-socket-dir))))
          daemon)
        sprite-cli-instance-id
        sprite-instance-id
        "solo")))

(defun sprite-instance-name ()
  "Return the current Emacs instance name, initialising it if needed.
Caches the result in `sprite-instance-id'.  This is the preferred public
accessor; call `sprite-resolve-instance-id' only when the raw resolution
chain must be re-evaluated."
  (unless sprite-instance-id
    (setq sprite-instance-id (sprite-resolve-instance-id)))
  sprite-instance-id)

(defun sprite-system-name ()
  (or sprite--system-name-cached (setq sprite--system-name-cached (system-name))))

(defun sprite-conf-host-and-instance ()
  "Return (HOSTNAME INSTANCE-ID) for state-path construction."
  (list (if (eq system-type 'darwin)
            (car (string-split (sprite-system-name) "\\."))
          (sprite-system-name))
        (sprite-instance-name)))

(defun sprite--symlink-home-p ()
  "Return non-nil when `user-emacs-directory' is a symbolic link."
  (or (file-symlink-p user-emacs-directory)
      (file-symlink-p (directory-file-name user-emacs-directory))))

(defun sprite--include-user-p ()
  "Return non-nil when state names should include the user login name."
  (or (equal "root" user-login-name)
      (sprite--symlink-home-p)))

(defun sprite--validate-path-segment (segment label)
  "Validate that SEGMENT is a safe single path component for LABEL."
  (unless (and (stringp segment)
               (not (string-empty-p segment))
               (not (member segment '("." "..")))
               (not (string-match-p "[/\\\0]" segment)))
    (user-error "Invalid %s: %S" label segment))
  segment)

(defun sprite--validate-relative-state-path (path)
  "Validate that PATH is a safe relative state path, preserving trailing slash."
  (unless (and (stringp path)
               (not (string-empty-p path))
               (not (file-remote-p path))
               (not (file-name-absolute-p path))
               (not (string-match-p "[\\\0]" path)))
    (user-error "Invalid relative state path: %S" path))
  (let* ((trimmed (if (string-suffix-p "/" path)
                      (substring path 0 -1)
                    path))
         (parts (and (not (string-empty-p trimmed))
                     (split-string trimmed "/"))))
    (unless (and parts
                 (seq-every-p (lambda (part)
                                (and (not (string-empty-p part))
                                     (not (member part '("." "..")))))
                              parts))
      (user-error "Invalid relative state path: %S" path)))
  path)

(defun sprite--canonical-containment-p (path root)
  "Return non-nil when PATH is lexically and canonically contained in ROOT."
  (let* ((root-dir (file-name-as-directory (expand-file-name root)))
         (root-clean (directory-file-name root-dir))
         (target (expand-file-name path))
         (target-dir (file-name-as-directory target)))
    (when (and (string-prefix-p root-dir target-dir)
               (not (file-symlink-p root-clean)))
      (let* ((true-root (file-name-as-directory (file-truename root-dir)))
             (probe (directory-file-name target))
             (ok t))
        (while (and ok probe
                    (string-prefix-p root-dir (file-name-as-directory probe)))
          (when (file-exists-p probe)
            (let ((true-probe (file-name-as-directory (file-truename probe))))
              (unless (and (not (file-symlink-p probe))
                           (string-prefix-p true-root true-probe))
                (setq ok nil))))
          (let ((parent (directory-file-name (file-name-directory probe))))
            (setq probe (unless (equal parent probe) parent))))
        ok))))

(defun sprite--validate-instance-directory (dir)
  "Validate explicit instance directory DIR and return it with trailing slash."
  (unless (and (stringp dir)
               (not (string-empty-p dir))
               (not (file-remote-p dir))
               (file-name-absolute-p dir)
               (not (string-match-p "[\\\0]" dir))
               (not (member ".." (split-string dir "/")))
               (not (member "." (split-string dir "/"))))
    (user-error "Invalid instance directory: %S" dir))
  (let ((clean (directory-file-name (expand-file-name dir))))
    (when (file-symlink-p clean)
      (user-error "Instance directory must not be a symlink: %s" dir))
    (unless (sprite--canonical-containment-p clean (sprite-state-root))
      (user-error "Instance directory escapes state root: %s" dir))
    (file-name-as-directory clean)))

(defun sprite--effective-state-layout ()
  "Return the active state layout symbol (`flat' or `directory')."
  (cond
   (sprite--established-state-layout sprite--established-state-layout)
   ((let ((env-root (getenv sprite--instance-root-env)))
      (and env-root (not (string-empty-p env-root))))
    'directory)
   ((let ((env-layout (getenv sprite--state-layout-env)))
      (pcase env-layout
        ("directory" 'directory)
        ("flat" 'flat)
        ((or 'nil "") nil)
        (_ (user-error "Invalid %s: %S" sprite--state-layout-env env-layout)))))
   ((memq sprite-state-layout '(flat directory))
    sprite-state-layout)
   (t (user-error "Invalid `sprite-state-layout': %S" sprite-state-layout))))

(defun sprite--instance-dir-segment (instance)
  "Return directory segment for top-level INSTANCE, adding user when needed."
  (sprite--validate-path-segment instance "instance name")
  (if (sprite--include-user-p)
      (format "%s-%s" instance
              (sprite--validate-path-segment user-login-name "user login name"))
    instance))

(defun sprite--controller-root (&optional controller)
  "Return the controller instance root directory for CONTROLLER."
  (let ((host (sprite--validate-path-segment
               (car (sprite-conf-host-and-instance)) "host name"))
        (ctrl (sprite--instance-dir-segment
               (or controller (cadr (sprite-conf-host-and-instance))))))
    (file-name-as-directory
     (file-name-concat (sprite-state-root)
                       sprite--instances-directory
                       host
                       ctrl))))

(defun sprite-instance-root (&optional full-name)
  "Return the owned root directory for FULL-NAME, or the current instance.
When FULL-NAME is nil, honors an established root or environment
`SPRITE_INSTANCE_DIRECTORY' before resolving from host and instance ID."
  (let ((own-id (cadr (sprite-conf-host-and-instance))))
    (cond
     ((null full-name)
      (or sprite--established-instance-root
          (when-let* ((env-root (getenv sprite--instance-root-env))
                      ((not (string-empty-p env-root))))
            (sprite--validate-instance-directory env-root))
          (if-let* ((parts (sprite--parse-full-name own-id)))
              (file-name-as-directory
               (file-name-concat (sprite--controller-root (car parts))
                                 sprite--workers-directory
                                 (sprite--validate-path-segment own-id "sprite name")))
            (sprite--controller-root own-id))))
     ((and sprite--established-instance-root (equal full-name own-id))
      sprite--established-instance-root)
     (t
      (sprite--validate-path-segment full-name "instance name")
      (if-let* ((parts (sprite--parse-full-name full-name)))
          (file-name-as-directory
           (file-name-concat (sprite--controller-root (car parts))
                             sprite--workers-directory
                             full-name))
        (sprite--controller-root full-name))))))

(defun sprite-instance-state-directory (&optional full-name)
  "Return the `state/' directory for FULL-NAME or the current instance."
  (file-name-as-directory
   (file-name-concat (sprite-instance-root full-name)
                     sprite--instance-state-directory)))

(defun sprite-instance-daemon-directory (&optional full-name)
  "Return the `daemon/' directory for FULL-NAME or the current instance."
  (file-name-as-directory
   (file-name-concat (sprite-instance-root full-name)
                     sprite--instance-daemon-directory)))

(defun sprite-instance-config-directory (&optional full-name)
  "Return the `config/' directory for FULL-NAME or the current instance."
  (file-name-as-directory
   (file-name-concat (sprite-instance-root full-name)
                     sprite--instance-config-directory)))

(defun sprite-instance-config-file (name &optional full-name)
  "Return owned generated config file path for relative NAME under FULL-NAME."
  (sprite--validate-relative-state-path name)
  (let* ((cfg-dir (sprite-instance-config-directory full-name))
         (path (file-name-concat cfg-dir name)))
    (unless (sprite--canonical-containment-p path cfg-dir)
      (user-error "Config path escapes owned config directory: %s" name))
    path))

(defun sprite-state-file-prefix (name)
  "Return the instance-scoped filename prefix for NAME.
Produces HOSTNAME-INSTANCE-NAME[-USERNAME] where USERNAME is included
only when running as root or under a symlinked `user-emacs-directory'."
  (let* ((host-and-instance (sprite-conf-host-and-instance))
         (host (sprite--validate-path-segment (nth 0 host-and-instance) "host name"))
         (instance (sprite--validate-path-segment (nth 1 host-and-instance) "instance name")))
    (string-join
     (seq-filter #'identity
                 (list host instance name
                       (when (sprite--include-user-p)
                         (sprite--validate-path-segment user-login-name "user login name"))))
     "-")))

;;;###autoload
(defun sprite-state-root ()
  "Return the state directory under `user-emacs-directory', with a trailing slash.
Unlike `sprite-state-path' the result is not scoped to host or instance,
so it suits shared files such as the package quickstart."
  (file-name-as-directory
   (expand-file-name sprite--conf-state-directory user-emacs-directory)))

;;;###autoload
(defun sprite-state-path (name)
  "Return full state-directory path for NAME, scoped to host and instance."
  (sprite--validate-relative-state-path name)
  (if (eq (sprite--effective-state-layout) 'directory)
      (let* ((state-dir (sprite-instance-state-directory))
             (path (file-name-concat state-dir name)))
        (unless (sprite--canonical-containment-p path state-dir)
          (user-error "State path escapes owned state directory: %s" name))
        path)
    (file-name-concat
     (sprite-state-root)
     (sprite-state-file-prefix name))))

;;;; Identity

(defun sprite--format-full-name (parent idx unique-name)
  "Format PARENT, IDX, and UNIQUE-NAME into a sprite full name."
  (format "%s.%d.%s" parent idx unique-name))

(defun sprite--parse-full-name (full-name)
  "Parse FULL-NAME into (PARENT IDX UNIQUE-NAME) or nil if malformed.
All three segments must be non-empty and contain no dots."
  (when-let* ((parts (string-split full-name "\\."))
              ((= (length parts) 3))
              ((seq-every-p (lambda (p) (not (string-empty-p p))) parts))
              ((string-match-p "^[0-9]+$" (nth 1 parts))))
    (list (nth 0 parts)
          (string-to-number (nth 1 parts))
          (nth 2 parts))))

(defun sprite--full-name-p (name)
  "Return t if NAME matches sprite full pattern <parent>.<idx>.<unique>."
  (and (stringp name)
       (string-match-p "^[^.]+\\.[0-9]+\\.[^.]+$" name)
       t))

(defun sprite--parent-letter (parent-id)
  "Return the first character of PARENT-ID as a single-char string."
  (substring parent-id 0 1))

(defun sprite--mode-line-id (full-name)
  "Return a mode-line display string for FULL-NAME.
For sprite names, abbreviates the parent to its first letter.
For top-level names, returns FULL-NAME unchanged."
  (if-let* ((parts (sprite--parse-full-name full-name)))
    (format "%s.%d.%s"
            (sprite--parent-letter (car parts))
            (cadr parts)
            (caddr parts))
    full-name))

(defun sprite--mode-line-string ()
  "Return mode-line display string for the current Emacs instance.
Always returns a non-nil string: abbreviated for sprite instances,
the raw instance id for top-level instances."
  (sprite--mode-line-id (sprite-instance-name)))

(cl-defun sprite-state-directory (&key full-name)
  "Return state directory for sprite FULL-NAME, or sprite root if nil."
  (when full-name
    (sprite--validate-path-segment full-name "sprite name"))
  (if (eq (sprite--effective-state-layout) 'directory)
      (if full-name
          (directory-file-name (sprite-instance-daemon-directory full-name))
        (file-name-as-directory
         (file-name-concat (sprite-instance-root) sprite--workers-directory)))
    (let ((base (file-name-as-directory (sprite-state-path sprite--state-subdir))))
      (if full-name
          (file-name-concat base full-name)
        base))))

(cl-defun sprite-conf-state-path (name &key full-name)
  "Return path for NAME within FULL-NAME's state directory.
If FULL-NAME is nil, returns path under the sprite root."
  (sprite--validate-relative-state-path name)
  (file-name-concat (sprite-state-directory :full-name full-name) name))


;;;###autoload
(defcustom sprite-startup-operations nil
  "Operations run during startup, in order.
Each entry is one of:
  FUNCTION                      called with no arguments if nilary,
                                otherwise with the startup argument (1)
  (:mode SYMBOL [PLIST...])     enable a global mode
  (:op FN [:args LIST] [:name STRING] [:interactive-only BOOL]
       [:when COND] [:unless COND])
                                call FN with only :args (none by default)
  (:form FORM :name STRING [:interactive-only BOOL]
         [:when COND] [:unless COND])
                                evaluate FORM with lexical binding;
                                :name is required for error reports
Mode entries also accept `:interactive-only', `:when', and `:unless'
and are audited by `sprite-state-reload'."
  :type '(repeat (choice function
                         (cons (const :mode) (cons symbol sexp))
                         (plist :tag "Operation" :key-type symbol :value-type sexp)))
  :group 'sprite)

;;;###autoload
(defcustom sprite-first-frame-operations nil
  "Legacy list of operations previously run after the first frame.
This option does not schedule operations; callers decide how to run it.
New configurations should use `sprite-startup-operations'."
  :type '(repeat function)
  :group 'sprite)

(defun sprite--execute-operation (fn &optional args frame log-prefix buffer)
  "Run operation FN with ARGS in FRAME and BUFFER context, reporting errors."
  (sprite-batch--execute-operation fn args frame buffer log-prefix))

(defun sprite--execute-startup-operation (fn &optional frame)
  "Run startup operation FN in FRAME, reporting errors."
  (sprite-batch--execute-operation fn '(1) frame nil "[startup]"))

(declare-function annotated-completing-read "annotated-completing-read")

(defun sprite--annotated-or-plain-read (prompt candidates &optional default)
  "Read a candidate string from CANDIDATES, an alist of (NAME . ANNOTATION).
Uses `annotated-completing-read', showing each ANNOTATION, when that
package is loaded; otherwise falls back to plain `completing-read' over
the candidate names, since `annotated-completing-read' is an optional
dependency.  Specify the text of the PROMPT; DEFAULT is the candidate
chosen on an empty answer."
  (if (fboundp 'annotated-completing-read)
      (apply #'annotated-completing-read candidates :prompt prompt :require-match t
             (and default (list :default default)))
    (completing-read prompt (seq-map #'car candidates) nil t nil nil default)))

(defun sprite--make-iterator (sequence)
  "Normalize SEQUENCE into (TOTAL-COUNT . NEXT-FN).
NEXT-FN is a function of zero arguments returning (IDX . ITEM) or nil.
SEQUENCE may be nil, a vector, a gen.el stream, a generator iterator,
or a list."
  (let ((idx 0))
    (cond
     ((null sequence)
      (cons 0 (lambda () nil)))
     ((vectorp sequence)
      (let ((total (length sequence)))
        (cons total
              (lambda ()
                (when (< idx total)
                  (let ((curr idx))
                    (setq idx (1+ idx))
                    (cons curr (aref sequence curr))))))))
     ;; gen struct duck-typing (gen-p or has gen--next)
     ((and (featurep 'gen) (fboundp 'gen-p) (funcall 'gen-p sequence))
      (cons nil
            (lambda ()
              (let ((v (funcall 'gen--next sequence)))
                (when v
                  (let ((curr idx))
                    (setq idx (1+ idx))
                    (cons curr (car v))))))))
     ;; Check `functionp' before `listp': in Emacs 29 closures are lists, so
     ;; the list branch must exclude functions to avoid treating generator
     ;; iterators as lists.
     ((and (listp sequence) (not (functionp sequence)))
      (let ((total (length sequence))
            (remaining sequence))
        (cons total
              (lambda ()
                (when remaining
                  (let ((curr idx)
                        (item (pop remaining)))
                    (setq idx (1+ idx))
                    (cons curr item)))))))
     ;; generator.el iterators (functions/closures) and anything else
     ;; that `iter-next' accepts.
     (t
      (cons nil
            (lambda ()
              (condition-case nil
                  (let ((item (iter-next sequence))
                        (curr idx))
                    (setq idx (1+ idx))
                    (cons curr item))
                (iter-end-of-sequence nil))))))))

(provide 'sprite)
(require 'sprite-batch)
;;; sprite.el ends here
