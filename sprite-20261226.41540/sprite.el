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
;; Sprite names use the three-segment grammar `<parent>.<idx>.<unique-name>',
;; where `parent' is the owning controller daemon ID, `idx' is a non-negative
;; generation integer scoped to `(parent, unique-name)', and `unique-name'
;; identifies the role or worker name.
;;
;; Sprites carry one of three lifecycle classes:
;;   `ephemeral' — disposable workers isolated in an owned directory root
;;                 that suppress heavy consumer persistence and auto-wipe
;;                 on stop, exit, or stale sweep.
;;   `pool'      — recreatable worker pool instances isolated in an owned
;;                 directory root.
;;   `bespoke'   — persistent named/dedicated/interactive/agentic instances
;;                 protected from automatic pool acquisition and cleanup.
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

(defconst sprite--conf-sprites-directory "sprites"
  "Name of the top-level sprites subdirectory under `user-emacs-directory'.")

(defconst sprite--state-subdir "sprite"
  "Subdirectory name under the state path where sprite state lives.")

(defconst sprite--instances-directory "instances"
  "Subdirectory under `sprite-state-root' for legacy instance layouts.")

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

(defconst sprite--lifecycle-env "SPRITE_LIFECYCLE"
  "Environment variable propagating a spawned worker's lifecycle class.")

(defconst sprite--valid-lifecycles '(ephemeral pool bespoke)
  "Valid explicit sprite lifecycle classes.")

(defcustom sprite-state-layout 'flat
  "Storage layout for untyped and bespoke instance state.
When `flat' (the default), untyped and bespoke state files live directly
under `sprite-state-root' with host and instance prefixes.
When `directory', each instance owns a dedicated directory hierarchy.
`ephemeral' and `pool' workers always use isolated owned directories
according to `sprite-directory-style' regardless of this setting."
  :type '(choice (const :tag "Flat (host-instance prefixes)" flat)
                 (const :tag "Directory (per-instance directories)" directory))
  :group 'sprite)

(defcustom sprite-directory-style 'state-grouped
  "Directory layout preset for isolated sprite worker roots.
Combines host and parent controller in a single flatter segment:
- `state-grouped' (default):
  `state/<host>-<parent[-user]>-sprites[-pool|-ephemeral]/<full-name>/'
- `sprites-flat':
  `sprites/<host>-<parent[-user]>-[pool-|ephemeral-]<full-name>/'
- `state-sprites-tree':
  `state/sprites/[pool/|ephemeral/]<host>-<parent[-user]>/<full-name>/'
- `instances' (legacy):
  `state/instances/<host>/<parent[-user]>/workers/<full-name>/'
- function `(FN HOST PARENT-SEG LIFECYCLE FULL-NAME)' returning a
  directory path inside `sprite-state-root' or `sprite-sprites-root'."
  :type '(choice (const :tag "State grouped" state-grouped)
                 (const :tag "Sprites flat" sprites-flat)
                 (const :tag "State sprites tree" state-sprites-tree)
                 (const :tag "Legacy instances" instances)
                 (function :tag "Custom resolver function"))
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

(defvar sprite--established-lifecycle nil
  "Established lifecycle class symbol for this process, or nil.")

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

(defun sprite--normalize-lifecycle (value)
  "Normalize lifecycle VALUE to `ephemeral', `pool', `bespoke', or nil.
Signals `user-error' for unrecognized values."
  (cond
   ((null value) nil)
   ((memq value sprite--valid-lifecycles) value)
   ((stringp value)
    (let ((trimmed (string-trim value)))
      (if (string-empty-p trimmed)
          nil
        (let ((sym (intern trimmed)))
          (if (memq sym sprite--valid-lifecycles)
              sym
            (user-error "Invalid sprite lifecycle: %S" value))))))
   (t (user-error "Invalid sprite lifecycle: %S" value))))

(defun sprite--effective-lifecycle ()
  "Return the established or environment lifecycle class for this process."
  (or sprite--established-lifecycle
      (when-let* ((env (getenv sprite--lifecycle-env))
                  ((not (string-empty-p env))))
        (sprite--normalize-lifecycle env))))

(defun sprite--lifecycle-isolated-p (lifecycle)
  "Return non-nil when LIFECYCLE requires an isolated owned directory root."
  (memq lifecycle '(ephemeral pool)))

(defun sprite--validate-instance-directory (dir)
  "Validate explicit instance directory DIR and return it with trailing slash.
Accepts paths canonically contained under `sprite-state-root' or
`sprite-sprites-root'."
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
    (unless (or (sprite--canonical-containment-p clean (sprite-state-root))
                (sprite--canonical-containment-p clean (sprite-sprites-root)))
      (user-error "Instance directory escapes state/sprites root: %s" dir))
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

(defun sprite--worker-root-for-style (style host parent-seg lifecycle full-name)
  "Compute the owned worker root directory under STYLE.
HOST and PARENT-SEG are validated path segments, LIFECYCLE is
`ephemeral', `pool', `bespoke', or nil, and FULL-NAME is validated."
  (let* ((norm (sprite--normalize-lifecycle lifecycle))
         (dir
         (pcase style
           ('state-grouped
            (let ((group (pcase norm
                           ('ephemeral (format "%s-%s-sprites-ephemeral" host parent-seg))
                           ('pool (format "%s-%s-sprites-pool" host parent-seg))
                           (_ (format "%s-%s-sprites" host parent-seg)))))
              (file-name-concat (sprite-state-root) group full-name)))
           ('sprites-flat
            (let ((leaf (pcase norm
                          ('ephemeral (format "%s-%s-ephemeral-%s" host parent-seg full-name))
                          ('pool (format "%s-%s-pool-%s" host parent-seg full-name))
                          (_ (format "%s-%s-%s" host parent-seg full-name)))))
              (file-name-concat (sprite-sprites-root) leaf)))
           ('state-sprites-tree
            (let ((hp (format "%s-%s" host parent-seg)))
              (if (memq norm '(ephemeral pool))
                  (file-name-concat (sprite-state-root)
                                    sprite--conf-sprites-directory
                                    (symbol-name norm)
                                    hp
                                    full-name)
                (file-name-concat (sprite-state-root)
                                  sprite--conf-sprites-directory
                                  hp
                                  full-name))))
           ('instances
            (file-name-concat (sprite-state-root)
                              sprite--instances-directory
                              host
                              parent-seg
                              sprite--workers-directory
                              full-name))
           ((pred functionp)
            (funcall style host parent-seg norm full-name))
           (_ (user-error "Invalid `sprite-directory-style': %S" style)))))
    (sprite--validate-instance-directory dir)))

(defun sprite--find-existing-worker-root (full-name)
  "Search all supported directory styles for an existing root for FULL-NAME.
Returns the validated directory path (with trailing slash), or nil."
  (when-let* ((parts (sprite--parse-full-name full-name)))
    (let ((host (sprite--validate-path-segment
                 (car (sprite-conf-host-and-instance)) "host name"))
          (parent-seg (sprite--instance-dir-segment (car parts)))
          (styles '(state-grouped sprites-flat state-sprites-tree instances))
          (lifecycles '(ephemeral pool nil))
          found)
      (cl-block search
        (when (functionp sprite-directory-style)
          (dolist (lc lifecycles)
            (let ((cand (ignore-errors
                          (sprite--worker-root-for-style
                           sprite-directory-style host parent-seg lc full-name))))
              (when (and cand (file-directory-p cand)
                         (not (file-symlink-p (directory-file-name cand))))
                (setq found cand)
                (cl-return-from search found)))))
        (dolist (style styles)
          (dolist (lc lifecycles)
            (let ((cand (sprite--worker-root-for-style
                         style host parent-seg lc full-name)))
              (when (and (file-directory-p cand)
                         (not (file-symlink-p (directory-file-name cand))))
                (setq found cand)
                (cl-return-from search found))))))
      found)))

(defun sprite--lifecycle-from-root-path (root)
  "Infer lifecycle class symbol from worker ROOT path name, or nil."
  (when (stringp root)
    (let* ((clean (directory-file-name (expand-file-name root)))
           (base (file-name-nondirectory clean))
           (parent (file-name-nondirectory
                    (directory-file-name (file-name-directory clean))))
           (grandparent (file-name-nondirectory
                         (directory-file-name
                          (file-name-directory
                           (directory-file-name (file-name-directory clean)))))))
      (cond
       ((or (string-suffix-p "-sprites-ephemeral" parent)
            (string-match-p "-ephemeral-" base)
            (equal grandparent "ephemeral"))
        'ephemeral)
       ((or (string-suffix-p "-sprites-pool" parent)
            (string-match-p "-pool-" base)
            (equal grandparent "pool"))
        'pool)
       (t nil)))))

(defun sprite--parse-sprites-flat-name (base host-prefix)
  "Parse `sprites-flat' dir BASE under HOST-PREFIX into (FULL LIFECYCLE).
Handles hyphenated host, parent, and unique-name segments."
  (when (string-prefix-p host-prefix base)
    (let ((rest (substring base (length host-prefix))))
      (cond
       ((string-match "-ephemeral-\\([^.]+\\.[0-9]+\\.[^.]+\\)\\'" rest)
        (list (match-string 1 rest) 'ephemeral))
       ((string-match "-pool-\\([^.]+\\.[0-9]+\\.[^.]+\\)\\'" rest)
        (list (match-string 1 rest) 'pool))
       (t
        (let ((pos 0) found)
          (while (and (not found) (string-match "-" rest pos))
            (let ((cand (substring rest (match-end 0)))
                  (parent-part (substring rest 0 (match-beginning 0))))
              (when (and (sprite--full-name-p cand)
                         (let ((p (car (sprite--parse-full-name cand))))
                           (or (equal parent-part p)
                               (string-prefix-p (concat p "-") parent-part))))
                (setq found (list cand nil))))
            (setq pos (match-end 0)))
          found))))))

(defun sprite--discover-worker-roots (&optional host parent-filter)
  "Scan all supported directory styles for worker roots.
When HOST is non-nil, restrict to HOST (defaults to current host).
When PARENT-FILTER is non-nil, restrict to sprites with that parent.
Returns plists with keys :name, :parent, :idx, :unique-name, :root-dir,
:state-dir, :lifecycle, :style, and :decommissioned without following
symlinks."
  (let* ((target-host (or host (car (sprite-conf-host-and-instance))))
         (host-prefix (concat target-host "-"))
         (state-root (sprite-state-root))
         (sprites-root (sprite-sprites-root))
         (seen (make-hash-table :test #'equal))
         result)
    (cl-labels
        ((record (full wroot style lc)
           (when-let* ((parts (sprite--parse-full-name full))
                       ((or (null parent-filter)
                            (equal parent-filter (car parts))))
                       (clean (directory-file-name (expand-file-name wroot)))
                       ((not (file-symlink-p clean)))
                       ((not (gethash clean seen))))
             (puthash clean t seen)
             (let* ((daemon-dir (file-name-concat clean sprite--instance-daemon-directory))
                    (inferred-lc (or lc (sprite--lifecycle-from-root-path clean))))
               (push (list :name full
                           :parent (nth 0 parts)
                           :idx (nth 1 parts)
                           :unique-name (nth 2 parts)
                           :root-dir (file-name-as-directory clean)
                           :state-dir daemon-dir
                           :lifecycle inferred-lc
                           :style style
                           :decommissioned
                           (file-exists-p
                            (file-name-concat daemon-dir "DECOMMISSIONED")))
                     result)))))
      ;; 1. state-grouped: state/<host>-<parent[-user]>-sprites[-pool|-ephemeral]/<full>/
      (when (and (file-directory-p state-root)
                 (not (file-symlink-p (directory-file-name state-root))))
        (dolist (dir (directory-files state-root t directory-files-no-dot-files-regexp))
          (let ((base (file-name-nondirectory dir)))
            (when (and (file-directory-p dir)
                       (not (file-symlink-p (directory-file-name dir)))
                       (string-prefix-p host-prefix base)
                       (string-match-p "-sprites\\(?:-pool\\|-ephemeral\\)?\\'" base))
              (let ((lc (cond ((string-suffix-p "-sprites-ephemeral" base) 'ephemeral)
                              ((string-suffix-p "-sprites-pool" base) 'pool)
                              (t nil))))
                (dolist (child (directory-files dir t directory-files-no-dot-files-regexp))
                  (when (and (file-directory-p child)
                             (not (file-symlink-p (directory-file-name child))))
                    (record (file-name-nondirectory child) child 'state-grouped lc))))))))
      ;; 2. state-sprites-tree: state/sprites/[pool/|ephemeral/]<host>-<parent[-user]>/<full>/
      (let ((tree-root (file-name-concat state-root sprite--conf-sprites-directory)))
        (when (and (file-directory-p tree-root)
                   (not (file-symlink-p (directory-file-name tree-root))))
          (dolist (entry (directory-files tree-root t directory-files-no-dot-files-regexp))
            (let ((ebase (file-name-nondirectory entry)))
              (when (and (file-directory-p entry)
                         (not (file-symlink-p (directory-file-name entry))))
                (cond
                 ((member ebase '("pool" "ephemeral"))
                  (let ((lc (intern ebase)))
                    (dolist (hp (directory-files entry t directory-files-no-dot-files-regexp))
                      (when (and (file-directory-p hp)
                                 (not (file-symlink-p (directory-file-name hp)))
                                 (string-prefix-p host-prefix (file-name-nondirectory hp)))
                        (dolist (child (directory-files hp t directory-files-no-dot-files-regexp))
                          (when (and (file-directory-p child)
                                     (not (file-symlink-p (directory-file-name child))))
                            (record (file-name-nondirectory child) child 'state-sprites-tree lc)))))))
                 ((string-prefix-p host-prefix ebase)
                  (dolist (child (directory-files entry t directory-files-no-dot-files-regexp))
                    (when (and (file-directory-p child)
                               (not (file-symlink-p (directory-file-name child))))
                      (record (file-name-nondirectory child) child 'state-sprites-tree nil))))))))))
      ;; 3. sprites-flat: sprites/<host>-<parent[-user]>-[pool-|ephemeral-]<full>/
      (when (and (file-directory-p sprites-root)
                 (not (file-symlink-p (directory-file-name sprites-root))))
        (dolist (entry (directory-files sprites-root t directory-files-no-dot-files-regexp))
          (when (and (file-directory-p entry)
                     (not (file-symlink-p (directory-file-name entry))))
            (when-let* ((parsed (sprite--parse-sprites-flat-name
                                 (file-name-nondirectory entry) host-prefix)))
              (record (nth 0 parsed) entry 'sprites-flat (nth 1 parsed))))))
      ;; 4. instances: state/instances/<host>/<parent[-user]>/workers/<full>/
      (let ((inst-host (file-name-concat state-root sprite--instances-directory target-host)))
        (when (and (file-directory-p inst-host)
                   (not (file-symlink-p (directory-file-name inst-host))))
          (dolist (ctrl (directory-files inst-host t directory-files-no-dot-files-regexp))
            (let ((workers (file-name-concat ctrl sprite--workers-directory)))
              (when (and (file-directory-p workers)
                         (not (file-symlink-p (directory-file-name workers))))
                (dolist (child (directory-files workers t directory-files-no-dot-files-regexp))
                  (when (and (file-directory-p child)
                             (not (file-symlink-p (directory-file-name child))))
                    (record (file-name-nondirectory child) child 'instances nil)))))))))
    (nreverse result)))

(defun sprite-instance-root (&optional full-name lifecycle)
  "Return the owned root directory for FULL-NAME, or the current instance.
When FULL-NAME is nil, honors an established root or environment
`SPRITE_INSTANCE_DIRECTORY' before resolving from host and instance ID.
Optional LIFECYCLE (`ephemeral', `pool', or `bespoke') selects the
lifecycle bucket under `sprite-directory-style'."
  (let ((own-id (cadr (sprite-conf-host-and-instance)))
        (host (sprite--validate-path-segment
               (car (sprite-conf-host-and-instance)) "host name")))
    (cond
     ((null full-name)
      (or sprite--established-instance-root
          (when-let* ((env-root (getenv sprite--instance-root-env))
                      ((not (string-empty-p env-root))))
            (sprite--validate-instance-directory env-root))
          (if-let* ((parts (sprite--parse-full-name own-id)))
              (sprite--worker-root-for-style
               sprite-directory-style
               host
               (sprite--instance-dir-segment (car parts))
               (or lifecycle (sprite--effective-lifecycle))
               (sprite--validate-path-segment own-id "sprite name"))
            (sprite--controller-root own-id))))
     ((and sprite--established-instance-root (equal full-name own-id))
      sprite--established-instance-root)
     (t
      (sprite--validate-path-segment full-name "instance name")
      (if-let* ((parts (sprite--parse-full-name full-name)))
          (sprite--worker-root-for-style
           sprite-directory-style
           host
           (sprite--instance-dir-segment (car parts))
           lifecycle
           full-name)
        (sprite--controller-root full-name))))))

(defun sprite-instance-state-directory (&optional full-name lifecycle)
  "Return the `state/' directory for FULL-NAME or the current instance.
Optional LIFECYCLE selects the directory bucket for isolated workers."
  (file-name-as-directory
   (file-name-concat (sprite-instance-root full-name lifecycle)
                     sprite--instance-state-directory)))

(defun sprite-instance-daemon-directory (&optional full-name lifecycle)
  "Return the `daemon/' directory for FULL-NAME or the current instance.
Optional LIFECYCLE selects the directory bucket for isolated workers."
  (file-name-as-directory
   (file-name-concat (sprite-instance-root full-name lifecycle)
                     sprite--instance-daemon-directory)))

(defun sprite-instance-config-directory (&optional full-name lifecycle)
  "Return the `config/' directory for FULL-NAME or the current instance.
Optional LIFECYCLE selects the directory bucket for isolated workers."
  (file-name-as-directory
   (file-name-concat (sprite-instance-root full-name lifecycle)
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
(defun sprite-sprites-root ()
  "Return the sprites directory under `user-emacs-directory', with trailing slash.
Used by the `sprites-flat' preset of `sprite-directory-style'."
  (file-name-as-directory
   (expand-file-name sprite--conf-sprites-directory user-emacs-directory)))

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

(cl-defun sprite-state-directory (&key full-name lifecycle)
  "Return state directory for sprite FULL-NAME, or sprite root if nil.
Optional LIFECYCLE (`ephemeral', `pool', or `bespoke') isolates workers
into owned directory roots under `sprite-directory-style'."
  (when full-name
    (sprite--validate-path-segment full-name "sprite name"))
  (let* ((lc (sprite--normalize-lifecycle lifecycle))
         (isolated (or (eq (sprite--effective-state-layout) 'directory)
                       (sprite--lifecycle-isolated-p lc))))
    (cond
     ((and full-name isolated)
      (directory-file-name (sprite-instance-daemon-directory full-name lc)))
     ((and full-name
           (when-let* ((existing (sprite--find-existing-worker-root full-name)))
             (directory-file-name
              (file-name-concat existing sprite--instance-daemon-directory)))))
     ((eq (sprite--effective-state-layout) 'directory)
      (file-name-as-directory
       (file-name-concat (sprite-instance-root) sprite--workers-directory)))
     (t
      (let ((base (file-name-as-directory (sprite-state-path sprite--state-subdir))))
        (if full-name
            (file-name-concat base full-name)
          base))))))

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
