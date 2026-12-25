;;; sprite-daemon.el --- Daemon orchestration, registry, and lifecycle for sprite -*- lexical-binding: t; -*-

;; Author: Sam Kleinman
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (seq "2.24") (map "3.0"))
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
;; sprite-daemon.el provides registry management, subprocess lifecycle,
;; communication, and interactive commands for sprite daemons.
;;
;; Entry points:
;;   `sprite-create'            — spawn a new sprite daemon
;;   `sprite-open-frame'        — open a frame connected to a sprite
;;   `with-sprite'               — evaluate a form in a sprite
;;   `sprite-get-next'          — get the next available sprite
;;   `sprite-get-or-create-next' — get or create a sprite
;;   `sprite-mode'              — global minor mode for registry persistence
;;

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'map)
(require 'sprite)

(declare-function sprite-direct-call-and-read "sprite-direct")
(declare-function sprite-direct-read-tcp-server-file "sprite-direct")
(declare-function sprite-system-add-on-idle "sprite-system")
(declare-function sprite-system-remove-on-idle "sprite-system")
(declare-function sprite-list "sprite-list")
(declare-function sprite-state--flat-files-for-instance "sprite-state" (full-name &optional state-dir host))
(defvar savehist-additional-variables)
(defvar savehist-mode)

;; server.el variables; server.el is loaded by any running daemon but may be
;; absent in batch/test contexts.
(defvar server-use-tcp)
(defvar server-auth-dir)
(defvar server-socket-dir)
(defvar server-name)

(defun sprite--live-p (s)
  "Return non-nil when S should appear in the overview list.
Provisional (unspawned) definitions are always live.
Full entries are live when not decommissioned."
  (or (sprite--provisional-p s)
      (not (sprite--decommissioned-p (sprite-name s)))))

;;;; Struct and registry

(cl-defstruct (sprite (:constructor sprite--make) (:copier nil))
  "Registry entry for a managed sprite daemon or discovered Emacs instance."
  name
  idx
  parent
  unique-name
  pid
  state-dir
  root-dir
  spawned-by
  start-time
  last-contact
  running-status
  startup       ; nil | 'sync | 'idle — non-nil marks a declared definition
  suspended     ; non-nil when explicitly stopped until manual resume/ensure
  lifecycle     ; nil | 'ephemeral | 'pool | 'bespoke
  tags          ; list of symbol tags (e.g. pool, fleet, dedicated, interactive, agentic)
  start-attempts ; consecutive failed start/recovery count
  last-failure  ; string describing most recent start/recovery error
  cooldown-until ; float-time timestamp before next automatic retry
  failure-reason ; symbol classifying failure
  origin        ; nil (managed) | 'self | 'external-daemon | 'external-process | 'other-sprite
  command-line  ; process command line string when discovered from OS
  server-type   ; nil | 'tcp | 'socket
  server-file)  ; socket or server-auth file path when discovered

(defcustom sprite-pool-tags '(pool fleet future)
  "Tags designating a sprite as usable for pool, fleet, or future dispatch."
  :type '(repeat symbol)
  :group 'sprite)

(defcustom sprite-dedicated-tags '(dedicated interactive agentic)
  "Tags designating a sprite as reserved for dedicated interactive/agentic use.
Sprites carrying any of these tags are excluded from pool reconciliation
and automatic fleet/next acquisition."
  :type '(repeat symbol)
  :group 'sprite)

(defcustom sprite-pool-require-tag nil
  "When non-nil, only sprites explicitly tagged with `sprite-pool-tags'
are eligible for pool reconciliation and automatic acquisition."
  :type 'boolean
  :group 'sprite)

(defun sprite--normalize-tags (tags)
  "Normalize TAGS (nil, symbol, string, or list) into a list of unique symbols."
  (let ((items (if (listp tags) tags (list tags)))
        result)
    (dolist (item items)
      (cond
       ((symbolp item)
        (when item (push item result)))
       ((stringp item)
        (let ((trimmed (string-trim item)))
          (unless (string-empty-p trimmed)
            (push (intern trimmed) result))))
       (t (user-error "Invalid sprite tag: %S" item))))
    (seq-uniq (nreverse result))))

(defun sprite--resolve-lifecycle (lifecycle tags startup)
  "Resolve lifecycle class from explicit LIFECYCLE, TAGS, and STARTUP.
Rejects combining `ephemeral' with bespoke tags or non-nil STARTUP."
  (let* ((explicit (sprite--normalize-lifecycle lifecycle))
         (norm-tags (sprite--normalize-tags tags))
         (has-bespoke-tag (seq-some (lambda (tag) (memq tag sprite-dedicated-tags))
                                    norm-tags))
         (has-ephemeral-tag (memq 'ephemeral norm-tags))
         (has-pool-tag (seq-some (lambda (tag) (memq tag sprite-pool-tags))
                                 norm-tags)))
    (when (and (or (eq explicit 'ephemeral) has-ephemeral-tag)
               (or has-bespoke-tag startup))
      (user-error "Cannot combine ephemeral lifecycle with bespoke tags or startup definition"))
    (cond
     (explicit explicit)
     ((or startup has-bespoke-tag) 'bespoke)
     (has-ephemeral-tag 'ephemeral)
     (has-pool-tag 'pool)
     (t nil))))

(defun sprite-effective-lifecycle (sprite-or-name)
  "Return lifecycle class (`ephemeral', `pool', `bespoke', or nil).
Accepts a `sprite' struct or a sprite name string.  Infers from tags,
startup definition, and root path when the raw `lifecycle' slot is nil."
  (when-let* ((s (if (sprite-p sprite-or-name)
                     sprite-or-name
                   (sprite--registry-get sprite-or-name))))
    (or (sprite-lifecycle s)
        (sprite--resolve-lifecycle nil (sprite-tags s) (sprite-startup s))
        (when-let* ((root (sprite-root-dir s)))
          (sprite--lifecycle-from-root-path root)))))

(defun sprite-ephemeral-p (sprite-or-name)
  "Return non-nil when SPRITE-OR-NAME has `ephemeral' lifecycle."
  (eq (sprite-effective-lifecycle sprite-or-name) 'ephemeral))

(defun sprite-bespoke-p (sprite-or-name)
  "Return non-nil when SPRITE-OR-NAME has `bespoke' lifecycle."
  (eq (sprite-effective-lifecycle sprite-or-name) 'bespoke))

(defun sprite--lifecycle-file (full-name &optional state-dir)
  "Return path to the LIFECYCLE metadata file for FULL-NAME."
  (file-name-concat (or state-dir (sprite-state-directory :full-name full-name))
                    "LIFECYCLE"))

(defun sprite--read-lifecycle-file (full-name &optional state-dir)
  "Read persisted lifecycle symbol from FULL-NAME's state dir, or nil."
  (let ((file (sprite--lifecycle-file full-name state-dir)))
    (when (and (file-regular-p file) (not (file-symlink-p file)))
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents file)
          (sprite--normalize-lifecycle (string-trim (buffer-string))))))))

(defun sprite--write-lifecycle-file (full-name lifecycle &optional state-dir)
  "Persist LIFECYCLE symbol into FULL-NAME's state dir when present."
  (let* ((norm (sprite--normalize-lifecycle lifecycle))
         (dir (or state-dir
                  (if norm
                      (sprite-state-directory :full-name full-name :lifecycle norm)
                    (sprite-state-directory :full-name full-name))))
         (file (sprite--lifecycle-file full-name dir)))
    (when (file-directory-p dir)
      (if norm
          (with-temp-file file
            (insert (symbol-name norm) "\n"))
        (when (file-exists-p file)
          (delete-file file))))
    norm))

(defun sprite--tags-file (full-name &optional state-dir)
  "Return path to the TAGS metadata file for FULL-NAME."
  (file-name-concat (or state-dir (sprite-state-directory :full-name full-name))
                    "TAGS"))

(defun sprite--read-tags-file (full-name &optional state-dir)
  "Read persisted tags list from FULL-NAME's state dir, or nil."
  (let ((file (sprite--tags-file full-name state-dir)))
    (when (and (file-regular-p file) (not (file-symlink-p file)))
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents file)
          (sprite--normalize-tags (read (current-buffer))))))))

(defun sprite--write-tags-file (full-name tags &optional state-dir)
  "Persist normalized TAGS list into FULL-NAME's state dir when present."
  (let ((dir (or state-dir (sprite-state-directory :full-name full-name)))
        (file (sprite--tags-file full-name state-dir))
        (norm (sprite--normalize-tags tags)))
    (when (file-directory-p dir)
      (if norm
          (with-temp-file file
            (prin1 norm (current-buffer))
            (insert "\n"))
        (when (file-exists-p file)
          (delete-file file))))
    norm))

(defvar sprite--registry (make-hash-table :test #'equal)
  "In-memory registry mapping full-name strings to `sprite' structs.")

(defun sprite--registry-get (name)
  "Return the sprite struct for NAME, or nil."
  (map-elt sprite--registry name))

(defun sprite--registry-put (s)
  "Store sprite struct S in the registry under its name."
  (setf (map-elt sprite--registry (sprite-name s)) s))

(defun sprite--registry-remove (name)
  "Remove the registry entry for NAME."
  (map-delete sprite--registry name))

(defun sprite--registry-all ()
  "Return a list of all sprite structs in the registry."
  (map-values sprite--registry))

(defvar sprite--registry-saved nil
  "Serialized registry for savehist persistence.
A list of plists; populated by `sprite--registry-serialize'.")

(defun sprite--struct-to-plist (s)
  "Convert sprite struct S to a plist for serialization."
  (list :name (sprite-name s)
        :idx (sprite-idx s)
        :parent (sprite-parent s)
        :unique-name (sprite-unique-name s)
        :pid (sprite-pid s)
        :state-dir (sprite-state-dir s)
        :root-dir (sprite-root-dir s)
        :spawned-by (sprite-spawned-by s)
        :start-time (sprite-start-time s)
        :last-contact (sprite-last-contact s)
        :startup (sprite-startup s)
        :suspended (sprite-suspended s)
        :lifecycle (sprite-lifecycle s)
        :tags (sprite-tags s)
        :start-attempts (sprite-start-attempts s)
        :last-failure (sprite-last-failure s)
        :cooldown-until (sprite-cooldown-until s)
        :failure-reason (sprite-failure-reason s)))

(defun sprite--plist-to-struct (plist)
  "Reconstruct a sprite struct from PLIST."
  (sprite--make
   :name (plist-get plist :name)
   :idx (plist-get plist :idx)
   :parent (plist-get plist :parent)
   :unique-name (plist-get plist :unique-name)
   :pid (plist-get plist :pid)
   :state-dir (plist-get plist :state-dir)
   :root-dir (plist-get plist :root-dir)
   :spawned-by (plist-get plist :spawned-by)
   :start-time (plist-get plist :start-time)
   :last-contact (plist-get plist :last-contact)
   :startup (plist-get plist :startup)
   :suspended (plist-get plist :suspended)
   :lifecycle (sprite--normalize-lifecycle (plist-get plist :lifecycle))
   :tags (sprite--normalize-tags (plist-get plist :tags))
   :start-attempts (plist-get plist :start-attempts)
   :last-failure (plist-get plist :last-failure)
   :cooldown-until (plist-get plist :cooldown-until)
   :failure-reason (plist-get plist :failure-reason)))

(defun sprite--registry-serialize ()
  "Serialize the registry to `sprite--registry-saved' for savehist."
  (setq sprite--registry-saved
        (seq-map #'sprite--struct-to-plist (sprite--registry-all))))

(defun sprite--registry-deserialize ()
  "Restore the registry hash table from `sprite--registry-saved'."
  (setq sprite--registry (make-hash-table :test #'equal))
  (seq-do (lambda (plist)
            (sprite--registry-put (sprite--plist-to-struct plist)))
          (or sprite--registry-saved nil)))

(defun sprite--discover-state-dirs ()
  "Return full-name strings for all sprite state directories on disk.
Scans both legacy `sprite-state-directory' and all supported directory
styles for the current parent instance."
  (let ((self (sprite-instance-name))
        (found (make-hash-table :test #'equal)))
    (when (file-directory-p (sprite-state-directory))
      (dolist (name (directory-files (sprite-state-directory) nil nil t))
        (when (sprite--full-name-p name)
          (puthash name t found))))
    (dolist (wr (sprite--discover-worker-roots nil self))
      (puthash (plist-get wr :name) t found))
    (sort (map-keys found) #'string<)))

(defun sprite--decommissioned-p (full-name)
  "Return t if the DECOMMISSIONED marker file exists for FULL-NAME."
  (let* ((s (sprite--registry-get full-name))
         (state-dir (or (and s (sprite-state-dir s))
                        (sprite-state-directory :full-name full-name))))
    (file-exists-p (file-name-concat state-dir "DECOMMISSIONED"))))

(defun sprite--write-decommissioned-file (full-name)
  "Write the DECOMMISSIONED marker file for FULL-NAME, returning t on success."
  (condition-case _
      (let* ((s (sprite--registry-get full-name))
             (state-dir (or (and s (sprite-state-dir s))
                            (sprite-state-directory :full-name full-name))))
        (write-region "" nil (file-name-concat state-dir "DECOMMISSIONED"))
        t)
    (error nil)))

(defun sprite--allocated-indices (parent &optional unique-name include-decommissioned)
  "Return list of idx integers in use for PARENT.
When UNIQUE-NAME is non-nil, restrict to entries matching
\(PARENT, UNIQUE-NAME) across both `sprite--registry-all' and
`sprite--discover-state-dirs'.  When INCLUDE-DECOMMISSIONED is non-nil,
include un-wiped DECOMMISSIONED tombstones."
  (let ((seen (make-hash-table :test #'eql)))
    (cl-labels
        ((record (full)
           (when-let* ((parts (sprite--parse-full-name full))
                       ((equal parent (car parts)))
                       ((or (null unique-name)
                            (equal unique-name (caddr parts))))
                       ((or include-decommissioned
                            (not (sprite--decommissioned-p full)))))
             (puthash (cadr parts) t seen))))
      (dolist (full (sprite--discover-state-dirs))
        (record full))
      (when unique-name
        (dolist (s (sprite--registry-all))
          (when (sprite--full-name-p (sprite-name s))
            (record (sprite-name s))))))
    (sort (map-keys seen) #'<)))

(defun sprite--next-idx (parent &optional unique-name)
  "Return the lowest non-negative integer index not in use for PARENT.
When UNIQUE-NAME is non-nil, scope allocation to (PARENT, UNIQUE-NAME)
across registry and disk, including un-wiped DECOMMISSIONED tombstones."
  (let ((used (if unique-name
                  (sprite--allocated-indices parent unique-name t)
                (sprite--allocated-indices parent)))
        (n 0))
    (while (member n used)
      (setq n (1+ n)))
    n))

(defun sprite--make-from-state-dir (full-name)
  "Create minimal sprite struct from discovered state directory FULL-NAME."
  (if-let* ((parts (sprite--parse-full-name full-name)))
    (let* ((parent (nth 0 parts))
           (idx (nth 1 parts))
           (unique-name (nth 2 parts))
           (existing-root (sprite--find-existing-worker-root full-name))
           (dir-mode (or existing-root
                         (eq (sprite--effective-state-layout) 'directory)))
           (root-dir (or existing-root
                         (when dir-mode (sprite-instance-root full-name))))
           (state-dir (if root-dir
                          (directory-file-name
                           (file-name-concat root-dir sprite--instance-daemon-directory))
                        (sprite-state-directory :full-name full-name)))
           (tags (sprite--read-tags-file full-name state-dir))
           (lc (or (sprite--read-lifecycle-file full-name state-dir)
                   (when root-dir (sprite--lifecycle-from-root-path root-dir))
                   (sprite--resolve-lifecycle nil tags nil))))
      (sprite--make :name full-name
                    :idx idx
                    :parent parent
                    :unique-name unique-name
                    :state-dir state-dir
                    :root-dir root-dir
                    :lifecycle lc
                    :tags tags))
    (error "Cannot parse sprite name: %s" full-name)))

(defun sprite--discover-and-sync-registry ()
  "Reconcile the registry with the filesystem.
Adds discovered sprite not in the registry.  Does not remove entries."
  (seq-do (lambda (name)
            (unless (sprite--registry-get name)
              (sprite--registry-put (sprite--make-from-state-dir name))))
          (sprite--discover-state-dirs)))

;;;; System-wide Emacs instance discovery

(defun sprite--parse-emacs-args (args)
  "Parse Emacs command-line ARGS string into an instance metadata plist.
Returns `(:daemon-name NAME :daemon-p BOOL :instance-id ID :batch-p BOOL)'."
  (let ((s (or args ""))
        daemon-name daemon-p instance-id batch-p)
    (when (string-match-p "\\(?:\\`\\|[ \t]\\)--batch\\(?:[ \t]\\|\\'\\)" s)
      (setq batch-p t))
    (cond
     ((string-match "--\\(?:bg-\\|fg-\\)?daemon=\\([^ \t]+\\)" s)
      (setq daemon-p t
            daemon-name (match-string 1 s)))
     ((string-match-p "\\(?:\\`\\|[ \t]\\)--\\(?:bg-\\|fg-\\)?daemon\\(?:[ \t]\\|\\'\\)" s)
      (setq daemon-p t
            daemon-name "server")))
    (when (string-match "--id\\(?:=\\|[ \t]+\\)\\([^ \t]+\\)" s)
      (setq instance-id (match-string 1 s)))
    (list :daemon-name daemon-name
          :daemon-p daemon-p
          :instance-id instance-id
          :batch-p batch-p)))

(defun sprite--list-emacs-processes ()
  "Return plists describing running non-batch Emacs processes for this user.
Uses built-in `list-system-processes' and `process-attributes' without
shelling out to external binaries."
  (let ((me (user-login-name))
        result)
    (dolist (pid (list-system-processes))
      (when-let* ((attrs (process-attributes pid))
                  (comm (alist-get 'comm attrs))
                  ((string-match-p "\\`emacs\\(?:-\\|\\.\\|\\'\\)" comm))
                  (owner (alist-get 'user attrs))
                  ((or (null owner) (equal owner me))))
        (let* ((args (or (alist-get 'args attrs) ""))
               (parsed (sprite--parse-emacs-args args))
               (etime (alist-get 'etime attrs))
               (start (when etime (time-subtract (current-time) etime))))
          (unless (plist-get parsed :batch-p)
            (push (list :pid pid
                        :name (or (plist-get parsed :daemon-name)
                                  (plist-get parsed :instance-id))
                        :daemon-p (plist-get parsed :daemon-p)
                        :args args
                        :start-time start)
                  result)))))
    (nreverse result)))

(defun sprite--discover-server-endpoints ()
  "Discover Emacs server sockets and TCP auth files on this host.
Returns a list of plists `(:name :server-type :server-file :live)'."
  (let ((auth-dir (or (bound-and-true-p server-auth-dir)
                      (locate-user-emacs-file "server")))
        (sock-dir (or (bound-and-true-p server-socket-dir)
                      (expand-file-name (format "emacs%d" (user-uid))
                                        (or (getenv "XDG_RUNTIME_DIR")
                                            temporary-file-directory))))
        endpoints)
    (when (and auth-dir (file-directory-p auth-dir))
      (dolist (file (directory-files auth-dir t directory-files-no-dot-files-regexp))
        (when (file-regular-p file)
          (push (list :name (file-name-nondirectory file)
                      :server-type 'tcp
                      :server-file file
                      :live (not (sprite--server-file-refused-p file)))
                endpoints))))
    (when (and sock-dir (file-directory-p sock-dir))
      (dolist (file (directory-files sock-dir t directory-files-no-dot-files-regexp))
        (when (eq 'socket (file-attribute-type (file-attributes file)))
          (push (list :name (file-name-nondirectory file)
                      :server-type 'socket
                      :server-file file
                      :live t)
                endpoints))))
    (nreverse endpoints)))

(defun sprite--discover-other-state-dirs ()
  "Discover sprite state directories belonging to other parent daemons.
Scans sibling `*-sprite' directories under `sprite-state-root', and all
supported worker directory styles (`state-grouped', `sprites-flat',
`state-sprites-tree', and `instances')."
  (let* ((root (sprite-state-root))
         (self (sprite-instance-name))
         (own-dir (file-name-as-directory (expand-file-name (sprite-state-directory))))
         (host (car (sprite-conf-host-and-instance)))
         (prefix (concat host "-"))
         (seen (make-hash-table :test #'equal))
         result)
    (when (file-directory-p root)
      (dolist (dir (directory-files root t directory-files-no-dot-files-regexp))
        (let ((base (file-name-nondirectory dir))
              (dir-slash (file-name-as-directory (expand-file-name dir))))
          (when (and (file-directory-p dir)
                     (not (file-symlink-p (directory-file-name dir)))
                     (not (equal dir-slash own-dir))
                     (string-prefix-p prefix base)
                     (string-match-p "-sprite\\(?:-.*\\)?\\'" base)
                     (not (string-match-p "-sprites\\(?:-pool\\|-ephemeral\\)?\\'" base)))
            (dolist (child (directory-files dir nil nil t))
              (when-let* ((parts (sprite--parse-full-name child))
                          ((not (gethash child seen))))
                (puthash child t seen)
                (let ((cdir (file-name-concat dir-slash child)))
                  (push (list :name child
                              :parent (nth 0 parts)
                              :idx (nth 1 parts)
                              :unique-name (nth 2 parts)
                              :state-dir cdir
                              :decommissioned
                              (file-exists-p
                               (file-name-concat cdir "DECOMMISSIONED")))
                        result))))))))
    (dolist (wr (sprite--discover-worker-roots host))
      (let ((name (plist-get wr :name))
            (parent (plist-get wr :parent)))
        (when (and (not (equal parent self))
                   (not (gethash name seen)))
          (puthash name t seen)
          (push wr result))))
    (nreverse result)))

(defun sprite--merge-process-and-endpoint (s proc ep)
  "Enrich sprite struct S with process PLIST PROC and server endpoint EP."
  (when proc
    (unless (sprite-pid s)
      (setf (sprite-pid s) (plist-get proc :pid)))
    (unless (sprite-start-time s)
      (setf (sprite-start-time s) (plist-get proc :start-time)))
    (unless (sprite-command-line s)
      (setf (sprite-command-line s) (plist-get proc :args)))
    (when (and (null (sprite-running-status s))
               (plist-get proc :pid))
      (setf (sprite-running-status s) 'running)))
  (when ep
    (unless (sprite-server-type s)
      (setf (sprite-server-type s) (plist-get ep :server-type)))
    (unless (sprite-server-file s)
      (setf (sprite-server-file s) (plist-get ep :server-file)))
    (when (null (sprite-running-status s))
      (setf (sprite-running-status s)
            (if (plist-get ep :live) 'running 'dead))))
  s)

(defun sprite--discover-endpoints-fast ()
  "Discover Emacs server sockets and TCP auth files without network probes."
  (let ((auth-dir (or (bound-and-true-p server-auth-dir)
                      (locate-user-emacs-file "server")))
        (sock-dir (or (bound-and-true-p server-socket-dir)
                      (expand-file-name (format "emacs%d" (user-uid))
                                        (or (getenv "XDG_RUNTIME_DIR")
                                            temporary-file-directory))))
        endpoints)
    (when (and auth-dir (file-directory-p auth-dir))
      (dolist (file (directory-files auth-dir t directory-files-no-dot-files-regexp))
        (when (file-regular-p file)
          (push (list :name (file-name-nondirectory file)
                      :server-type 'tcp
                      :server-file file
                      :live nil)
                endpoints))))
    (when (and sock-dir (file-directory-p sock-dir))
      (dolist (file (directory-files sock-dir t directory-files-no-dot-files-regexp))
        (when (eq 'socket (file-attribute-type (file-attributes file)))
          (push (list :name (file-name-nondirectory file)
                      :server-type 'socket
                      :server-file file
                      :live nil)
                endpoints))))
    (nreverse endpoints)))

(defun sprite--discover-instances-with-endpoints (endpoints &optional include-decommissioned)
  "Build `sprite' structs for all visible instances using ENDPOINTS."
  (sprite--discover-and-sync-registry)
  (let* ((self-name (sprite-instance-name))
         (self-pid (emacs-pid))
         (procs (sprite--list-emacs-processes))
         (other-dirs (sprite--discover-other-state-dirs))
         (proc-by-name (make-hash-table :test #'equal))
         (proc-by-pid (make-hash-table :test #'eql))
         (ep-by-name (make-hash-table :test #'equal))
         (seen (make-hash-table :test #'equal))
         (entries nil))
    (dolist (p procs)
      (setf (map-elt proc-by-pid (plist-get p :pid)) p)
      (when-let* ((pname (plist-get p :name)))
        (unless (map-elt proc-by-name pname)
          (setf (map-elt proc-by-name pname) p))))
    (dolist (ep endpoints)
      (let ((ename (plist-get ep :name)))
        (when (or (not (map-elt ep-by-name ename))
                  (plist-get ep :live))
          (setf (map-elt ep-by-name ename) ep))))
    ;; 1. Current instance ('self).
    (let* ((self-proc (or (map-elt proc-by-pid self-pid)
                          (map-elt proc-by-name self-name)))
           (self-ep (map-elt ep-by-name self-name))
           (self-entry (sprite--make
                        :name self-name
                        :idx nil
                        :parent nil
                        :unique-name self-name
                        :pid self-pid
                        :start-time (and (boundp 'before-init-time) before-init-time)
                        :running-status 'running
                        :origin 'self)))
      (sprite--merge-process-and-endpoint self-entry self-proc self-ep)
      (setf (map-elt seen self-name) t)
      (when self-pid (setf (map-elt seen self-pid) t))
      (push self-entry entries))
    ;; 2. Managed sprites belonging to current parent.
    (dolist (s (sprite--registry-all))
      (when (and (equal (sprite-parent s) self-name)
                 (or include-decommissioned (sprite--live-p s)))
        (let ((copy (sprite--make
                     :name (sprite-name s)
                     :idx (sprite-idx s)
                     :parent (sprite-parent s)
                     :unique-name (sprite-unique-name s)
                     :pid (sprite-pid s)
                     :state-dir (sprite-state-dir s)
                     :root-dir (sprite-root-dir s)
                     :spawned-by (sprite-spawned-by s)
                     :start-time (sprite-start-time s)
                     :last-contact (sprite-last-contact s)
                     :running-status (sprite-running-status s)
                     :startup (sprite-startup s)
                     :suspended (sprite-suspended s)
                     :lifecycle (sprite-effective-lifecycle s)
                     :tags (copy-sequence (sprite-tags s))
                     :origin nil)))
          (sprite--merge-process-and-endpoint
           copy
           (map-elt proc-by-name (sprite-name s))
           (map-elt ep-by-name (sprite-name s)))
          (setf (map-elt seen (sprite-name s)) t)
          (when (sprite-pid copy)
            (setf (map-elt seen (sprite-pid copy)) t))
          (push copy entries))))
    ;; 3. Other daemons' sprites from sibling state dirs, processes, or endpoints.
    (dolist (od other-dirs)
      (let ((name (plist-get od :name))
            (decomm (plist-get od :decommissioned)))
        (when (and (not (map-elt seen name))
                   (or include-decommissioned (not decomm)))
          (let ((s (sprite--make
                    :name name
                    :idx (plist-get od :idx)
                    :parent (plist-get od :parent)
                    :unique-name (plist-get od :unique-name)
                    :state-dir (plist-get od :state-dir)
                    :root-dir (plist-get od :root-dir)
                    :lifecycle (plist-get od :lifecycle)
                    :running-status (when decomm 'decommissioned)
                    :origin 'other-sprite)))
            (sprite--merge-process-and-endpoint
             s (map-elt proc-by-name name) (map-elt ep-by-name name))
            (setf (map-elt seen name) t)
            (when (sprite-pid s) (setf (map-elt seen (sprite-pid s)) t))
            (push s entries)))))
    ;; 4. Running processes or server endpoints not yet accounted for.
    (dolist (p procs)
      (let ((pid (plist-get p :pid))
            (pname (plist-get p :name)))
        (unless (or (map-elt seen pid)
                    (and pname (map-elt seen pname)))
          (let* ((parts (and pname (sprite--parse-full-name pname)))
                 (origin (cond
                          (parts 'other-sprite)
                          ((plist-get p :daemon-p) 'external-daemon)
                          (t 'external-process)))
                 (display-name (or pname (format "emacs[pid:%d]" pid)))
                 (s (sprite--make
                     :name display-name
                     :idx (and parts (nth 1 parts))
                     :parent (and parts (nth 0 parts))
                     :unique-name (or (and parts (nth 2 parts)) display-name)
                     :pid pid
                     :start-time (plist-get p :start-time)
                     :running-status 'running
                     :command-line (plist-get p :args)
                     :origin origin)))
            (when pname
              (sprite--merge-process-and-endpoint s nil (map-elt ep-by-name pname))
              (setf (map-elt seen pname) t))
            (setf (map-elt seen pid) t)
            (push s entries)))))
    ;; 5. Server endpoints with no matching process (e.g. stale or unreachable).
    (dolist (ep endpoints)
      (let ((ename (plist-get ep :name)))
        (unless (map-elt seen ename)
          (let* ((parts (sprite--parse-full-name ename))
                 (origin (if parts 'other-sprite 'external-daemon))
                 (s (sprite--make
                     :name ename
                     :idx (and parts (nth 1 parts))
                     :parent (and parts (nth 0 parts))
                     :unique-name (or (and parts (nth 2 parts)) ename)
                     :running-status (if (plist-get ep :live) 'running 'dead)
                     :server-type (plist-get ep :server-type)
                     :server-file (plist-get ep :server-file)
                     :origin origin)))
            (setf (map-elt seen ename) t)
            (push s entries)))))
    (nreverse entries)))

(defun sprite-discover-all-instances (&optional include-decommissioned)
  "Return `sprite' structs for all Emacs instances visible on this system.
Includes the current instance (`origin' `'self'), this instance's managed
sprites (`origin' nil), other daemons' sprites (`origin' `'other-sprite'),
external Emacs daemons (`origin' `'external-daemon'), and standalone
external Emacs processes (`origin' `'external-process').
Does not mutate `sprite--registry'.  When INCLUDE-DECOMMISSIONED is
non-nil, include decommissioned sprites for this and other daemons."
  (sprite--discover-instances-with-endpoints
   (sprite--discover-server-endpoints) include-decommissioned))

(defun sprite-discover-all-instances-fast (&optional include-decommissioned)
  "Return `sprite' structs without TCP probes or `emacsclient' calls.
Non-blocking counterpart to `sprite-discover-all-instances' suitable for
immediate UI rendering."
  (sprite--discover-instances-with-endpoints
   (sprite--discover-endpoints-fast) include-decommissioned))

;;;; Definitions — declared sub-sprite instances

(defun sprite--provisional-p (s)
  "Return non-nil when S is a declared definition not yet spawned.
Provisional entries carry a `startup' value but have no numeric index."
  (and (sprite-startup s) (null (sprite-idx s))))

(cl-defun sprite-define (&key unique-name (parent (sprite-instance-name)) (startup 'idle) tags lifecycle)
  "Declare that a sprite named UNIQUE-NAME should exist under PARENT.
STARTUP controls creation when absent:
  `sync'  — create immediately when `sprite-defs-activate' runs.
  `idle'  — create on the next Emacs idle period after activation.
Optional TAGS attaches role tags (e.g. `pool' or `dedicated').
Optional LIFECYCLE sets the lifecycle class; `ephemeral' is rejected.
Definitions persist across sessions via savehist.  Returns the
provisional sprite struct."
  (unless unique-name
    (user-error "sprite-define: :unique-name is required"))
  (let* ((norm-tags (sprite--normalize-tags tags))
         (lc (sprite--resolve-lifecycle lifecycle norm-tags startup))
         (key (format "%s.%s" parent unique-name))
         (s (or (sprite--registry-get key)
                (sprite--make :name key :parent parent :unique-name unique-name))))
    (setf (sprite-startup s) startup)
    (setf (sprite-lifecycle s) lc)
    (when norm-tags
      (setf (sprite-tags s) norm-tags))
    (sprite--registry-put s)
    s))

(defun sprite--definition-needs-idle-p (s self)
  "Return non-nil when definition S for SELF still awaits idle activation."
  (and (equal (sprite-parent s) self)
       (not (sprite-ephemeral-p s))
       (or (and (sprite--provisional-p s) (eq (sprite-startup s) 'idle))
           (and (sprite--full-name-p (sprite-name s))
                (eq (sprite-startup s) 'idle)
                (not (sprite-suspended s))
                (not (sprite--decommissioned-p (sprite-name s)))
                (not (sprite--starting-p (sprite-name s)))
                (not (sprite--running-p (sprite-name s)))))))

(defun sprite--ensure-promoted-definition (s)
  "Ensure promoted definition S is running when eligible for its startup policy."
  (let ((full (sprite-name s)))
    (cond
     ((or (sprite-suspended s) (sprite--decommissioned-p full)) nil)
     ((sprite--running-p full) nil)
     ((eq (sprite-startup s) 'sync)
      (condition-case err
          (sprite-ensure-running full)
        (error
         (display-warning 'sprite
                          (format "Failed to activate definition %s: %s"
                                  full (error-message-string err))
                          :warning))))
     ((eq (sprite-startup s) 'idle)
      (require 'sprite-system)
      (sprite-system-add-on-idle #'sprite-defs-activate-idle-check)))))

(defun sprite-defs-activate ()
  "Reconcile declared definitions with the running instance.
Promotes matching provisional definitions, ensures eligible stopped
definitions according to their `startup' policy, and skips suspended or
decommissioned sprites."
  (let ((self (sprite-instance-name)))
    (seq-do
     (lambda (s)
       (when (and (sprite--provisional-p s) (equal (sprite-parent s) self))
         (let ((match (seq-find (lambda (r)
                                  (and (sprite--full-name-p (sprite-name r))
                                       (equal (sprite-parent r) (sprite-parent s))
                                       (equal (sprite-unique-name r) (sprite-unique-name s))))
                                (sprite--registry-all))))
           (cond
            (match
             (setf (sprite-startup match) (sprite-startup s))
             (when (sprite-tags s)
               (setf (sprite-tags match)
                     (seq-uniq (append (sprite-tags match) (sprite-tags s))))
               (sprite--write-tags-file (sprite-name match) (sprite-tags match)))
             (sprite--registry-remove (sprite-name s)))
            ((eq (sprite-startup s) 'sync)
             (let ((new-s (sprite-create (sprite-unique-name s)
                                         :tags (sprite-tags s))))
               (setf (sprite-startup new-s) (sprite-startup s))
               (sprite--registry-put new-s)
               (sprite--registry-remove (sprite-name s))))
            (t
             (require 'sprite-system)
             (sprite-system-add-on-idle #'sprite-defs-activate-idle-check))))))
     (sprite--registry-all))
    (seq-do
     (lambda (r)
       (when (and (sprite--full-name-p (sprite-name r))
                  (sprite-startup r)
                  (not (sprite-ephemeral-p r))
                  (equal (sprite-parent r) self))
         (sprite--ensure-promoted-definition r)))
     (sprite--registry-all))))

(defun sprite-defs-activate-idle-check ()
  "Idle hook: activate pending definitions; deregister when none remain."
  (let ((self (sprite-instance-name)))
    (seq-do
     (lambda (s)
       (when (and (equal (sprite-parent s) self)
                  (eq (sprite-startup s) 'idle))
         (cond
          ((sprite--provisional-p s)
           (let ((match (seq-find (lambda (r)
                                    (and (sprite--full-name-p (sprite-name r))
                                         (equal (sprite-parent r) self)
                                         (equal (sprite-unique-name r)
                                                (sprite-unique-name s))))
                                  (sprite--registry-all))))
             (if match
                 (progn
                   (setf (sprite-startup match) 'idle)
                   (when (sprite-tags s)
                     (setf (sprite-tags match)
                           (seq-uniq (append (sprite-tags match) (sprite-tags s))))
                     (sprite--write-tags-file (sprite-name match) (sprite-tags match)))
                   (sprite--registry-remove (sprite-name s))
                   (unless (or (sprite-suspended match)
                               (sprite--decommissioned-p (sprite-name match))
                               (sprite--running-p (sprite-name match)))
                     (ignore-errors (sprite-ensure-running (sprite-name match)))))
               (let ((new-s (sprite-create (sprite-unique-name s)
                                           :tags (sprite-tags s))))
                 (setf (sprite-startup new-s) 'idle)
                 (sprite--registry-put new-s)
                 (sprite--registry-remove (sprite-name s))))))
          ((and (sprite--full-name-p (sprite-name s))
                (not (sprite-suspended s))
                (not (sprite--decommissioned-p (sprite-name s)))
                (not (sprite--running-p (sprite-name s))))
           (ignore-errors (sprite-ensure-running (sprite-name s)))))))
     (sprite--registry-all))
    (unless (seq-some (lambda (s) (sprite--definition-needs-idle-p s self))
                      (sprite--registry-all))
      (require 'sprite-system)
      (sprite-system-remove-on-idle #'sprite-defs-activate-idle-check))))

;;;; Communication and eval

(defcustom sprite-communication-backend 'emacsclient
  "Transport used for sprite eval calls.
`emacsclient' shells out to the emacsclient binary (default, matches
current behaviour).  `direct' speaks the server wire protocol over a
socket via sprite-direct.el, with no subprocess."
  :type '(choice (const emacsclient) (const direct))
  :group 'sprite)

(defcustom sprite-communication-fallback nil
  "When non-nil, retry with the other backend after a failed direct call.
Only applies when `sprite-communication-backend' is `direct': a failed
socket connection retries once via emacsclient before giving up."
  :type 'boolean
  :group 'sprite)

(defconst sprite--log-time-format "%H:%M:%S"
  "Format string for timestamps in sprite log buffers.")

(defun sprite--log-buffer-name (name)
  "Return the name of the log buffer for sprite NAME."
  (format "*sprite:%s*" name))

(defun sprite--log (name direction content)
  "Log a message to the sprite NAME log buffer.
DIRECTION is the symbol `sent' or `received'.  CONTENT is a string."
  (with-current-buffer (get-buffer-create (sprite--log-buffer-name name))
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert (propertize (format "%s" direction) 'face 'bold))
      (insert (format " [%s]: %s\n"
                      (format-time-string sprite--log-time-format)
                      content)))))

(defun sprite--emacsclient-address-args (target)
  "Return the emacsclient CLI arguments that address TARGET.
TARGET may be a `sprite' struct or a server name string.  When TARGET is
a struct carrying an explicit `server-type', honor it (`--server-file'
for `tcp', `--socket-name' for `socket'); otherwise fall back to
`server-use-tcp'."
  (let* ((s (and (sprite-p target) target))
         (stype (and s (sprite-server-type s)))
         (sfile (and s (sprite-server-file s)))
         (name (sprite--target-name target)))
    (cond
     ((eq stype 'tcp)
      (list "--server-file" (or sfile name)))
     ((eq stype 'socket)
      (list "--socket-name" (or sfile name)))
     ((bound-and-true-p server-use-tcp)
      (list "--server-file" name))
     (t
      (list "--socket-name" name)))))

(cl-defun sprite--call (name form &key buffer)
  "The single site where emacsclient is invoked for eval-based communication.
Evaluates FORM in sprite NAME; captures output in BUFFER when non-nil.
Returns the emacsclient exit code."
  (apply #'call-process "emacsclient" nil buffer nil
         (append (sprite--emacsclient-address-args name)
                 (list "--eval" (format "%S" form)))))

(defun sprite--call-and-read-emacsclient (name form)
  "Invoke emacsclient against NAME evaluating FORM; return the read result.
Returns the read Lisp value on success, nil if the call fails or output is
unreadable.  Process errors propagate to the caller."
  (with-temp-buffer
    (when (= 0 (sprite--call name form :buffer (current-buffer)))
      (condition-case _ (read (buffer-string))
        (error nil)))))
(defun sprite--call-and-read-direct (name form)
  "Evaluate FORM in sprite NAME using the direct-socket backend."
  (require 'sprite-direct)
  (sprite-direct-call-and-read (sprite--direct-target name) form))

(defun sprite--call-and-read (name form)
  "Evaluate FORM in sprite NAME using `sprite-communication-backend'.
Falls back to the emacsclient backend once when the direct backend
fails and `sprite-communication-fallback' is non-nil."
  (pcase sprite-communication-backend
    ('direct
     (or (sprite--call-and-read-direct name form)
         (when sprite-communication-fallback
           (sprite--call-and-read-emacsclient name form))))
    (_ (sprite--call-and-read-emacsclient name form))))

(cl-defmacro with-sprite (name form &key log)
  "Evaluate FORM in sprite NAME via emacsclient.
Returns the read result, or nil if the connection fails.
LOG enables logging of the exchange.
Updates last-contact when a non-nil result is received."
  (declare (indent 1))
  (let ((gname (make-symbol "name"))
        (gresult (make-symbol "result"))
        (glog (make-symbol "log")))
    `(let ((,gname ,name)
           (,glog ,log))
       (when ,glog (sprite--log ,gname 'sent (format "%S" ',form)))
       (let ((,gresult
              (condition-case err
                  (sprite--call-and-read ,gname ',form)
                (error
                 (when ,glog (sprite--log ,gname 'error (error-message-string err)))
                 nil))))
         (when ,gresult
           (when ,glog (sprite--log ,gname 'received (format "%S" ,gresult)))
           (when-let* ((s (sprite--registry-get ,gname)))
             (setf (sprite-last-contact s) (current-time))))
         ,gresult))))

(defun sprite-open-log (name)
  "Switch to the communication log buffer for sprite NAME."
  (interactive (list (completing-read "Sprite log: "
                                      (seq-map #'sprite-name (sprite--registry-all)))))
  (pop-to-buffer (sprite--log-buffer-name name)))

;;;; Lifecycle

(defcustom sprite-startup-timeout 30
  "Seconds to wait for a newly spawned sprite server to accept connections."
  :type 'integer
  :group 'sprite)

(defun sprite--resolve-name (name)
  "Resolve NAME to a full sprite name.
NAME may be a full name (returned as-is) or a unique-name matched in the
registry.  When multiple entries share a unique-name, prefer a live
sprite before falling back to the first match.  Signals `user-error' if
NAME cannot be resolved."
  (cond
   ((sprite--registry-get name) name)
   (t
    (let ((matches (seq-filter (lambda (s)
                                 (equal name (sprite-unique-name s)))
                               (sprite--registry-all))))
      (cond
       ((null matches)
        (user-error "No sprite found with name: %s" name))
       ((null (cdr matches))
        (sprite-name (car matches)))
       (t
        (let ((live (seq-find (lambda (s)
                                (sprite--running-p (sprite-name s)))
                              matches)))
          (sprite-name (or live (car matches))))))))))

(defun sprite--worker-root-for (full-name &optional s)
  "Resolve and validate worker root directory for FULL-NAME and struct S."
  (let* ((recorded (and s (sprite-root-dir s)))
         (lc (and s (sprite-effective-lifecycle s)))
         (existing (unless recorded (sprite--find-existing-worker-root full-name))))
    (cond
     (recorded
      (sprite--validate-instance-directory recorded))
     (existing
      (sprite--validate-instance-directory existing))
     ((or (sprite--lifecycle-isolated-p lc)
          (eq (sprite--effective-state-layout) 'directory))
      (sprite-instance-root full-name lc))
     (t nil))))

(defun sprite--ensure-state-dir (full-name)
  "Create the state directory for FULL-NAME if it does not exist.
In isolated (`directory', `ephemeral', or `pool') layout, also ensures
`state/', `daemon/', and `config/' exist beneath the worker root.
Returns the daemon state directory path."
  (let* ((s (sprite--registry-get full-name))
         (lc (and s (sprite-effective-lifecycle s)))
         (root (sprite--worker-root-for full-name s))
         (dir (if root
                  (directory-file-name
                   (file-name-concat root sprite--instance-daemon-directory))
                (if lc
                    (sprite-state-directory :full-name full-name :lifecycle lc)
                  (sprite-state-directory :full-name full-name)))))
    (if root
        (dolist (sub (list sprite--instance-state-directory
                           sprite--instance-daemon-directory
                           sprite--instance-config-directory))
          (make-directory (file-name-concat root sub) t))
      (make-directory dir t))
    (when lc
      (sprite--write-lifecycle-file full-name lc dir))
    dir))

(defun sprite--reap-ephemeral-if-dead (full-name)
  "Automatically wipe FULL-NAME if it is `ephemeral' and no longer running."
  (when-let* ((s (sprite--registry-get full-name))
              ((sprite-ephemeral-p s))
              ((not (sprite--starting-p full-name)))
              ((not (member full-name (sprite-protected-names)))))
    (unless (sprite--running-p full-name)
      (condition-case nil
          (sprite-wipe-owned full-name :allow-non-decommissioned t)
        (error nil)))))

(defun sprite--attach-ephemeral-sentinel (proc full-name)
  "Attach exit sentinel on PROC to auto-wipe ephemeral sprite FULL-NAME."
  (when (and (processp proc) (sprite-ephemeral-p full-name))
    (set-process-sentinel
     proc
     (lambda (p _event)
       (when (memq (process-status p) '(exit signal))
         (when (and (sprite-ephemeral-p full-name)
                    (not (sprite--starting-p full-name)))
           (sprite--reap-ephemeral-if-dead full-name)))))))

(defun sprite--spawn (full-name)
  "Low-level: start an Emacs daemon named FULL-NAME.
Returns the sprite struct with `start-time' set.  Updates the registry
and propagates any owned worker root and lifecycle via scoped
`process-environment'."
  (let* ((s (or (sprite--registry-get full-name)
                (sprite--make-from-state-dir full-name)))
         (lc (sprite-effective-lifecycle s))
         (root (sprite--worker-root-for full-name s))
         (log-buf (get-buffer-create (sprite--log-buffer-name full-name))))
    (when root
      (setf (sprite-root-dir s) root)
      (unless (sprite-state-dir s)
        (setf (sprite-state-dir s)
              (directory-file-name
               (file-name-concat root sprite--instance-daemon-directory))))
      (dolist (sub (list sprite--instance-state-directory
                         sprite--instance-daemon-directory
                         sprite--instance-config-directory))
        (make-directory (file-name-concat root sub) t)))
    (when lc
      (sprite--write-lifecycle-file full-name lc (sprite-state-dir s)))
    (let* ((process-environment (copy-sequence process-environment))
           (init-dir (file-name-as-directory (expand-file-name user-emacs-directory)))
           (default-init (file-name-as-directory (expand-file-name "~/.emacs.d/")))
           (init-args (unless (equal init-dir default-init)
                        (list (concat "--init-directory=" (directory-file-name init-dir)))))
           (proc (progn
                   (setenv sprite--instance-root-env root)
                   (setenv sprite--state-layout-env (if root "directory" "flat"))
                   (setenv sprite--lifecycle-env (when lc (symbol-name lc)))
                   (apply #'start-process "sprite-daemon" log-buf
                          (expand-file-name invocation-name invocation-directory)
                          (concat "--daemon=" full-name)
                          init-args))))
      (setf (sprite-pid s) (process-id proc))
      (setf (sprite-start-time s) (current-time))
      (sprite--registry-put s)
      (sprite--attach-ephemeral-sentinel proc full-name)
      s)))

(defun sprite-process-live-p (full-name)
  "Return non-nil when FULL-NAME's log buffer owns a live matching PID."
  (when-let* ((buf (get-buffer (sprite--log-buffer-name full-name)))
              (proc (get-buffer-process buf))
              ((process-live-p proc))
              (s (sprite--registry-get full-name))
              (pid (sprite-pid s))
              ((= pid (process-id proc))))
    t))

(defun sprite--running-p (full-name)
  "Return t if the sprite FULL-NAME appears to be live.
Checks `sprite-process-live-p' first; falls back to an emacsclient ping.
The ping does not update `last-contact'."
  (or (sprite-process-live-p full-name)
      (not (null (condition-case nil
                     (sprite--call-and-read full-name t)
                   (error nil))))))

(defvar sprite--start-reservations (make-hash-table :test #'equal)
  "Map of sprite full-name to in-flight start reservation plist.")

(defun sprite--starting-p (full-name)
  "Return non-nil if FULL-NAME has an active in-flight start reservation."
  (not (null (map-elt sprite--start-reservations full-name))))

(defun sprite--cancel-start-reservation (full-name)
  "Cancel any async readiness timer and clear reservation for FULL-NAME."
  (when-let* ((res (map-elt sprite--start-reservations full-name)))
    (when-let* ((timer (plist-get res :timer)))
      (cancel-timer timer))
    (map-delete sprite--start-reservations full-name)))

(defun sprite--record-start-failure (full-name message &optional reason base-delay max-delay)
  "Record a start/recovery failure for FULL-NAME with backoff cooldown."
  (when-let* ((s (sprite--registry-get full-name)))
    (let* ((attempts (1+ (or (sprite-start-attempts s) 0)))
           (base (or base-delay 2))
           (cap (or max-delay 60))
           (delay (min cap (* base (expt 2 (1- attempts))))))
      (setf (sprite-start-attempts s) attempts
            (sprite-last-failure s) message
            (sprite-failure-reason s) (or reason 'startup-failed)
            (sprite-cooldown-until s) (+ (float-time) delay)
            (sprite-running-status s) 'failed))))

(defun sprite--clear-start-failure (full-name)
  "Reset failure and cooldown state for FULL-NAME on healthy readiness."
  (when-let* ((s (sprite--registry-get full-name)))
    (setf (sprite-start-attempts s) 0
          (sprite-last-failure s) nil
          (sprite-failure-reason s) nil
          (sprite-cooldown-until s) nil
          (sprite-suspended s) nil
          (sprite-running-status s) 'running)))

(defun sprite--poll-ready-p (full-name)
  "Return non-nil if FULL-NAME responds to a non-mutating readiness ping."
  (not (null (condition-case nil
                 (sprite--call-and-read full-name t)
               (error nil)))))

(cl-defun sprite--wait-for-server (full-name &key timeout-secs)
  "Poll until sprite FULL-NAME's server is accepting connections.
Times out after TIMEOUT-SECS seconds (default 10).  Returns t on success."
  (let ((deadline (time-add (current-time) (or timeout-secs 10)))
        ready)
    (while (and (not ready) (time-less-p (current-time) deadline))
      (when (sprite--poll-ready-p full-name)
        (setq ready t))
      (unless ready
        (sleep-for 0.5)))
    ready))

(defun sprite--poll-starting-worker (full-name)
  "Non-blocking timer callback polling readiness for starting FULL-NAME."
  (when-let* ((res (map-elt sprite--start-reservations full-name)))
    (let ((deadline (plist-get res :deadline))
          (on-ready (plist-get res :on-ready))
          (on-fail (plist-get res :on-fail))
          (base (plist-get res :base-delay))
          (cap (plist-get res :max-delay))
          (proc (let ((buf (get-buffer (sprite--log-buffer-name full-name))))
                  (and buf (get-buffer-process buf)))))
      (cond
       ((sprite--poll-ready-p full-name)
        (sprite--cancel-start-reservation full-name)
        (sprite--clear-start-failure full-name)
        (when on-ready (funcall on-ready (sprite--registry-get full-name))))
       ((and proc (not (process-live-p proc)))
        (let ((msg (format "Sprite %s exited before becoming ready" full-name)))
          (sprite--cancel-start-reservation full-name)
          (sprite--record-start-failure full-name msg 'process-exited base cap)
          (when on-fail (funcall on-fail msg))))
       ((> (float-time) deadline)
        (let ((msg (format "Sprite %s startup timed out" full-name)))
          (sprite--cancel-start-reservation full-name)
          (sprite--record-start-failure full-name msg 'timeout base cap)
          (when on-fail (funcall on-fail msg))))))))

(cl-defun sprite--ensure-running-async (full-name &key timeout on-ready on-fail base-delay max-delay poll-interval)
  "Start or attach to non-blocking recovery for FULL-NAME.
Returns `(:status STATUS :sprite S)' where STATUS is `running', `starting',
or `failed'."
  (cond
   ((sprite--decommissioned-p full-name)
    (list :status 'failed :reason 'decommissioned))
   ((sprite--running-p full-name)
    (sprite--cancel-start-reservation full-name)
    (sprite--clear-start-failure full-name)
    (list :status 'running :sprite (sprite--registry-get full-name)))
   ((sprite--starting-p full-name)
    (list :status 'starting :sprite (sprite--registry-get full-name)))
   (t
    (let* ((wait-secs (or timeout sprite-startup-timeout))
           (s (or (sprite--registry-get full-name)
                  (sprite--make-from-state-dir full-name)))
           (res (list :started (float-time)
                      :deadline (+ (float-time) wait-secs)
                      :on-ready on-ready
                      :on-fail on-fail
                      :base-delay base-delay
                      :max-delay max-delay)))
      (setf (map-elt sprite--start-reservations full-name) res)
      (condition-case err
          (progn
            (setf (sprite-suspended s) nil)
            (sprite--ensure-state-dir full-name)
            (setq s (sprite--spawn full-name))
            (setf (sprite-running-status s) 'starting)
            (let ((timer (run-with-timer
                          (or poll-interval 0.25)
                          (or poll-interval 0.25)
                          #'sprite--poll-starting-worker full-name)))
              (plist-put res :timer timer))
            (list :status 'starting :sprite s))
        (error
         (let ((msg (error-message-string err)))
           (sprite--cancel-start-reservation full-name)
           (sprite--record-start-failure full-name msg 'spawn-error base-delay max-delay)
           (when on-fail (funcall on-fail msg))
           (list :status 'failed :reason msg :sprite s))))))))

;;;###autoload
(cl-defun sprite-ensure-running (name &key timeout)
  "Ensure existing sprite NAME is running without killing a live daemon.
Resolves NAME (full name or unique name), rejects decommissioned
sprites, joins any in-flight start reservation, or spawns and waits for
readiness while preserving the existing identity and root.  Returns the
`sprite' struct."
  (interactive (list (sprite--completing-read "Ensure sprite running: ")))
  (let* ((full-name (if (and (sprite--full-name-p name)
                             (or (sprite--registry-get name)
                                 (file-directory-p
                                  (sprite-state-directory :full-name name))))
                        (progn
                          (unless (sprite--registry-get name)
                            (sprite--registry-put (sprite--make-from-state-dir name)))
                          name)
                      (sprite--resolve-name name)))
         (wait-timeout (or timeout sprite-startup-timeout)))
    (when (sprite--decommissioned-p full-name)
      (user-error "Sprite %s is decommissioned and cannot be started" full-name))
    (if (sprite--running-p full-name)
        (progn
          (sprite--cancel-start-reservation full-name)
          (sprite--clear-start-failure full-name)
          (sprite--registry-get full-name))
      (let ((already-starting (sprite--starting-p full-name))
            (s (or (sprite--registry-get full-name)
                   (sprite--make-from-state-dir full-name)))
            succeeded)
        (unless already-starting
          (setf (map-elt sprite--start-reservations full-name)
                (list :started (float-time)
                      :deadline (+ (float-time) wait-timeout))))
        (unwind-protect
            (progn
              (unless already-starting
                (setf (sprite-suspended s) nil)
                (sprite--ensure-state-dir full-name)
                (setq s (sprite--spawn full-name))
                (setf (sprite-running-status s) 'starting))
              (unless (sprite--wait-for-server full-name :timeout-secs wait-timeout)
                (let ((msg (format "Sprite %s did not become ready within %ds"
                                   full-name wait-timeout)))
                  (sprite--record-start-failure full-name msg 'timeout)
                  (user-error "%s" msg)))
              (sprite--clear-start-failure full-name)
              (setq succeeded t)
              (sprite--registry-get full-name))
          (unless succeeded
            (unless (sprite--running-p full-name)
              (sprite--cancel-start-reservation full-name)))
          (when succeeded
            (sprite--cancel-start-reservation full-name)))))))

;;;###autoload
(cl-defun sprite-create (unique-name &key timeout tags lifecycle)
  "Spawn a new sprite daemon with UNIQUE-NAME under the current instance.
The current instance's ID becomes the parent.  Optional TAGS assigns role
tags such as `pool' or `dedicated'.  Optional LIFECYCLE sets `ephemeral',
`pool', or `bespoke'.
Returns the new sprite struct.

Times out after TIMEOUT seconds."
  (interactive "sSprite unique name: ")
  (let* ((parent (sprite-instance-name))
         (norm-tags (sprite--normalize-tags tags))
         (lc (sprite--resolve-lifecycle lifecycle norm-tags nil))
         (idx (sprite--next-idx parent unique-name))
         (full-name (sprite--format-full-name parent idx unique-name))
         (wait-timeout (or timeout sprite-startup-timeout))
         (root-dir (when (or (sprite--lifecycle-isolated-p lc)
                             (eq (sprite--effective-state-layout) 'directory))
                     (sprite-instance-root full-name lc)))
         succeeded)
    (when (sprite--decommissioned-p full-name)
      (user-error "Sprite %s is decommissioned and cannot be restarted" full-name))
    (when (sprite--starting-p full-name)
      (user-error "Sprite %s already has a start in flight" full-name))
    (setf (map-elt sprite--start-reservations full-name)
          (list :started (float-time)
                :deadline (+ (float-time) wait-timeout)))
    ;; Pre-register lifecycle/root so sprite--ensure-state-dir and sprite--spawn
    ;; honor the resolved lifecycle immediately.
    (sprite--registry-put
     (sprite--make :name full-name
                   :idx idx
                   :parent parent
                   :unique-name unique-name
                   :root-dir root-dir
                   :lifecycle lc
                   :tags norm-tags))
    (unwind-protect
        (progn
          (sprite--ensure-state-dir full-name)
          (let ((s (sprite--spawn full-name)))
            (setf (sprite-spawned-by s) (buffer-name (current-buffer)))
            (when norm-tags
              (setf (sprite-tags s) norm-tags)
              (sprite--write-tags-file full-name norm-tags (sprite-state-dir s)))
            (when lc
              (setf (sprite-lifecycle s) lc)
              (sprite--write-lifecycle-file full-name lc (sprite-state-dir s)))
            (sprite--registry-put s)
            (unless (sprite--wait-for-server full-name :timeout-secs wait-timeout)
              (let ((msg (format "Sprite %s did not become ready within %ds"
                                 full-name wait-timeout)))
                (sprite--record-start-failure full-name msg 'timeout)
                (user-error "%s" msg)))
            (sprite--clear-start-failure full-name)
            (setq succeeded t)
            s))
      (sprite--cancel-start-reservation full-name)
      (unless succeeded
        (when-let* ((s (sprite--registry-get full-name)))
          (setf (sprite-running-status s) 'failed))
        (when (eq lc 'ephemeral)
          (sprite--reap-ephemeral-if-dead full-name))))))

(defun sprite--completing-read (prompt)
  "Read a sprite name from the registry using annotated completion.
Each candidate is annotated with index and uptime.  Specify PROMPT text."
  (sprite--annotated-or-plain-read
   prompt
   (seq-map (lambda (s)
              (cons (sprite-name s)
                    (format "idx:%d uptime:%s"
                            (sprite-idx s)
                            (if (sprite-start-time s)
                                (sprite--format-uptime (float-time (time-since (sprite-start-time s))))
                              "?"))))
            (sprite--registry-all))))

(defun sprite-stop (name)
  "Send (kill-emacs) to sprite NAME via emacsclient and mark it suspended.
For `ephemeral' sprites, auto-wipes owned state once the process exits."
  (interactive (list (sprite--completing-read "Stop sprite: ")))
  (let* ((full-name (sprite--resolve-name name))
         (ephemeral-p (sprite-ephemeral-p full-name)))
    (when-let* ((s (sprite--registry-get full-name)))
      (setf (sprite-suspended s) t
            (sprite-running-status s) 'suspended))
    (sprite--cancel-start-reservation full-name)
    (with-sprite full-name (kill-emacs))
    (when ephemeral-p
      (sprite--reap-ephemeral-if-dead full-name))))

(defun sprite-restart-async (name callback)
  "Restart sprite NAME asynchronously without blocking.
Invokes CALLBACK with `(:name FULL :status ok|error :error MSG)'."
  (condition-case err
      (let ((full-name (sprite--resolve-name name)))
        (when (sprite--decommissioned-p full-name)
          (user-error "Cannot restart decommissioned sprite: %s" full-name))
        (sprite-stop-async
         full-name
         (lambda (_res)
           (condition-case serr
               (progn
                 (sprite--ensure-state-dir full-name)
                 (sprite--spawn full-name)
                 (when-let* ((s (sprite--registry-get full-name)))
                   (setf (sprite-start-time s) (current-time)
                         (sprite-suspended s) nil
                         (sprite-running-status s) 'starting))
                 (funcall callback (list :name full-name :status 'ok)))
             (error
              (funcall callback (list :name full-name :status 'error
                                      :error (error-message-string serr))))))))
    (error
     (funcall callback (list :name name :status 'error
                             :error (error-message-string err))))))

(defun sprite-decommission-async (name callback)
  "Decommission sprite NAME asynchronously without blocking.
Stops NAME, writes DECOMMISSIONED marker, and invokes CALLBACK with plist."
  (condition-case err
      (let ((full-name (sprite--resolve-name name)))
        (sprite-stop-async
         full-name
         (lambda (_res)
           (condition-case serr
               (progn
                 (sprite--ensure-state-dir full-name)
                 (unless (sprite--write-decommissioned-file full-name)
                   (error "Failed to write DECOMMISSIONED file for %s" full-name))
                 (when-let* ((s (sprite--registry-get full-name)))
                   (setf (sprite-last-contact s) (current-time)
                         (sprite-running-status s) 'decommissioned))
                 (funcall callback (list :name full-name :status 'ok)))
             (error
              (funcall callback (list :name full-name :status 'error
                                      :error (error-message-string serr))))))))
    (error
     (funcall callback (list :name name :status 'error
                             :error (error-message-string err))))))

;;;###autoload
(cl-defun sprite-resume (name &key timeout)
  "Resume deliberately suspended sprite NAME by ensuring it is running."
  (interactive (list (sprite--completing-read "Resume sprite: ")))
  (sprite-ensure-running name :timeout timeout))
(defun sprite-restart (name)
  "Restart sprite NAME: stop it then create daemon with same unique-name."
  (interactive (list (sprite--completing-read "Restart sprite: ")))
  (let* ((full-name (sprite--resolve-name name))
         (s (sprite--registry-get full-name)))
    (when (sprite--decommissioned-p full-name)
      (user-error "Cannot restart decommissioned sprite: %s" full-name))
    (sprite-stop full-name)
    (sprite--ensure-state-dir full-name)
    (sprite--spawn full-name)
    (when s
      (setf (sprite-start-time (sprite--registry-get full-name)) (current-time)))))

;;;###autoload
(defun sprite-restart-all ()
  "Restart all currently running sprites belonging to this instance.
Continues past individual restart errors, returning the list of
restarted sprite full names."
  (interactive)
  (let ((running (sprite--running-list))
        (restarted nil)
        (failed nil))
    (if (null running)
        (progn
          (message "No running sprites to restart")
          nil)
      (dolist (s running)
        (let ((name (sprite-name s)))
          (condition-case err
              (progn
                (sprite-restart name)
                (push name restarted))
            (error
             (push (cons name (error-message-string err)) failed)))))
      (setq restarted (nreverse restarted)
            failed (nreverse failed))
      (if failed
          (message "Restarted %d sprite(s); %d failed (%s)"
                   (length restarted)
                   (length failed)
                   (mapconcat (lambda (f) (format "%s: %s" (car f) (cdr f)))
                              failed ", "))
        (message "Restarted %d sprite(s): %s"
                 (length restarted)
                 (mapconcat #'identity restarted ", ")))
      restarted)))

(defun sprite-decommission (name)
  "Decommission sprite NAME: stop it and write the DECOMMISSIONED marker."
  (interactive (list (sprite--completing-read "Decommission sprite: ")))
  (let ((full-name (sprite--resolve-name name)))
    (condition-case _ (sprite-stop full-name) (error nil))
    (sprite--ensure-state-dir full-name)
    (unless (sprite--write-decommissioned-file full-name)
      (error "Failed to write DECOMMISSIONED file for %s" full-name))
    (when-let* ((s (sprite--registry-get full-name)))
      (setf (sprite-last-contact s) (current-time)))))

(defun sprite--decommissioned-list (&optional parent)
  "Return sorted list of decommissioned sprite full names on disk.
When PARENT is non-nil, restrict results to sprites under PARENT."
  (thread-last (sprite--discover-state-dirs)
    (seq-filter (lambda (full)
                  (and (sprite--decommissioned-p full)
                       (or (null parent)
                           (equal parent (car (sprite--parse-full-name full)))))))
    (seq-sort #'string<)))

(defun sprite--resolve-decommissioned-name (name)
  "Resolve NAME to a decommissioned sprite full name.
NAME may be a full name or a unique-name; signals `user-error' if not found."
  (cond
   ((and (sprite--full-name-p name) (sprite--decommissioned-p name))
    name)
   (t
    (let* ((self (sprite-instance-name))
           (all (sprite--decommissioned-list))
           (match (or (seq-find (lambda (full)
                                  (let ((parts (sprite--parse-full-name full)))
                                    (and (equal self (car parts))
                                         (equal name (caddr parts)))))
                                all)
                      (seq-find (lambda (full)
                                  (equal name (caddr (sprite--parse-full-name full))))
                                all))))
      (or match
          (user-error "No decommissioned sprite found with name: %s" name))))))

(defun sprite--read-decommissioned-name (prompt)
  "Read a decommissioned sprite full name using PROMPT."
  (let ((decomm (sprite--decommissioned-list)))
    (unless decomm
      (user-error "No decommissioned sprites found"))
    (sprite--annotated-or-plain-read
     prompt
     (seq-map (lambda (full) (cons full "decommissioned")) decomm))))

;;;###autoload
(defun sprite-reset (name)
  "Reset decommissioned sprite NAME so it can be started again.
Removes its DECOMMISSIONED marker file and clears stale runtime fields
from the registry.  Returns the resolved full sprite name."
  (interactive (list (sprite--read-decommissioned-name "Reset decommissioned sprite: ")))
  (let* ((full-name (sprite--resolve-decommissioned-name name))
         (marker (file-name-concat (sprite-state-directory :full-name full-name)
                                   "DECOMMISSIONED")))
    (when (equal full-name (sprite-instance-name))
      (user-error "Cannot reset current sprite instance: %s" full-name))
    (when (file-exists-p marker)
      (delete-file marker))
    (when-let* ((s (sprite--registry-get full-name)))
      (setf (sprite-pid s) nil
            (sprite-running-status s) nil
            (sprite-start-time s) nil
            (sprite-last-contact s) nil))
    full-name))

(defun sprite--collect-tree-without-symlinks (dir root)
  "Walk DIR under ROOT without following symlinks.
Return `(:files FILES :dirs DIRS :symlinks SYMS)' with deepest dirs first."
  (let (files dirs symlinks)
    (when (file-exists-p dir)
      (if (file-symlink-p (directory-file-name dir))
          (push (directory-file-name dir) symlinks)
        (when (file-directory-p dir)
          (dolist (entry (sort (directory-files dir t directory-files-no-dot-files-regexp)
                               #'string-lessp))
            (let ((no-slash (directory-file-name entry)))
              (cond
               ((not (sprite--canonical-containment-p no-slash root))
                (push no-slash symlinks))
               ((file-symlink-p no-slash)
                (push no-slash symlinks))
               ((file-directory-p no-slash)
                (let ((sub (sprite--collect-tree-without-symlinks no-slash root)))
                  (setq files (append files (plist-get sub :files))
                        dirs (append dirs (plist-get sub :dirs) (list no-slash))
                        symlinks (append symlinks (plist-get sub :symlinks)))))
               (t
                (setq files (append files (list no-slash))))))))))
    (list :files files :dirs dirs :symlinks symlinks)))

(defun sprite--read-owned-manifest (daemon-dir)
  "Read manifest plist from DAEMON-DIR, or nil if absent/unreadable."
  (let ((file (file-name-concat daemon-dir "manifest.eld")))
    (when (and (file-regular-p file) (not (file-symlink-p file)))
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents file)
          (read (current-buffer)))))))

(defun sprite--validate-manifest-entries (manifest base-dir key)
  "Return `(:valid PATHS :rejected BAD)' for KEY in MANIFEST under BASE-DIR."
  (let (valid rejected)
    (dolist (rel (plist-get manifest key))
      (condition-case _
          (progn
            (sprite--validate-relative-state-path rel)
            (let ((full (expand-file-name (directory-file-name (file-name-concat base-dir rel)))))
              (if (sprite--canonical-containment-p full base-dir)
                  (push full valid)
                (push rel rejected))))
        (error (push rel rejected))))
    (list :valid (nreverse valid) :rejected (nreverse rejected))))

(defun sprite--collect-owned-wipe-plan (full-name)
  "Build an execution-checked cleanup plan for decommissioned sprite FULL-NAME."
  (let* ((s (sprite--registry-get full-name))
         (root (sprite--worker-root-for full-name s))
         (layout (if root 'directory 'flat))
         (daemon-dir (if root
                         (directory-file-name (file-name-concat root sprite--instance-daemon-directory))
                       (directory-file-name (sprite-state-directory :full-name full-name))))
         (self-p (equal full-name (sprite-instance-name)))
         (decomm-p (file-exists-p (file-name-concat daemon-dir "DECOMMISSIONED")))
         (running-p (sprite--running-p full-name))
         state-paths config-paths daemon-paths unknown symlinks manifest reason)
    (if (eq layout 'directory)
        (let* ((clean-root (directory-file-name root))
               (state-dir (file-name-concat clean-root sprite--instance-state-directory))
               (cfg-dir (file-name-concat clean-root sprite--instance-config-directory)))
          (if (file-symlink-p clean-root)
              (push clean-root symlinks)
            (when (file-directory-p clean-root)
              (dolist (entry (directory-files clean-root t directory-files-no-dot-files-regexp))
                (let ((base (file-name-nondirectory entry)))
                  (unless (member base (list sprite--instance-state-directory
                                             sprite--instance-daemon-directory
                                             sprite--instance-config-directory))
                    (push (directory-file-name entry) unknown))))))
          (setq manifest (sprite--read-owned-manifest daemon-dir))
          (when manifest
            (let ((sv (sprite--validate-manifest-entries manifest state-dir 'state))
                  (cv (sprite--validate-manifest-entries manifest cfg-dir 'config)))
              (setq unknown (append unknown
                                    (plist-get sv :rejected)
                                    (plist-get cv :rejected)))))
          (let ((st (sprite--collect-tree-without-symlinks state-dir clean-root))
                (cf (sprite--collect-tree-without-symlinks cfg-dir clean-root))
                (dm (sprite--collect-tree-without-symlinks daemon-dir clean-root)))
            (setq state-paths (append (plist-get st :files) (plist-get st :dirs))
                  config-paths (append (plist-get cf :files) (plist-get cf :dirs))
                  daemon-paths (append (plist-get dm :files) (plist-get dm :dirs))
                  symlinks (append symlinks
                                   (plist-get st :symlinks)
                                   (plist-get cf :symlinks)
                                   (plist-get dm :symlinks)))))
      (let ((dm (sprite--collect-tree-without-symlinks daemon-dir daemon-dir)))
        (setq daemon-paths (append (plist-get dm :files) (plist-get dm :dirs))
              symlinks (plist-get dm :symlinks))))
    (setq reason
          (cond
           (self-p (format "Cannot wipe current sprite instance: %s" full-name))
           ((not decomm-p) (format "Sprite is not decommissioned: %s" full-name))
           (running-p (format "Cannot wipe running sprite: %s" full-name))
           ((and root (file-symlink-p (directory-file-name root)))
            (format "Refusing symlinked worker root: %s" root))
           ((and (not root) (file-symlink-p daemon-dir))
            (format "Refusing symlinked state directory: %s" daemon-dir))))
    (list :name full-name
          :layout layout
          :root root
          :daemon-dir daemon-dir
          :state-paths state-paths
          :config-paths config-paths
          :daemon-paths daemon-paths
          :unknown unknown
          :symlinks symlinks
          :manifest manifest
          :eligible-p (null reason)
          :reason reason)))

;;;###autoload
(defun sprite-wipe-preview (name)
  "Preview owned state and generated config paths for decommissioned sprite NAME.
Does not mutate files or the registry."
  (let ((full-name (condition-case _
                       (sprite--resolve-decommissioned-name name)
                     (user-error
                      (if (sprite--full-name-p name)
                          name
                        (sprite--resolve-name name))))))
    (sprite--collect-owned-wipe-plan full-name)))

(defun sprite--delete-owned-paths (paths root)
  "Delete owned files and empty directories in PATHS strictly under ROOT.
Return `(:removed REMOVED :failed FAILED)'."
  (let (removed failed)
    (dolist (path paths)
      (condition-case err
          (cond
           ((not (file-exists-p path)) nil)
           ((file-symlink-p (directory-file-name path))
            (push (cons path "Refused symlink deletion") failed))
           ((not (sprite--canonical-containment-p path root))
            (push (cons path "Path escapes owned root") failed))
           ((file-directory-p path)
            (delete-directory path)
            (push path removed))
           (t
            (delete-file path)
            (push path removed)))
        (error (push (cons path (error-message-string err)) failed))))
    (list :removed (nreverse removed) :failed (nreverse failed))))

(defun sprite--wipe-execute-plan (plan)
  "Execute wipe PLAN and return a structured result plist."
  (let* ((full-name (plist-get plan :name))
         (layout (plist-get plan :layout))
         (root (plist-get plan :root))
         (daemon-dir (plist-get plan :daemon-dir))
         (contain-root (or root daemon-dir))
         (unknown (plist-get plan :unknown))
         (symlinks (plist-get plan :symlinks))
         removed failed)
    (when (eq layout 'directory)
      (let ((r1 (sprite--delete-owned-paths (plist-get plan :state-paths) contain-root))
            (r2 (sprite--delete-owned-paths (plist-get plan :config-paths) contain-root)))
        (setq removed (append (plist-get r1 :removed) (plist-get r2 :removed))
              failed (append (plist-get r1 :failed) (plist-get r2 :failed)))))
    ;; Delete daemon internals except recovery metadata when prior steps failed.
    (let* ((dpaths (plist-get plan :daemon-paths))
           (meta-names '("DECOMMISSIONED" "manifest.eld"))
           (non-meta (seq-remove (lambda (p) (member (file-name-nondirectory p) meta-names)) dpaths))
           (meta (seq-filter (lambda (p) (member (file-name-nondirectory p) meta-names)) dpaths))
           (r3 (sprite--delete-owned-paths non-meta contain-root)))
      (setq removed (append removed (plist-get r3 :removed))
            failed (append failed (plist-get r3 :failed)))
      (when (and (null failed) (null unknown) (null symlinks))
        (let ((r4 (sprite--delete-owned-paths meta contain-root)))
          (setq removed (append removed (plist-get r4 :removed))
                failed (append failed (plist-get r4 :failed))))
        (when (null failed)
          (dolist (dir (if root
                           (list (file-name-concat root sprite--instance-state-directory)
                                 (file-name-concat root sprite--instance-config-directory)
                                 daemon-dir
                                 (directory-file-name root))
                         (list daemon-dir)))
            (when (and (file-directory-p dir)
                       (not (file-symlink-p (directory-file-name dir))))
              (condition-case err
                  (progn
                    (delete-directory dir)
                    (push (directory-file-name dir) removed))
                (error (push (cons dir (error-message-string err)) failed))))))))
    (when (and (null failed) (null unknown) (null symlinks))
      (sprite--registry-remove full-name)
      (when-let* ((buf (get-buffer (sprite--log-buffer-name full-name))))
        (let ((proc (get-buffer-process buf)))
          (when (or (null proc) (not (process-live-p proc)))
            (kill-buffer buf)))))
    (list :name full-name
          :status (if (or failed unknown symlinks) 'partial 'ok)
          :removed removed
          :failed failed
          :unknown unknown
          :symlinks symlinks
          :registry-retained (not (null (sprite--registry-get full-name))))))

;;;###autoload
(cl-defun sprite-wipe (name &key dry-run preview report)
  "Wipe decommissioned sprite NAME: delete owned artifacts and registry entry.
Signals `user-error' if NAME is not decommissioned, is the current
instance, is still running, or PREVIEW is stale.
When DRY-RUN is non-nil, return `sprite-wipe-preview' without deleting.
When REPORT is non-nil, return a structured result plist instead of NAME."
  (interactive (list (sprite--read-decommissioned-name "Wipe decommissioned sprite: ")))
  (let ((full-name (sprite--resolve-decommissioned-name name)))
    (if dry-run
        (sprite-wipe-preview full-name)
      (let ((plan (sprite--collect-owned-wipe-plan full-name)))
        (unless (plist-get plan :eligible-p)
          (user-error "%s" (plist-get plan :reason)))
        (when preview
          (unless (and (equal (plist-get preview :name) full-name)
                       (equal (plist-get preview :root) (plist-get plan :root))
                       (equal (plist-get preview :symlinks) (plist-get plan :symlinks))
                       (equal (plist-get preview :unknown) (plist-get plan :unknown)))
            (user-error "Stale cleanup preview for %s; refresh before wiping" full-name)))
        (let ((res (sprite--wipe-execute-plan plan)))
          (when (and (not report) (plist-get res :failed))
            (error "Partial wipe failure for %s: %S" full-name (plist-get res :failed)))
          (if report res full-name))))))

;;;###autoload
(defun sprite-wipe-decommissioned (&optional all-parents)
  "Wipe all decommissioned sprites for the current instance.
With prefix argument ALL-PARENTS, wipe decommissioned sprites across all
parents.  Skips any sprite that is still running.  Returns the list of
wiped full sprite names."
  (interactive "P")
  (let* ((parent (unless all-parents (sprite-instance-name)))
         (targets (sprite--decommissioned-list parent)))
    (cond
     ((null targets)
      (when (called-interactively-p 'interactive)
        (message "No decommissioned sprites to wipe"))
      nil)
     ((and (called-interactively-p 'interactive)
           (not (yes-or-no-p (format "Wipe %d decommissioned sprite(s)? "
                                     (length targets)))))
      nil)
     (t
      (let ((wiped (delq nil
                         (seq-map (lambda (full)
                                    (condition-case nil
                                        (sprite-wipe full)
                                      (error nil)))
                                  targets))))
        (when (called-interactively-p 'interactive)
          (message "Wiped %d decommissioned sprite(s)" (length wiped)))
        wiped)))))

(defun sprite-protected-names ()
  "Return names of this instance and its parent, which must not be touched."
  (let* ((own (sprite-instance-name))
         (parts (sprite--parse-full-name own)))
    (delq nil (list own
                    (car parts)
                    (bound-and-true-p server-name)))))

(defun sprite--wipe-server-files (full-name)
  "Delete non-protected server auth/socket files matching FULL-NAME.
Returns list of deleted paths."
  (let ((protected (sprite-protected-names))
        removed)
    (unless (member full-name protected)
      (dolist (dir (list (bound-and-true-p server-auth-dir)
                         (bound-and-true-p server-socket-dir)))
        (when (and dir (file-directory-p dir)
                   (not (file-symlink-p (directory-file-name dir))))
          (let ((f (expand-file-name full-name dir)))
            (when (and (file-exists-p f)
                       (not (file-symlink-p f))
                       (sprite--canonical-containment-p f dir))
              (condition-case nil
                  (progn
                    (delete-file f)
                    (push f removed))
                (error nil)))))))
    (nreverse removed)))

(defun sprite--collect-flat-owned-paths (full-name)
  "Collect exact-suffix flat state artifacts for FULL-NAME.
Returns `(:paths LIST :unknown LIST :symlinks LIST)'."
  (if (fboundp 'sprite-state--flat-files-for-instance)
      (sprite-state--flat-files-for-instance full-name)
    (list :paths nil :unknown nil :symlinks nil)))

(defun sprite--delete-flat-artifact (path state-root)
  "Delete flat file or directory PATH strictly under STATE-ROOT without symlinks.
Returns `(:removed LIST :failed LIST :symlinks LIST)'."
  (let (removed failed symlinks)
    (cond
     ((not (file-exists-p path)) nil)
     ((file-symlink-p (directory-file-name path))
      (push (directory-file-name path) symlinks))
     ((not (sprite--canonical-containment-p path state-root))
      (push (cons path "Path escapes state root") failed))
     ((file-directory-p path)
      (let ((tree (sprite--collect-tree-without-symlinks path state-root)))
        (setq symlinks (append symlinks (plist-get tree :symlinks)))
        (if (plist-get tree :symlinks)
            (push (cons path "Directory contains symlinks") failed)
          (let ((r (sprite--delete-owned-paths
                    (append (plist-get tree :files)
                            (plist-get tree :dirs)
                            (list (directory-file-name path)))
                    state-root)))
            (setq removed (plist-get r :removed)
                  failed (plist-get r :failed))))))
     (t
      (condition-case err
          (progn
            (delete-file path)
            (push path removed))
        (error (push (cons path (error-message-string err)) failed)))))
    (list :removed removed :failed failed :symlinks symlinks)))

;;;###autoload
(cl-defun sprite-wipe-owned (name &key dry-run preview report force-flat allow-non-decommissioned)
  "Wipe owned directory or exact-suffix flat artifacts for NAME.
Verifies NAME is not running, not protected (`self'/parent), and that
all deleted paths remain contained within `sprite-state-root' or
`sprite-sprites-root' without following symlinks.  Ephemeral sprites or
calls with ALLOW-NON-DECOMMISSIONED do not require a DECOMMISSIONED
marker.  When FORCE-FLAT is non-nil, also wipe exact-suffix flat
artifacts even when a directory root exists."
  (let* ((full-name (if (sprite--full-name-p name) name (sprite--resolve-name name)))
         (s (sprite--registry-get full-name))
         (root (sprite--worker-root-for full-name s))
         (ephemeral-p (sprite-ephemeral-p full-name))
         (protected-p (member full-name (sprite-protected-names)))
         (running-p (and (not protected-p) (sprite--running-p full-name)))
         (decomm-p (sprite--decommissioned-p full-name))
         (flat-info (when (or (not root) force-flat)
                      (sprite--collect-flat-owned-paths full-name)))
         (flat-paths (plist-get flat-info :paths))
         (flat-unknown (plist-get flat-info :unknown))
         (flat-symlinks (plist-get flat-info :symlinks))
         (dir-plan (when root
                     (let ((p (sprite--collect-owned-wipe-plan full-name)))
                       (when (and (or ephemeral-p allow-non-decommissioned)
                                  (not running-p)
                                  (not protected-p)
                                  (not (plist-get p :eligible-p))
                                  (string-prefix-p "Sprite is not decommissioned:"
                                                   (or (plist-get p :reason) "")))
                         (plist-put p :eligible-p t)
                         (plist-put p :reason nil))
                       p)))
         (reason (cond
                  (protected-p (format "Cannot wipe protected instance: %s" full-name))
                  (running-p (format "Cannot wipe running sprite: %s" full-name))
                  ((and (not ephemeral-p)
                        (not allow-non-decommissioned)
                        (not decomm-p))
                   (format "Sprite is not decommissioned: %s" full-name))
                  ((and dir-plan (not (plist-get dir-plan :eligible-p)))
                   (plist-get dir-plan :reason))))
         (plan (list :name full-name
                     :layout (if root 'directory 'flat)
                     :root root
                     :dir-plan dir-plan
                     :flat-paths flat-paths
                     :unknown (append (and dir-plan (plist-get dir-plan :unknown))
                                      flat-unknown)
                     :symlinks (append (and dir-plan (plist-get dir-plan :symlinks))
                                       flat-symlinks)
                     :eligible-p (null reason)
                     :reason reason)))
    (if dry-run
        plan
      (unless (plist-get plan :eligible-p)
        (user-error "%s" (plist-get plan :reason)))
      (when preview
        (unless (and (equal (plist-get preview :name) full-name)
                     (equal (plist-get preview :root) root)
                     (equal (plist-get preview :symlinks) (plist-get plan :symlinks))
                     (equal (plist-get preview :unknown) (plist-get plan :unknown)))
          (user-error "Stale cleanup preview for %s; refresh before wiping" full-name)))
      (let (removed failed symlinks)
        ;; Execute directory/daemon cleanup when present or flat marker dir exists.
        (let ((dplan (or dir-plan
                         (when (file-directory-p (sprite-state-directory :full-name full-name))
                           (let ((p (sprite--collect-owned-wipe-plan full-name)))
                             (when (or ephemeral-p allow-non-decommissioned)
                               (plist-put p :eligible-p t)
                               (plist-put p :reason nil))
                             p)))))
          (when dplan
            (let ((dr (sprite--wipe-execute-plan dplan)))
              (setq removed (append removed (plist-get dr :removed))
                    failed (append failed (plist-get dr :failed))
                    symlinks (append symlinks (plist-get dr :symlinks))))))
        ;; Execute exact-suffix flat artifact cleanup.
        (let ((state-root (sprite-state-root)))
          (dolist (fp flat-paths)
            (let ((fr (sprite--delete-flat-artifact fp state-root)))
              (setq removed (append removed (plist-get fr :removed))
                    failed (append failed (plist-get fr :failed))
                    symlinks (append symlinks (plist-get fr :symlinks))))))
        ;; Clean server files, log buffer, and registry if fully clean.
        (let ((server-removed (when (null failed)
                                (sprite--wipe-server-files full-name))))
          (setq removed (append removed server-removed)))
        (when (and (null failed)
                   (null (plist-get plan :unknown))
                   (null (plist-get plan :symlinks))
                   (null symlinks))
          (sprite--registry-remove full-name)
          (when-let* ((buf (get-buffer (sprite--log-buffer-name full-name))))
            (let ((proc (get-buffer-process buf)))
              (when (or (null proc) (not (process-live-p proc)))
                (kill-buffer buf)))))
        (let ((res (list :name full-name
                         :status (if (or failed (plist-get plan :unknown)
                                         (plist-get plan :symlinks) symlinks)
                                     'partial
                                   'ok)
                         :removed removed
                         :failed failed
                         :unknown (plist-get plan :unknown)
                         :symlinks (seq-uniq (append (plist-get plan :symlinks) symlinks))
                         :registry-retained (not (null (sprite--registry-get full-name))))))
          (when (and (not report) failed)
            (error "Partial wipe failure for %s: %S" full-name failed))
          (if report res full-name))))))

;;;###autoload
(cl-defun sprite-wipe-owned-async (name callback &key dry-run preview report force-flat allow-non-decommissioned)
  "Non-blocking counterpart to `sprite-wipe-owned'.
Probes liveness via `sprite--running-p-async' before deleting and
invokes CALLBACK with the result plist (or error plist)."
  (let ((full-name (condition-case _
                       (if (sprite--full-name-p name) name (sprite--resolve-name name))
                     (error name))))
    (if (member full-name (sprite-protected-names))
        (funcall callback (list :name full-name :status 'error
                                :error (format "Cannot wipe protected instance: %s" full-name)))
      (sprite--running-p-async
       full-name
       (lambda (alive)
         (if alive
             (funcall callback (list :name full-name :status 'error
                                     :error (format "Cannot wipe running sprite: %s" full-name)))
           (condition-case err
               (cl-letf (((symbol-function 'sprite--running-p) (lambda (_) nil)))
                 (let ((res (sprite-wipe-owned
                             full-name
                             :dry-run dry-run
                             :preview preview
                             :report (or report t)
                             :force-flat force-flat
                             :allow-non-decommissioned allow-non-decommissioned)))
                   (funcall callback res)))
             (error
              (funcall callback (list :name full-name :status 'error
                                      :error (error-message-string err)))))))))))

(defun sprite--stale-state-reason (full)
  "Return reason string when FULL's state dir holds only staleness, else nil.
A directory is stale when it is a real directory (not a symlink)
containing either nothing or only a DECOMMISSIONED marker, or belongs to
an `ephemeral' sprite."
  (let* ((dir (sprite-state-directory :full-name full))
         (files (and (file-directory-p dir)
                     (not (file-symlink-p (directory-file-name dir)))
                     (directory-files dir nil directory-files-no-dot-files-regexp))))
    (cond
     ((not (file-directory-p dir)) nil)
     ((file-symlink-p (directory-file-name dir)) nil)
     ((sprite-ephemeral-p full) "ephemeral")
     ((null files) "empty")
     ((equal files '("DECOMMISSIONED")) "decommissioned-marker-only"))))

(defun sprite--server-file-refused-p (file)
  "Return non-nil when TCP server FILE names a refused connection."
  (when-let* ((line (with-temp-buffer
                      (insert-file-contents file nil 0 80)
                      (car (split-string (buffer-string) "\n"))))
              ((string-match "\\`\\([^: ]+\\):\\([0-9]+\\)" line)))
    (condition-case nil
        (progn (delete-process
                (make-network-process :name "sprite-stale-probe" :noquery t
                                      :host (match-string 1 line)
                                      :service (string-to-number (match-string 2 line))))
               nil)
      (file-error t))))

(defun sprite--stale-server-files ()
  "Return server files in `server-auth-dir' whose connections are refused.
Protected (current instance, parent, and `server-name') names are skipped."
  (when (and (boundp 'server-auth-dir)
             server-auth-dir
             (file-directory-p server-auth-dir))
    (let ((protected (sprite-protected-names)))
      (seq-filter
       (lambda (f)
         (and (not (member (file-name-nondirectory f) protected))
              (sprite--server-file-refused-p f)))
       (directory-files server-auth-dir t directory-files-no-dot-files-regexp)))))

;;;###autoload
(defun sprite-cleanup-stale (&optional dry-run)
  "Find, and optionally delete, stale sprite state dirs and server files.
Stale state directories belong to non-running, unprotected sprites and
contain nothing or only a DECOMMISSIONED marker.  Stale server files in
`server-auth-dir' are unprotected files whose TCP connection is refused.
When DRY-RUN is non-nil, report candidates without deleting anything.
Returns a plist with `:dry-run', `:found', `:removed', and
`:stale-server-files'."
  (interactive "P")
  (let ((protected (sprite-protected-names))
        found removed stale-files)
    (dolist (full (sprite--discover-state-dirs))
      (unless (or (member full protected)
                  (sprite--running-p full))
        (when-let* ((reason (sprite--stale-state-reason full)))
          (let* ((dir (sprite-state-directory :full-name full))
                 (entry (list :name full
                              :directory (expand-file-name dir)
                              :reason reason)))
            (push entry found)
            (unless dry-run
              (condition-case err
                  (if (equal reason "ephemeral")
                      (progn
                        (sprite-wipe-owned full :allow-non-decommissioned t)
                        (push entry removed))
                    (when (equal reason "decommissioned-marker-only")
                      (delete-file (expand-file-name "DECOMMISSIONED" dir)))
                    (delete-directory dir)
                    (sprite--registry-remove full)
                    (push entry removed))
                (error (setf (plist-get (car found) :error)
                             (error-message-string err)))))))))
    (setq stale-files (sprite--stale-server-files))
    (unless dry-run
      (mapc #'delete-file stale-files))
    (setq found (nreverse found)
          removed (nreverse removed))
    (when (called-interactively-p 'interactive)
      (if dry-run
          (message "Found %d stale state dir(s) and %d stale server file(s)"
                   (length found) (length stale-files))
        (message "Removed %d stale state dir(s) and %d stale server file(s)"
                 (length removed) (length stale-files))))
    (list :dry-run (and dry-run t)
          :found found
          :removed removed
          :stale-server-files stale-files)))

(cl-defun sprite-fan-out-async (items fn done &key on-error)
  "Call (FN ITEM CB) for each item in ITEMS concurrently.
Invokes DONE once with results preserving ITEMS order.  Duplicate item
callbacks are ignored.  If FN signals synchronously before invoking CB,
the slot settles to nil or (funcall ON-ERROR ITEM ERR) when ON-ERROR is
non-nil.  Exceptions from DONE propagate without redelivery."
  (let* ((list (seq-into items 'list))
         (count (length list)))
    (if (zerop count)
        (funcall done nil)
      (let* ((results (make-vector count nil))
             (remaining count)
             (dispatching t)
             (done-called nil)
             (maybe-finish
              (lambda ()
                (when (and (not dispatching) (not done-called) (zerop remaining))
                  (setq done-called t)
                  (funcall done (append results nil)))))
             (idx 0))
        (seq-do
         (lambda (item)
           (let* ((i idx)
                  (called nil)
                  (item-cb
                   (lambda (val)
                     (unless called
                       (setq called t)
                       (aset results i val)
                       (setq remaining (1- remaining))
                       (funcall maybe-finish)))))
             (setq idx (1+ idx))
             (condition-case err
                 (funcall fn item item-cb)
               (error
                (unless called
                  (funcall item-cb (when on-error (funcall on-error item err))))))))
         list)
        (setq dispatching nil)
        (funcall maybe-finish)))))

(defun sprite--fan-out-async (items fn done)
  "Internal wrapper calling `sprite-fan-out-async' for ITEMS, FN, DONE."
  (sprite-fan-out-async items fn done))

(defun sprite--eval-emacsclient-async (full-name form timeout callback)
  "Evaluate FORM in FULL-NAME via async emacsclient within TIMEOUT seconds.
Invokes CALLBACK once with (EXIT-CODE OUTPUT), or (nil nil) on error or
timeout.  Cleans up timer, process, and buffer before calling CALLBACK."
  (let* ((secs (or timeout 2))
         (buf (generate-new-buffer " *sprite-emacsclient-async*"))
         (proc nil)
         (timer nil)
         (settled nil)
         (finish (lambda (status output)
                   (unless settled
                     (setq settled t)
                     (when (timerp timer)
                       (cancel-timer timer)
                       (setq timer nil))
                     (when (and proc (process-live-p proc))
                       (delete-process proc))
                     (when (buffer-live-p buf)
                       (kill-buffer buf))
                     (funcall callback status output)))))
    (condition-case nil
        (progn
          (setq proc
                (make-process
                 :name (format "sprite-eval-%s" full-name)
                 :buffer buf
                 :noquery t
                 :command (append (list "emacsclient")
                                  (sprite--emacsclient-address-args full-name)
                                  (list "-w" (number-to-string (ceiling secs))
                                        "--eval" (format "%S" form)))
                 :sentinel
                 (lambda (p _event)
                   (when (not (process-live-p p))
                     (funcall finish
                              (process-exit-status p)
                              (when (buffer-live-p buf)
                                (with-current-buffer buf (buffer-string))))))))
          (setq timer (run-at-time secs nil (lambda () (funcall finish nil nil)))))
      (error (funcall finish nil nil)))))

(defun sprite--probe-emacsclient-async (full-name timeout callback)
  "Ping FULL-NAME via async emacsclient within TIMEOUT seconds.
Invokes CALLBACK once with non-nil when the ping evaluates non-nil."
  (sprite--eval-emacsclient-async
   full-name t timeout
   (lambda (status output)
     (funcall callback
              (and (eql status 0)
                   (stringp output)
                   (not (null (condition-case nil
                                  (read output)
                                (error nil)))))))))

(defun sprite-running-p-async (full-name callback &optional timeout probe)
  "Check asynchronously whether sprite FULL-NAME appears to be live.
Checks `sprite-process-live-p' first (no I/O); otherwise calls PROBE
\(FULL-NAME TIMEOUT CB) or `sprite--probe-emacsclient-async'.  TIMEOUT
defaults to 2 seconds.  Invokes CALLBACK once with non-nil if live."
  (let* ((called nil)
         (finish (lambda (alive)
                   (unless called
                     (setq called t)
                     (funcall callback (and alive t))))))
    (if (sprite-process-live-p full-name)
        (funcall finish t)
      (condition-case nil
          (if probe
              (funcall probe full-name (or timeout 2) finish)
            (sprite--probe-emacsclient-async full-name (or timeout 2) finish))
        (error (funcall finish nil))))))

(defun sprite--running-p-async (full-name callback &optional timeout)
  "Internal wrapper calling `sprite-running-p-async' for FULL-NAME."
  (sprite-running-p-async full-name callback timeout))

(defun sprite--wait-ready-poll-async (full-name timeout callback)
  "Poll FULL-NAME for readiness up to TIMEOUT seconds without blocking.
Calls CALLBACK once with non-nil when ready or nil on timeout.  Returns
a zero-argument cancel function."
  (let ((deadline (+ (float-time) (or timeout sprite-startup-timeout)))
        (done nil)
        (timer nil))
    (letrec ((step
              (lambda ()
                (setq timer nil)
                (unless done
                  (sprite--probe-emacsclient-async
                   full-name 2
                   (lambda (alive)
                     (unless done
                       (cond
                        (alive
                         (setq done t)
                         (funcall callback t))
                        ((>= (float-time) deadline)
                         (setq done t)
                         (funcall callback nil))
                        (t
                         (setq timer (run-at-time 0.2 nil step)))))))))))
      (funcall step)
      (lambda ()
        (setq done t)
        (when (timerp timer)
          (cancel-timer timer)
          (setq timer nil))))))

(cl-defun sprite-create-async (unique-name callback &key timeout tags lifecycle wait-ready)
  "Spawn a new sprite daemon with UNIQUE-NAME without blocking.
TIMEOUT defaults to `sprite-startup-timeout'.  Optional TAGS assigns role
tags.  Optional LIFECYCLE sets `ephemeral', `pool', or `bespoke'.
Optional WAIT-READY is (FULL-NAME TIMEOUT CB) overriding default
readiness polling.  Calls CALLBACK once with (:ok SPRITE) or
\(:error MESSAGE).  Returns a zero-argument cancel function."
  (let* ((parent (sprite-instance-name))
         (norm-tags (sprite--normalize-tags tags))
         (lc (sprite--resolve-lifecycle lifecycle norm-tags nil))
         (idx (sprite--next-idx parent unique-name))
         (full-name (sprite--format-full-name parent idx unique-name))
         (wait-secs (or timeout sprite-startup-timeout))
         (root-dir (when (or (sprite--lifecycle-isolated-p lc)
                             (eq (sprite--effective-state-layout) 'directory))
                     (sprite-instance-root full-name lc)))
         (settled nil)
         (poll-cancel nil)
         (finish (lambda (res)
                   (unless settled
                     (setq settled t)
                     (funcall callback res)))))
    (cond
     ((sprite--decommissioned-p full-name)
      (funcall finish
               (list :error (format "Sprite %s is decommissioned and cannot be restarted"
                                    full-name)))
      #'ignore)
     ((sprite--starting-p full-name)
      (funcall finish
               (list :error (format "Sprite %s already has a start in flight" full-name)))
      #'ignore)
     (t
      (setf (map-elt sprite--start-reservations full-name)
            (list :started (float-time) :deadline (+ (float-time) wait-secs)))
      (sprite--registry-put
       (sprite--make :name full-name
                     :idx idx
                     :parent parent
                     :unique-name unique-name
                     :root-dir root-dir
                     :lifecycle lc
                     :tags norm-tags))
      (condition-case err
          (progn
            (sprite--ensure-state-dir full-name)
            (let* ((s (sprite--spawn full-name))
                   (on-ready
                   (lambda (ready)
                     (unless settled
                       (sprite--cancel-start-reservation full-name)
                       (if ready
                           (progn
                             (sprite--clear-start-failure full-name)
                             (funcall finish
                                      (list :ok (or (sprite--registry-get full-name) s))))
                         (let ((msg (format "Sprite %s did not become ready within %ds"
                                            full-name wait-secs)))
                           (sprite--record-start-failure full-name msg 'timeout)
                           (when-let* ((cur (sprite--registry-get full-name)))
                             (setf (sprite-running-status cur) 'failed))
                           (funcall finish (list :error msg))))))))
              (setf (sprite-spawned-by s) (buffer-name (current-buffer)))
              (setf (sprite-lifecycle s) lc)
              (sprite--write-lifecycle-file full-name lc (sprite-state-dir s))
              (when norm-tags
                (setf (sprite-tags s) norm-tags)
                (sprite--write-tags-file full-name norm-tags))
              (sprite--registry-put s)
              (setq poll-cancel
                    (if wait-ready
                        (funcall wait-ready full-name wait-secs on-ready)
                      (sprite--wait-ready-poll-async full-name wait-secs on-ready)))
              (lambda ()
                (unless settled
                  (setq settled t)
                  (when (functionp poll-cancel)
                    (funcall poll-cancel))
                  (sprite--cancel-start-reservation full-name)))))
        (error
         (sprite--cancel-start-reservation full-name)
         (when-let* ((s (sprite--registry-get full-name)))
           (setf (sprite-running-status s) 'failed))
         (funcall finish (list :error (error-message-string err)))
         #'ignore))))))

(cl-defun sprite-stop-async (full-name callback &key send-kill)
  "Mark FULL-NAME suspended and send (kill-emacs) without blocking.
Optional SEND-KILL is (FULL-NAME FORM TIMEOUT CB) overriding the default
async emacsclient transport.  For `ephemeral' sprites, auto-wipes owned
state once stopped.  Calls CALLBACK once with t."
  (let ((ephemeral-p (sprite-ephemeral-p full-name)))
    (when-let* ((s (sprite--registry-get full-name)))
      (setf (sprite-suspended s) t
            (sprite-running-status s) 'suspended))
    (sprite--cancel-start-reservation full-name)
    (let* ((called nil)
           (finish (lambda (_val)
                     (unless called
                       (setq called t)
                       (if (and ephemeral-p (not send-kill))
                           (sprite--running-p-async
                            full-name
                            (lambda (alive)
                              (unless alive
                                (condition-case nil
                                    (sprite-wipe-owned full-name :allow-non-decommissioned t)
                                  (error nil)))
                              (funcall callback t)))
                         (funcall callback t))))))
      (if send-kill
          (funcall send-kill full-name '(kill-emacs) 5 finish)
        (sprite--eval-emacsclient-async full-name '(kill-emacs) 5
                                        (lambda (_s _o) (funcall finish t)))))))

(defun sprite-restart-spawn (full-name)
  "Spawn a fresh daemon for FULL-NAME without calling blocking `sprite-stop'.
Rejects decommissioned sprites and updates `start-time' on success."
  (when (sprite--decommissioned-p full-name)
    (user-error "Cannot restart decommissioned sprite: %s" full-name))
  (let ((s (sprite--registry-get full-name)))
    (sprite--ensure-state-dir full-name)
    (sprite--spawn full-name)
    (let ((fresh (sprite--registry-get full-name)))
      (when (and s fresh)
        (setf (sprite-start-time fresh) (current-time)))
      fresh)))

(defun sprite--server-file-refused-p-async (file callback &optional timeout)
  "Probe TCP server FILE without blocking; call CALLBACK non-nil if refused.
Opens a non-blocking TCP connection (`:nowait t') and invokes CALLBACK
once with t when the connection is refused/failed, or nil when the
connection succeeds, FILE is not a TCP server file, or TIMEOUT seconds
\(default 2) elapse."
  (let* ((line (condition-case nil
                   (with-temp-buffer
                     (insert-file-contents file nil 0 80)
                     (car (split-string (buffer-string) "\n")))
                 (error nil)))
         (secs (or timeout 2)))
    (if (not (and line (string-match "\\`\\([^: ]+\\):\\([0-9]+\\)" line)))
        (funcall callback nil)
      (let* ((host (match-string 1 line))
             (port (string-to-number (match-string 2 line)))
             (proc nil)
             (timer nil)
             (settled nil)
             (finish (lambda (refused)
                       (unless settled
                         (setq settled t)
                         (when (timerp timer)
                           (cancel-timer timer)
                           (setq timer nil))
                         (when (and proc (process-live-p proc))
                           (delete-process proc))
                         (funcall callback refused)))))
        (condition-case nil
            (progn
              (setq proc
                    (make-network-process
                     :name "sprite-stale-probe"
                     :noquery t
                     :nowait t
                     :host host
                     :service port
                     :sentinel (lambda (p event)
                                 (cond
                                  ((string-prefix-p "open" event)
                                   (funcall finish nil))
                                  ((or (string-prefix-p "failed" event)
                                       (string-prefix-p "connection broken" event)
                                       (string-prefix-p "deleted" event)
                                       (not (process-live-p p)))
                                   (funcall finish t))))))
              (when (and proc (eq (process-status proc) 'open))
                (funcall finish nil))
              (unless settled
                (setq timer (run-at-time secs nil (lambda () (funcall finish nil))))))
          (file-error (funcall finish t))
          (error (funcall finish nil)))))))

(defun sprite--stale-server-files-async (callback)
  "Find unprotected refused TCP server files asynchronously.
Calls CALLBACK with the list of refused files in `server-auth-dir'."
  (if (not (and (boundp 'server-auth-dir)
                server-auth-dir
                (file-directory-p server-auth-dir)))
      (funcall callback nil)
    (let* ((protected (sprite-protected-names))
           (candidates
            (seq-filter
             (lambda (f) (not (member (file-name-nondirectory f) protected)))
             (directory-files server-auth-dir t directory-files-no-dot-files-regexp))))
      (sprite-fan-out-async
       candidates
       (lambda (f cb)
         (sprite--server-file-refused-p-async
          f (lambda (refused) (funcall cb (and refused f)))))
       (lambda (results)
         (funcall callback (delq nil results)))))))

;;;###autoload
(defun sprite-cleanup-stale-async (dry-run callback)
  "Find, and optionally delete, stale sprite state dirs and server files.
Non-blocking counterpart to `sprite-cleanup-stale': liveness probes run
via `sprite--running-p-async' and TCP server-file probes use `:nowait t'.
When DRY-RUN is non-nil, report candidates without deleting anything.
Invokes CALLBACK once with a plist containing `:dry-run', `:found',
`:removed', `:stale-server-files', and `:server-file-errors'."
  (let* ((protected (sprite-protected-names))
         (dir-candidates
          (delq nil
                (seq-map
                 (lambda (full)
                   (unless (member full protected)
                     (when-let* ((reason (sprite--stale-state-reason full)))
                       (cons full reason))))
                 (sprite--discover-state-dirs))))
         (pending 2)
         (stale-dirs nil)
         (stale-files nil)
         (finish-part
          (lambda ()
            (cl-decf pending)
            (when (zerop pending)
              (let (found removed server-file-errors)
                (dolist (pair stale-dirs)
                  (let* ((full (car pair))
                         (reason (cdr pair))
                         (dir (sprite-state-directory :full-name full))
                         (entry (list :name full
                                      :directory (expand-file-name dir)
                                      :reason reason)))
                    (push entry found)
                    (unless dry-run
                      (condition-case err
                          (if (equal reason "ephemeral")
                              (progn
                                (sprite-wipe-owned full :allow-non-decommissioned t)
                                (push entry removed))
                            (when (equal reason "decommissioned-marker-only")
                              (delete-file (expand-file-name "DECOMMISSIONED" dir)))
                            (delete-directory dir)
                            (sprite--registry-remove full)
                            (push entry removed))
                        (error (setf (plist-get (car found) :error)
                                     (error-message-string err)))))))
                (unless dry-run
                  (seq-do
                   (lambda (file)
                     (condition-case err
                         (delete-file file)
                       (file-missing nil)
                       (file-error
                        (push (list :file file :error (error-message-string err))
                              server-file-errors))))
                   stale-files))
                (funcall callback
                         (list :dry-run (and dry-run t)
                               :found (nreverse found)
                               :removed (nreverse removed)
                               :stale-server-files stale-files
                               :server-file-errors (nreverse server-file-errors))))))))
    (sprite-fan-out-async
     dir-candidates
     (lambda (pair cb)
       (sprite--running-p-async
        (car pair)
        (lambda (alive) (funcall cb (and (not alive) pair)))))
     (lambda (checked)
       (setq stale-dirs (delq nil checked))
       (funcall finish-part)))
    (sprite--stale-server-files-async
     (lambda (files)
       (setq stale-files files)
       (funcall finish-part)))))

(defun sprite-direct-target (full-name)
  "Return the sprite-direct TARGET string for FULL-NAME.
When the sprite runs with `server-use-tcp', reads its TCP server file
via `sprite-direct-read-tcp-server-file' if present; otherwise returns
FULL-NAME as a Unix socket name."
  (if (and (bound-and-true-p server-use-tcp)
           (bound-and-true-p server-auth-dir))
      (progn
        (require 'sprite-direct)
        (or (sprite-direct-read-tcp-server-file
             (expand-file-name full-name server-auth-dir))
            full-name))
    full-name))

(defun sprite--direct-target (full-name)
  "Internal wrapper calling `sprite-direct-target' for FULL-NAME."
  (sprite-direct-target full-name))

;;;; Uptime formatting and remote frames
;;
;; The tabulated overview buffer (`sprite-list', `sprite-list-mode', etc.)
;; lives in sprite-list.el, loaded on demand -- it depends on tabulated-list
;; and transient, neither of which the rest of this file needs.

(defun sprite--format-uptime (seconds)
  "Format SECONDS as a human-readable uptime string.
Returns \"?\" when SECONDS is nil."
  (cond
   ((null seconds) "?")
   ((< seconds 60) (format "%ds" (round seconds)))
   ((< seconds 3600) (format "%dm" (round (/ seconds 60))))
   ((< seconds 86400) (format "%dh" (round (/ seconds 3600))))
   (t (format "%dd" (round (/ seconds 86400))))))

(defun sprite--format-duration (seconds)
  "Format SECONDS as a compact duration string, or \"?\" when nil."
  (cond
   ((null seconds)    "?")
   ((< seconds 60)   (format "%ds" seconds))
   ((< seconds 3600) (format "%dm" (/ seconds 60)))
   (t                (format "%dh" (/ seconds 3600)))))

(defcustom sprite-terminal-configs
  '(("ghostty"
     :description "Ghostty new window"
     :command ("ghostty" "+new-window" "--title=%t" "-e"
               "emacsclient" "--tty" :address))
    ("alacritty"
     :description "Alacritty IPC window"
     :command ("alacritty" "msg" "create-window" "--title" "%t"
               "--command" "emacsclient" "--tty" :address))
    ("kitty"
     :description "Kitty new OS window"
     :command ("kitty" "--title" "%t" "emacsclient" "--tty" :address))
    ("wezterm"
     :description "WezTerm start window"
     :command ("wezterm" "start" "--" "emacsclient" "--tty" :address))
    ("xterm"
     :description "XTerm window"
     :command ("xterm" "-T" "%t" "-e" "emacsclient" "--tty" :address)))
  "Named terminal emulator configs for `sprite-open-terminal-frame'.
Each entry is `(NAME . SPEC)` where NAME is a string and SPEC is either:
- a plist with `:command' (a list of string arguments or `:address',
  where `:address' splices `sprite--emacsclient-address-args', `%n'
  expands to the daemon name, `%t' to the formatted title, `%f' to the
  address flag, and `%s' to the socket/server-file name), optional
  `:description', and optional `:env' (list of \"VAR=VAL\" strings); or
- a function of `(NAME TITLE ADDRESS-ARGS)` returning a command argv."
  :type '(alist :key-type string
                :value-type (choice (plist :key-type symbol :value-type sexp)
                                    function))
  :group 'sprite)

(defcustom sprite-terminal-default-config "ghostty"
  "Default configuration key in `sprite-terminal-configs'.
When nil, `sprite-open-terminal-frame' prompts for a configuration."
  :type '(choice (const :tag "Always prompt" nil) string)
  :group 'sprite)

(defcustom sprite-terminal-title-format "emacs.%s"
  "Format string for terminal window titles, receiving the target name."
  :type 'string
  :group 'sprite)

(defun sprite--read-sprite-for-frame ()
  "Interactively select a sprite for opening a frame."
  (let* ((sprites (sprite-resolve-list))
         (name (sprite--annotated-or-plain-read
                "sprite:"
                (seq-map (lambda (s)
                           (cons (sprite-name s)
                                 (format "%s  up:%s"
                                         (or (sprite-running-status s) "?")
                                         (sprite--format-duration
                                          (when-let* ((st (sprite-start-time s)))
                                            (floor (float-time
                                                    (time-since st))))))))
                         sprites))))
    (seq-find (lambda (s) (equal name (sprite-name s))) sprites)))

(defun sprite--read-terminal-config ()
  "Interactively select a terminal configuration from `sprite-terminal-configs'."
  (unless sprite-terminal-configs
    (user-error "No terminal configurations defined in `sprite-terminal-configs'"))
  (sprite--annotated-or-plain-read
   "Terminal config: "
   (seq-map (lambda (entry)
              (let ((name (car entry))
                    (spec (cdr entry)))
                (cons name
                      (cond
                       ((and (listp spec) (plist-get spec :description)))
                       ((functionp spec) "function")
                       ((and (listp spec) (plist-get spec :command))
                        (mapconcat (lambda (x) (format "%s" x))
                                   (plist-get spec :command) " "))
                       (t "")))))
            sprite-terminal-configs)
   sprite-terminal-default-config))

(defun sprite--expand-terminal-arg (arg name title addr-args)
  "Expand placeholders in terminal argument string ARG."
  (let ((flag (car addr-args))
        (sock (cadr addr-args)))
    (replace-regexp-in-string
     "%[ntfs]"
     (lambda (match)
       (pcase match
         ("%n" name)
         ("%t" title)
         ("%f" (or flag ""))
         ("%s" (or sock ""))))
     arg t t)))

(defun sprite--resolve-terminal-command (target &optional config-name address-args)
  "Build terminal launch plist `(:command ARGV :env ENV)' for TARGET.
CONFIG-NAME selects an entry from `sprite-terminal-configs', defaulting
to `sprite-terminal-default-config'.  ADDRESS-ARGS overrides
`sprite--emacsclient-address-args' when supplied."
  (let* ((name (sprite--target-name target))
         (key (or config-name sprite-terminal-default-config))
         (entry (and key (assoc key sprite-terminal-configs))))
    (unless entry
      (user-error "Unknown terminal config: %S" key))
    (let* ((spec (cdr entry))
           (title (format sprite-terminal-title-format name))
           (addr-args (or address-args (sprite--emacsclient-address-args name))))
      (cond
       ((functionp spec)
        (let ((cmd (funcall spec name title addr-args)))
          (unless (and (consp cmd) (seq-every-p #'stringp cmd))
            (user-error "Terminal config %S must return a list of strings" key))
          (list :command cmd :env nil)))
       ((listp spec)
        (let ((template (plist-get spec :command)))
          (unless (consp template)
            (user-error "Terminal config %S has no :command list" key))
          (let ((argv (mapcan
                       (lambda (el)
                         (cond
                          ((eq el :address) (copy-sequence addr-args))
                          ((stringp el)
                           (list (sprite--expand-terminal-arg el name title addr-args)))
                          (t (user-error "Invalid element in terminal :command: %S" el))))
                       template)))
            (list :command argv :env (plist-get spec :env)))))
       (t (user-error "Invalid terminal config spec for %S" key))))))

;;;###autoload
(defun sprite-open-frame (sprite)
  "Open a new Emacs frame connected to SPRITE.
SPRITE may be a `sprite' struct or target name string.
When called interactively, select from accessible sprites via
`annotated-completing-read' (when available), annotated with status and
uptime."
  (interactive (list (sprite--read-sprite-for-frame)))
  (unless sprite
    (user-error "No sprite selected"))
  (let ((name (sprite--target-name sprite)))
    (with-environment-variables (("DISPLAY" (or (getenv "DISPLAY") ":0"))
                                 ("TERM" nil))
      (apply #'start-process
             (format "sprite-frame-%s" name)
             (get-buffer-create (sprite--log-buffer-name name))
             "emacsclient" "--no-wait" "--create-frame"
             (sprite--emacsclient-address-args sprite)))))

;;;###autoload
(defun sprite-open-terminal-frame (sprite &optional config-name address-args)
  "Open a terminal frame running `emacsclient --tty' for SPRITE.
SPRITE may be a `sprite' struct or target name string.
CONFIG-NAME selects an entry from `sprite-terminal-configs', defaulting
to `sprite-terminal-default-config'.  With a prefix argument interactively
\(or when `sprite-terminal-default-config' is nil), prompt for CONFIG-NAME.
Optional ADDRESS-ARGS overrides `sprite--emacsclient-address-args'."
  (interactive
   (let* ((s (sprite--read-sprite-for-frame))
          (cfg (if (or current-prefix-arg (null sprite-terminal-default-config))
                   (sprite--read-terminal-config)
                 sprite-terminal-default-config)))
     (list s cfg)))
  (unless sprite
    (user-error "No sprite selected"))
  (let* ((name (sprite--target-name sprite))
         (resolved (sprite--resolve-terminal-command
                    name config-name
                    (or address-args (sprite--emacsclient-address-args sprite))))
         (argv (plist-get resolved :command))
         (extra-env (plist-get resolved :env))
         (exe (car argv)))
    (unless (executable-find exe)
      (user-error "Terminal executable %S not found in PATH" exe))
    (let ((process-environment (append extra-env process-environment)))
      (with-environment-variables (("DISPLAY" (or (getenv "DISPLAY") ":0"))
                                   ("TERM" nil))
        (apply #'start-process
               (format "sprite-tty-frame-%s" name)
               (get-buffer-create (sprite--log-buffer-name name))
               exe (cdr argv))))))

;;;; Fleet API

(defcustom sprite-active-threshold 30
  "Seconds since last-contact after which a sprite is considered available.
A sprite is \"active\" if it was contacted within this many seconds."
  :type 'integer
  :group 'sprite)

(defcustom sprite-max-count 4
  "Maximum number of sprite `sprite-get-or-create-next' will spawn."
  :type 'integer
  :group 'sprite)


(defun sprite-worker-p ()
  "Return t if this instance is itself a sprite (has a parent)."
  (sprite--full-name-p (sprite-instance-name)))

(defun sprite-resolve-list ()
  "Return list of sprite structs accessible to this instance.
Includes direct children.  If this instance is itself a sprite (worker),
also includes sibling sprite from the same parent."
  (let ((own-id (sprite-instance-name)))
    (if (sprite-worker-p)
      (let ((parts (sprite--parse-full-name own-id)))
        (thread-last (sprite--registry-all)
          (seq-filter (lambda (s)
                        (and (sprite--live-p s)
                             (or (equal own-id (sprite-parent s))
                                 (equal (car parts) (sprite-parent s))))))))
      (thread-last (sprite--registry-all)
        (seq-filter (lambda (s)
                      (and (equal own-id (sprite-parent s))
                           (sprite--live-p s))))))))

(defun sprite-controller-p ()
  "Return t if this instance has at least one non-decommissioned sprite."
  (not (null (thread-last (sprite--registry-all)
               (seq-filter (lambda (s)
                              (and (equal (sprite-instance-name) (sprite-parent s))
                                   (sprite--live-p s))))))))

(defun sprite-available-p ()
  "Return t if any accessible sprite are configured."
  (not (null (sprite-resolve-list))))

(defun sprite--available-p (s)
  "Return t if sprite S has not been contacted recently."
  (or (null (sprite-last-contact s))
      (> (float-time (time-since (sprite-last-contact s)))
         sprite-active-threshold)))

(defun sprite-tags-of (sprite-or-name)
  "Return the list of symbol tags for SPRITE-OR-NAME."
  (let ((s (if (sprite-p sprite-or-name)
               sprite-or-name
             (sprite--registry-get (sprite--resolve-name sprite-or-name)))))
    (when s
      (copy-sequence (sprite-tags s)))))

(defun sprite--read-tag-list (prompt &optional default)
  "Read a list of sprite tags from the minibuffer using PROMPT."
  (let* ((known '("ephemeral" "pool" "fleet" "future" "dedicated" "interactive" "agentic"))
         (raw (completing-read-multiple
               prompt known nil nil
               (when default
                 (mapconcat #'symbol-name default ",")))))
    (sprite--normalize-tags raw)))

;;;###autoload
(defun sprite-set-tags (name tags)
  "Replace tags on sprite NAME with TAGS.
TAGS may be a symbol, string, or list of symbols/strings."
  (interactive
   (let* ((target (sprite--completing-read "Tag sprite: "))
          (cur (sprite-tags-of target)))
     (list target (sprite--read-tag-list "Tags (comma-separated): " cur))))
  (let* ((full-name (sprite--resolve-name name))
         (s (sprite--registry-get full-name))
         (norm (sprite--normalize-tags tags)))
    (setf (sprite-tags s) norm)
    (sprite--write-tags-file full-name norm)
    norm))

;;;###autoload
(defun sprite-tag (name &rest tags)
  "Add TAGS to sprite NAME, preserving existing tags."
  (interactive
   (let ((target (sprite--completing-read "Add tag to sprite: ")))
     (cons target (sprite--read-tag-list "Add tags: "))))
  (let* ((full-name (sprite--resolve-name name))
         (s (sprite--registry-get full-name))
         (combined (seq-uniq (append (sprite-tags s)
                                     (sprite--normalize-tags tags)))))
    (setf (sprite-tags s) combined)
    (sprite--write-tags-file full-name combined)
    combined))

;;;###autoload
(defun sprite-untag (name &rest tags)
  "Remove TAGS from sprite NAME."
  (interactive
   (let* ((target (sprite--completing-read "Remove tag from sprite: "))
          (cur (sprite-tags-of target)))
     (cons target
           (sprite--normalize-tags
            (completing-read-multiple
             "Remove tags: "
             (seq-map #'symbol-name cur))))))
  (let* ((full-name (sprite--resolve-name name))
         (s (sprite--registry-get full-name))
         (drop (sprite--normalize-tags tags))
         (remaining (seq-remove (lambda (tag) (memq tag drop))
                                (sprite-tags s))))
    (setf (sprite-tags s) remaining)
    (sprite--write-tags-file full-name remaining)
    remaining))

(defun sprite-pool-eligible-p (sprite-or-name &optional required-tags)
  "Return non-nil when SPRITE-OR-NAME is eligible for pool/fleet/future use.
Excludes provisional definitions, decommissioned sprites, `ephemeral'
sprites, and sprites carrying any tag in `sprite-dedicated-tags'.  When
`sprite-pool-require-tag' is non-nil, requires at least one tag from
`sprite-pool-tags'.  When REQUIRED-TAGS is non-nil, requires every tag
in REQUIRED-TAGS."
  (when-let* ((s (if (sprite-p sprite-or-name)
                     sprite-or-name
                   (sprite--registry-get sprite-or-name))))
    (let* ((full (sprite-name s))
           (tags (sprite-tags s))
           (req (sprite--normalize-tags required-tags)))
      (and (not (sprite--provisional-p s))
           (not (sprite--decommissioned-p full))
           (not (sprite-ephemeral-p s))
           (not (seq-some (lambda (tag) (memq tag sprite-dedicated-tags)) tags))
           (or (not sprite-pool-require-tag)
               (seq-some (lambda (tag) (memq tag sprite-pool-tags)) tags))
           (or (null req)
               (seq-every-p (lambda (tag) (memq tag tags)) req))))))

(defun sprite--usable-p (s &optional required-tags)
  "Return non-nil if sprite struct S is pool-eligible, running, and idle.
Check eligibility and availability first: `sprite--running-p' may ping S,
which refreshes `last-contact' and would make every pinged sprite look
busy."
  (and (sprite-pool-eligible-p s required-tags)
       (sprite--available-p s)
       (sprite--running-p (sprite-name s))))

(defun sprite--running-list ()
  "Return the subset of `sprite-resolve-list' that are actually running.
`sprite-resolve-list' includes any registry entry that has not been
decommissioned, even a stale one whose daemon process is long gone;
counting those against `sprite-max-count' would falsely report the
fleet as busy."
  (seq-filter (lambda (s) (sprite--running-p (sprite-name s))) (sprite-resolve-list)))

(defun sprite--pool-active-count ()
  "Return count of running or starting pool-eligible sprites."
  (seq-count (lambda (s)
               (and (sprite-pool-eligible-p s)
                    (or (sprite--starting-p (sprite-name s))
                        (sprite--running-p (sprite-name s)))))
             (sprite-resolve-list)))

(defun sprite--pool-stopped-candidate (&optional required-tags exclude)
  "Return first eligible stopped, non-suspended pool sprite matching REQUIRED-TAGS.
Skips names in EXCLUDE."
  (let ((self (sprite-instance-name)))
    (seq-find (lambda (s)
                (let ((full (sprite-name s)))
                  (and (equal (sprite-parent s) self)
                       (sprite-pool-eligible-p s required-tags)
                       (not (member full exclude))
                       (not (sprite-suspended s))
                       (not (sprite--starting-p full))
                       (not (sprite--running-p full)))))
              (sprite-resolve-list))))

(defun sprite--target-name (s)
  "Return target name string for sprite S (struct or string)."
  (if (stringp s) s (sprite-name s)))

;;;###autoload
(cl-defun sprite-get-next (&key tags)
  "Return the struct of the next available pool-eligible sprite, or nil.
\"Available\" means pool-eligible, running, and not recently contacted.
Optional TAGS requires matching tags."
  (seq-find (lambda (s) (sprite--usable-p s tags))
            (sprite-resolve-list)))

(defun sprite--next-worker-name (parent _idx &optional start)
  "Return first unused \"worker-N\" name across all indices of PARENT.
Starts searching from START (default 0), skipping any name present in
the registry or on disk under PARENT regardless of index."
  (let ((n (or start 0))
        (used (make-hash-table :test #'equal))
        candidate)
    (dolist (s (sprite--registry-all))
      (when (equal (sprite-parent s) parent)
        (puthash (sprite-unique-name s) t used)))
    (dolist (full (sprite--discover-state-dirs))
      (when-let* ((parts (sprite--parse-full-name full))
                  ((equal (car parts) parent)))
        (puthash (caddr parts) t used)))
    (while (progn
             (setq candidate (format "worker-%d" n))
             (gethash candidate used))
      (setq n (1+ n)))
    candidate))

;;;###autoload
(cl-defun sprite-get-or-create-next (&key timeout tags)
  "Return the next available pool sprite, recovering or creating one if needed.
Reuses an idle running pool worker first, then recovers an eligible
stopped pool worker via `sprite-ensure-running', then creates a new
pool-tagged worker (`<parent>.<idx>.worker') up to `sprite-max-count'.
Times out after TIMEOUT seconds.  Signals `user-error' if
`sprite-max-count' would be exceeded."
  (or (sprite-get-next :tags tags)
      (let ((active-count (sprite--pool-active-count)))
        (if (>= active-count sprite-max-count)
            (user-error "All %d sprite are busy and max-count (%d) reached"
                        active-count sprite-max-count)
          (if-let* ((stopped (sprite--pool-stopped-candidate tags)))
              (sprite-ensure-running (sprite-name stopped) :timeout timeout)
            (let ((worker-tags (seq-uniq (cons 'pool (sprite--normalize-tags tags)))))
              (sprite-create "worker" :timeout timeout :tags worker-tags
                             :lifecycle 'pool)))))))

;;;###autoload
(cl-defun sprite-get-or-create-fleet (count &key timeout tags)
  "Return a list of up to COUNT available or newly created pool sprites.
Reuses idle running pool workers first, recovers eligible stopped pool
workers via `sprite-ensure-running', and spawns new pool-tagged workers
up to `sprite-max-count' or COUNT."
  (let* ((available (seq-take
                     (seq-filter (lambda (s) (sprite--usable-p s tags))
                                 (sprite-resolve-list))
                     count))
         (needed (- count (length available)))
         (active-count (sprite--pool-active-count))
         (used-names (seq-map #'sprite-name available))
         (created-list nil))
    (while (and (> needed 0) (< active-count sprite-max-count))
      (let ((acquired
             (if-let* ((stopped (sprite--pool-stopped-candidate tags used-names)))
                 (ignore-errors
                   (sprite-ensure-running (sprite-name stopped) :timeout timeout))
               (let ((worker-tags (seq-uniq (cons 'pool (sprite--normalize-tags tags)))))
                 (ignore-errors
                   (sprite-create "worker" :timeout timeout :tags worker-tags
                                  :lifecycle 'pool))))))
        (if acquired
            (progn
              (push (sprite-name acquired) used-names)
              (push acquired created-list)
              (cl-decf needed)
              (cl-incf active-count))
          (setq needed 0))))
    (nconc available (nreverse created-list))))

;;;###autoload
(cl-defun sprite-start-sprites (count &key timeout tags)
  "Start COUNT new pool worker sprites, respecting `sprite-max-count'.
When called interactively, uses numeric prefix arg COUNT or prompts
for a positive integer.  TIMEOUT and TAGS are passed to `sprite-create'.
Returns the list of newly created `sprite' structs."
  (interactive
   (list (if current-prefix-arg
             (prefix-numeric-value current-prefix-arg)
           (read-number "Number of sprites to start: " 1))))
  (unless (and (integerp count) (> count 0))
    (user-error "Count must be a positive integer: %S" count))
  (let* ((active-count (sprite--pool-active-count))
         (capacity (- sprite-max-count active-count)))
    (when (<= capacity 0)
      (user-error "Cannot start sprites: %d running (sprite-max-count is %d)"
                  active-count sprite-max-count))
    (let ((to-start (min count capacity))
          (worker-tags (seq-uniq (cons 'pool (sprite--normalize-tags tags))))
          (created nil))
      (dotimes (_ to-start)
        (let ((s (sprite-create "worker" :timeout timeout :tags worker-tags
                                :lifecycle 'pool)))
          (push s created)
          (cl-incf active-count)))
      (setq created (nreverse created))
      (if (< (length created) count)
          (message "Started %d of %d requested sprite(s) (sprite-max-count %d reached): %s"
                   (length created) count sprite-max-count
                   (mapconcat #'sprite-name created ", "))
        (message "Started %d sprite(s): %s"
                 (length created)
                 (mapconcat #'sprite-name created ", ")))
      created)))

(defun sprite-fleet-diagnostics ()
  "Return a concise status plist for managed pool workers."
  (let* ((self (sprite-instance-name))
         (children (seq-filter (lambda (s)
                                 (and (equal (sprite-parent s) self)
                                      (not (sprite--provisional-p s))
                                      (not (sprite--decommissioned-p (sprite-name s)))))
                               (sprite--registry-all)))
         (pool (seq-filter #'sprite-pool-eligible-p children))
         (dedicated (seq-remove #'sprite-pool-eligible-p children)))
    (list :parent self
          :max-count sprite-max-count
          :pool-total (length pool)
          :dedicated-total (length dedicated)
          :starting (seq-count (lambda (s) (sprite--starting-p (sprite-name s))) pool)
          :suspended (seq-count #'sprite-suspended pool)
          :workers (seq-map (lambda (s)
                              (list :name (sprite-name s)
                                    :tags (sprite-tags s)
                                    :status (sprite-running-status s)
                                    :suspended (sprite-suspended s)
                                    :attempts (or (sprite-start-attempts s) 0)
                                    :last-failure (sprite-last-failure s)))
                            children))))


;;;; Global minor mode

(defvar-keymap sprite-mode-command-map
  "c" #'sprite-create
  "S" #'sprite-start-sprites
  "R" #'sprite-restart-all
  "l" #'sprite-list
  "o" #'sprite-open-frame
  "t" #'sprite-open-terminal-frame
  "n" #'sprite-get-or-create-next
  "u" #'sprite-reset
  "w" #'sprite-wipe
  "W" #'sprite-wipe-decommissioned)

(defcustom sprite-mode-map-prefix nil
  "Cons storing `sprite-mode-command-map' is bound as a nested prefix keymap.

Applied when `sprite-mode' is enabled and removed when it is
disabled.  Set to nil to skip binding it into any parent keymap."
  :type '(choice (const :tag "Do not bind" nil)
                 (cons (string :tag "Key") (symbol :tag "Keymap")))
  :group 'sprite)

(defun sprite-mode--bind-map-prefix ()
  "Bind `sprite-mode-command-map' per `sprite-mode-map-prefix'."
  (when sprite-mode-map-prefix
    (keymap-set (symbol-value (cdr sprite-mode-map-prefix))
                (car sprite-mode-map-prefix)
                (cons "sprite" sprite-mode-command-map))))

(defun sprite-mode--unbind-map-prefix ()
  "Remove the binding installed by `sprite-mode--bind-map-prefix'."
  (when sprite-mode-map-prefix
    (keymap-unset (symbol-value (cdr sprite-mode-map-prefix))
                  (car sprite-mode-map-prefix) t)))

(defun sprite-mode--enable ()
  "Wire the sprite registry into `savehist' persistence and populate it.
Registers `sprite--registry-saved' with `savehist-additional-variables' and
hooks the serialize/deserialize/activate/discovery steps onto `savehist' so
the registry survives across sessions, then scans the filesystem for
sprites already running to populate the in-memory registry immediately."
  (require 'savehist)
  (add-to-list 'savehist-additional-variables 'sprite--registry-saved)
  (add-hook 'savehist-save-hook #'sprite--registry-serialize)
  ;; Explicit depths, not call order: `sprite-defs-activate' and
  ;; `sprite--discover-and-sync-registry' need the registry already
  ;; populated, so `sprite--registry-deserialize' must run first.
  (add-hook 'savehist-mode-hook #'sprite--registry-deserialize -10)
  (add-hook 'savehist-mode-hook #'sprite-defs-activate)
  (add-hook 'savehist-mode-hook #'sprite--discover-and-sync-registry -5)
  ;; `savehist-mode-hook' only fires on the transition to enabled; if
  ;; `savehist-mode' is already on by the time `sprite-mode' is turned on,
  ;; run the same reconciliation steps directly.
  (when (bound-and-true-p savehist-mode)
    (sprite--registry-deserialize))
  (sprite--discover-and-sync-registry)
  (when (bound-and-true-p savehist-mode)
    (sprite-defs-activate))
  (sprite-mode--bind-map-prefix))

(defun sprite-mode--disable ()
  "Undo `sprite-mode--enable': remove sprite's `savehist' hooks and variable."
  (setq savehist-additional-variables
        (delq 'sprite--registry-saved savehist-additional-variables))
  (remove-hook 'savehist-save-hook #'sprite--registry-serialize)
  (remove-hook 'savehist-mode-hook #'sprite--registry-deserialize)
  (remove-hook 'savehist-mode-hook #'sprite-defs-activate)
  (remove-hook 'savehist-mode-hook #'sprite--discover-and-sync-registry)
  (sprite-mode--unbind-map-prefix))

(defvar-keymap sprite-mode-map
  :doc "Empty by design -- `sprite-mode' ships no default bindings of its
own. See `sprite-mode-command-map' for commands, nested per
`sprite-mode-map-prefix'; bind directly into this map for anything that
should be active unconditionally whenever `sprite-mode' is on.")

(defvar sprite-mode--active (bound-and-true-p sprite-mode)
  "Non-nil after Sprite management has been initialized.")

;;;###autoload
(define-minor-mode sprite-mode
  "Global minor mode for managing sprite (subordinate Emacs daemon) state.
Enabling wires the registry into `savehist' persistence and scans the
filesystem for already-running sprites to populate the registry;
disabling removes the `savehist' hooks and variable registration.
See `sprite-mode-map' and `sprite-mode-command-map'."
  :global t
  :group 'sprite
  :keymap sprite-mode-map
  (cond
   ((and sprite-mode (not sprite-mode--active))
    (setq sprite-mode--active t)
    (condition-case err
        (sprite-mode--enable)
      (error
       (sprite-mode -1)
       (signal (car err) (cdr err)))))
   ((and (not sprite-mode) sprite-mode--active)
    (sprite-mode--disable)
    (setq sprite-mode--active nil))))

(provide 'sprite-daemon)
;;; sprite-daemon.el ends here
