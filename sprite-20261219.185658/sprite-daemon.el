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
  spawned-by
  start-time
  last-contact
  running-status
  startup       ; nil | 'sync | 'idle — non-nil marks a declared definition
  origin        ; nil (managed) | 'self | 'external-daemon | 'external-process | 'other-sprite
  command-line  ; process command line string when discovered from OS
  server-type   ; nil | 'tcp | 'socket
  server-file)  ; socket or server-auth file path when discovered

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
        :spawned-by (sprite-spawned-by s)
        :start-time (sprite-start-time s)
        :last-contact (sprite-last-contact s)
        :startup (sprite-startup s)))

(defun sprite--plist-to-struct (plist)
  "Reconstruct a sprite struct from PLIST."
  (sprite--make
   :name (plist-get plist :name)
   :idx (plist-get plist :idx)
   :parent (plist-get plist :parent)
   :unique-name (plist-get plist :unique-name)
   :pid (plist-get plist :pid)
   :state-dir (plist-get plist :state-dir)
   :spawned-by (plist-get plist :spawned-by)
   :start-time (plist-get plist :start-time)
   :last-contact (plist-get plist :last-contact)
   :startup (plist-get plist :startup)))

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
  "Return full-name strings for all sprite state directories on disk."
  (when (file-directory-p (sprite-state-directory))
    (thread-last (directory-files (sprite-state-directory) nil nil t)
      (seq-filter #'sprite--full-name-p))))

(defun sprite--decommissioned-p (full-name)
  "Return t if the DECOMMISSIONED marker file exists for FULL-NAME."
  (file-exists-p
   (file-name-concat (sprite-state-directory :full-name full-name) "DECOMMISSIONED")))

(defun sprite--write-decommissioned-file (full-name)
  "Write the DECOMMISSIONED marker file for FULL-NAME, returning t on success."
  (condition-case _
      (progn
        (write-region "" nil
                      (file-name-concat (sprite-state-directory :full-name full-name)
                                        "DECOMMISSIONED"))
        t)
    (error nil)))

(defun sprite--allocated-indices (parent)
  "Return list of idx integers in use for PARENT, from disk state directories."
  (thread-last (sprite--discover-state-dirs)
    (seq-map #'sprite--parse-full-name)
    (seq-filter (lambda (parts)
                  (and parts
                       (equal parent (car parts))
                       (not (sprite--decommissioned-p
                              (sprite--format-full-name
                               (car parts) (cadr parts) (caddr parts)))))))
    (seq-map #'cadr)))

(defun sprite--next-idx (parent)
  "Return the lowest non-negative integer index not in use for PARENT."
  (let ((used (sprite--allocated-indices parent))
        (n 0))
    (while (member n used)
      (setq n (1+ n)))
    n))

(defun sprite--make-from-state-dir (full-name)
  "Create minimal sprite struct from discovered state directory FULL-NAME."
  (if-let* ((parts (sprite--parse-full-name full-name)))
    (let ((parent (nth 0 parts))
          (idx (nth 1 parts))
          (unique-name (nth 2 parts)))
      (sprite--make :name full-name
                    :idx idx
                    :parent parent
                    :unique-name unique-name
                    :state-dir (sprite-state-directory :full-name full-name)))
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
Scans sibling `*-sprite' directories under `sprite-state-root'.
Returns plists `(:name :parent :idx :unique-name :state-dir :decommissioned)'."
  (let* ((root (sprite-state-root))
         (own-dir (file-name-as-directory (expand-file-name (sprite-state-directory))))
         (host (car (sprite-conf-host-and-instance)))
         (prefix (concat host "-"))
         result)
    (when (file-directory-p root)
      (dolist (dir (directory-files root t directory-files-no-dot-files-regexp))
        (let ((base (file-name-nondirectory dir))
              (dir-slash (file-name-as-directory (expand-file-name dir))))
          (when (and (file-directory-p dir)
                     (not (equal dir-slash own-dir))
                     (string-prefix-p prefix base)
                     (string-match-p "-sprite\\(?:-.*\\)?\\'" base))
            (dolist (child (directory-files dir nil nil t))
              (when-let* ((parts (sprite--parse-full-name child)))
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

(defun sprite-discover-all-instances (&optional include-decommissioned)
  "Return `sprite' structs for all Emacs instances visible on this system.
Includes the current instance (`origin' `'self'), this instance's managed
sprites (`origin' nil), other daemons' sprites (`origin' `'other-sprite'),
external Emacs daemons (`origin' `'external-daemon'), and standalone
external Emacs processes (`origin' `'external-process').
Does not mutate `sprite--registry'.  When INCLUDE-DECOMMISSIONED is
non-nil, include decommissioned sprites for this and other daemons."
  (sprite--discover-and-sync-registry)
  (let* ((self-name (sprite-instance-name))
         (self-pid (emacs-pid))
         (procs (sprite--list-emacs-processes))
         (endpoints (sprite--discover-server-endpoints))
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
                     :spawned-by (sprite-spawned-by s)
                     :start-time (sprite-start-time s)
                     :last-contact (sprite-last-contact s)
                     :running-status (sprite-running-status s)
                     :startup (sprite-startup s)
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

;;;; Definitions — declared sub-sprite instances

(defun sprite--provisional-p (s)
  "Return non-nil when S is a declared definition not yet spawned.
Provisional entries carry a `startup' value but have no numeric index."
  (and (sprite-startup s) (null (sprite-idx s))))

(cl-defun sprite-define (&key unique-name (parent (sprite-instance-name)) (startup 'idle))
  "Declare that a sprite named UNIQUE-NAME should exist under PARENT.
STARTUP controls creation when absent:
  `sync'  — create immediately when `sprite-defs-activate' runs.
  `idle'  — create on the next Emacs idle period after activation.
Definitions persist across sessions via savehist.  Returns the
provisional sprite struct."
  (unless unique-name
    (user-error "sprite-define: :unique-name is required"))
  (let* ((key (format "%s.%s" parent unique-name))
         (s (or (sprite--registry-get key)
                (sprite--make :name key :parent parent :unique-name unique-name))))
    (setf (sprite-startup s) startup)
    (sprite--registry-put s)
    s))

(defun sprite-defs-activate ()
  "Reconcile declared definitions with the running instance.
For each provisional entry whose :parent matches `sprite-instance-name':
  - If a real sprite with the same (parent, unique-name) is already in
    the registry, promote it (copy startup, remove provisional entry).
  - If absent and startup is `sync', create the sprite immediately.
  - If absent and startup is `idle', schedule via the session idle hook."
  (let ((self (sprite-instance-name)))
    (seq-do
     (lambda (s)
       (when (and (sprite--provisional-p s) (equal (sprite-parent s) self))
         (let ((live (seq-find (lambda (r)
                                 (and (sprite--full-name-p (sprite-name r))
                                      (equal (sprite-parent r) (sprite-parent s))
                                      (equal (sprite-unique-name r) (sprite-unique-name s))))
                               (sprite--registry-all))))
           (cond
            (live
             (setf (sprite-startup live) (sprite-startup s))
             (sprite--registry-remove (sprite-name s)))
            ((eq (sprite-startup s) 'sync)
             (let ((new-s (sprite-create (sprite-unique-name s))))
               (setf (sprite-startup new-s) (sprite-startup s))
               (sprite--registry-put new-s)
               (sprite--registry-remove (sprite-name s))))
            (t
             (require 'sprite-system)
             (sprite-system-add-on-idle #'sprite-defs-activate-idle-check))))))
     (sprite--registry-all))))

(defun sprite-defs-activate-idle-check ()
  "Idle hook: activate pending definitions; deregister when none remain."
  (sprite-defs-activate)
  (unless (seq-some #'sprite--provisional-p (sprite--registry-all))
    (require 'sprite-system)
    (sprite-system-remove-on-idle #'sprite-defs-activate-idle-check)))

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
registry.  Signals `user-error' if NAME cannot be resolved."
  (cond
   ((sprite--registry-get name) name)
   (t
    (if-let* ((found (seq-find (lambda (s)
                                 (equal name (sprite-unique-name s)))
                               (sprite--registry-all))))
      (sprite-name found)
      (user-error "No sprite found with name: %s" name)))))

(defun sprite--ensure-state-dir (full-name)
  "Create the state directory for FULL-NAME if it does not exist.
Returns the state directory path."
  (let ((dir (sprite-state-directory :full-name full-name)))
    (make-directory dir t)
    dir))

(defun sprite--spawn (full-name)
  "Low-level: start an Emacs daemon named FULL-NAME.
Returns the sprite struct with `start-time' set.  Updates the registry."
  (let* ((s (or (sprite--registry-get full-name)
                (sprite--make-from-state-dir full-name)))
         (log-buf (get-buffer-create (sprite--log-buffer-name full-name)))
         (proc (start-process "sprite-daemon" log-buf
                              (expand-file-name invocation-name invocation-directory)
                              (concat "--daemon=" full-name))))
    (setf (sprite-pid s) (process-id proc))
    (setf (sprite-start-time s) (current-time))
    (sprite--registry-put s)
    s))

(defun sprite--running-p (full-name)
  "Return t if the sprite FULL-NAME appears to be live.
Checks whether the log buffer's associated process is still alive with a
matching PID first; falls back to an emacsclient ping.  The ping is not
real work, so it does not update `last-contact' (which would mark every
checked sprite busy)."
  (or (when-let* ((buf (get-buffer (sprite--log-buffer-name full-name)))
                  (proc (get-buffer-process buf))
                  ((process-live-p proc))
                  (s (sprite--registry-get full-name))
                  (pid (sprite-pid s))
                  ((= pid (process-id proc))))
        t)
      (not (null (condition-case nil
                     (sprite--call-and-read full-name t)
                   (error nil))))))

(cl-defun sprite--wait-for-server (full-name &key timeout-secs)
  "Poll until sprite FULL-NAME's server is accepting connections.
Times out after TIMEOUT-SECS seconds (default 10).  Returns t on success."
  (let ((deadline (time-add (current-time) (or timeout-secs 10)))
        ready)
    (while (and (not ready) (time-less-p (current-time) deadline))
      (when (with-sprite full-name t)
        (setq ready t))
      (unless ready
        (sleep-for 0.5)))
    ready))

;;;###autoload
(cl-defun sprite-create (unique-name &key timeout)
  "Spawn a new sprite daemon with UNIQUE-NAME under the current instance.
The current instance's ID becomes the parent.
Returns the new sprite struct.

Times out after TIMEOUT seconds."
  (interactive "sSprite unique name: ")
  (let* ((parent (sprite-instance-name))
         (idx (sprite--next-idx parent))
         (full-name (sprite--format-full-name parent idx unique-name))
         (wait-timeout (or timeout sprite-startup-timeout)))
    (when (sprite--decommissioned-p full-name)
      (user-error "Sprite %s is decommissioned and cannot be restarted" full-name))
    (sprite--ensure-state-dir full-name)
    (let ((s (sprite--spawn full-name)))
      (setf (sprite-spawned-by s)
            (buffer-name (current-buffer)))
      (sprite--registry-put s)
      (unless (sprite--wait-for-server full-name :timeout-secs wait-timeout)
        (user-error "Sprite %s did not become ready within %ds"
                    full-name wait-timeout))
      s)))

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
  "Send (kill-emacs) to sprite NAME via emacsclient."
  (interactive (list (sprite--completing-read "Stop sprite: ")))
  (with-sprite (sprite--resolve-name name) (kill-emacs)))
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

;;;###autoload
(defun sprite-wipe (name)
  "Wipe decommissioned sprite NAME: delete state dir and registry entry.
Signals `user-error' if NAME is not decommissioned, is the current
instance, or is still running.  Returns the wiped full sprite name."
  (interactive (list (sprite--read-decommissioned-name "Wipe decommissioned sprite: ")))
  (let* ((full-name (sprite--resolve-decommissioned-name name))
         (dir (sprite-state-directory :full-name full-name)))
    (when (equal full-name (sprite-instance-name))
      (user-error "Cannot wipe current sprite instance: %s" full-name))
    (when (sprite--running-p full-name)
      (user-error "Cannot wipe running sprite: %s" full-name))
    (when (and dir (file-directory-p dir)
               (not (file-symlink-p (directory-file-name dir))))
      (delete-directory dir t))
    (sprite--registry-remove full-name)
    (when-let* ((buf (get-buffer (sprite--log-buffer-name full-name))))
      (let ((proc (get-buffer-process buf)))
        (when (or (null proc) (not (process-live-p proc)))
          (kill-buffer buf))))
    full-name))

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

(defun sprite--stale-state-reason (full)
  "Return reason string when FULL's state dir holds only staleness, else nil.
A directory is stale when it is a real directory (not a symlink)
containing either nothing or only a DECOMMISSIONED marker."
  (let* ((dir (sprite-state-directory :full-name full))
         (files (and (file-directory-p dir)
                     (not (file-symlink-p (directory-file-name dir)))
                     (directory-files dir nil directory-files-no-dot-files-regexp))))
    (cond
     ((not (file-directory-p dir)) nil)
     ((file-symlink-p (directory-file-name dir)) nil)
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
                  (progn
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

(defun sprite--direct-target (full-name)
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

(defun sprite--usable-p (s)
  "Return non-nil if sprite struct S is running and available.
Check availability first: `sprite--running-p' may ping S, which refreshes
`last-contact' and would make every pinged sprite look busy."
  (and (sprite--available-p s)
       (sprite--running-p (sprite-name s))))

(defun sprite--running-list ()
  "Return the subset of `sprite-resolve-list' that are actually running.
`sprite-resolve-list' includes any registry entry that has not been
decommissioned, even a stale one whose daemon process is long gone;
counting those against `sprite-max-count' would falsely report the
fleet as busy."
  (seq-filter (lambda (s) (sprite--running-p (sprite-name s))) (sprite-resolve-list)))

(defun sprite--target-name (s)
  "Return target name string for sprite S (struct or string)."
  (if (stringp s) s (sprite-name s)))

;;;###autoload
(defun sprite-get-next ()
   "Return the struct of the next available sprite, or nil.
 \"Available\" means running and not recently contacted."
   (seq-find #'sprite--usable-p (sprite-resolve-list)))

(defun sprite--next-worker-name (parent idx &optional start)
  "Return first non-decommissioned \"worker-N\" name for PARENT at IDX.
Starts searching from START (default 0), skipping any name whose full
sprite name is already decommissioned or present in the registry."
  (let ((n (or start 0))
        candidate)
    (while (progn
             (setq candidate (format "worker-%d" n))
             (let ((full (sprite--format-full-name parent idx candidate)))
               (or (sprite--decommissioned-p full)
                   (sprite--registry-get full))))
      (setq n (1+ n)))
    candidate))

;;;###autoload
(cl-defun sprite-get-or-create-next (&key timeout)
   "Return the next available sprite, creating one if none are free.
 Times out after TIMEOUT seconds.  Signals `user-error' if
 `sprite-max-count' would be exceeded."
   (or (sprite-get-next)
       (let ((active-count (length (sprite--running-list))))
         (if (>= active-count sprite-max-count)
             (user-error "All %d sprite are busy and max-count (%d) reached"
                         active-count sprite-max-count)
           (let* ((parent (sprite-instance-name))
                  (idx (sprite--next-idx parent))
                  (wname (sprite--next-worker-name parent idx active-count)))
             (sprite-create wname :timeout timeout))))))

;;;###autoload
(cl-defun sprite-get-or-create-fleet (count &key timeout)
   "Return a list of up to COUNT available or newly created sprite structs.
 Reuses available sprites first, spawning new ones up to `sprite-max-count'
 or COUNT."
   (let* ((available (seq-take (seq-filter #'sprite--usable-p (sprite-resolve-list)) count))
          (needed (- count (length available)))
          (active-count (length (sprite--running-list)))
          (created-list nil)
          (created nil))
     (while (and (> needed 0) (< active-count sprite-max-count))
       (let* ((parent (sprite-instance-name))
              (idx (sprite--next-idx parent))
              (wname (sprite--next-worker-name parent idx active-count)))
         (setq created (ignore-errors
                         (sprite-create wname :timeout timeout))))
       (if created
           (progn
             (push created created-list)
             (cl-decf needed)
             (cl-incf active-count))
         (setq needed 0)))
     (nconc available (nreverse created-list))))

;;;###autoload
(cl-defun sprite-start-sprites (count &key timeout)
  "Start COUNT new worker sprites, respecting `sprite-max-count'.
When called interactively, uses numeric prefix arg COUNT or prompts
for a positive integer.  TIMEOUT is passed to `sprite-create'.
Returns the list of newly created `sprite' structs."
  (interactive
   (list (if current-prefix-arg
             (prefix-numeric-value current-prefix-arg)
           (read-number "Number of sprites to start: " 1))))
  (unless (and (integerp count) (> count 0))
    (user-error "Count must be a positive integer: %S" count))
  (let* ((active-count (length (sprite--running-list)))
         (capacity (- sprite-max-count active-count)))
    (when (<= capacity 0)
      (user-error "Cannot start sprites: %d running (sprite-max-count is %d)"
                  active-count sprite-max-count))
    (let ((to-start (min count capacity))
          (created nil))
      (dotimes (_ to-start)
        (let* ((parent (sprite-instance-name))
               (idx (sprite--next-idx parent))
               (wname (sprite--next-worker-name parent idx active-count))
               (s (sprite-create wname :timeout timeout)))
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
