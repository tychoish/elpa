;;; arch-upgrade.el --- On-demand package upgrade groups -*- lexical-binding: t; -*-

;;; Commentary:
;; Configured package groups executed through `hitl-plan' with a serial,
;; asynchronous worker driver.  Full system upgrades remain available through
;; `arch-upgrade-all'.

;;; Code:

(require 'arch)
(require 'logx)
(require 'hitl-plan)
(require 'hitl-plan-ui)

(defcustom arch-upgrade-packages-list nil
  "Package names to upgrade with `arch-upgrade-packages'.
Packages must already be installed on the selected host.  AUR packages
use `arch-aur-install-method', including ABS rebuilds for development packages."
  :type '(repeat string)
  :group 'arch)

(defcustom arch-upgrade-package-groups nil
  "Alist of named package groups, such as ((daily . (\"foo\" \"bar\"))).
Each group is upgraded on demand with `arch-upgrade-group' on the selected host."
  :type '(alist :key-type symbol :value-type (repeat string))
  :group 'arch)

(defvar arch-upgrade--sessions (make-hash-table :test #'equal)
  "Runtime state for active `arch' upgrade plans keyed by plan ID.")

(defun arch-upgrade--names (packages)
  "Validate PACKAGES and return unique string names in their original order."
  (thread-last (flatten-tree packages)
               (seq-map (lambda (name)
                          (let ((name (if (symbolp name) (symbol-name name) name)))
                            (unless (and (stringp name)
                                         (string-match-p "\\`[[:alnum:]@+_.][[:alnum:]@+_.:-]*\\'" name))
                              (user-error "Invalid package name: %S" name))
                            name)))
               (seq-uniq)))

;;;###autoload
(defun arch-register-upgrade-package (&rest packages)
  "Append unique PACKAGES to `arch-upgrade-packages-list'.
Accept strings, symbols, or lists of either.  Return the resulting list."
  (setq arch-upgrade-packages-list
        (arch-upgrade--names (append arch-upgrade-packages-list packages))))

;;;###autoload
(defun arch-register-package-group (group &rest packages)
  "Register or append unique PACKAGES under GROUP in `arch-upgrade-package-groups'.
GROUP is a symbol.  Accept strings, symbols, or lists of either."
  (unless (symbolp group)
    (user-error "Package group must be a symbol: %S" group))
  (let* ((existing (cdr (assq group arch-upgrade-package-groups)))
         (merged (arch-upgrade--names (append existing packages))))
    (setf (alist-get group arch-upgrade-package-groups) merged)
    merged))

(defun arch-upgrade--format-target (target)
  "Return (HOST . LABEL) for an `arch' `hitl-plan' TARGET."
  (let ((host (or (plist-get target :host) "local"))
        (name (or (plist-get target :name) "?"))
        (backend (or (plist-get target :backend) "pacman"))
        (aur (plist-get target :aur)))
    (cons host (if aur (format "%s (%s, AUR)" name backend)
                 (format "%s (%s)" name backend)))))

(defun arch-upgrade--visit-target (target &optional _other-window)
  "Inspect worker output or package info for `arch' TARGET."
  (let ((arch-host (plist-get target :host))
        (arch-default-backend (or (plist-get target :backend) arch-default-backend))
        (worker (arch--worker-buffer)))
    (if (buffer-live-p worker)
        (display-buffer worker)
      (arch-show-info (plist-get target :name)))))

(defun arch-upgrade--format-summary (plan)
  "Return summary header pairs for an `arch' `hitl-plan' PLAN."
  (let* ((meta (hitl-plan-metadata plan))
         (host (or (plist-get meta :host) "local"))
         (backend (or (plist-get meta :backend) "pacman")))
    (list (cons "Host" (format "%s (%s)" host backend)))))

(defun arch-upgrade--dispatch-step (mode)
  "Dispatch current `hitl-plan' step asynchronously under MODE.
MODE is `upgrade' or `abs-install'."
  (let* ((plan hitl-plan-current-plan)
         (step hitl-plan-current-step)
         (step-id (hitl-plan-step-id step))
         (target hitl-plan-current-target)
         (meta (hitl-plan-metadata plan))
         (host (or (plist-get target :host) (plist-get meta :host)))
         (backend-name (or (plist-get target :backend) (plist-get meta :backend) arch-default-backend))
         (aur-backend (or (plist-get meta :aur-backend) arch-aur-backend))
         (aur-method (or (plist-get target :aur-method) (plist-get meta :aur-method) arch-aur-install-method))
         (name (plist-get target :name))
         (aur-p (or (eq mode 'abs-install) (plist-get target :aur)))
         (arch-host host)
         (arch-default-backend backend-name)
         (arch-aur-backend aur-backend)
         (arch-aur-install-method aur-method)
         (backend (arch--default-backend))
         (session (map-elt arch-upgrade--sessions (hitl-plan-id plan)))
         (worker (or (plist-get session :worker) (arch--worker-buffer)))
         (callback nil))
    (unless session
      (setq session (list :worker worker :host host :backend backend-name
                          :active-callback nil :active-step-id nil))
      (setf (map-elt arch-upgrade--sessions (hitl-plan-id plan)) session))
    (setq callback
          (lambda (process)
            (when (and session (eq (plist-get session :active-step-id) step-id))
              (setf (plist-get session :active-callback) nil
                    (plist-get session :active-step-id) nil))
            (if (and process (eq (process-status process) 'exit)
                     (zerop (process-exit-status process)))
                (hitl-plan-complete-step plan step-id 'done)
              (hitl-plan-complete-step
               plan step-id 'failed
               (if process
                   (format "%s: %d" (process-status process) (process-exit-status process))
                 "Could not start worker")))))
    (setq session (plist-put session :active-callback callback))
    (setq session (plist-put session :active-step-id step-id))
    (setq session (plist-put session :worker worker))
    (setf (map-elt arch-upgrade--sessions (hitl-plan-id plan)) session)
    (let ((arch--operation-callback callback))
      (cond
       ((eq mode 'install)
        (let* ((method (arch-backend-default-install-method backend))
               (fn (or (cdr (assq method (arch-backend-install-methods backend)))
                       (cdr (car (arch-backend-install-methods backend))))))
          (unless fn
            (user-error "Backend does not support package installation"))
          (funcall fn name)))
       ((eq mode 'abs-install)
        (let ((arch--aur-operation 'upgrade))
          (funcall (or (arch-backend-abs-install-fn (arch--aur-backend))
                       (user-error "Backend does not support ABS"))
                   name)))
       (aur-p
        (pcase aur-method
          ('abs
           (let ((arch--aur-operation 'upgrade))
             (funcall (or (arch-backend-abs-install-fn (arch--aur-backend))
                          (user-error "Backend does not support ABS"))
                      name)))
          ('helper
           (funcall (or (arch-backend-aur-batch-fn (arch--aur-backend))
                        (user-error "Backend does not support AUR helper upgrades"))
                    (list name) 'upgrade))
          (_ (user-error "Invalid AUR install method"))))
       (t
        (funcall (or (arch-backend-upgrade-fn backend)
                     (user-error "Backend does not support upgrades"))
                 name))))
    (hitl-plan-async "Queued/running")))

(defun arch-upgrade--cancel-step (plan step)
  "Cancel active or queued worker process for STEP of `arch' PLAN."
  (when-let* ((session (map-elt arch-upgrade--sessions (hitl-plan-id plan)))
              (cb (plist-get session :active-callback)))
    (setq arch--worker-queue
          (seq-remove (lambda (operation) (eq (nth 4 operation) cb))
                      arch--worker-queue))
    (when-let* ((worker (plist-get session :worker))
                ((buffer-live-p worker))
                (process (get-buffer-process worker))
                ((eq (process-get process 'arch-callback) cb))
                ((process-live-p process)))
      (interrupt-process process))
    (when (eql (plist-get session :active-step-id) (hitl-plan-step-id step))
      (setf (plist-get session :active-callback) nil
            (plist-get session :active-step-id) nil))))

(defun arch-upgrade--recover-step (_plan step)
  "Show worker output for failed STEP of an `arch' plan."
  (let* ((target (hitl-plan-step-target step))
         (arch-host (plist-get target :host))
         (arch-default-backend (or (plist-get target :backend) arch-default-backend))
         (worker (arch--worker-buffer)))
    (if (buffer-live-p worker)
        (display-buffer worker)
      (user-error "Worker buffer no longer exists"))))

(hitl-plan-register-domain 'arch
  :label "Arch System Packages"
  :async-p t
  :yield-delay 0.005
  :concurrency 1
  :resolve-target #'identity
  :format-target #'arch-upgrade--format-target
  :visit-target #'arch-upgrade--visit-target
  :format-summary #'arch-upgrade--format-summary
  :cancel-step #'arch-upgrade--cancel-step
  :recover-step #'arch-upgrade--recover-step)

(hitl-plan-register-op 'arch 'upgrade
  :key ?u
  :label "upgrade system package"
  :describe (lambda () "upgrade")
  :apply (lambda () (arch-upgrade--dispatch-step 'upgrade)))

(hitl-plan-register-op 'arch 'install
  :key ?i
  :label "install missing package"
  :describe (lambda () "install")
  :apply (lambda () (arch-upgrade--dispatch-step 'install)))

(hitl-plan-register-op 'arch 'abs-install
  :key ?b
  :label "AUR ABS build/upgrade"
  :describe (lambda () "abs-install")
  :apply (lambda () (arch-upgrade--dispatch-step 'abs-install)))

(defun arch-upgrade--active-host-plan (host)
  "Return an active or paused-with-pending `arch' upgrade plan for HOST, if any."
  (seq-find
   (lambda (plan)
     (and (eq (hitl-plan-domain plan) 'arch)
          (equal (plist-get (hitl-plan-metadata plan) :host) host)
          (or (hitl-plan-async-running-p plan)
              (eq (hitl-plan-status plan) 'running))))
   (map-values hitl-plan--store)))

;;;###autoload
(defun arch-upgrade-packages (&optional packages)
  "Upgrade installed PACKAGES, defaulting to `arch-upgrade-packages-list'.
Confirm once, then execute asynchronously in a `hitl-plan-mode' buffer.
Return the review buffer, or nil when confirmation is declined."
  (interactive)
  (let* ((names (or (arch-upgrade--names (or packages arch-upgrade-packages-list))
                    (user-error "No upgrade packages configured")))
         (backend (arch--default-backend))
         (installed (funcall (arch-backend-list-fn backend)))
         (missing (seq-remove (lambda (name)
                                (seq-find (lambda (pkg) (equal (arch-pkg-name pkg) name)) installed))
                              names))
         (host arch-host)
         (backend-name arch-default-backend)
         (aur-backend arch-aur-backend)
         (aur-method arch-aur-install-method)
         (foreign (when-let* ((fn (arch-backend-foreign-fn backend))) (funcall fn))))
    (when missing
      (user-error "Packages not installed on %s: %s" (or host "local") (string-join missing ", ")))
    (when (arch-upgrade--active-host-plan host)
      (user-error "An upgrade session is already active for this host"))
    (when (yes-or-no-p (format "Upgrade %d packages on %s? " (length names) (or host "local")))
      (let* ((aur-names
              (seq-filter (lambda (name)
                            (or (map-elt foreign name)
                                (seq-some (lambda (pkg) (and (equal (arch-pkg-name pkg) name)
                                                             (arch-pkg-aur-p pkg)))
                                          installed)))
                          names))
             (targets (seq-map (lambda (name)
                                 (list :name name
                                       :host host
                                       :backend backend-name
                                       :aur (and (member name aur-names) t)))
                               names))
             (plan (hitl-plan-create
                    :domain 'arch
                    :description (format "Upgrade %d system packages on %s" (length names) (or host "local"))
                    :targets targets
                    :ops '(upgrade)
                    :metadata (list :host host
                                    :backend backend-name
                                    :aur-backend aur-backend
                                    :aur-method aur-method
                                    :async t
                                    :pause-on-error t)))
             (worker (let ((arch-host host)
                           (arch-default-backend backend-name))
                       (arch--worker-buffer)))
             (buf (hitl-plan-review plan nil)))
        (setf (map-elt arch-upgrade--sessions (hitl-plan-id plan))
              (list :worker worker :host host :backend backend-name
                    :active-callback nil :active-step-id nil))
        (if (bound-and-true-p arch-bury-progress-buffers)
            (bury-buffer buf)
          (pop-to-buffer buf))
        (hitl-plan-execute-async
         plan
         :pause-on-error t
         :on-finish (lambda (p) (map-delete arch-upgrade--sessions (hitl-plan-id p))))
        buf))))

;;;###autoload
(defun arch-upgrade-group (group &optional batch)
  "Upgrade the configured package GROUP on the selected host.
When BATCH is non-nil (or with prefix arg), upgrade in a single batch per
backend when supported."
  (interactive
   (list (intern (completing-read "Upgrade group: "
                                  (seq-map (lambda (entry) (symbol-name (car entry)))
                                           arch-upgrade-package-groups)
                                  nil t))
         current-prefix-arg))
  (let ((names (or (cdr (assq group arch-upgrade-package-groups))
                   (user-error "Unknown or empty package group: %s" group))))
    (if batch
        (arch-upgrade-batch names)
      (arch-upgrade-packages names))))

(defun arch-upgrade--partition-installed (names packages)
  "Return (INSTALLED-NAMES . MISSING-NAMES) from installed PACKAGES."
  (let ((installed (map-into (seq-map (lambda (pkg) (cons (arch-pkg-name pkg) t))
                                      packages)
                             '(hash-table :test equal)))
        (present nil)
        (missing nil))
    (seq-do (lambda (name)
              (if (map-elt installed name)
                  (push name present)
                (push name missing)))
            names)
    (cons (nreverse present) (nreverse missing))))

;;;###autoload
(defun arch-install-packages (&optional packages)
  "Bootstrap-install any missing PACKAGES on the selected host.
Packages already installed are skipped so this is safe on clean or
partially configured environments.  Uses batch installation when the
backend provides `install-batch-fn', otherwise runs a `hitl-plan'."
  (interactive)
  (let* ((names (or (arch-upgrade--names (or packages arch-upgrade-packages-list))
                    (user-error "No packages configured")))
         (backend (arch--default-backend))
         (parts (arch-upgrade--partition-installed
                 names (funcall (arch-backend-list-fn backend))))
         (missing (cdr parts))
         (host arch-host)
         (backend-name arch-default-backend))
    (cond
     ((null missing)
      (logx-echo "arch: all %d package(s) already installed on %s"
                 (length names) (or host "local"))
      nil)
     ((not (yes-or-no-p (format "Install %d missing package(s) on %s? "
                                (length missing) (or host "local"))))
      nil)
     ((arch-backend-install-batch-fn backend)
      (funcall (arch-backend-install-batch-fn backend) missing))
     (t
      (let* ((targets (seq-map (lambda (name)
                                 (list :name name :host host :backend backend-name))
                               missing))
             (plan (hitl-plan-create
                    :domain 'arch
                    :description (format "Install %d missing packages on %s"
                                         (length missing) (or host "local"))
                    :targets targets
                    :ops '(install)
                    :metadata (list :host host :backend backend-name
                                    :async t :pause-on-error t)))
             (buf (hitl-plan-review plan nil)))
        (if (bound-and-true-p arch-bury-progress-buffers)
            (bury-buffer buf)
          (pop-to-buffer buf))
        (hitl-plan-execute-async
         plan
         :pause-on-error t
         :on-finish (lambda (p) (map-delete arch-upgrade--sessions (hitl-plan-id p))))
        buf)))))

;;;###autoload
(defun arch-install-group (group)
  "Bootstrap-install missing packages from configured GROUP."
  (interactive
   (list (intern (completing-read "Install group: "
                                  (seq-map (lambda (entry) (symbol-name (car entry)))
                                           arch-upgrade-package-groups)
                                  nil t))))
  (arch-install-packages
   (or (cdr (assq group arch-upgrade-package-groups))
       (user-error "Unknown or empty package group: %s" group))))

;;;###autoload
(defun arch-upgrade-batch (&optional packages)
  "Upgrade PACKAGES in a single batch per backend when supported.
Defaults to `arch-upgrade-packages-list'.  AUR packages are passed to
`aur-batch-fn' when available; repository packages use `install-batch-fn'
if available, otherwise falls back to `arch-upgrade-packages'."
  (interactive)
  (let* ((names (or (arch-upgrade--names (or packages arch-upgrade-packages-list))
                    (user-error "No upgrade packages configured")))
         (backend (arch--default-backend))
         (installed (funcall (arch-backend-list-fn backend)))
         (parts (arch-upgrade--partition-installed names installed))
         (missing (cdr parts))
         (foreign (when-let* ((fn (arch-backend-foreign-fn backend))) (funcall fn)))
         (aur-backend (arch--aur-backend))
         (aur-names nil)
         (repo-names nil))
    (when missing
      (user-error "Packages not installed on %s: %s"
                  (or arch-host "local") (string-join missing ", ")))
    (seq-do (lambda (name)
              (if (or (map-elt foreign name)
                      (seq-some (lambda (pkg)
                                  (and (equal (arch-pkg-name pkg) name)
                                       (arch-pkg-aur-p pkg)))
                                installed))
                  (push name aur-names)
                (push name repo-names)))
            names)
    (setq aur-names (nreverse aur-names))
    (setq repo-names (nreverse repo-names))
    (when (yes-or-no-p (format "Batch upgrade %d package(s) on %s? "
                               (length names) (or arch-host "local")))
      (let ((aur-batch (and aur-backend (arch-backend-aur-batch-fn aur-backend)))
            (repo-batch (arch-backend-install-batch-fn backend)))
        (when repo-names
          (if repo-batch
              (funcall repo-batch repo-names)
            (arch-upgrade-packages repo-names)))
        (when aur-names
          (if aur-batch
              (funcall aur-batch aur-names 'upgrade)
            (arch-upgrade-packages aur-names)))))))

(provide 'arch-upgrade)
;;; arch-upgrade.el ends here
