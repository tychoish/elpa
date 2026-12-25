;;; arch-daemons-config.el --- Declarative daemon config and YAML sync -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: tools, arch, services, yaml
;; URL: https://github.com/tychoish/arch.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Declarative service specification registry, verification against live
;; `arch-daemons' items, and YAML import/export helpers.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'subr-x)
(require 'yaml)
(require 'logx)
(require 'arch-daemons)

(defgroup arch-daemons-config nil
  "Declarative service configuration and verification for `arch-daemons'."
  :group 'arch-daemons)

(defvar arch-daemons-config-registry (make-hash-table :test #'equal)
  "Hash table mapping service names to declarative specification plists.")

(defun arch-daemons-config-clear ()
  "Clear all registered declarative daemon specifications."
  (interactive)
  (clrhash arch-daemons-config-registry))

;;;###autoload
(defun arch-daemons-register-service (name &rest props)
  "Register a declarative daemon specification for NAME with PROPS.
PROPS is a plist supporting:
  :provider        symbol (`systemd-user', `systemd-system', `sprite', `docker')
  :expected-status symbol (`active', `inactive', `running', `stopped')
  :auto-restart    boolean
  :ports           list of strings/numbers
  :command         string
  :doc             string"
  (unless (stringp name)
    (error "Service name must be a string, got %S" name))
  (let ((spec (list :name name
                    :provider (or (plist-get props :provider) 'systemd-user)
                    :expected-status (or (plist-get props :expected-status) 'active)
                    :auto-restart (plist-get props :auto-restart)
                    :ports (plist-get props :ports)
                    :command (plist-get props :command)
                    :doc (plist-get props :doc))))
    (setf (map-elt arch-daemons-config-registry name) spec)
    spec))

;;;###autoload
(defmacro arch-daemons-define-daemon (name &rest props)
  "Declare a managed daemon NAME with configuration PROPS."
  (declare (indent defun))
  (let ((norm-props nil)
        (tail props))
    (while tail
      (let ((k (pop tail))
            (v (pop tail)))
        (push k norm-props)
        (push (if (and (symbolp v) (not (memq v '(nil t))))
                  `',v
                v)
              norm-props)))
    `(arch-daemons-register-service ,name ,@(nreverse norm-props))))

(defun arch-daemons-config--normalize-status (status)
  "Normalize STATUS symbol so active/running and inactive/stopped match."
  (pcase status
    ((or 'active 'running) 'active)
    ((or 'inactive 'stopped) 'inactive)
    (_ status)))

(defun arch-daemons-config-verify (item)
  "Compare live `arch-daemons-item' ITEM against `arch-daemons-config-registry'.
Sets `config-status' (`match', `desync', `untracked') and `expected-status'."
  (let* ((name (arch-daemons-item-name item))
         (spec (map-elt arch-daemons-config-registry name)))
    (if (not spec)
        (progn
          (setf (arch-daemons-item-config-status item) 'untracked)
          (setf (arch-daemons-item-expected-status item) nil))
      (let* ((expected (or (plist-get spec :expected-status) 'active))
             (actual (arch-daemons-item-status item))
             (norm-expected (arch-daemons-config--normalize-status expected))
             (norm-actual (arch-daemons-config--normalize-status actual)))
        (setf (arch-daemons-item-expected-status item) expected)
        (setf (arch-daemons-item-config-status item)
              (if (eq norm-expected norm-actual) 'match 'desync))))
    item))

(defun arch-daemons-config-annotate-entries (entries)
  "Annotate all `arch-daemons-item' structs in ENTRIES with config status."
  (mapcar #'arch-daemons-config-verify entries))

(defun arch-daemons-config--alist-to-plist (alist)
  "Convert ALIST with symbol or string keys to a normalized spec plist."
  (let ((get (lambda (k)
               (or (alist-get k alist nil nil #'equal)
                   (alist-get (symbol-name k) alist nil nil #'equal)))))
    (list :name (funcall get 'name)
          :provider (let ((p (funcall get 'provider)))
                      (if (stringp p) (intern p) p))
          :expected-status (let ((s (or (funcall get 'expected_status)
                                        (funcall get 'expected-status))))
                             (if (stringp s) (intern s) s))
          :doc (funcall get 'doc)
          :auto-restart (funcall get 'auto_restart)
          :ports (let ((ports (funcall get 'ports)))
                   (when (vectorp ports) (append ports nil)))
          :command (funcall get 'command))))

(defun arch-daemons-config--spec-to-alist (spec)
  "Convert specification plist SPEC to an alist suitable for YAML encoding."
  (let ((alist nil))
    (when (plist-get spec :name)
      (push (cons "name" (plist-get spec :name)) alist))
    (when (plist-get spec :provider)
      (push (cons "provider" (symbol-name (plist-get spec :provider))) alist))
    (when (plist-get spec :expected-status)
      (push (cons "expected_status"
                  (symbol-name (plist-get spec :expected-status)))
            alist))
    (when (plist-get spec :doc)
      (push (cons "doc" (plist-get spec :doc)) alist))
    (when (plist-get spec :auto-restart)
      (push (cons "auto_restart" t) alist))
    (when (plist-get spec :ports)
      (push (cons "ports" (vconcat (plist-get spec :ports))) alist))
    (when (plist-get spec :command)
      (push (cons "command" (plist-get spec :command)) alist))
    (nreverse alist)))

(defun arch-daemons-config--export-yaml-fallback (specs)
  "Serialize list of daemon SPECS to a YAML string."
  (let ((lines (list "daemons:" "  services:")))
    (dolist (spec specs)
      (push (format "    - name: %S" (plist-get spec :name)) lines)
      (when-let* ((prov (plist-get spec :provider)))
        (push (format "      provider: %s" prov) lines))
      (when-let* ((exp (plist-get spec :expected-status)))
        (push (format "      expected_status: %s" exp) lines))
      (when-let* ((doc (plist-get spec :doc)))
        (push (format "      doc: %S" doc) lines))
      (when (plist-get spec :auto-restart)
        (push "      auto_restart: true" lines))
      (when-let* ((cmd (plist-get spec :command)))
        (push (format "      command: %S" cmd) lines))
      (when-let* ((ports (plist-get spec :ports)))
        (push "      ports:" lines)
        (dolist (p ports)
          (push (format "        - %s" p) lines))))
    (concat (string-join (nreverse lines) "\n") "\n")))

(defun arch-daemons-config--import-yaml-fallback (yaml-str)
  "Parse simple YAML-STR declarations into `arch-daemons-config-registry'."
  (let ((lines (split-string yaml-str "\n"))
        (current nil)
        (in-ports nil)
        (specs nil))
    (dolist (raw-line lines)
      (let ((line (string-trim-right raw-line)))
        (cond
         ((string-match "^[ \t]*- name:[ \t]*\\(.+\\)$" line)
          (when current (push current specs))
          (setq in-ports nil)
          (let ((val (string-trim (match-string 1 line) "[\"']+" "[\"']+")))
            (setq current (list :name val))))
         ((and current in-ports (string-match "^[ \t]*-[ \t]*\\(.+\\)$" line))
          (let ((port (string-trim (match-string 1 line) "[\"']+" "[\"']+")))
            (setq current
                  (plist-put current :ports
                             (append (plist-get current :ports) (list port))))))
         ((and current (string-match "^[ \t]+\\([a-zA-Z0-9_-]+\\):[ \t]*\\(.*\\)$" line))
          (let ((key (match-string 1 line))
                (val (string-trim (match-string 2 line) "[\"']+" "[\"']+")))
            (setq in-ports nil)
            (pcase key
              ("provider"
               (setq current (plist-put current :provider (intern val))))
              ("expected_status"
               (setq current (plist-put current :expected-status (intern val))))
              ("doc"
               (setq current (plist-put current :doc val)))
              ("command"
               (setq current (plist-put current :command val)))
              ("auto_restart"
               (setq current
                     (plist-put current :auto-restart
                                (member val '("true" "t" "yes")))))
              ("ports"
               (setq in-ports t))))))))
    (when current (push current specs))
    (dolist (spec (nreverse specs))
      (when (plist-get spec :name)
        (apply #'arch-daemons-register-service (plist-get spec :name) spec)))
    (length specs)))

;;;###autoload
(defun arch-daemons-config-export-yaml (&optional file)
  "Export registered daemon specifications to YAML.
When FILE is non-nil, write output to FILE.  Returns YAML string."
  (interactive
   (list (read-file-name "Export daemons YAML to: " nil nil nil "daemons.yaml")))
  (let* ((specs nil)
         (_ (map-do (lambda (_k v) (push v specs)) arch-daemons-config-registry))
         (sorted-specs (sort specs
                             (lambda (a b)
                               (string< (or (plist-get a :name) "")
                                        (or (plist-get b :name) "")))))
         (yaml-str
          (if (fboundp 'yaml-encode)
              (let* ((svcs (vconcat (mapcar #'arch-daemons-config--spec-to-alist
                                            sorted-specs)))
                     (root (list (cons "daemons" (list (cons "services" svcs))))))
                (condition-case nil
                    (yaml-encode root)
                  (error (arch-daemons-config--export-yaml-fallback sorted-specs))))
            (arch-daemons-config--export-yaml-fallback sorted-specs))))
    (when file
      (with-temp-file file
        (insert yaml-str))
      (logx-info :cat 'arch.daemons :echo t
                 :msg (format "arch-daemons-config: exported %d services to %s"
                              (length sorted-specs) file)))
    yaml-str))

;;;###autoload
(defun arch-daemons-config-import-yaml (file-or-string)
  "Import daemon declarations from FILE-OR-STRING and register them.
If FILE-OR-STRING points to an existing readable file, read its contents;
otherwise treat it as a YAML text string."
  (interactive "fImport daemons YAML file: ")
  (let* ((content (if (and (stringp file-or-string)
                           (not (string-search "\n" file-or-string))
                           (file-readable-p file-or-string))
                      (with-temp-buffer
                        (insert-file-contents file-or-string)
                        (buffer-string))
                    file-or-string))
         (parsed
          (when (fboundp 'yaml-parse-string)
            (condition-case nil
                (yaml-parse-string content
                                   :object-type 'alist
                                   :sequence-type 'array)
              (error nil)))))
    (if parsed
        (let* ((daemons-sec (or (alist-get 'daemons parsed)
                                (alist-get "daemons" parsed nil nil #'equal)))
               (services (or (alist-get 'services daemons-sec)
                             (alist-get "services" daemons-sec nil nil #'equal)
                             (and (vectorp parsed) parsed)))
               (count 0))
          (when (or (vectorp services) (listp services))
            (seq-doseq (svc services)
              (let ((spec (arch-daemons-config--alist-to-plist svc)))
                (when (plist-get spec :name)
                  (apply #'arch-daemons-register-service
                         (plist-get spec :name) spec)
                  (cl-incf count)))))
          (logx-info :cat 'arch.daemons :echo t
                     :msg (format "arch-daemons-config: imported %d services" count))
          count)
      (let ((count (arch-daemons-config--import-yaml-fallback content)))
        (logx-warn :cat 'arch.daemons :echo t
                   :msg (format "arch-daemons-config: imported %d services via fallback parser" count))
        count))))

(provide 'arch-daemons-config)
;;; arch-daemons-config.el ends here
