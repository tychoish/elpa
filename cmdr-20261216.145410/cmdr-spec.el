;;; cmdr-spec.el --- Declarative binding and command specs with discovery -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: convenience, tools
;; URL: https://github.com/tychoish/cmdr.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; A spec is data: prefixes, key bindings, deferred keymaps and registry
;; commands for one feature, plus an optional probe naming the command(s)
;; whose presence makes the spec applicable: a function symbol must be
;; `fboundp' (autoloads count) and a string must name a library that
;; `locate-library' finds.  `cmdr-spec-discover' installs every applicable
;; spec, so nothing is required just to be bound; a spec may name autoloads
;; libraries to `load' for packages that live outside `package.el'.  Specs that are not installed are recorded,
;; with the reason, in `cmdr-spec-skipped'; see `cmdr-spec-report'.
;;
;; Registry commands are handed to `cmdr-register-command' only once
;; `cmdr' itself is loaded, so installing specs never loads Transient.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'cmdr-keys)
(eval-when-compile (require 'cmdr-macros))

(declare-function cmdr--deferred-keymap-activate "cmdr-macros")
(declare-function cmdr-register-cycle-group "cmdr-cycle")
(declare-function annotated-completing-read "annotated-completing-read")
(declare-function cmdr-register-command "cmdr")
(declare-function cmdr-transient-insert-suffix-once "cmdr")

(defgroup cmdr-spec nil
  "Declarative cmdr specs."
  :group 'convenience)

(defcustom cmdr-disabled-specs nil
  "Names of specs that discovery must not install."
  :type '(repeat symbol))

(defcustom cmdr-opt-in-specs nil
  "Names of opt-in specs (those defined with :opt-in) discovery installs."
  :type '(repeat symbol))

(defcustom cmdr-spec-libraries '(cmdr-defaults cmdr-ecosystem cmdr-integrations)
  "Libraries of specs that `cmdr-spec-discover' loads.
These contain only `cmdr-register-spec' forms and require nothing else."
  :type '(repeat symbol))

(cl-defstruct (cmdr-spec (:copier nil))
  "One feature's prefixes, bindings and registry commands."
  name doc probe autoloads opt-in prefixes bindings deferred-keymaps commands keymap-bindings transient-suffixes settings feature install-hook activate-hook cycle-groups hooks)

(cl-defstruct (cmdr-spec-command (:copier nil))
  "A registry command carried by a spec until `cmdr' loads.
Mirrors the arguments of `cmdr-register-command'."
  category command description transient-key display-name row visible inapt
  exclude-from-transient)

(defvar cmdr-spec-table nil
  "List of `cmdr-spec' structs in definition order.")

(defvar cmdr-spec-skipped nil
  "Alist of (NAME . REASON) for specs the last discovery did not install.")

(defcustom cmdr-spec-discover-delay 2
  "Idle seconds `cmdr-spec-discover-soon' waits before discovering specs."
  :type 'number
  :group 'cmdr-spec)

(defvar cmdr-spec--discover-timer nil
  "Pending idle timer for `cmdr-spec-discover-soon'.")

(defvar cmdr-spec--pending nil
  "Specs whose commands wait for `cmdr' to load.")

(defvar cmdr-spec--pending-by-feature (make-hash-table :test #'eq)
  "Map features to names of specs waiting for them.")

(defvar cmdr-spec--dispatching nil
  "Non-nil while the mode activation dispatcher is running.")

(defvar cmdr-spec--dispatch-again nil
  "Non-nil when a nested load requires another dispatch pass.")

(defvar cmdr-spec--activating (make-hash-table :test #'eq)
  "Names of specs currently running activation hooks.")

(defvar cmdr-spec--installed (make-hash-table :test #'eq)
  "Names of specs installed in this session.")

(defvar cmdr-spec--loaded-autoloads (make-hash-table :test #'eq)
  "Map spec names to autoload libraries successfully loaded for them.")

(defvar cmdr-spec--activated (make-hash-table :test #'eq)
  "Names of specs whose activation hooks have run.")

(defvar cmdr-spec--pending-resources (make-hash-table :test #'eq)
  "Map spec names to resources or activation retries awaiting a later load.")

(defvar cmdr-spec--owned-hooks nil
  "Alist mapping (HOOK . FUNCTION) pairs to their owning spec names.
Functions already present before installation are never owned by cmdr.")

(defvar cmdr-spec--watched-commands nil
  "Alist of command entry points and the pending specs they initialize.")

(defvar cmdr-spec--feature-hooks nil
  "Mode hooks whose activation callbacks are owned by Cmdr.")

(defvar cmdr-spec--mode-watch-owned nil
  "Non-nil when Cmdr owns its general major mode activation callback.")

(defvar cmdr-spec--transient-watch-owned nil
  "Non-nil when Cmdr owns its advice on Transient activation.")

(defun cmdr-spec--feature-hook (feature)
  "Return the mode hook corresponding to FEATURE."
  (intern (format "%s%s-hook" feature
                  (if (string-suffix-p "-mode" (symbol-name feature))
                      ""
                    "-mode"))))

(defun cmdr-spec--watch-command (command name)
  "Initialize spec NAME when COMMAND is invoked.
Only autoloaded or dynamically defined commands are advised; C primitives
and already-loaded commands cannot load a deferred feature."
  (when-let* (((symbolp command))
              ((fboundp command))
              ((not (eq command 'cmdr-spec-refresh)))
              (fn (symbol-function command))
              ((not (subrp fn)))
              ((or (autoloadp fn)
                   (not (symbol-file command 'defun)))))
    (if-let* ((entry (assq command cmdr-spec--watched-commands)))
        (setcdr entry (cons name (delq name (cdr entry))))
      (unless (advice-member-p #'cmdr-spec-refresh command)
        (push (list command name) cmdr-spec--watched-commands)
        (advice-add command :before #'cmdr-spec-refresh)))))

(defun cmdr-spec--unwatch-commands (name)
  "Release command activation advice owned by spec NAME."
  (seq-do (lambda (entry)
            (setcdr entry (delq name (cdr entry)))
            (unless (cdr entry)
              (advice-remove (car entry) #'cmdr-spec-refresh)
              (setq cmdr-spec--watched-commands
                    (delq entry cmdr-spec--watched-commands))))
          (copy-sequence cmdr-spec--watched-commands)))

(defun cmdr-spec--watch-activation ()
  "Reconcile pending specs when a mode or Transient command is used."
  (unless (memq #'cmdr-spec-refresh after-change-major-mode-hook)
    (setq cmdr-spec--mode-watch-owned t)
    (add-hook 'after-change-major-mode-hook #'cmdr-spec-refresh))
  (unless (advice-member-p #'cmdr-spec-refresh 'transient-setup)
    (setq cmdr-spec--transient-watch-owned t)
    (advice-add 'transient-setup :before #'cmdr-spec-refresh)))

(defun cmdr-spec--unwatch-feature (feature)
  "Remove Cmdr's owned activation hook for FEATURE."
  (let ((hook (cmdr-spec--feature-hook feature)))
    (when (memq hook cmdr-spec--feature-hooks)
      (remove-hook hook #'cmdr-spec-refresh)
      (setq cmdr-spec--feature-hooks (delq hook cmdr-spec--feature-hooks)))))

(defun cmdr-spec--stop-watching ()
  "Remove Cmdr's pending mode and Transient activation triggers."
  (when cmdr-spec--mode-watch-owned
    (remove-hook 'after-change-major-mode-hook #'cmdr-spec-refresh)
    (setq cmdr-spec--mode-watch-owned nil))
  (when cmdr-spec--transient-watch-owned
    (advice-remove 'transient-setup #'cmdr-spec-refresh)
    (setq cmdr-spec--transient-watch-owned nil))
  (seq-do (lambda (hook) (remove-hook hook #'cmdr-spec-refresh))
          cmdr-spec--feature-hooks)
  (setq cmdr-spec--feature-hooks nil)
  (seq-do (lambda (entry)
            (advice-remove (car entry) #'cmdr-spec-refresh))
          cmdr-spec--watched-commands)
  (setq cmdr-spec--watched-commands nil))

(cl-defmacro cmdr-spec-command (&key category command description transient-key display-name row if ifapt exclude-from-transient)
  "Construct a `cmdr-spec-command'; symbol arguments are quoted data.
The keywords are those of `cmdr-register-command'.  IF and IFAPT are
function symbols or lambda forms."
  `(make-cmdr-spec-command :category ',category :command ',command
                           :description ,description
                           :transient-key ,transient-key
                           :display-name ,display-name :row ',row
                           :visible ,(when if `(function ,if))
                           :inapt ,(when ifapt `(function ,ifapt))
                           :exclude-from-transient ',exclude-from-transient))

(defun cmdr-spec--install-hook-name (name)
  "Return the install hook variable symbol for spec NAME."
  (intern (format "cmdr-spec-%s-install-hook" name)))

(defun cmdr-spec--activate-hook-name (name)
  "Return the activate hook variable symbol for spec NAME."
  (intern (format "cmdr-spec-%s-activate-hook" name)))

(defun cmdr-spec--define-hooks (name)
  "Ensure install and activate hook variables are defined for spec NAME."
  (let ((inst-hook (cmdr-spec--install-hook-name name))
        (act-hook (cmdr-spec--activate-hook-name name)))
    (unless (boundp inst-hook)
      (set inst-hook nil)
      (put inst-hook 'custom-type 'hook)
      (put inst-hook 'variable-documentation
           (format "Hook run immediately when cmdr spec `%s' is installed." name)))
    (unless (boundp act-hook)
      (set act-hook nil)
      (put act-hook 'custom-type 'hook)
      (put act-hook 'variable-documentation
           (format "Hook run when the feature for cmdr spec `%s' is loaded/activated." name)))))

(defun cmdr-spec--hook-function-symbol-p (x)
  "Return non-nil when X is a named function reference."
  (or (and (symbolp x) x)
      (and (consp x)
           (memq (car x) '(function quote))
           (symbolp (cadr x))
           (cadr x))))

(defun cmdr-spec--normalize-hook-function (form)
  "Normalize FORM to a named function symbol or form."
  (cond
   ((and (consp form) (eq (car form) 'function) (symbolp (cadr form)))
    form)
   ((and (consp form) (eq (car form) 'quote) (symbolp (cadr form)))
    `(function ,(cadr form)))
   ((and (symbolp form) form)
    `(function ,form))
   (t
    (user-error "Hook function must be a named function symbol, got %S" form))))

(defun cmdr-spec--normalize-hook-arg (arg)
  "Normalize ARG into an expression returning a list of functions."
  (cond
   ((null arg) nil)
   ((and (consp arg)
         (not (memq (car arg) '(function quote lambda)))
         (seq-every-p #'cmdr-spec--hook-function-symbol-p arg))
    `(list ,@(mapcar #'cmdr-spec--normalize-hook-function arg)))
   (t
    `(list ,(cmdr-spec--normalize-hook-function arg)))))

(defun cmdr-spec--register-hooks (name install-functions activate-functions)
  "Define and attach INSTALL-FUNCTIONS and ACTIVATE-FUNCTIONS for spec NAME."
  (cmdr-spec--define-hooks name)
  (dolist (fn install-functions)
    (add-hook (cmdr-spec--install-hook-name name) fn))
  (dolist (fn activate-functions)
    (add-hook (cmdr-spec--activate-hook-name name) fn)))

(cl-defmacro cmdr-register-spec (&key name doc probe feature autoloads opt-in prefixes bindings deferred-keymaps commands keymap-bindings cycle-groups transient-suffixes settings hooks install-hook activate-hook)
  "Register or replace the spec NAME, a required symbol.
Every argument is quoted data, except COMMANDS, INSTALL-HOOK, and ACTIVATE-HOOK.
PROBE is a function symbol (must be `fboundp') or library name string
(must be found by `locate-library'), or a list of them, all of which must hold.
FEATURE is the feature symbol whose loading triggers ACTIVATE-HOOK; defaults
to PROBE if a library, or NAME.
AUTOLOADS is a library name or list of names that installing loads when
`locate-library' finds them.
OPT-IN non-nil installs only when NAME is in `cmdr-opt-in-specs'.
PREFIXES is a list of (KEY . LABEL), BINDINGS a list of (KEY . COMMAND),
DEFERRED-KEYMAPS a list of (KEY PACKAGE KEYMAP-SYMBOL LABEL).  COMMANDS is a
list of `cmdr-spec-command' forms.
KEYMAP-BINDINGS is a list of (PACKAGE KEYMAP-SYMBOL . SPEC) defining bindings
in external keymaps when PACKAGE is loaded.  SPEC may contain :prefixes
and :bindings options, or direct (KEY . COMMAND) bindings.
CYCLE-GROUPS is a list of cycle-group plists passed to
`cmdr-register-cycle-group', plus an optional :keymaps list of
\\(PACKAGE KEYMAP-SYMBOL) entries that bind `C-c SPC' and `C-c C-SPC'.
TRANSIENT-SUFFIXES is a list of (PACKAGE PREFIX LOC SUFFIX) or
(PREFIX LOC SUFFIX) entries passed to `cmdr-transient-insert-suffix-once'.
SETTINGS is an alist of (SYMBOL . VALUE) settings applied upon installation.
HOOKS is an alist of (HOOK . FUNCTION-OR-FUNCTIONS), using named functions.
Hooks install before activation; replacement removes hooks owned by the spec.
INSTALL-HOOK is a named function or list of named functions run when the
spec is installed.  ACTIVATE-HOOK has the same form and runs when
FEATURE is loaded."
  (declare (indent 0))
  (unless (and name (symbolp name))
    (user-error "cmdr-register-spec requires a symbol :name, got %S" name))
  (seq-do (lambda (entry)
            (unless (and (consp entry) (symbolp (car entry)) (car entry)
                         (cdr entry)
                         (seq-every-p (lambda (function)
                                        (and function (symbolp function)))
                                      (ensure-list (cdr entry))))
              (user-error "Invalid spec hook entry: %S" entry)))
          hooks)
  (dolist (group cycle-groups)
    (unless (and (listp group) (symbolp (plist-get group :name)) (plist-get group :name))
      (user-error "Cycle group must have a symbol :name, got %S" group))
    (unless (or (plist-get group :modes) (plist-get group :buffers))
      (user-error "Cycle group %S requires :modes or :buffers" (plist-get group :name))))
  (dolist (entry keymap-bindings)
    (let ((options (cddr entry)))
      (while options
        (if (keywordp (car options))
            (progn
              (unless (memq (car options) '(:prefixes :bindings))
                (user-error "Unknown keymap option %S" (car options)))
              (unless (cdr options)
                (user-error "Missing value for keymap option %S" (car options)))
              (setq options (cddr options)))
          (pop options)))))
  `(let* ((inst-funcs ,(cmdr-spec--normalize-hook-arg install-hook))
          (act-funcs ,(cmdr-spec--normalize-hook-arg activate-hook))
          (spec (make-cmdr-spec :name ',name :doc ,doc :probe ',probe
                                :feature ',(if (and (consp feature) (eq (car feature) 'quote))
                                               (cadr feature)
                                             feature)
                                :autoloads ',autoloads
                                :opt-in ',opt-in :prefixes ',prefixes
                                :bindings ',bindings
                                :deferred-keymaps ',deferred-keymaps
                                :commands (list ,@commands)
                                :keymap-bindings ',keymap-bindings
                                :cycle-groups ',cycle-groups
                                :transient-suffixes ',transient-suffixes
                                :settings ',settings
                                :hooks ',hooks
                                :install-hook inst-funcs
                                :activate-hook act-funcs)))
     (cmdr-spec--register spec inst-funcs act-funcs)))

(defun cmdr-spec--register (spec install-functions activate-functions)
  "Register SPEC with INSTALL-FUNCTIONS and ACTIVATE-FUNCTIONS.
When SPEC replaces an already-installed spec, preserve its hooks
immediately and schedule discovery to reconcile other changes."
  (let* ((name (cmdr-spec-name spec))
         (was-installed (map-elt cmdr-spec--installed name)))
    (cmdr-spec--put spec)
    (cmdr-spec--define-hooks name)
    (when install-functions
      (cmdr-spec--register-hooks name install-functions nil))
    (when activate-functions
      (cmdr-spec--register-hooks name nil activate-functions))
    (when was-installed
      (if (or (memq name cmdr-disabled-specs)
              (cmdr-spec--missing-probe spec))
          (map-delete cmdr-spec--installed name)
        (cmdr-spec--install-hooks spec)
        (unless noninteractive
          (cmdr-spec-discover-soon))))
    spec))

(defun cmdr-spec--put (spec)
  "Add SPEC to `cmdr-spec-table', replacing a same-named spec in place."
  (let* ((name (cmdr-spec-name spec))
         (old (seq-find (lambda (s) (eq (cmdr-spec-name s) name)) cmdr-spec-table)))
    (if (not old)
        (setq cmdr-spec-table (append cmdr-spec-table (list spec)))
      (cmdr-spec-remove-hooks name)
      (cmdr-spec--unwatch-commands name)
      (let ((inst-hook (cmdr-spec--install-hook-name name))
            (act-hook (cmdr-spec--activate-hook-name name)))
        (dolist (fn (ignore-errors (cmdr-spec-install-hook old)))
          (remove-hook inst-hook fn))
        (dolist (fn (ignore-errors (cmdr-spec-activate-hook old)))
          (remove-hook act-hook fn)))
      (map-delete cmdr-spec--activated name)
      (map-delete cmdr-spec--pending-resources name)
      (dolist (feature (map-keys cmdr-spec--pending-by-feature))
        (let ((remaining (delq name (map-elt cmdr-spec--pending-by-feature feature))))
          (if remaining
              (map-put! cmdr-spec--pending-by-feature feature remaining)
            (map-delete cmdr-spec--pending-by-feature feature)
            (cmdr-spec--unwatch-feature feature))))
      (setq cmdr-spec--pending
            (seq-remove (lambda (item) (eq (cmdr-spec-name item) name))
                        cmdr-spec--pending))
      (when (and (map-empty-p cmdr-spec--pending-by-feature)
                 (map-empty-p cmdr-spec--pending-resources))
        (cmdr-spec--stop-watching))
      (setq cmdr-spec-table
            (seq-map (lambda (s) (if (eq (cmdr-spec-name s) name) spec s))
                     cmdr-spec-table)))
    spec))

;;;###autoload
(defun cmdr-spec-remove-hooks (&optional name)
  "Remove hooks owned by spec NAME, or all specs when NAME is nil.
Preserve pre-existing functions and functions still owned by another spec.
Installing or discovering specs again reinstalls their hooks."
  (seq-do (lambda (entry)
            (let ((owners (and name (remq name (cdr entry)))))
              (if owners
                  (setcdr entry owners)
                (remove-hook (caar entry) (cdar entry))
                (setq cmdr-spec--owned-hooks
                      (delq entry cmdr-spec--owned-hooks)))))
          (copy-sequence cmdr-spec--owned-hooks)))

(defun cmdr-spec--install-hooks (spec)
  "Install SPEC's hooks, retaining ownership of newly added functions."
  (seq-do
   (lambda (entry)
     (seq-do
      (lambda (function)
        (let* ((pair (cons (car entry) function))
               (owned (assoc pair cmdr-spec--owned-hooks)))
          (cond
           (owned
            (setcdr owned (cons (cmdr-spec-name spec)
                                (remq (cmdr-spec-name spec) (cdr owned)))))
           ((not (and (boundp (car entry))
                      (memq function (symbol-value (car entry)))))
            (push (list pair (cmdr-spec-name spec)) cmdr-spec--owned-hooks)))
          (add-hook (car entry) function)))
      (ensure-list (cdr entry))))
   (cmdr-spec-hooks spec)))

(defun cmdr-spec--normalize-command (cmd)
  "Normalize CMD for `cmdr-keys-set'."
  (cond
   ((and (consp cmd) (eq (car cmd) 'quote))
    (cadr cmd))
   ((and (consp cmd) (eq (car cmd) 'cons))
    (eval cmd t))
   ((and (consp cmd) (consp (cdr cmd)) (null (cddr cmd)) (stringp (car cmd)))
    (cons (car cmd) (if (and (consp (cadr cmd)) (eq (car (cadr cmd)) 'quote))
                        (cadr (cadr cmd))
                      (cadr cmd))))
   (t cmd)))

(defun cmdr-spec-get (name)
  "Return the spec called NAME or signal `user-error'."
  (or (seq-find (lambda (s) (eq (cmdr-spec-name s) name)) cmdr-spec-table)
      (user-error "No cmdr spec named %S" name)))

(defun cmdr-spec--probe-missing-p (probe)
  "Return non-nil when PROBE, a function symbol or library string, is absent."
  (if (stringp probe)
      (not (locate-library probe))
    (not (fboundp probe))))

(defun cmdr-spec--missing-probe (spec)
  "Return the first probe of SPEC that is absent, or nil."
  (seq-find #'cmdr-spec--probe-missing-p (ensure-list (cmdr-spec-probe spec))))

(defun cmdr-spec--skip-reason (spec)
  "Return a string saying why discovery skips SPEC, or nil to install it."
  (cond
   ((memq (cmdr-spec-name spec) cmdr-disabled-specs)
    "disabled")
   ((and (cmdr-spec-opt-in spec) (not (memq (cmdr-spec-name spec) cmdr-opt-in-specs)))
    "opt-in")
   (t
    (when-let* ((missing (cmdr-spec--missing-probe spec)))
      (if (stringp missing)
          (format "library %s not found" missing)
        (format "%s is not defined" missing))))))

(defun cmdr-spec--record-failure (spec what err)
  "Warn about and record the failure ERR of WHAT for SPEC."
  (let ((message (format "%s failed: %s" what (error-message-string err))))
    (display-warning 'cmdr (format "spec %s: %s" (cmdr-spec-name spec) message))
    (push (cons (cmdr-spec-name spec) message) cmdr-spec-skipped)))

(defun cmdr-spec-flush-commands ()
  "Register the commands of every pending spec with `cmdr'.
A spec whose commands fail to register is recorded in `cmdr-spec-skipped'
and does not stop the others."
  (let ((specs (reverse (prog1 cmdr-spec--pending
                          (setq cmdr-spec--pending nil)))))
    (seq-do (lambda (spec)
              (condition-case err
                  (seq-do (lambda (command)
                            (cmdr-register-command
                             :category (cmdr-spec-command-category command)
                             :command (cmdr-spec-command-command command)
                             :description (cmdr-spec-command-description command)
                             :transient-key (cmdr-spec-command-transient-key command)
                             :display-name (cmdr-spec-command-display-name command)
                             :row (or (cmdr-spec-command-row command) 1)
                             :if (cmdr-spec-command-visible command)
                             :ifapt (cmdr-spec-command-inapt command)
                             :exclude-from-transient (cmdr-spec-command-exclude-from-transient command)))
                          (cmdr-spec-commands spec))
                (error (cmdr-spec--record-failure spec "registering commands" err))))
            specs)))

(defun cmdr-spec--apply-keymap-bindings (keymap-symbol prefixes bindings)
  "Apply PREFIXES and BINDINGS to KEYMAP-SYMBOL if it is bound to a keymap.
Return non-nil if applied, nil otherwise."
  (let ((map (if (symbolp keymap-symbol)
                 (and (boundp keymap-symbol) (symbol-value keymap-symbol))
               keymap-symbol)))
    (when (keymapp map)
      (seq-do (pcase-lambda (`(,key . ,rest-prefix))
                (let ((label (if (consp rest-prefix) (car rest-prefix) rest-prefix))
                      (var (when (consp rest-prefix) (cadr rest-prefix))))
                  (let ((child (cmdr-keys-prefix map key label)))
                    (when var
                      (set var child)))))
              prefixes)
      (seq-do (pcase-lambda (`(,key . ,command))
                (cmdr-keys-set map key (cmdr-spec--normalize-command command)))
              bindings)
      t)))

(defun cmdr-spec--install-cycle-group (group)
  "Register cycle group plist GROUP via `cmdr-register-cycle-group'."
  (require 'cmdr-cycle)
  (cmdr-register-cycle-group
   :name (plist-get group :name)
   :label (plist-get group :label)
   :modes (plist-get group :modes)
   :buffers (plist-get group :buffers)
   :sort (plist-get group :sort)
   :current (plist-get group :current)
   :display (plist-get group :display)
   :displayed-p (plist-get group :displayed-p)
   :commands (plist-get group :commands)))

(defun cmdr-spec--cycle-groups (spec)
  "Return cycle groups from SPEC, safely ignoring older compiled structs."
  (when (> (length spec) 16)
    (cmdr-spec-cycle-groups spec)))

(defun cmdr-spec--cycle-keymap-bindings (spec)
  "Return keymap-binding entries derived from SPEC's `:cycle-groups'."
  (seq-mapcat
   (lambda (group)
     (seq-map (pcase-lambda (`(,feature ,keymap . ,opts))
                (let ((next-key (or (plist-get opts :next) "C-c SPC"))
                      (prev-key (or (plist-get opts :previous) "C-c C-SPC")))
                  `(,feature ,keymap
                             (,next-key . cmdr-cycle-next-buffer)
                             (,prev-key . cmdr-cycle-previous-buffer))))
              (plist-get group :keymaps)))
   (cmdr-spec--cycle-groups spec)))

(defun cmdr-spec--activate-keymap-bindings (spec)
  "Apply available external keymaps in SPEC; defer the rest by feature."
  (let (missing)
    (dolist (entry (append (cmdr-spec-keymap-bindings spec)
                           (cmdr-spec--cycle-keymap-bindings spec)))
      (pcase-let* ((`(,feature ,keymap . ,rest) entry)
                   (prefixes (plist-get rest :prefixes))
                   (bindings (if (keywordp (car-safe rest))
				 (or (plist-get rest :bindings)
                                     (let ((items rest) result)
                                       (while items
					 (if (keywordp (car items))
                                             (setq items (cddr items))
                                           (push (pop items) result)))
                                       (nreverse result)))
                               rest)))
	(unless (cmdr-spec--apply-keymap-bindings keymap prefixes bindings)
          (if (featurep feature)
              (push entry missing)
            (cmdr-spec--queue-feature feature (cmdr-spec-name spec))))))
    missing))

(defun cmdr-spec--activate-transient-suffixes (spec)
  "Apply transient suffixes in SPEC or retain them until their layout exists."
  (let ((name (cmdr-spec-name spec)) pending)
    (dolist (entry (cmdr-spec-transient-suffixes spec))
      (pcase-let* ((feature (and (= (length entry) 4) (car entry)))
                   (`(,prefix ,loc ,suffix) (if feature (cdr entry) entry)))
        (cond
         ((and feature (not (featurep feature)))
          (cmdr-spec--queue-feature feature name))
         ((and (get prefix 'transient--layout) (featurep 'cmdr))
          (cmdr-transient-insert-suffix-once prefix loc suffix))
         (t (push entry pending)))))
    (when (and pending (not (featurep 'cmdr)))
      (cmdr-spec--queue-feature 'cmdr name))
    (if pending
        (progn
          (map-put! cmdr-spec--pending-resources name (nreverse pending))
          (cmdr-spec--watch-activation))
      (map-delete cmdr-spec--pending-resources name))))

(defcustom cmdr-spec-merge-variables '(popper-reference-buffers)
  "Variables whose setting values are merged as collections via `add-to-list'.
Other variables are set via `set-default'."
  :type '(repeat symbol)
  :group 'cmdr-spec)

(defvar cmdr-spec--saved-settings nil
  "Alist of (SYMBOL . (BOUNDP . VALUE)) saved by `cmdr-spec--apply-settings'.")

(defun cmdr-spec--apply-settings (settings)
  "Apply SETTINGS alist, recording prior values for reversal."
  (seq-do (pcase-lambda (`(,sym . ,val))
            (unless (assq sym cmdr-spec--saved-settings)
              (let ((prior (and (boundp sym) (symbol-value sym))))
                (push (cons sym (if (boundp sym)
                                    (cons t (if (consp prior) (copy-sequence prior) prior))
                                  (cons nil nil)))
                      cmdr-spec--saved-settings)))
            (if (memq sym cmdr-spec-merge-variables)
                (if (and (boundp sym) (consp (symbol-value sym)))
                    (dolist (item val)
                      (add-to-list sym item))
                  (set-default sym (copy-sequence val)))
              (if-let* ((setter (get sym 'custom-set)))
                  (funcall setter sym val)
                (set-default sym val))))
          settings))

(defun cmdr-spec--revert-settings ()
  "Restore variables saved by `cmdr-spec--apply-settings'."
  (seq-do (lambda (entry)
            (let ((sym (car entry))
                  (status (cdr entry)))
              (if (car status)
                  (if-let* ((setter (get sym 'custom-set)))
                      (funcall setter sym (cdr status))
                    (set-default sym (cdr status)))
                (makunbound sym))))
          cmdr-spec--saved-settings)
  (setq cmdr-spec--saved-settings nil))

(defun cmdr-spec--resolve-feature (spec)
  "Resolve the feature symbol for SPEC."
  (or (cmdr-spec-feature spec)
      (let ((probe (cmdr-spec-probe spec))
            (name (cmdr-spec-name spec)))
        (cond
         ((stringp probe) (intern probe))
         ((and (consp probe) (stringp (car probe))) (intern (car probe)))
         ((or (null probe) (not (symbolp probe)) (eq probe name)) name)
         ((and (fboundp probe) (autoloadp (symbol-function probe)))
          (if (equal (file-name-base (cadr (symbol-function probe)))
                     (symbol-name probe))
              probe
            name))
         ((when-let* (((fboundp probe))
                      (file (symbol-file probe 'defun)))
            (if (equal (file-name-base file) (symbol-name probe))
                probe
              name)))
         ((locate-library (symbol-name probe)) probe)
         (t name)))))

(defun cmdr-spec--queue-feature (feature name)
  "Wait for FEATURE's mode activation on behalf of spec NAME."
  (unless (or (null feature) (eq feature 'none))
    (map-put! cmdr-spec--pending-by-feature feature
              (cons name (delq name (map-elt cmdr-spec--pending-by-feature feature))))
    (cmdr-spec--watch-activation)
    (let ((hook (cmdr-spec--feature-hook feature)))
      (unless (and (boundp hook)
                   (memq #'cmdr-spec-refresh (symbol-value hook)))
        (push hook cmdr-spec--feature-hooks)
        (add-hook hook #'cmdr-spec-refresh)))
    (let* ((spec (cmdr-spec-get name))
           (own-feature-p (eq feature (cmdr-spec--resolve-feature spec)))
           (commands (if own-feature-p
                         (append (list feature)
                                 (ensure-list (cmdr-spec-probe spec))
                                 (seq-map #'cdr (cmdr-spec-bindings spec))
                                 (seq-map #'cmdr-spec-command-command
                                          (cmdr-spec-commands spec)))
                       (list feature))))
      (seq-do (lambda (command) (cmdr-spec--watch-command command name))
              commands))))

(defun cmdr-spec--activate-spec (name &optional force resolved-feature)
  "Apply resources and activate NAME once, or again when FORCE is non-nil.
Use RESOLVED-FEATURE when the caller has already resolved it."
  (unless (map-elt cmdr-spec--activating name)
    (map-put! cmdr-spec--activating name t)
    (unwind-protect
        (let* ((spec (cmdr-spec-get name))
               (feature (or resolved-feature (cmdr-spec--resolve-feature spec))))
          (let ((missing (cmdr-spec--activate-keymap-bindings spec)))
            (cmdr-spec--activate-transient-suffixes spec)
            (when missing
              (map-put! cmdr-spec--pending-resources name t)
              (cmdr-spec--watch-activation)))
          (when (and (not (eq feature 'none)) (featurep feature)
                     (or force (not (map-elt cmdr-spec--activated name))))
            (run-hooks (cmdr-spec--activate-hook-name name))
            (map-put! cmdr-spec--activated name t)
            (setq cmdr-spec--dispatch-again t))
          (unless (or (map-contains-key cmdr-spec--pending-resources name)
                      (seq-some (lambda (names) (memq name names))
                                (map-values cmdr-spec--pending-by-feature)))
            (cmdr-spec--unwatch-commands name)))
      (map-delete cmdr-spec--activating name)
      (when (and cmdr-spec--dispatch-again
                 (not cmdr-spec--dispatching)
                 (map-empty-p cmdr-spec--activating))
        (cmdr-spec-refresh nil)))))

;;;###autoload
(defun cmdr-spec-refresh (&rest _ignored)
  "Apply pending spec work from mode hooks or explicit Cmdr entry points."
  (if (or cmdr-spec--dispatching (not (map-empty-p cmdr-spec--activating)))
      (setq cmdr-spec--dispatch-again t)
    (let ((cmdr-spec--dispatching t)
          (cmdr-spec--dispatch-again t)
          failed)
      (while cmdr-spec--dispatch-again
        (setq cmdr-spec--dispatch-again nil)
        (let (names)
          (dolist (feature (map-keys cmdr-spec--pending-by-feature))
            (when (featurep feature)
              (setq names (append (map-elt cmdr-spec--pending-by-feature feature) names))
              (cmdr-spec--unwatch-feature feature)
              (map-delete cmdr-spec--pending-by-feature feature)
              (when (and (eq feature 'cmdr) cmdr-spec--pending)
                (cmdr-spec-flush-commands))))
          (dolist (name (delete-dups (append names (map-keys cmdr-spec--pending-resources))))
            (unless (memq name failed)
              (condition-case err
                  (cmdr-spec--activate-spec name)
                (error
                 (push name failed)
                 (map-put! cmdr-spec--pending-resources name t)
                 (cmdr-spec--record-failure (cmdr-spec-get name) "activation" err)))))))
      (when (and (map-empty-p cmdr-spec--pending-by-feature)
                 (map-empty-p cmdr-spec--pending-resources))
        (cmdr-spec--stop-watching)))
    (setq cmdr-spec--dispatch-again nil)))

;;;###autoload
(defun cmdr-spec-reload (&optional name)
  "Reinstall and reactivate installed spec NAME, or all installed specs if nil."
  (interactive
   (progn
     (require 'annotated-completing-read)
     (let* ((candidates
             (cons (cons "All installed specs" "Reload every installed spec")
                   (seq-map (lambda (spec)
                              (cons (symbol-name (cmdr-spec-name spec))
                                    (or (cmdr-spec-doc spec) "")))
                            cmdr-spec-table)))
            (choice (annotated-completing-read
                     candidates :prompt "Reload spec: " :require-match t
                     :category 'cmdr-spec :or-nil t)))
       (unless choice (user-error "No spec selected"))
       (list (unless (equal choice "All installed specs") (intern choice))))))
  (dolist (spec (if name (list (cmdr-spec-get name))
                  (seq-filter (lambda (item)
                                (map-elt cmdr-spec--installed (cmdr-spec-name item)))
                              cmdr-spec-table)))
    (map-delete cmdr-spec--activated (cmdr-spec-name spec))
    (map-delete cmdr-spec--loaded-autoloads (cmdr-spec-name spec))
    (cmdr-spec-install (cmdr-spec-name spec))))

(defun cmdr-spec--load-autoloads (spec)
  "Load available autoload libraries in SPEC once per installation."
  (let ((name (cmdr-spec-name spec)))
    (seq-do (lambda (library)
              (unless (member library (map-elt cmdr-spec--loaded-autoloads name))
                (when (locate-library library)
                  (load library nil t)
                  (map-put! cmdr-spec--loaded-autoloads name
                            (cons library (map-elt cmdr-spec--loaded-autoloads name))))))
            (ensure-list (cmdr-spec-autoloads spec)))))

(defvar cmdr-spec--defer-refresh nil
  "When non-nil, `cmdr-spec-install' skips `cmdr-spec-refresh'.")

;;;###autoload
(defun cmdr-spec-install (name)
  "Install the spec called NAME into `cmdr-mode-map', ignoring its probe.
Installing again is idempotent."
  (interactive (list (intern (completing-read "Spec: " (seq-map #'cmdr-spec-name cmdr-spec-table) nil t))))
  (let ((spec (cmdr-spec-get name)))
    (cmdr-spec--load-autoloads spec)
    (seq-do (pcase-lambda (`(,key . ,label))
              (cmdr-keys-prefix cmdr-mode-map key label))
            (cmdr-spec-prefixes spec))
    (seq-do (pcase-lambda (`(,key . ,command))
              (cmdr-keys-set cmdr-mode-map key command))
            (cmdr-spec-bindings spec))
    (seq-do (pcase-lambda (`(,key ,package ,keymap-symbol ,label))
              (unless (keymap-lookup cmdr-mode-map key)
                (cmdr-bind-deferred-keymap cmdr-mode-map key package keymap-symbol label)))
            (cmdr-spec-deferred-keymaps spec))
    (when (cmdr-spec-commands spec)
      (setq cmdr-spec--pending (cons spec (delq spec cmdr-spec--pending)))
      (if (featurep 'cmdr)
          (cmdr-spec-flush-commands)
        (cmdr-spec--queue-feature 'cmdr name)))
    (when (cmdr-spec-settings spec)
      (cmdr-spec--apply-settings (cmdr-spec-settings spec)))
    (seq-do #'cmdr-spec--install-cycle-group (cmdr-spec--cycle-groups spec))
    (cmdr-spec--install-hooks spec)
    (run-hooks (cmdr-spec--install-hook-name (cmdr-spec-name spec)))
    (let* ((needs-feature-p
            (and (not (map-elt cmdr-spec--activated name))
                 (or (cmdr-spec-feature spec)
                     (symbol-value (cmdr-spec--activate-hook-name name))
                     (cmdr-spec-keymap-bindings spec)
                     (cmdr-spec-transient-suffixes spec)
                     (cmdr-spec--cycle-groups spec))))
           (feature (if needs-feature-p
                        (cmdr-spec--resolve-feature spec)
                      'none)))
      (when (and needs-feature-p
                 (not (eq feature 'none))
                 (not (featurep feature)))
        (cmdr-spec--queue-feature feature name))
      (cmdr-spec--activate-spec name nil feature))
    (map-put! cmdr-spec--installed name spec)
    (unless cmdr-spec--defer-refresh
      (cmdr-spec-refresh))
    spec))

;;;###autoload
(defun cmdr-spec-discover-soon ()
  "Run `cmdr-spec-discover' once Emacs is idle, coalescing repeated requests.
Suitable for hooks that fire many times in a burst, such as one run per
installed package."
  (when (timerp cmdr-spec--discover-timer)
    (cancel-timer cmdr-spec--discover-timer))
  (setq cmdr-spec--discover-timer
        (run-with-idle-timer cmdr-spec-discover-delay nil
                             #'cmdr-spec--discover-from-timer)))

(defun cmdr-spec--discover-from-timer ()
  "Clear the debounce timer and run `cmdr-spec-discover'."
  (setq cmdr-spec--discover-timer nil)
  (cmdr-spec-discover))

;;;###autoload
(defun cmdr-spec-discover ()
  "Install every applicable spec and record the rest in `cmdr-spec-skipped'.
Unchanged specs retain their settings and bindings.  Missing autoloads
are retried and owned hooks are restored on subsequent calls.
Use `cmdr-spec-reload' to explicitly reinstall existing specs."
  (interactive)
  (seq-do #'require cmdr-spec-libraries)
  (setq cmdr-spec-skipped nil)
  (let ((cmdr-spec--defer-refresh t))
    (seq-do (lambda (spec)
              (if-let* ((reason (cmdr-spec--skip-reason spec)))
                  (push (cons (cmdr-spec-name spec) reason) cmdr-spec-skipped)
                (condition-case err
                    (if (eq spec (map-elt cmdr-spec--installed
                                         (cmdr-spec-name spec)))
                        (progn
                          (cmdr-spec--load-autoloads spec)
                          (cmdr-spec--install-hooks spec)
                          (cmdr-spec--activate-spec (cmdr-spec-name spec)))
                      (cmdr-spec-install (cmdr-spec-name spec)))
                  (error (cmdr-spec--record-failure spec "install" err)))))
            cmdr-spec-table))
  (cmdr-spec-refresh)
  (setq cmdr-spec-skipped (nreverse cmdr-spec-skipped)))

(defun cmdr-spec--key-key (key)
  "Return the normalized description of key sequence string KEY."
  (key-description (key-parse key)))

(defun cmdr-spec-validate (&optional specs)
  "Return a list of conflict descriptions between SPECS, default `cmdr-spec-table'.
Detects a prefix given different labels, a key bound to different
commands, and a key that is a command in one place and a prefix in
another.  Specs are compared whether or not their probes pass.  Called
interactively, show the result."
  (interactive)
  (let ((labels nil)
        (bound nil)
        (conflicts nil))
    (seq-do
     (lambda (spec)
       (let ((name (cmdr-spec-name spec)))
         (seq-do (pcase-lambda (`(,key . ,label))
                   (let ((key (cmdr-spec--key-key key)))
                     (if-let* ((old (map-elt labels key))
                               ((not (equal (cdr old) label))))
                         (push (format "prefix %s labelled %S by %s but %S by %s"
                                       key (cdr old) (car old) label name)
                               conflicts)
                       (setf (map-elt labels key) (cons name label)))))
                 (append (cmdr-spec-prefixes spec)
                         (seq-map (pcase-lambda (`(,key ,_package ,_symbol ,label))
                                    (cons key label))
                                  (cmdr-spec-deferred-keymaps spec))))
         (seq-do (pcase-lambda (`(,key . ,command))
                   (let ((key (cmdr-spec--key-key key)))
                     (if-let* ((old (map-elt bound key))
                               ((not (eq (cdr old) command))))
                         (push (format "key %s bound to %s by %s but %s by %s"
                                       key (cdr old) (car old) command name)
                               conflicts)
                       (setf (map-elt bound key) (cons name command)))))
                 (cmdr-spec-bindings spec))))
     (or specs cmdr-spec-table))
    (map-do (lambda (key old)
              (when-let* ((other (map-elt labels key)))
                (push (format "key %s is a command (%s, by %s) and a prefix (by %s)"
                              key (cdr old) (car old) (car other))
                      conflicts))
              (seq-do (lambda (other-key)
                        (when (string-prefix-p (concat key " ") other-key)
                          (push (format "key %s is a command (by %s) but a prefix of %s"
                                        key (car old) other-key)
                                conflicts)))
                      (append (map-keys bound) (map-keys labels))))
            bound)
    (setq conflicts (nreverse conflicts))
    (when (called-interactively-p 'any)
      (message "%s" (if conflicts
                        (string-join conflicts "\n")
                      "No cmdr spec conflicts")))
    conflicts))

(defun cmdr-spec-report ()
  "Show which specs the last discovery skipped, and why."
  (interactive)
  (with-current-buffer (get-buffer-create "*cmdr-specs*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "%d specs, %d skipped\n\n" (length cmdr-spec-table) (length cmdr-spec-skipped)))
      (seq-do (pcase-lambda (`(,name . ,reason))
                (insert (format "%-24s %s\n" name reason)))
              cmdr-spec-skipped))
    (special-mode)
    (pop-to-buffer (current-buffer))))

(provide 'cmdr-spec)
;;; cmdr-spec.el ends here
