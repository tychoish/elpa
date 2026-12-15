;;; cmdr-macros.el --- Self-contained command and keymap macros -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: convenience, tools
;; URL: https://github.com/tychoish/cmdr.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Independent macros; no dependency on xtd-macro or any configuration.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)

(declare-function cmdr-spec-refresh "cmdr-spec")

(eval-and-compile
  (defun cmdr--build-symbol-name (&rest parts)
    "Join PARTS into a single hyphen-separated string suitable for a symbol name."
    (replace-regexp-in-string
     "-\\{3,\\}" "-"
     (mapconcat #'identity
                (thread-last
                  parts
                  (seq-filter #'stringp)
                  (seq-map (lambda (elem) (replace-regexp-in-string "[ \t\n\r]+" " " elem)))
                  (seq-map #'string-trim)
                  (seq-map (lambda (elem) (replace-regexp-in-string "[=+_'\"\\/ ]+" "-" elem)))
                  (seq-remove #'string-empty-p))
                "-"))))

(cl-defmacro create-toggle-functions (value &key short-name local keymap key)
  "Define turn-on, turn-off, and toggle interactive commands for variable VALUE.
Use SHORT-NAME to override the generated name.  LOCAL makes the commands use
`setq-local'.  Optionally bind the toggle to KEY in KEYMAP."
  (let* ((name (or short-name (symbol-name value)))
         (suffix (when local "local"))
         (ops (list
               `(,(intern (cmdr--build-symbol-name "turn-on" name suffix)) t)
               `(,(intern (cmdr--build-symbol-name "turn-off" name suffix)) nil)
               `(,(intern (cmdr--build-symbol-name "toggle" name suffix)) (not ,value))))
         (setter (if local 'setq-local 'setq)))

    (when (and keymap (not key))
      (user-error "Must define both keymap and a key"))

    `(progn
       ,@(seq-map (lambda (op)
                    `(defun ,(car op) ()
                       (interactive)
                       (,setter ,value ,(cadr op))))
                  ops)
       ,(when keymap
          `(keymap-set ,keymap ,key #',(car (nth 2 ops)))))))

(cl-defmacro make-read-extended-command-for-prefix (prefix &key bind-map bind-key key-alias)
  "Define a command running `execute-extended-command' filtered to PREFIX.
Only commands whose names begin with PREFIX are offered for completion.
Optionally bind the command to BIND-KEY in BIND-MAP (default `global-map')
labeled KEY-ALIAS."
  (declare (indent defun))
  (unless (setq prefix (and prefix
                            (let ((trimmed (string-trim prefix)))
                              (unless (string-empty-p trimmed) trimmed))))
    (user-error "Cannot build predicate function for an empty prefix"))

  (let* ((predicate-symbol (intern (format "read-extended-command-for-%s-prefix-p" prefix)))
         (user-command-symbol (intern (format "execute-extended-%s-command" prefix))))
    `(prog1
         (defun ,user-command-symbol ()
           ,(format "Read an extended command beginning with prefix `%s'." prefix)
           (interactive)
           (let ((read-extended-command-predicate #',predicate-symbol))
             (with-suppressed-warnings ((interactive-only execute-extended-command))
               (execute-extended-command nil))))

       (defun ,predicate-symbol (command _)
         ,(format "Match commands beginning with prefix `%s'." prefix)
         (string-prefix-p ,prefix (symbol-name command)))
       ,(when bind-key
          `(keymap-set ,(or bind-map 'global-map) ,bind-key
                       (cons ,(or key-alias (format "%s-commands" prefix))
                             #',user-command-symbol))))))

;;;###autoload
(defun cmdr--deferred-keymap-activate (map key package keymap-symbol name stand-in)
  "Load PACKAGE for the deferred binding of KEY in MAP, then replay the keys.
KEYMAP-SYMBOL must hold a keymap once PACKAGE loads; otherwise signal a
`user-error' and leave STAND-IN installed so a later use can retry.  KEY
is only rebound, labeled NAME, if it is still bound to STAND-IN."
  (require package)
  (require 'cmdr-spec)
  (cmdr-spec-refresh)
  (let ((real-map (and (boundp keymap-symbol) (symbol-value keymap-symbol))))
    (unless (keymapp real-map)
      (user-error "Package `%s' did not define `%s' as a keymap" package keymap-symbol))
    (when (eq (lookup-key map (key-parse key)) stand-in)
      (keymap-set map key (cons name real-map))))
  (setq unread-command-events
        (append (listify-key-sequence (this-command-keys-vector))
                unread-command-events)))

(defmacro cmdr-bind-deferred-keymap (map key package keymap-symbol name)
  "Bind KEY in MAP to a labeled stand-in that loads PACKAGE on first use.
All arguments are evaluated exactly once, when the binding is installed;
PACKAGE and KEYMAP-SYMBOL evaluate to symbols and PACKAGE is not loaded
at expansion or install time.  KEY is the full key sequence relative to
MAP.  NAME is the label stored in the binding.

On first use the stand-in requires PACKAGE, checks that KEYMAP-SYMBOL's
value is a keymap, rebinds KEY to that keymap (keeping NAME) only if KEY
is still bound to the stand-in, and replays the invoking key sequence so
it falls through to the real map.  If loading or validation fails, the
stand-in stays installed, nothing is replayed, and a later use retries.
Returns the stand-in command."
  (let ((map-var (gensym "map"))
        (key-var (gensym "key"))
        (package-var (gensym "package"))
        (symbol-var (gensym "keymap-symbol"))
        (name-var (gensym "name"))
        (stand-in (gensym "stand-in")))
    `(let* ((,map-var ,map)
            (,key-var ,key)
            (,package-var ,package)
            (,symbol-var ,keymap-symbol)
            (,name-var ,name)
            (,stand-in nil))
       (setq ,stand-in
             (lambda ()
               (interactive)
               (unless (fboundp 'cmdr--deferred-keymap-activate)
                 (require 'cmdr-macros))
               (cmdr--deferred-keymap-activate
                ,map-var ,key-var ,package-var ,symbol-var ,name-var ,stand-in)))
       (keymap-set ,map-var ,key-var (cons ,name-var ,stand-in))
       ,stand-in)))

(provide 'cmdr-macros)
;;; cmdr-macros.el ends here
