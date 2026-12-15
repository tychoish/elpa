;;; cmdr-keys.el --- Annotated key-binding helpers -*- lexical-binding: t; -*-

;; Author: sam kleinman <sam@tychoish.com>
;; Maintainer: sam kleinman <sam@tychoish.com>
;; Version: 0.1.0
;; Keywords: convenience, tools
;; URL: https://github.com/tychoish/cmdr.el

;; This file is not part of GNU Emacs.

;;; Commentary:
;; Root map, prefix annotation and full-sequence binding helpers.  Built-ins only.

;;; Code:

(require 'map)
(require 'subr-x)

;; Prefix labels are stored in the binding itself as the native
;; (LABEL . KEYMAP) menu-item form.  `lookup-key' and `keymap-lookup' strip
;; the label and return KEYMAP, while Help and which-key read the label.
;; Nothing here touches `global-map' or maps owned by other packages unless
;; the caller passes them in explicitly.

(defvar-keymap cmdr-mode-map
  :doc "Root key map attached by `cmdr-mode' (the cmdr prefix tree).")

(defun cmdr-keys--events (seq)
  "Return the vector of events for key sequence SEQ, or signal `user-error'."
  (unless (and (stringp seq) (not (string-empty-p seq)) (key-valid-p seq))
    (user-error "Malformed key sequence: %S" seq))
  (key-parse seq))

(defun cmdr-keys--descend (map events seq &optional end)
  "Return the prefix keymap reached from MAP by EVENTS, creating it as needed.
When END is non-nil, descend only indices [0, END) of EVENTS.
SEQ is the full sequence, used only for error messages.  Signal `user-error'
when an event is already bound to something that is not a prefix."
  (let ((current map)
        (limit (or end (length events)))
        (idx 0))
    (while (< idx limit)
      (let* ((ev (vector (aref events idx)))
             (binding (lookup-key current ev)))
        (setq current
              (cond
               ((keymapp binding) binding)
               ((null binding)
                (let ((child (make-sparse-keymap)))
                  (define-key current ev child)
                  child))
               (t
                (user-error "Key %s in %s is bound to a non-prefix command"
                            (key-description ev) seq))))
        (setq idx (1+ idx))))
    current))

(defun cmdr-keys-prefix (map seq label)
  "Create or label a sparse prefix keymap at key sequence SEQ in MAP.
Intermediate prefixes are created.  LABEL is stored in the binding as the
native (LABEL . KEYMAP) form.  An existing prefix keymap is reused and only
relabelled.  Signal `user-error' for a malformed SEQ, a non-string LABEL, or
when any key along SEQ is already bound to a non-prefix command.  Return the
prefix keymap."
  (unless (stringp label)
    (user-error "Prefix label must be a string: %S" label))
  (let* ((events (cmdr-keys--events seq))
         (last-idx (1- (length events)))
         (last-ev-sym (aref events last-idx))
         (last-event (vector last-ev-sym))
         (parent (cmdr-keys--descend map events seq last-idx))
         (existing (lookup-key parent last-event))
         (child (cond
                 ((keymapp existing) existing)
                 ((null existing)
                  (make-sparse-keymap))
                 (t
                  (user-error "Key %s in %s is bound to a non-prefix command"
                              (key-description last-event) seq))))
         (raw (assq last-ev-sym (cdr parent))))
    (unless (equal (car-safe (cdr-safe raw)) label)
      (define-key parent last-event (cons label child)))
    child))

(defun cmdr-keys-set (map seq command)
  "Bind full key sequence SEQ to COMMAND in MAP, creating intermediate prefixes.
Signal `user-error' for a malformed SEQ, when an intermediate key is bound to
a non-prefix command, or when SEQ itself is currently a prefix."
  (let* ((events (cmdr-keys--events seq))
         (last-idx (1- (length events)))
         (parent (cmdr-keys--descend map events seq last-idx))
         (last-event (vector (aref events last-idx)))
         (target-is-map (or (keymapp command)
                            (and (consp command) (stringp (car command)) (keymapp (cdr command))))))
    (when (and (not target-is-map)
               (keymapp (lookup-key parent last-event)))
      (user-error "Key sequence %s is a prefix in the map" seq))
    (define-key parent last-event command)))

(provide 'cmdr-keys)
;;; cmdr-keys.el ends here
