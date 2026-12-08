;;; magit-dash-collect.el --- Run plan collectors in a worker sprite -*- lexical-binding: t; -*-

;;; Commentary:

;; magit-dash plans that must gather data before they know their steps (merged
;; worktrees, your open PRs, a PR chain) are `hitl-plan-create-collecting'
;; plans: their first step runs a collector.  This module supplies the runner
;; that moves that work off the main Emacs: with `magit-dash-collect-sprite'
;; set, the collector runs in that sprite; otherwise it runs here from an idle
;; timer, which is what `hitl-plan-collect-runner' does by default.

;;; Code:

(require 'seq)
(require 'hitl-plan-collect)
(require 'sprite-future)

(defgroup magit-dash-collect nil
  "Collect plan data in the first step of a plan."
  :group 'magit-dash)

(defcustom magit-dash-collect-sprite nil
  "Full name of the sprite that runs collector functions, or nil.
With nil, collection runs in this Emacs from an idle timer, so the plan
buffer appears first but Emacs is still blocked while the collector runs.
The sprite must be able to `require' magit-dash."
  :type '(choice (const :tag "This Emacs" nil) string)
  :group 'magit-dash-collect)

(defun magit-dash-collect-run (fn args feature on-done on-error)
  "Run collector FN with ARGS, requiring FEATURE first, in the worker sprite.
Call ON-DONE with the result or ON-ERROR with a message.  Without
`magit-dash-collect-sprite', run in this Emacs instead."
  (if (null magit-dash-collect-sprite)
      (progn
        (message "magit-dash: no worker sprite (`magit-dash-collect-sprite'); collecting in this Emacs")
        (hitl-plan-collect-run-inline fn args feature on-done on-error))
    (sprite-future-then
     (sprite-future-eval
      magit-dash-collect-sprite
      `(progn
         (require ',feature)
         (,fn ,@(seq-map (lambda (arg) `(quote ,arg)) args))))
     on-done
     (lambda (_reason)
       (funcall on-error (format "sprite %s failed or was cancelled"
                                 magit-dash-collect-sprite))))))

(defun magit-dash-collect-start (plan)
  "Run only the collect step of PLAN through `magit-dash-collect-run'."
  (hitl-plan-collect-start plan #'magit-dash-collect-run))

(provide 'magit-dash-collect)
;;; magit-dash-collect.el ends here
