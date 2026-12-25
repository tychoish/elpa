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
(require 'logx)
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
        (logx-warn :cat 'magit-dash
                   :msg "magit-dash: no worker sprite (`magit-dash-collect-sprite'); collecting in this Emacs")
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

;;;; Detached runner

(defconst magit-dash-collect--marker "MAGIT-DASH-RESULT:"
  "Prefix of the line a detached child Emacs prints its result on.")

(defun magit-dash-collect--detached-form (fn args feature)
  "Return the form a child Emacs evaluates to run FN with ARGS after FEATURE."
  `(progn
     (setq load-path ',load-path)
     (require ',feature)
     (princ (concat "\n" ,magit-dash-collect--marker
                    (prin1-to-string
                     (condition-case err
                         (list :ok (,fn ,@(seq-map (lambda (arg) `(quote ,arg)) args)))
                       (error (list :error (error-message-string err)))))
                    "\n"))))

(defun magit-dash-collect--detached-result (output)
  "Return the (:ok VALUE) or (:error MESSAGE) plist printed in OUTPUT, or nil."
  (when (string-match (concat "^" (regexp-quote magit-dash-collect--marker))
                      output)
    (ignore-errors (car (read-from-string output (match-end 0))))))

(defun magit-dash-collect-run-detached (fn args feature on-done on-error)
  "Run FN with ARGS, after requiring FEATURE, in a throwaway child Emacs.
The child is `emacs --batch' with this Emacs's `load-path', so this
Emacs is never blocked.  ARGS must be readable data.  Call ON-DONE with the
result or ON-ERROR with a message.  Return the process."
  (let* ((out (generate-new-buffer " *magit-dash-detached*"))
         (err (generate-new-buffer " *magit-dash-detached-err*"))
         (default-directory temporary-file-directory)
         (finish
          (lambda (proc)
            (when (memq (process-status proc) '(exit signal))
              (let* ((output (if (buffer-live-p out)
                                 (with-current-buffer out (buffer-string))
                               ""))
                     (result (magit-dash-collect--detached-result output)))
                (seq-do (lambda (buf)
                          (when (buffer-live-p buf)
                            (kill-buffer buf)))
                        (list out err))
                (cond
                 ((eq (car-safe result) :ok)
                  (funcall on-done (cadr result)))
                 ((eq (car-safe result) :error)
                  (funcall on-error (cadr result)))
                 (t
                  (funcall on-error
                           (format "background Emacs %s without a result: %s"
                                   (process-status proc)
                                   (string-trim (substring output 0 (min 300 (length output)))))))))))))
    (make-process
     :name "magit-dash-detached"
     :buffer out
     :noquery t
     :connection-type 'pipe
     :stderr err
     :command (list (expand-file-name invocation-name invocation-directory)
                    "--batch" "-Q" "--eval"
                    (prin1-to-string (magit-dash-collect--detached-form fn args feature)))
     :sentinel (lambda (proc _event) (funcall finish proc)))))

(defun magit-dash-collect-run-background (fn args feature on-done on-error)
  "Run FN with ARGS off the main Emacs, requiring FEATURE first.
Use `magit-dash-collect-sprite' when set, otherwise a throwaway child Emacs
\(see `magit-dash-collect-run-detached').  ON-DONE gets the result, ON-ERROR
a message."
  (if magit-dash-collect-sprite
      (magit-dash-collect-run fn args feature on-done on-error)
    (magit-dash-collect-run-detached fn args feature on-done on-error)))

(provide 'magit-dash-collect)
;;; magit-dash-collect.el ends here
