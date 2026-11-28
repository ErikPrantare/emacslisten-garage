;; -*- lexical-binding: t; -*-

(phony-defun magit-checkout "checkout"
  :mode magit-status-mode
  (call-interactively #'magit-checkout))

(phony-defun magit-log "log"
  :mode magit-status-mode
  (magit-log-head))

(phony-defun magit-reflog "reflog"
  :mode magit-status-mode
  (magit-reflog-head))

(phony-defun magit-commit "commit"
  :mode magit-status-mode
  (magit-commit-create))

(phony-defun magit-reword "reword"
  :mode magit-status-mode
  (magit-commit-reword))

(phony-defun magit-stage ("stage" (? (target cursorfree-target)))
  :mode magit-status-mode
  (cursorfree-jump (or target (cursorfree-this)))
  (let ((this-command #'magit-stage))
    (magit-stage)))

(phony-defun magit-unstage ("unstage" (? (target cursorfree-target)))
  :mode magit-status-mode
  (cursorfree-jump (or target (cursorfree-this)))
  (let ((this-command #'magit-unstage))
    (magit-unstage)))

(phony-defun magit-push "push"
  :mode magit-status-mode
  (call-interactively #'magit-push-current))

(phony-defun magit-pull "pull"
  :mode magit-status-mode
  (call-interactively #'magit-pull-from-pushremote))

(phony-defun magit-show-references "list branches"
  :mode magit-status-mode
  (magit-show-refs))

(provide 'emacslisten-garage-magit)
;;; emacslisten-garage-magit.el ends here
