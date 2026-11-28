;; -*- lexical-binding: t; -*-

(define-minor-mode phony-sleep-mode
  "Mode enabled when not registering spoken commands."
  :global t
  (if phony-sleep-mode
      (progn
        (phony-interactive-mode -1)
        (my/set-talon-enabled-status nil))
    (phony-interactive-mode 1)
    (my/set-talon-enabled-status t)))

(phony-defun my/go-to-sleep "sleepy"
  (phony-sleep-mode 1))

(phony-defun my/wake-up "welcome back"
  :interactive phony-sleep-mode
  (phony-sleep-mode -1))

(phony-defun my/sleep-ignore-phrase phrase
  :interactive phony-sleep-mode
  (ignore phrase))

(provide 'emacslisten-garage-sleep)
;;; emacslisten-garage-sleep.el ends here
