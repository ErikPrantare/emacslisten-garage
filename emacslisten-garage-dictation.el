;; -*- lexical-binding: t; -*-

(define-minor-mode phony-dictation-mode
  "Mode enabled when dictating free text."
  :global t
  (if phony-dictation-mode
      (phony-interactive-mode -1)
    (phony-interactive-mode 1)))

(phony-defun my/start-dictation "start dictation"
  (phony-dictation-mode 1)
  (message "Starting dictation mode"))

(phony-defun my/dictate-phrase (phrase)
  :interactive phony-dictation-mode
  :anchor-beginning t
  (insert phrase))

(phony-defun my/exit-dictation "stop dictation"
  :interactive phony-dictation-mode
  (phony-dictation-mode -1)
  (message "Stopping dictation mode"))

(provide 'emacslisten-garage-dictation)
;;; emacslisten-garage-dictation.el ends here
