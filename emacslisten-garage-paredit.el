;; -*- lexical-binding: t; -*-

(phony-defun raiser ("raiser" (? (target cursorfree-target)))
  :mode paredit-mode
  (setq target (or target (cursorfree-this)))
  (my/cursorfree-at-beginning-of-target target
    (paredit-raise-sexp)))

(phony-defun slurp ("slurp" (? (target cursorfree-target)))
  :mode paredit-mode
  (setq target (or target (cursorfree-this)))
  (my/cursorfree-at-beginning-of-target target
    (paredit-forward-slurp-sexp)))

(phony-defun barf ("barf" (? (target cursorfree-target)))
  :mode paredit-mode
  (setq target (or target (cursorfree-this)))
  (my/cursorfree-at-beginning-of-target target
    (paredit-forward-barf-sexp)))

(phony-defun convolute ("convolute" (target cursorfree-target))
  :mode paredit-mode
  (my/cursorfree-at-beginning-of-target target
    (paredit-convolute-sexp)))

(phony-defun splice ("splice" (target cursorfree-target))
  :mode paredit-mode
  (my/cursorfree-at-beginning-of-target target
    (paredit-splice-sexp)))

(phony-defun splice-back-chuck
    ("splice back chuck" (target cursorfree-target))
  :mode paredit-mode
  (my/cursorfree-at-beginning-of-target target
    (paredit-splice-sexp-killing-backward)))

(phony-defun splice-front-chuck
    ("splice front chuck" (target cursorfree-target))
  :mode paredit-mode
  (my/cursorfree-at-beginning-of-target target
    (paredit-splice-sexp-killing-forward)))

(phony-defun splitter ("splitter" (target cursorfree-target))
  :mode paredit-mode
  (my/cursorfree-at-beginning-of-target target
    (paredit-split-sexp)))

(phony-defun paredit-mode-forward "forward"
  :mode paredit-mode
  (paredit-forward))

(phony-defun paredit-mode-backward "backward"
  :mode paredit-mode
  (paredit-backward))

(phony-defun paredit-mode-forward-down "forward down"
  :mode paredit-mode
  (paredit-forward-down))

(phony-defun paredit-mode-backward-down "backward down"
  :mode paredit-mode
  (paredit-backward-down))

(phony-defun paredit-mode-forward-up "forward up"
  :mode paredit-mode
  (paredit-forward-up))

(phony-defun paredit-mode-backward-up "backward up"
  :mode paredit-mode
  (paredit-backward-up))

(provide 'emacslisten-garage-paredit)
;;; emacslisten-garage-paredit.el ends here
