;; -*- lexical-binding: t; -*-

(defvar my/last-search-term nil)
(defvar my//match-region nil)

(defun my/search (search text)
  (setq my/last-search-term text)
  (if (funcall search text nil t)
      (setq my//match-region (cons (match-beginning 0) (match-end 0)))
    (message "No match for \"%s\"" text)
    nil))

(defun my/search-forward (text)
  "Put point after next occurrence of TEXT.
Return non-nil if found, nil otherwise."
  (my/search #'search-forward text))
(defun my/search-backward (text)
  "Put point before previous occurrence of TEXT.
Return non-nil if found, nil otherwise."
  (my/search #'search-backward text))

(defun my/match-region ()
  my//match-region)

(defun my/search-repeat-forward (&optional n)
  (interactive "p")
  (setq n (or n 1))
  (if (< n 0)
      (my/search-repeat-backward (- n))
    (dotimes (_ n)
      (my/search-forward my/last-search-term))))

(defun my/search-repeat-backward (&optional n)
  (interactive "p")
  (setq n (or n 1))
  (if (< n 0)
      (my/search-repeat-forward (- n))
    (dotimes (_ n)
      (my/search-backward my/last-search-term))))

(defun my/goto-marker (marker)
  (switch-to-buffer (window-normalize-buffer (marker-buffer marker)))
  (goto-char marker))

(defvar my/point-stack nil)

(phony-defun push-point "push point"
  (push (point-marker) my/point-stack)
  (message "Pushed point"))

(phony-defun peek-point "peek point"
  (my/goto-marker (car my/point-stack)))

(phony-defun pop-point "pop point"
  (my/goto-marker (pop my/point-stack)))

(phony-defun peek-point-target "peek point"
  :contributes-to (cursorfree-primitive)
  (let ((previous (car my/point-stack)))
    (cursorfree-make-target
     (cons previous previous))))

(phony-defun pop-point-target "pop point"
  :contributes-to (cursorfree-primitive)
  (let ((previous (pop my/point-stack)))
    (cursorfree-make-target
     (cons previous previous))))

(defun my/scroll-down (&optional n)
  "Scroll down, agnostic to mode."
  (interactive "p")
  (setq n (or n 1))
  (if (< n 0)
      (my/scroll-up (- n))
    (dotimes (_ n)
      (pcase major-mode
        ('exwm-mode (pcase exwm-class-name
                      ("Zathura" (my/exwm-send-keys "C-u"))
                      (_ (my/exwm-send-keys "<prior>"))))
        ('pdf-view-mode (pdf-view-scroll-down-or-previous-page))
        (_ (pixel-scroll-interpolate-up))))))

(defun my/scroll-up (&optional n)
  "Scroll up, agnostic to mode."
  (interactive "p")
  (setq n (or n 1))
  (if (< n 0)
      (my/scroll-down (- n))
    (dotimes (_ n)
      (pcase major-mode
        ('exwm-mode (pcase exwm-class-name
                      ("Zathura" (my/exwm-send-keys "C-d"))
                      (_ (my/exwm-send-keys "<next>"))))
        ('pdf-view-mode (pdf-view-scroll-up-or-next-page))
        (_ (pixel-scroll-interpolate-down))))))

(defun my/scroll-way-down (&optional arg)
  "Go to the top of the buffer, agnostic to mode."
  (interactive "p")
  (setq arg (or arg 1))
  (if (< arg 0)
      (my/scroll-way-up)
    (if (not (eq major-mode 'exwm-mode))
        (goto-char (point-min))
      (pcase exwm-class-name
        ("Zathura" (mapc #'exwm-input--fake-key "gg"))
        (otherwise (mapc #'exwm-input--fake-key "<home>"))))))

(defun my/scroll-way-up (&optional arg)
  "Go to the bottom of the buffer, agnostic to mode."
  (interactive "p")
  (setq arg (or arg 1))
  (if (< arg 0)
      (my/scroll-way-down)
    (if (not (eq major-mode 'exwm-mode))
        (goto-char (point-max))
      (pcase exwm-class-name
        ("Zathura" (mapc #'exwm-input--fake-key "G"))
        (otherwise (mapc #'exwm-input--fake-key "<end>"))))))

(defun my/sub-before (&optional n)
  (interactive "p")
  (setq n (or n 1))
  (if (< n 0)
      (my/sub-after (- n))
    (dotimes (_ n)
      (pcase major-mode
        ('Info-mode (Info-history-back))
        ('help-mode (help-go-back))
        ('exwm-mode (pcase exwm-class-name
                      ("librewolf" (my/exwm-send-keys "M-<left>"))))
        ('pdf-view-mode (pdf-history-backward 1))
        ('eww-mode (eww-back-url))))))

(defun my/sub-after (&optional n)
  (interactive "p")
  (setq n (or n 1))
  (if (< n 0)
      (my/sub-before (- n))
    (dotimes (_ n)
      (pcase major-mode
        ('Info-mode (Info-history-forward))
        ('help-mode (help-go-forward))
        ('exwm-mode (pcase exwm-class-name
                      ("librewolf" (my/exwm-send-keys "M-<right>"))))
        ('pdf-view-mode (pdf-history-forward 1))
        ('eww-mode (eww-forward-url))))))

(phony-defun sub-before ("in before" (? (target cursorfree-target)))
  "Go to the previous page in whatever mode is currently active."
  (with-selected-window (if target
                            (cursorfree-window target)
                          (selected-window))
    (my/sub-before current-prefix-arg)))

(phony-defun sub-after ("in after" (? (target cursorfree-target)))
  "Go to the next page in whatever mode is currently active."
  (with-selected-window (if target
                            (cursorfree-window target)
                          (selected-window))
    (my/sub-after current-prefix-arg)))

(defun my/exwm-browser-search-forward (needle)
  (my/exwm-send-keys "C-f")
  (cursorfree-bring-here needle))

(defun my/incremental-search (needle &optional arg)
  (setq arg (or arg 1))
  (if (< arg 0)
      (my/search-backward needle)
    (if (equal exwm-class-name "librewolf")
        (my/exwm-browser-search-forward needle)
      (my/search-forward needle))))

(phony-defun incremental-search ("search for" (needle text))
  :anchor-end t
  (my/incremental-search needle current-prefix-arg))

(phony-defun incremental-search-backwards
    ("back search for" (needle text))
  :anchor-end t
  (my/incremental-search needle (- (or current-prefix-arg 1))))

(phony-defun incremental-search-next "search next"
  (my/search-repeat-forward current-prefix-arg))

(phony-defun incremental-search-previous "search preeve"
  (my/search-repeat-backward current-prefix-arg))

(provide 'emacslisten-garage-navigation)
;;; emacslisten-garage-navigation.el ends here
