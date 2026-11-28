;; -*- lexical-binding: t; -*-

(defun my/barf-buffer ()
  "Move selected window's buffer to the next window."
  (let ((buffer (current-buffer)))
    (previous-buffer)
    (with-selected-window (next-window)
      (switch-to-buffer buffer))))

(defun my/slurp-buffer ()
  "Move next window's buffer to the selected window."
  (switch-to-buffer (window-buffer (next-window)))
  (with-selected-window (next-window window)
    (previous-buffer)))

(cl-defstruct my/window-action-entry
  utterance action (elide-prefix nil))

(defun my/make-window-action-entry (utterance action &optional elide-prefix)
  (make-my/window-action-entry
   :utterance utterance
   :action action
   :elide-prefix elide-prefix))

(defmacro my/window-action-entry (utterance &rest body)
  (declare (indent defun))
  (let ((pargs '()))
    (while (symbolp (car body))
      (setq pargs (append (take 2 body) pargs))
      (setq body (nthcdr 2 body)))
    `(my/make-window-action-entry
      ,utterance
      (llama progn ,@body)
      ,(plist-get pargs :elide-prefix))))

(defvar my/window-action-entries
  (append
   (list
    (my/window-action-entry "select"
      (select-window %))

    (my/window-action-entry "annihilate"
      (kill-buffer (window-buffer %))
      (delete-window %))

    (my/window-action-entry "only"
      (delete-other-windows %))

    (my/window-action-entry "horizontal"
      (split-window-horizontally nil %))

    (my/window-action-entry "vertical"
      (split-window-vertically nil %))

    (my/window-action-entry "before"
      :elide-prefix t
      (with-selected-window %
        (previous-buffer)))

    (my/window-action-entry "after"
      :elide-prefix t
      (with-selected-window %
        (next-buffer)))

    (my/window-action-entry "climb"
      :elide-prefix t
      (with-selected-window %
        (my/scroll-down current-prefix-arg)))

    (my/window-action-entry "fall"
      :elide-prefix t
      (with-selected-window %
        (my/scroll-up current-prefix-arg)))

    (my/window-action-entry "attic"
      :elide-prefix t
      (with-selected-window %
        (my/scroll-way-down current-prefix-arg)))

    (my/window-action-entry "basement"
      :elide-prefix t
      (with-selected-window %
        (my/scroll-way-up current-prefix-arg)))

    (my/window-action-entry "barf"
      (with-selected-window %
        (my/barf-buffer)))

    (my/window-action-entry "slurp"
      (with-selected-window %
        (my/slurp-buffer)))

    (my/window-action-entry "infest"
      (with-selected-window (next-window %)
        (switch-to-buffer (window-buffer %))))

    (my/window-action-entry "dedicate"
      (set-window-dedicated-p % t)
      (message "Dedicated window %s to its buffer." %))

    (my/window-action-entry "undedicate"
      (set-window-dedicated-p % nil)
      (message "Removed dedication of window %s to its buffer." %))

    (my/window-action-entry "scout buffer"
      :elide-prefix t
      (with-selected-window %
        (call-interactively #'switch-to-buffer)))

    (my/window-action-entry "other buff"
      :elide-prefix t
      (with-selected-window %
        (switch-to-buffer (caar (window-prev-buffers)))))

    (my/window-action-entry "scout notes"
      :elide-prefix t
      (with-selected-window %
        (call-interactively #'org-roam-node-find)))

    (my/window-action-entry "capture note"
      :elide-prefix t
      (select-window %)
      (call-interactively #'org-roam-capture))

    (my/window-action-entry "eshell"
      (with-selected-window %
        (eshell)))

    (my/window-action-entry "term"
      (with-selected-window %
        (multi-vterm)))

    (my/window-action-entry "hats on"
      :elide-prefix t
      (with-selected-window %
        (hatty-mode 1)
        (hatty-reallocate)))

    (my/window-action-entry "hats off"
      :elide-prefix t
      (with-selected-window %
        (hatty-mode -1))))))

(defvar my/window-project-action-entries
  (list
   (my/window-action-entry "scout"
     (with-selected-window %
       (dired (project-prompt-project-dir))))

   (my/window-action-entry "eshell"
     (with-selected-window %
       (project-eshell)))

   (my/window-action-entry "scout buffer"
     (with-selected-window %
       (call-interactively #'project-switch-to-buffer)))

   (my/window-action-entry "directory"
     (with-selected-window %
       (project-dired)))

   (my/window-action-entry "next task"
     (with-selected-window %
       (rgrep "NEXT" "*" (project-root (project-current)))))

   (my/window-action-entry "next todo"
     (with-selected-window %
       (rgrep "TODO" "*" (project-root (project-current)))))

   (my/window-action-entry "guix hash"
     (with-selected-window %
       (guix-hash (project-root (project-current)))))))

(phony-define-dictionary window-action
  (append
   (mapcar (lambda (entry) (cons (my/window-action-entry-utterance entry)
                                 (my/window-action-entry-action entry)))
           my/window-action-entries)
   (mapcar (lambda (entry) (cons (concat "project " (my/window-action-entry-utterance entry))
                                 (my/window-action-entry-action entry)))
           my/window-project-action-entries)))

(phony-define-dictionary window-action-shorthand
  (append
   (mapcar (lambda (entry) (cons (my/window-action-entry-utterance entry)
                                 (my/window-action-entry-action entry)))
           (seq-filter #'my/window-action-entry-elide-prefix my/window-action-entries))
   (mapcar (lambda (entry) (cons (concat "project " (my/window-action-entry-utterance entry))
                                 (my/window-action-entry-action entry)))
           my/window-project-action-entries)))

(phony-defun window-action-shorthand-do
    ((action window-action-shorthand))
  (funcall action (selected-window)))

(phony-defun window-action-do
    ((action window-action)
     (target cursorfree-target))
  (funcall action (cursorfree-window target)))

(phony-defun file-scout ("scout file" (? (target cursorfree-target)))
  (pcase target
    ((cl-type my/project-target)
     (let ((default-directory (my/path-target-path (my/cursorfree-path target))))
       (project-find-file)))
    ('nil (call-interactively #'find-file))
    (_ (find-file (with-current-buffer (cursorfree-buffer target)
                    (expand-file-name (cursorfree-get target)))))))

(phony-define-open-rule buffer-target)

(phony-defun save-buffer ("save" (target cursorfree-target))
  (cursorfree--sweep target
    (with-current-buffer (cursorfree-buffer target)
      (save-buffer)))
  (setq cursorfree--target-that target))

(phony-defun my/in-other-window "in other window"
  (other-window-prefix))

(provide 'emacslisten-garage-window)
;;; emacslisten-garage-window.el ends here
