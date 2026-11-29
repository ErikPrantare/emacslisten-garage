;; -*- lexical-binding: t; -*-

(defmacro emacslisten-garage-with-supressed-sleep (&rest body)
  "Run BODY with `phony-sleep-mode' disabled."
  (let ((sleep-symbol (make-symbol "sleep-mode")))
    `(let ((,sleep-symbol phony-sleep-mode))
       (phony-sleep-mode -1)
       (unwind-protect
           (progn ,@body)
         (phony-sleep-mode (if ,sleep-symbol 1 -1))))))

(defun my/mimic ()
  ;; FIXME: Depends on vertico
  (interactive)
  (cl-incf phony-parser--current-generation)
  (let (cleanup-transient-map)
    (unwind-protect
        (let* ((grammar phony--exported-grammar)
               (parser (phony-parser--parser grammar))
               (input-so-far nil)
               (control-map (make-sparse-keymap))
               undo
               (initial-input "")
               prompt-start-time
               (parser-history '()))
          (cl-block nil
            (keymap-set control-map "SPC"
                        (lambda ()
                          (interactive)
                          (call-interactively
                           (if (time-less-p (time-since prompt-start-time)
                                            (seconds-to-time 0.4))
                               #'vertico-exit-input
                             #'vertico-exit))))
            (keymap-set control-map "RET"
                        #'vertico-exit-input)
            (keymap-set control-map "s-SPC"
                        (lambda ()
                          (interactive)
                          (if (phony-parser--parses parser)
                              (call-interactively
                               #'vertico-exit-input)
                            (message "No available parses"))))
            (keymap-set control-map "C-/"
                        (lambda ()
                          (interactive)
                          (setq undo t)
                          (call-interactively #'vertico-exit-input)))
            (keymap-set control-map "DEL"
                        (lambda ()
                          (interactive)
                          (if (= (point) (minibuffer-prompt-end))
                              (progn
                                (setq undo t)
                                (call-interactively #'vertico-exit-input))
                            (delete-char -1))))
            (setq cleanup-transient-map
                  (set-transient-map control-map (lambda () t)))
            (while t
              (cl-block loop
                (setq prompt-start-time (current-time))
                (let* ((wants
                        (emacslisten-garage-with-supressed-sleep
                         (phony-parser--wants parser)))
                       (token
                        (completing-read
                         (concat
                          (if (memq phony-parser--wants-any-token wants)
                              "(*) "
                            "")
                          (string-join (reverse input-so-far) " ")
                          ": ")
                         (seq-filter #'stringp wants)
                         nil (not (memq phony-parser--wants-any-token wants))
                         initial-input)))
                  (when undo
                    (setq undo nil)
                    (setq initial-input (pop input-so-far))
                    (setq parser (pop parser-history))
                    (cl-return-from loop))
                  (when (equal token "")
                    (cl-return))
                  (setq initial-input "")
                  (push token input-so-far)
                  (push parser parser-history)
                  (setq parser (phony-parser--step parser token))))))
          (emacslisten-garage-with-supressed-sleep
           (phony-evaluate
            (string-join (nreverse input-so-far) " "))))
      (funcall cleanup-transient-map))))

(defvar my/talon-debug-next-expression nil)
(defvar my/talon-go-to-definition-of-next-command nil)

(defun my/go-to-definition-of-phony-form (form &optional arg)
  (when arg
    (setq form (cadr form)))
  (let ((xref-backend-functions (list (lambda () 'phony))))
    (xref-find-definitions (symbol-name (car form))))
  (when (phony--dictionary-p (phony--get-rule (car form) phony--default-grammar))
    (re-search-forward (rx "\"" (literal (cadr form)) "\""))))

(defun my/read-spoken-event (prompt)
  (let* ((phony-ast-evaluation-function #'phony-generate-event)
         (event (read-event prompt)))
    (unless (eq (event-basic-type event) 'phony-command)
      (user-error "Event was not a spoken command"))
    (car (simulacrum--event-data event))))

(phony-defun go-to-definition-of-next-command "definition"
  (let* ((form (my/read-spoken-event "Going to definition of next uttered command...")))
    (my/go-to-definition-of-phony-form form)))

(phony-defun go-to-definition-of-argument-of-next-command
    "argument definition"
  (let* ((form (my/read-spoken-event "Going to definition of the argument of next uttered command...")))
    (my/go-to-definition-of-phony-form form t)))

(phony-defun my/print-target ("message" cursorfree-target)
  (message "%s" cursorfree-target))

(defun my/event-type (event)
  (event-basic-type (if (symbolp event)
                        event
                      (car event))))

(defun my/simulacrum-event-data (event)
  (nthcdr 3 event))

(defun my/describe-ast (ast)
  (help-setup-xref (list #'my/describe-ast ast)
                   (called-interactively-p 'interactive))
  (save-excursion
    (with-help-window (help-buffer)
      (insert "Utterance structure:")
      (ensure-empty-lines)
      (let ((ast-string (format "%s" (-tree-map
                            (lambda (x)
                              (if (symbolp x)
                                  (substitute-command-keys (format "`%s'" x))
                                x))
                            ast))))
        (insert (with-temp-buffer
                  (emacs-lisp-mode)
                  (insert ast-string)
                  (pp-buffer)
                  (buffer-string))))
      (help-make-xrefs)
      (buffer-string))))

(defun my/phony-describe-command (ast)
  (interactive (my/simulacrum-event-data
                (let ((event (read-event "Describe the following utterance: ")))
                  (unless (eq (my/event-type event) 'phony-command)
                    (user-error "Not an utterance"))
                  event)))
  (my/describe-ast ast))

(phony-defun my/phony-describe-command "describe speech"
  (call-interactively #'my/phony-describe-command))

(phony-defun debug-next-expression "insert form"
  (interactive)
  (let ((form (my/read-spoken-event "Speak form to insert: ")))
    (pp `(phony--evaluate-ast ',form) (point-marker))))

(phony-defun copy-next-expression "copy form"
  (interactive)
  (let ((form (my/read-spoken-event "Speak form to copy: ")))
    (kill-new (pp-to-string form))
    (message "Copied form")))

(phony-defun refresh-buffer ("refresh" (? (window cursorfree-target)))
  (setq window (or window (selected-window)))
  (with-current-buffer (cursorfree-buffer window)
    (pcase major-mode
      ((and 'exwm-mode
            (guard (equal exwm-class-name "librewolf")))
       (my/exwm-send-keys "C-r"))
      ('xref--xref-buffer-mode (xref-revert-buffer))
      (_ (revert-buffer t t)))))

(phony-define-dictionary global-voice-commands
  `(("describe help" . help-for-help)
    ("describe key" . describe-key)
    ("describe mode" . describe-mode)
    ("describe command" . describe-command)
    ("describe variable" . describe-variable)
    ("describe function" . describe-function)
    ("describe car" . ,(lambda ()
                         (describe-char (point))))
    ("describe package" . describe-package)
    ("describe face" . describe-face)
    ("describe manual" . info-display-manual)
    ("describe manual emacs" . info-emacs-manual)
    ("teal dear" . tldr)

    ("scout package" . my/find-package-configuration)
    ("directory" . dired-jump)
    ("git status" . magit)
    ("git clone" . magit-clone)
    ("git worktree" . magit-worktree)))

(phony-defun speech-run-function ((f global-voice-commands))
  (if (interactive-form f)
      (call-interactively f)
    (funcall f)))

(phony-defun yank ("dump" (? (target cursorfree-target)))
  (cursorfree-do-bring (cursorfree-kill-ring) target))

(phony-defun describe-symbol ("describe" (? (name cursorfree-target)))
  (if name
      (if (intern-soft (cursorfree-get name))
          (describe-symbol (intern-soft (cursorfree-get name)))
        (user-error "No symbol named %s" name))
    (call-interactively #'describe-symbol)))

(phony-defun my/info-lookup-symbol ("information" (? (name cursorfree-target)))
  (if name
      (if-let* ((symbol (intern-soft (cursorfree-get name))))
          (info-lookup-symbol symbol)
        (user-error "No symbol named %s" name))
    (call-interactively #'info-lookup-symbol)))

(phony-defun insert-current-date "insert current date"
  (org-timestamp '(16) t))

(phony-defun insert-date "insert date"
  (org-timestamp nil t))

(phony-defun undo ("undo" (? (target cursorfree-target)))
  (my/undo (cursorfree-buffer-or-current target)))

(phony-defun redo ("redo" (? (target cursorfree-target)))
  (my/redo (cursorfree-buffer-or-current target)))

(defun my/undo (buffer)
  (if (eq (with-current-buffer buffer major-mode) 'exwm-mode)
      (my/exwm-with-current-buffer buffer
        (my/exwm-send-keys "C-z"))
    (with-current-buffer buffer
      (cond
       (undo-tree-mode (undo-tree-undo))
       ((eq major-mode 'dired-mode)
        (dired-undo))
       (t (message "No method for undo"))))))

(defun my/redo (buffer)
  (if (eq (with-current-buffer buffer major-mode) 'exwm-mode)
      (my/exwm-with-current-buffer buffer
        (my/exwm-send-keys "C-y"))
    (with-current-buffer buffer
      (cond
       (undo-tree-mode (undo-tree-redo))
       ((eq major-mode 'dired-mode)
        (undo-redo))
       (t (message "No method for redo"))))))

(phony-defun winner-undo ("winner undo")
  (setq this-command 'winner-undo) ; Needed for repeated undos
  (winner-undo))

(phony-defun winner-redo ("winner redo")
  (winner-redo))

(defun my/repeat ()
  (interactive)
  (let ((repeat-on-final-keystroke nil))
    (repeat 1))
  (setq last-repeatable-command 'repeat))

(defun my/repeat-opposite ()
  (interactive)
  (let ((repeat-on-final-keystroke nil))
    (repeat -1))
  (setq last-repeatable-command 'repeat))

(phony-defun repeat-command-once "twice"
  (my/repeat))

(phony-defun repeat-command-multiple ((times ordinal))
  (let ((repeat-on-final-keystroke nil))
    (dotimes (_ (1- times))
      (my/repeat)))
  (setq last-repeatable-command 'repeat))

(cl-defgeneric my/submit-form ())

(with-eval-after-load 'with-editor
  (cl-defmethod my/submit-form (&context (with-editor-mode (eql t)))
    (with-editor-finish nil)))

(cl-defmethod my/submit-form (&context (major-mode org-capture-mode))
  (org-capture-finalize))

(cl-defmethod my/submit-form (&context (major-mode minibuffer-mode))
  (vertico-exit))

(cl-defmethod my/submit-form (&context (gptel-mode (eql t)))
  (save-excursion
    (goto-char (point-max))
    (gptel-send)))

(cl-defmethod my/submit-form (&context (major-mode forge-post-mode))
  (forge-post-submit))

(cl-defmethod my/submit-form (&context (major-mode exwm-mode))
  (my/exwm-send-keys '(return)))

(cl-defmethod my/submit-form (&context (org-capture-mode (eql t)))
  (org-capture-finalize))

(cl-defmethod my/submit-form (&context (org-src-mode (eql t)))
  (org-edit-src-exit))

(cl-defmethod my/submit-form (&context (major-mode eshell-mode))
  (eshell-send-input))

(cl-defmethod my/submit-form (&context (major-mode agent-shell-mode))
  (shell-maker-submit))

(cl-defmethod my/submit-form (&context (major-mode vterm-mode))
  (vterm-send-return))

(phony-defun submit-text "submit"
  :mode (with-editor-mode
         org-capture-mode
         gptel-mode
         forge-post-mode
         exwm-mode
         org-capture-mode
         org-src-mode
         eshell-mode
         agent-shell-mode
         minibuffer-mode
         vterm-mode)
  (my/submit-form))

(phony-defun minibuffer-select-choice ("pick" (index ordinal))
  :mode minibuffer-mode
  (let ((vertico--index index))
    (vertico-exit)))

(phony-defun minibuffer-select-yes "yes indeed"
  :mode minibuffer-mode
  (my/insert-as-typed "yes")
  (sleep-for 0.1) ;; Visual indication that yes was selected
  (exit-minibuffer))

(phony-defun minibuffer-select-no "no I don't think so"
  :mode minibuffer-mode
  (my/insert-as-typed "no")
  (sleep-for 0.1) ;; Visual indication that no was selected
  (exit-minibuffer))

(provide 'emacslisten-garage-other)
;;; emacslisten-garage-other.el ends here
