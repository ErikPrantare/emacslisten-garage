;; -*- lexical-binding: t; -*-

(defun my/insert-template (template &optional target)
  (cond
   ((cursorfree-region-p target)
    (cursorfree-on-content-region target
      (lambda (region)
        (save-mark-and-excursion
          (set-mark (car region))
          (goto-char (cdr region))
          (tempel-insert template)))))
   (target
    (let ((content (cursorfree-get target)))
      (insert content)
      (forward-char (- (length content)))
      (set-mark (point))
      (forward-char (length content))
      (tempel-insert template)))
   (t
    ;; HACK: If we expand the template immediately, the current
    ;; template field overlay (if present) is not cleared.  This is
    ;; needed for performing recursive expansions.  We thus trigger
    ;; the relevant modification hooks manually.  The culprit is
    ;; (tempel--inhibit-hooks t) in tempel--insert.
    ;; https://github.com/minad/tempel/issues/185
    (insert " ")
    (delete-char -1)
    (tempel-insert template))))

(phony-define-open-rule template)

(phony-defun insert-template ("snip" (template template))
  (my/insert-template template))

(phony-defun template-wrapper ((? "snip") (template template))
  :contributes-to cursorfree-wrapper
  (apply-partially #'my/insert-template template))

(provide 'emacslisten-garage-template)
;;; emacslisten-garage-template.el ends here
