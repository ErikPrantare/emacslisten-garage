;; -*- lexical-binding: t; -*-

;; TODO: Fix (missing: alternation, interface rules)

(defun my/format-pattern (pattern)
  (cl-etypecase pattern
    (phony-pattern--sequence
     (string-join
      (seq-map #'my/format-pattern
               (phony-pattern--sequence-patterns
                pattern))
      " "))
    (phony-pattern--literal
     (format "\"%s\""
             (phony-pattern--literal-string pattern)))
    (phony-pattern--rule
     (format "‘%s’" (phony-pattern--rule-name pattern)))
    (phony-pattern--optional
     (concat
      "(? "
      (my/format-pattern (phony-pattern--optional-pattern pattern))
      ")"))
    (phony-pattern--one-or-more
     (concat
      "(+ "
      (my/format-pattern (phony-pattern--one-or-more-pattern pattern))
      ")"))
    (phony-pattern--zero-or-more
     (concat
      "(* "
      (my/format-pattern (phony-pattern--zero-or-more-pattern pattern))
      ")"))
    (phony-pattern--argument
     (format "(%s %s)"
             (phony-pattern--argument-name pattern)
             (my/format-pattern
              (phony-pattern--argument-pattern pattern))))
    (phony-pattern--builtin-word "#<word>")
    (phony-pattern--builtin-phrase "#<phrase>")))

(cl-defgeneric my/insert-rule-information (rule)
  (insert "Help not implemented for this rule type."))

(cl-defmethod my/insert-rule-information ((rule phony--dictionary))
  (insert "Value:\n")
  (let ((from (point)))
    (prin1 (phony--dictionary-mapping rule))
    (save-excursion
      (with-restriction from (point)
        (pp-buffer)))))

(cl-defmethod my/insert-rule-information ((rule phony--open-rule))
  (if (not (phony--products rule))
      (insert "No alternatives have been provided for this rule.")
    (insert "Alternatives:\n")
    (insert (string-join
             (seq-map
              (lambda (production)
                (concat (substitute-command-keys "`")
                        (format "%s" (phony--name production))
                        (substitute-command-keys "'")))
              (phony--products rule))
             "\n"))))

(cl-defmethod my/insert-rule-information ((rule phony--procedure-rule))
  (insert "Arglist:\n")
  (prin1 (phony--procedure-rule-arglist rule))
  (insert "\n\n")
  (insert "Spoken form:\n")
  (let ((from (point)))
    (insert (string-join
             (seq-map #'my/format-pattern
                      (phony-pattern--sequence-patterns
                       (phony--procedure-rule-pattern rule)))
             "\n"))
    (save-excursion
      (with-restriction from (point)
        (pp-buffer)))))

(define-button-type 'phony-help-rule-def
  :supertype 'help-function-def
  'help-function
  (lambda (name)
    (let ((xref-backend-functions (list (lambda () 'phony))))
      (xref-find-definitions (symbol-name name)))))

(defun my/describe-rule (name)
  (help-setup-xref (list #'my/describe-rule name)
                   (called-interactively-p 'interactive))
  (save-excursion
    (with-help-window (help-buffer)
      ;; Let it be known!  Setting the current buffer to
      ;; standard-output is superfluous, contrary to what other
      ;; functions using the help buffer seemed to imply!
      ;; [2026-04-22 Wed]
      (let ((rule (phony--get-rule name phony--exported-grammar)))
        (insert (symbol-name name)
                (if (and (phony--procedure-rule-p rule)
                         (phony--procedure-rule-interactive-p rule))
                    " is an interactive spoken rule"
                  " is a spoken rule"))
        (insert " of type "
                (cl-etypecase rule
                  (phony--dictionary "dictionary")
                  (phony--procedure-rule "procedure rule")
                  (phony--open-rule "open rule")))
        (when (phony--rule-file-name rule)
          (insert " defined in ")
          (insert (substitute-command-keys "`"))
          (help-insert-xref-button
           (file-name-nondirectory (phony--rule-file-name rule))
           'phony-help-rule-def
           name)
          (insert (substitute-command-keys "'")))
        (insert ".")
        (fill-region (point-min) (point))
        (ensure-empty-lines)
        (my/insert-rule-information rule)
        (ensure-empty-lines)
        (insert (or (phony--rule-documentation rule)
                    "Not documented."))
        (ensure-empty-lines)
        (if (not (phony--get-producers rule))
            (insert "Not matched as part of other rules.\n")
          (insert "May match in the following rules:\n")
          (seq-doseq (producer (phony--get-producers rule))
            (insert (substitute-command-keys "`")
                    (symbol-name (phony--rule-name producer))
                    (substitute-command-keys "'\n"))))
        (help-make-xrefs)
        (buffer-string)))))

(defun my/describe-rule-backend (name a b)
  (my/describe-rule name))

(setf (alist-get "phony rule" describe-symbol-backends nil nil #'equal)
      (list (lambda (name) (phony--get-rule name phony--exported-grammar))
            #'my/describe-rule-backend))

(provide 'emacslisten-garage-describe-symbol)
;;; emacslisten-garage-describe-symbol.el ends here
