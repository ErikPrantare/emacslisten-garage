;; -*- lexical-binding: t; -*-

(phony-define-open-rule unmodified-key
  :alternatives
  (letter non-alphanumeric-character))

(phony-defun digit-key (digit)
  :contributes-to unmodified-key
  (+ digit ?0))

(phony-defun arrow-key (direction)
  :contributes-to unmodified-key
  direction)

(phony-define-dictionary function-key
  :contributes-to unmodified-key
  (seq-map-indexed
   (lambda (utterance index)
     (cons (concat "function key " utterance)
           (intern (format "f%s" (1+ index)))))
   (string-split "one two three four five six seven eight nine ten eleven twelve")))

(phony-define-dictionary special-key
  :contributes-to unmodified-key
  '(("delete" . delete)
    ("junk" . backspace)
    ("void" . ? )
    ("page up" . prior)
    ("page down" . next)
    ("flop" . return)
    ("flee" . escape)
    ("insert key" . insert)
    ("home key" . home)
    ("end key" . end)
    ("tab" . tab)))

(phony-define-dictionary modifier-key
  '(("alter" . alt)
    ("super" . super)
    ("hyper" . hyper)
    ("shift" . shift)
    ("toll" . control)
    ("meta" . meta)))

(phony-defun modified-key ((+ (modifiers modifier-key)) (c unmodified-key))
  :interactive nil
  (event-convert-list (append modifiers (list c))))

(provide 'emacslisten-garage-keys)
;;; emacslisten-garage-keys.el ends here
