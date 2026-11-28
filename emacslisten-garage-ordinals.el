;; -*- lexical-binding: t; -*-

(phony-define-dictionary ordinal-small
  '(("zeroth" . 0)
    ("first" . 1)
    ("second" . 2)
    ("twain" . 2) ;; "second" is annoying to say.
    ("third" . 3)
    ("fourth" . 4)
    ("fifth" . 5)
    ("sixth" . 6)
    ("sixt" . 6) ;; "sixth" is difficult for me to pronounce
    ("seventh" . 7)
    ("eighth" . 8)
    ("ninth" . 9)
    ("tenth" . 10)
    ("eleventh" . 11)
    ("twelfth" . 12)
    ("thirteenth" . 13)
    ("fourteenth" . 14)
    ("fifteenth" . 15)
    ("sixteenth" . 16)
    ("seventeenth" . 17)
    ("eighteenth" . 18)
    ("nineteenth" . 19)
    ("twentieth" . 20)))

(phony-define-dictionary natural-language-ordinal
  (append (phony-dictionary-alist 'ordinal-small)
          (seq-map-indexed (lambda (word n) (cons word (* 10 (+ n 3))))
                           (string-split "thirtieth fortieth fiftieth sixtieth seventieth eightieth ninetieth"))
          (let ((rest '())
                (ordinal-tens (seq-map-indexed (lambda (word n) (cons word (* 10 (+ n 2))))
                                               (string-split "twenty thirty forty fifty sixty seventy eighty ninety"))))
            (seq-doseq (ordinal-ten ordinal-tens)
              (seq-doseq (ordinal-one (take 9 (drop 1 (phony-dictionary-alist 'ordinal-small))))
                (push (cons (concat (car ordinal-ten) " " (car ordinal-one))
                            (+ (cdr ordinal-ten) (cdr ordinal-one)))
                      rest)))
            (nreverse rest))))

(phony-defun more-explicit-ordinal ("ordinal" (n number))
  :interactive nil
  n)

(phony-define-open-rule ordinal
  :alternatives (natural-language-ordinal more-explicit-ordinal))

(provide 'emacslisten-garage-ordinals)
;;; emacslisten-garage-ordinals.el ends here
