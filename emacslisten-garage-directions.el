;; -*- lexical-binding: t; -*-

(phony-define-dictionary spatial-direction
  '(("up" . up)
    ("down" . down)
    ("left" . left)
    ("right" . right)))

(phony-defun direction (spatial-direction)
  :interactive nil
  ;; TODO: Remove me
  spatial-direction)

(cl-defstruct (my/sequential-position
               (:constructor my/make-sequential-position)
               (:copier nil))
  direction inclusive)

(phony-define-dictionary sequential-direction-inclusive
  `(("front" .
     ,(my/make-sequential-position :direction 'forward
                                   :inclusive t))
    ("back" .
     ,(my/make-sequential-position :direction 'backward
                                   :inclusive t))))

(phony-define-dictionary sequential-direction-exclusive
  `(("next" .
     ,(my/make-sequential-position :direction 'forward
                                   :inclusive nil))
    ("preve" .
     ,(my/make-sequential-position :direction 'backward
                                   :inclusive nil))
    ("previous" .
     ,(my/make-sequential-position :direction 'backward
                                   :inclusive nil))))

(phony-define-open-rule sequential-direction
  :alternatives (sequential-direction-inclusive
                 sequential-direction-exclusive))

(provide 'emacslisten-garage-directions)
;;; emacslisten-garage-directions.el ends here
