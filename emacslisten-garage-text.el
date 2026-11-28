;; -*- lexical-binding: t; -*-

(require 'filenotify)

(phony-define-open-rule my/word
  :alternatives (phony-stdlib-word)
  :provides word)

(defvar my/extra-vocabulary-file
  (locate-user-emacs-file "lisp/additional-words.eld"))

(defun my/read-extra-vocabulary ()
  (condition-case _
      (with-temp-buffer
        (insert "(\n")
        (insert-file-contents my/extra-vocabulary-file)
        (goto-char (point-max))
        (insert "\n)")
        (goto-char (point-min))
        (seq-map (lambda (entry)
                   (if (stringp entry) (cons entry entry) entry))
                 (read (current-buffer))))
    (error '())))

(phony-define-dictionary extra-vocabulary
  (my/read-extra-vocabulary))

(file-notify-add-watch
 my/extra-vocabulary-file
 '(change)
 (lambda (event)
   (when (eq (nth 1 event) 'changed)
     (phony-set-dictionary-alist
      'extra-vocabulary
      (my/read-extra-vocabulary)))))

(defvar my/word-replacement-file
  (locate-user-emacs-file "lisp/words-to-replace.eld"))

(defun my/read-word-replacements ()
  (condition-case _
      (with-temp-buffer
        (insert "(\n")
        (insert-file-contents my/word-replacement-file)
        (goto-char (point-max))
        (insert "\n)")
        (goto-char (point-min))
        (read (current-buffer)))
    (error '())))

(defvar my/word-replacements
  (my/read-word-replacements))

(file-notify-add-watch
 my/word-replacement-file
 '(change)
 (lambda (event)
   (when (eq (nth 1 event) 'changed)
     (setf my/word-replacements
           (my/read-word-replacements)))))

(phony-defun vocabulary-word ((word extra-vocabulary))
  :contributes-to my/word
  word)

(phony-define-open-rule text-component
  :alternatives (vocabulary-word))

(cl-defstruct (my/text-component
               (:constructor my/make-text-component
                             (text pre-insertion post-insertion sentence-introducer-p)))
  text pre-insertion post-insertion sentence-introducer-p)

(phony-define-dictionary my/punctuation
  :contributes-to text-component
  `(("spamma" . ,(my/make-text-component "," "" " " nil))
    ("question" . ,(my/make-text-component "?" "" "  " t))
    ("bang" . ,(my/make-text-component "!" "" "  " t))
    ("dotter" . ,(my/make-text-component "." "" "  " t))
    ("stack" . ,(my/make-text-component ":" "" " " t))
    ("flop" . ,(my/make-text-component "\n" "" "" t))))

(defun my/text-component-get (component)
  (if (stringp component)
      component
    (my/text-component-text component)))

(defun my/text-component-joiner (previous next)
  (cond
   ((my/text-component-p previous)
    (my/text-component-post-insertion previous))
   ((my/text-component-p next)
    (my/text-component-pre-insertion next))
   (t " ")))

(phony-defun my/text-leading-phrase
    ((initial-phrase phony-stdlib-phrase)
     (* (words text-component)
        (? (rest-phrases phony-stdlib-phrase))))
  :interactive nil
  (cons initial-phrase
        (seq-filter #'identity (cl-mapcan #'list words rest-phrases))))

(phony-defun my/text-leading-word
    ((+ (words text-component)
        (? (rest-phrases phony-stdlib-phrase))))
  :interactive nil
  (seq-filter #'identity (cl-mapcan #'list words rest-phrases)))

(phony-define-open-rule my/text-component-sequence
  "A sequence of text components."
  ;; The reason we jump through these hoops is to reduce ambiguity for
  ;; runs of words that make up phrases.  The naive implementation
  ;; causes ambiguity in where to break a sense, e.g. [like this]
  ;; [here] or [like] [this here].
  :alternatives (my/text-leading-word my/text-leading-phrase))

(phony-defun text ((words my/text-component-sequence))
  :interactive nil
  (cl-flet ((upcase-first-char (string)
              (concat (upcase (seq-subseq string 0 1)) (seq-rest string))))
    (my/phrase-replace
     (let* ((previous (pop words))
            (interspersed (list (my/text-component-get previous))))
       (while words
         (push (my/text-component-joiner previous (car words)) interspersed)
         (push (if (and (my/text-component-p previous)
                        (my/text-component-sentence-introducer-p previous))
                   (upcase-first-char (my/text-component-get (car words)))
                 (my/text-component-get (car words)))
               interspersed)
         (setq previous (pop words)))
       (string-join (reverse interspersed)))
     my/word-replacements)))

(phony-defun my/cursorfree-primitive-text-component ("graft" (target cursorfree-primitive))
  :contributes-to text-component
  (cursorfree-get target))

(phony-defun my/cursorfree-target-text-component ("longgraft" (target cursorfree-target))
  :contributes-to text-component
  (cursorfree-get target))

(phony-define-open-rule my/cursorfree-text-component-target
  :alternatives (cursorfree--simple-modifier))

(phony-define-dictionary formatter
  `(("kebab" . s-dashed-words)
    ("snake" . s-snake-case)
    ("camel" . s-lower-camel-case)
    ("hammer" . s-upper-camel-case)
    ("upcase" . upcase)
    ("downcase" . downcase)
    ("smash" . ,(lambda (text)
                  (apply #'string (seq-filter (lambda (c) (/= c ? )) text))))
    ("titlecase" . capitalize)
    ("doted" . ,(lambda (text)
                  (string-replace " " "." text)))
    ("slasher" . ,(lambda (text)
                    (string-replace " " "/" text)))))

(phony-defun format-modifier ((formatter formatter))
  :contributes-to (cursorfree-modifier)
  (lambda (target)
    (funcall formatter (cursorfree-get target))))

(defvar-local my/last-typed-position nil)

(defun my/set-last-typed-position (position)
  (when my/last-typed-position
    (delete-overlay my/last-typed-position))
  (with-silent-modifications
    (setq my/last-typed-position (make-overlay position position nil t t)))
  (overlay-put my/last-typed-position 'after-string (propertize (string ?\N{ZERO WIDTH SPACE})
                                                                'face '(:background "green"))))

(defun my/set-last-typed-position-to-point ()
  (my/set-last-typed-position (point)))

(add-hook 'post-self-insert-hook #'my/set-last-typed-position-to-point)

(defun my/get-last-typed-position ()
  (overlay-start my/last-typed-position))

(phony-defun last-typed-position "loost"
  :contributes-to cursorfree-primitive
  (cursorfree-make-target (cons (my/get-last-typed-position) (my/get-last-typed-position))))

(defun my/insert-as-typed (string)
  (cond
   ((eq major-mode 'exwm-mode)
    (my/exwm-paste string))
   (isearch-mode
    (isearch-yank-string string))
   ((eq major-mode 'vterm-mode)
    (vterm-insert string))
   (t
    (cursorfree-bring-here string)
    (my/set-last-typed-position (point))))
  (when (fboundp #'dtk-speak)
    (dtk-speak string)))

(phony-defun insert-word ("word" (word word))
  (my/insert-as-typed
   (my/phrase-replace word my/word-replacements)))

(add-to-list 'my/isearch-passthrough-functions #'insert-word)

(phony-defun insert-text ((formatter formatter) (text text))
  :anchor-end t
  (my/insert-as-typed (funcall formatter text)))

(cl-defgeneric my/format-identifier (text)
  "Format TEXT to an identifier according to current major mode."
  (s-dashed-words text))

(add-to-list 'my/isearch-passthrough-functions #'insert-text)

(phony-defun insert-identifier ("denty" text)
  :anchor-end t
  (my/insert-as-typed (my/format-identifier text)))

(add-to-list 'my/isearch-passthrough-functions #'insert-identifier)

(phony-defun prose ((text text))
  :interactive nil
  text)

(phony-defun insert-sentence-noninitial ("speak" (text text))
  :anchor-end t
  (when (and
         (not (memq major-mode '(exwm-mode)))
         (not isearch-mode)
         (derived-mode-p 'text-mode)
         (save-excursion
           (when (use-region-p)
             (goto-char (region-beginning)))
           (and (looking-back (rx (or alphanumeric
                                      (syntax punctuation)
                                      (syntax close-parenthesis)))))))
    (my/insert-as-typed (if (eq (char-before) ?\.) "  " " ")))
  (my/insert-as-typed text))

(add-to-list 'my/isearch-passthrough-functions #'insert-sentence-noninitial)

(defun my/insert-sentence-initial (text)
  (setq text (concat (upcase (seq-subseq text 0 1))
                     (seq-subseq text 1)))
  (when (and
         (not (memq major-mode '(exwm-mode)))
         (not isearch-mode)
         (derived-mode-p 'text-mode))
    (my/insert-as-typed
     (save-excursion
       (when (use-region-p)
         (goto-char (region-beginning)))
       (cond
        ((looking-back (rx (or alphanumeric
                               (syntax close-parenthesis))))
         ".  ")
        ((looking-back (rx (syntax punctuation))) "  ")
        (t "")))))
  (my/insert-as-typed text))

(phony-defun insert-sentence-initial-over ("meaning" (text text) "over")
  (my/insert-sentence-initial text))

(phony-defun insert-sentence-initial-anchored ("meaning" (text text))
  :anchor-end t
  (my/insert-sentence-initial text))

(add-to-list 'my/isearch-passthrough-functions #'insert-sentence-initial-over)
(add-to-list 'my/isearch-passthrough-functions #'insert-sentence-initial-anchored)

(defun my/phrase-replace (text replacements)
  "Translate TEXT by applying the replacements of REPLACEMENT.

REPLACEMENT is an alist from a matching string to what it should be
replaced with.

Replacements can only match on full words.

Ambiguities are resolved by prioritizing replacements earlier in TEXT,
and otherwise the longest matching replacement is selected."
  ;; We sort the replacement in reverse lexicographical order
  ;; (according to key), so that prefix alternatives always occur
  ;; after and get lower priority.
  (let ((replacements (sort replacements :key #'car :reverse t)))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (/= (point) (point-max))
        (skip-chars-forward "[:space:]\n")
        (cl-block nil
          (seq-doseq (replacement replacements)
            (when (looking-at (rx (literal (car replacement)) word-end))
              (replace-match (cdr replacement))
              (cl-return)))
          (skip-chars-forward "^[:space:]\n")))
      (buffer-string))))

(ert-deftest my/test-replacement ()
  (let ((replacement '(("this" . "foo")
                       ("that" . "bar")
                       ("this is" . "stopping early")
                       ("this is a test" . "it worked!"))))
    ;; Tests taken from talon-knausj (nowadays "talon community")
    (should (equal (my/phrase-replace "gnork" replacement)
                   "gnork"))
    (should (equal (my/phrase-replace "this" replacement)
                   "foo"))
    (should (equal (my/phrase-replace "this that this" replacement)
                   "foo bar foo"))
    (should (equal (my/phrase-replace "this is a test" replacement)
                   "it worked!"))
    (should (equal (my/phrase-replace "well this is a test really" replacement)
                   "well it worked! really"))
    (should (equal (my/phrase-replace "try this is too" replacement)
                   "try stopping early too"))
    (should (equal (my/phrase-replace "this is a tricky one" replacement)
                   "stopping early a tricky one"))
    ;; End of talon tests
    (should (equal (my/phrase-replace "thisp" replacement)
                   "thisp"))))

(phony-define-dictionary special-string
  '(("smiley nose happy" . ":^)")
    ("smiley nose wink" . ";^)")
    ("spamma" . ", ")
    ("arrow" . "->")
    ("dub arrow" . "=>")))

(phony-defun insert-special-string (special-string)
  (my/insert-as-typed special-string))

(phony-defun insert-parenthes "args"
  (my/insert-as-typed "()")
  (my/emulate-events (list 'left)))

(provide 'emacslisten-garage-text)
;;; emacslisten-garage-text.el ends here
