;; -*- lexical-binding: t; -*-

;; TODO: Fuse the classic modifiers with the corresponding scope test

(ert-deftest cursorfree--test-scope-sub ()
  "sub."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "kebab-case"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "case"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect (make-my/sub-scope-type)
                      :relative-to (cursorfree-make-target (cons 1 1))))
    :setup (lambda ()
             (emacs-lisp-mode)
             ;; The default span that the sub uses to find the
             ;; delimiter between subs tries to find a hatty token if
             ;; it is enabled.  This fails because hatty has not had
             ;; the chance to token eyes of the buffer yet.  Disabling
             ;; it makes the sub look at the current symbol instead.
             (hatty-mode -1)))))

(ert-deftest cursorfree--test-scope-line-chuck-relative ()
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "a\nb\nc\nd\n"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "a\nb\nd\n"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect (make-my/line-scope-type)
                      :relative-to (cursorfree-make-target (cons 5 5)))))))

(ert-deftest cursorfree--test-scope-line-chuck-last ()
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "a\nb\n\nc\nd\n"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "a\n\nc\nd\n"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect-absolute (make-my/line-scope-type)
                      :starting-with 'last))
    :from-same-buffer t)))

(defun cursorfree-scopes-test--make-word-scope-type ()
  (make-my/thing-scope-type :thing 'word))

(ert-deftest cursorfree--test-scope-word-collect-forward ()
  "Collect two words forward from target."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "one two three four five"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "one two five"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect (cursorfree-scopes-test--make-word-scope-type)
                      :relative-to (cursorfree-make-target (cons 9 14))
                      :length 2)))))

(ert-deftest cursorfree--test-scope-word-collect-backward ()
  "Collect two words backward from target."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "one two three four five"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "one four five"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect (cursorfree-scopes-test--make-word-scope-type)
                      :relative-to (cursorfree-make-target (cons 9 14))
                      :length -2)))))

(ert-deftest cursorfree--test-scope-word-collect-offset ()
  "Collect word with offset from target."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "one two three four five"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "one two three five"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect (cursorfree-scopes-test--make-word-scope-type)
                      :relative-to (cursorfree-make-target (cons 9 14))
                      :offset 1)))))

(ert-deftest cursorfree--test-scope-word-absolute-first ()
  "Collect absolute words starting from first."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "one two three four five"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "one four five"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect-absolute (cursorfree-scopes-test--make-word-scope-type)
                      :inside (cursorfree-make-target (cons 5 19))
                      :starting-with 'first
                      :length 2)))))

(ert-deftest cursorfree--test-scope-word-absolute-last ()
  "Collect absolute words starting from last."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "one two three four five"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "one two five"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect-absolute (cursorfree-scopes-test--make-word-scope-type)
                      :inside (cursorfree-make-target (cons 5 19))
                      :starting-with 'last
                      :length -2)))))

(ert-deftest cursorfree--test-scope-word-absolute-last-with-offset ()
  "Collect absolute words from last with negative offset."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "one two three four five"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "one two four five"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect-absolute (cursorfree-scopes-test--make-word-scope-type)
                      :inside (cursorfree-make-target (cons 5 19))
                      :starting-with 'last
                      :length 1
                      :offset -1)))))

(ert-deftest cursorfree--test-word-first-last-default ()
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "one two\nthree four five"
             :points '(16))
    :after (make-cursorfree--test-buffer-state
            :string "one two\nfour five"
            :points '(10))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect-absolute (cursorfree-scopes-test--make-word-scope-type)
                      :inside nil
                      :starting-with 'first
                      :length 1
                      :offset 0))
    :from-same-buffer t)))

(ert-deftest cursorfree--test-word-next-inbetween ()
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "12    78"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "12"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect (cursorfree-scopes-test--make-word-scope-type)
                      :relative-to (cursorfree-make-target (cons 5 5))
                      :length 1
                      :offset 1))
    :from-same-buffer t)))

(defun cursorfree-scopes-test--make-character-scope-type ()
  (make-my/thing-scope-type :thing 'char))

(ert-deftest cursorfree--test-scope-char-first ()
  "Pick the first character of a region."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "1234567"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "124567"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect-absolute (cursorfree-scopes-test--make-character-scope-type)
                      :inside (cursorfree-make-target (cons 3 6))
                      :starting-with 'first)))))

(ert-deftest cursorfree--test-scope-char-last ()
  "Pick the last character of a region."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "1234567"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "123467"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect-absolute (cursorfree-scopes-test--make-character-scope-type)
                      :inside (cursorfree-make-target (cons 3 6))
                      :starting-with 'last)))))

(ert-deftest cursorfree--test-scope-range ()
  "Range from first with offset to last with offset."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "1234567"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "127"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect-range (cursorfree-scopes-test--make-character-scope-type)
                      :inside (cursorfree-make-target (cons 1 8))
                      :starting-with 'first
                      :starting-offset 2
                      :ending-with 'last
                      :ending-offset -1)))))

(ert-deftest cursorfree--test-scope-range-inverted ()
  "Range with inverted start/end positions."
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "1234567"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "127"
            :points '(1))
    :command-form '(cursorfree-delete
                    (cursorfree-scopes--collect-range (cursorfree-scopes-test--make-character-scope-type)
                      :inside (cursorfree-make-target (cons 1 8))
                      :starting-with 'last
                      :starting-offset -1
                      :ending-with 'first
                      :ending-offset 2)))))

(ert-deftest cursorfree--test-multiple-thing-scope ()
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "a b c"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "  "
            :points '(1 2 3))
    :command-form '(cursorfree-change
                    (my/scope-current
                     (make-my/thing-scope-type :thing 'symbol)
                     :relative-to (cursorfree--make-parallel
                                   (cursorfree-make-target (cons 1 1))
                                   (cursorfree-make-target (cons 3 3))
                                   (cursorfree-make-target (cons 5 5))))))))

(ert-deftest cursorfree--test-multiple-thing-scope-next ()
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "a b c"
             :points '(1))
    :after (make-cursorfree--test-buffer-state
            :string "a  "
            :points '(3 4))
    :command-form '(cursorfree-change
                    (my/scope-next
                     (my/scope-current
                      (make-my/thing-scope-type :thing 'symbol)
                      :relative-to (cursorfree--make-parallel
                                    (cursorfree-make-target (cons 1 1))
                                    (cursorfree-make-target (cons 3 3))))
                     (make-my/thing-scope-type :thing 'symbol)
                     1)))))

(ert-deftest cursorfree--test-next-thing-scope-no-current ()
  (cursorfree--run-test
   (make-cursorfree--test-parameters
    :before (make-cursorfree--test-buffer-state
             :string "a  b"
             :points '(3))
    :after (make-cursorfree--test-buffer-state
            :string "a  "
            :points '(4))
    :command-form '(cursorfree-change
                    (my/scope-next
                     (my/scope-current
                      (make-my/thing-scope-type :thing 'symbol)
                      :relative-to (cursorfree-make-target (cons 3 3)))
                     (make-my/thing-scope-type :thing 'symbol)
                     1)))))

(provide 'emacslisten-garage-cursorfree-scopes-test)
;;; emacslisten-garage-cursorfree-scopes-test.el ends here
