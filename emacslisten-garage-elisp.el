;; -*- lexical-binding: t; -*-

(phony-defun elisp-evaluate ("evaluate" (? (target cursorfree-target)))
  :mode emacs-lisp-mode
  (setq target (or target (cursorfree-block)))
  (cursorfree-on-content-region target
    (lambda (region)
      (eval-region (car region) (cdr region) t)))
  (cursorfree-pulse target))

(phony-defun elisp-run-tests "test run"
  :mode emacs-lisp-mode
  (call-interactively #'ert))

(defun my/arglist (f)
  ;; If a docstring is present, its representation of the arg list is
  ;; sometimes more accurate than that given by help-function-arglist.
  ;; See e.g. for #'seq-map.  [2025-10-29]
  (if-let* ((use (car-safe (help-split-fundoc (documentation f) f)))
            (without-parentheses (substring use 1 (1- (length use)))))
      (thread-last
        without-parentheses
        string-split
        seq-rest
        (seq-map #'downcase)
        (seq-map #'intern))
    (byte-compile-arglist-vars
     (help-function-arglist f t))))

(defmacro my/make-elisp-template (f &optional region-last arguments)
  `(funcall
    ,(lambda ()
       (setq arguments
             (or arguments
                 (seq-take (my/arglist f)
                           (car (func-arity f)))))
       (let ((region-argument (if region-last
                                  (car-safe (last arguments))
                                (car-safe arguments))))
         ;; We build the template in reverse order.  On return,
         ;; we will reverse it to the correct order.
         (let ((template (list (symbol-name f) "(")))
           (seq-doseq (argument arguments)
             (push " " template)
             (if (eq argument region-argument)
                 (push `(r ,(downcase (symbol-name argument))) template)
               (push `(p ,(downcase (symbol-name argument))) template)))
           (push ")" template)
           (push 'q template)
           (nreverse template))))))

(phony-define-dictionary elisp-template
  :mode emacs-lisp-mode
  :contributes-to template
  (seq-mapcat
   (lambda (entry)
     (seq-map (lambda (key) (cons key (cdr entry)))
              (ensure-list (car entry))))
   `(,@(seq-map (lambda (entry)
                  (cons (car entry) `("(" ,(cdr entry) " ((" p ")" p ")\n" > (r "") ")" q)))
                '(("let" . "let")
                  ("let star" . "let*")
                  ("while let" . "while-let")
                  ("when let" . "when-let")
                  ("when let star" . "when-let*")
                  ("if let" . "if-let")
                  ("if let star" . "if-let*")
                  ("pee let" . "pcase-let")
                  ("pee let star" . "pcase-let*")
                  (("and let" "and let star") . "and-let*")))
     ("defun" . ("(defun " p " (" p ")" n> r ")"))
     (("defgeneric" "generic") . ("(cl-defgeneric " p " (" p ")" n> r ")"))
     (("defmethod" "method") . ("(cl-defmethod " p " (" p ")" n> r ")"))
     (("defmacro" "macro") . ("(defmacro " p " (" p ")" n> r ")"))
     ("deftest" . ("(ert-deftest " p " ()" n> r ")"))
     ("lambda" . ("(lambda (" p ") " (r "") ")" q))
     ("block" . ("(cl-block " (p "nil") n> (r "") ")" q))
     ("return" . ("(cl-return " (r "result") ")" q))
     ("return from" . ("(cl-return-from " (p "name") " " (p "result") ")" q))
     ("save excursion" . ("(save-excursion\n" > (r "") ")"))
     ("save window excursion" . ("(save-window-excursion\n" > (r "") ")"))
     ("with current buffer" . ("(with-current-buffer " p n> (r "") ")"))
     ("with selected window" . ("(with-selected-window " p n> (r "") ")"))
     ("car" . ,(my/make-elisp-template car))
     ("cadder" . ,(my/make-elisp-template cdr))
     ("car safe" . ,(my/make-elisp-template car-safe))
     ("cadder safe" . ,(my/make-elisp-template cdr-safe))
     ("caradder" . ,(my/make-elisp-template cadr))
     ("caradderadder" . ,(my/make-elisp-template caddr))
     ("map" . ,(my/make-elisp-template seq-map t))
     (("zip" "map en") . ,(my/make-elisp-template seq-mapn t))
     ("filter" . ,(my/make-elisp-template seq-filter t))
     (("fold" "reduce") . ("(seq-reduce " (p "function") " " (r "sequence") " " (p "initial-value") ")" q))
     (("member" "contains") . ,(my/make-elisp-template seq-contains-p))
     ("oref" . ,(my/make-elisp-template oref))
     (("flatmap" "mapcat") . ,(my/make-elisp-template seq-mapcat t))
     ("length" . ,(my/make-elisp-template seq-length t))
     ("count" . ,(my/make-elisp-template seq-count t))
     ("first" . ,(my/make-elisp-template seq-first))
     ("last" . ("(seq-first (seq-subseq " (r "sequence") " -1))" q))
     ("map get" . ,(my/make-elisp-template map-elt t))
     ("map put" . ,(my/make-elisp-template map-put t))
     ("go to char" . ,(my/make-elisp-template goto-char))
     ("go to marker" . ,(my/make-elisp-template my/goto-marker nil (marker)))
     ("nil" . ("nil"))
     ("true" . ("t"))
     ("interactive" . ("(interactive)"))
     ("declare" . ("(declare " p ")" q))
     ("point" . ,(my/make-elisp-template point))
     ("point min" . ,(my/make-elisp-template point-min))
     ("point max" . ,(my/make-elisp-template point-max))
     ("current buffer" . ,(my/make-elisp-template current-buffer))
     ("selected window" . ,(my/make-elisp-template selected-window))
     ("if" . ("(if " p n> (r "") n> q ")"))
     ("when" . ("(when " p n> (r "") ")"))
     ("unless" . ("(unless " p n> (r "") ")"))
     ("cond" . ("(cond" n> q ")"))
     ("cons" . ,(my/make-elisp-template cons))
     ("list" . ,(my/make-elisp-template list))
     ("set cu" . ,(my/make-elisp-template setq t (target source)))
     ("set cu local" . ,(my/make-elisp-template setq-local t (target source)))
     ("set eff" . ,(my/make-elisp-template setf t (target source)))
     ("set opt" . ,(my/make-elisp-template setopt t (target source)))
     ("oset" . ,(my/make-elisp-template oset t))
     ("default" . ("(setq " (p "argument" arg) " (or " (identity arg) " " (r "") "))" q))
     ("add hook" . ,(my/make-elisp-template add-hook t))
     ("e cu" . ,(my/make-elisp-template eq))
     ("equal" . ,(my/make-elisp-template equal))
     ("not" . ,(my/make-elisp-template not))
     ("and" . ,(my/make-elisp-template and nil (p q)))
     ("or" . ,(my/make-elisp-template or nil (p q)))
     ,@(seq-map (lambda (entry)
                  (cons (car entry) (eval `(my/make-elisp-template ,(cdr entry) nil (x y)))))
                '(("plus" . +)
                  ("minus" . -)
                  ("times" . *)
                  ("divide" . /)))
     ("one plus" . ,(my/make-elisp-template 1+))
     ("one minus" . ,(my/make-elisp-template 1-))
     ("push" . ,(my/make-elisp-template push))
     ("pop" . ,(my/make-elisp-template pop))
     ("funcall" . ,(my/make-elisp-template funcall))
     ("apply" . ,(my/make-elisp-template apply))
     (("for each" "do sec") . ("(seq-doseq (" p ")" n> (r "") ")" q))
     ("do times" . ("(dotimes (" p ")" n> (r "") ")" q))
     ("while" . ("(while (" p ")" n> (r "") ")" q))
     ("do list" . ("(dolist (" p ")" n> (r "") ")" q))
     (("defstruct" "struct") . ("(cl-defstruct (" p n> "(:constructor " p ")" n> "(:copier nil))" n> q ")"))
     ("alist get" . ,(my/make-elisp-template alist-get))
     ("cell" . ("(" (r "car") " . " (p "cdr") ")" q))
     ("defvar" . ,(my/make-elisp-template defvar t))
     ("defconst" . ,(my/make-elisp-template defconst t))
     ("defcustom" . ,(my/make-elisp-template defcustom t))
     ("defgroup" . ,(my/make-elisp-template defgroup t))
     ("format" . ("(format \"" p "\" " (r "") ")" q))
     ("error" . ("(error \"" p "\" " (r "") ")" q))
     ("user error" . ("(user-error \"" p "\" " (r "") ")" q))
     ("message" . ("(message \"" p "\" " (r "") ")" q))
     ("use package" . ("(use-package " p n> ":config" n> (r "") ")" n>))
     ("scope" . ((let ((package (when (buffer-file-name)
                                  (file-name-base (buffer-file-name)))))
                   (cond
                    ((equal package "init") "my/")
                    ((equal (buffer-name) "*scratch*") "my/")
                    ((equal package "test")
                     (concat
                      (file-name-nondirectory
                       (directory-file-name
                        (file-name-directory (buffer-file-name))))
                      "-"))
                    (t (concat package "-"))))))
     ("phony" . ("(phony-defun " p " " p n> r ")"))
     ("phony dictionary" . ("(phony-define-dictionary " p n> (r "") ")" q))
     ("phony open rule" . ("(phony-define-open-rule " p n> (r "") ")" q)))))

(phony-defun elisp-macro-expand "macro expand"
  :mode emacs-lisp-mode
  (call-interactively #'pp-macroexpand-last-sexp))

(phony-defun elisp-debug "debug"
  :mode emacs-lisp-mode
  (edebug-defun))

(provide 'emacslisten-garage-elisp)
;;; emacslisten-garage-elisp.el ends here
