;; -*- lexical-binding: t; -*-

(require 'cursorfree)
(require 'cursorfree-phony)

(phony-dictionary-put "link" 'cursorfree--simple-modifier
  (apply-partially #'cursorfree--expand-to-thing 'url))

(defun my/search-nlab (&optional query)
  (setq query (cursorfree-get
               (or query (read-string "Search on nlab: "))))
  (eww (format "https://ncatlab.org/nlab/search?query=%s" query)))

(defun my/add-word-to-vocabulary (&optional word)
  (setq word (cursorfree-get
              (or word (read-string "Add word to vocabulary: "))))
  (write-region (format "\"%s\"" word) nil my/extra-vocabulary-file t)
  (message "Added %S to additional words." word))

(phony-defun add-word-to-vocabulary ("add word" (? (target cursorfree-target)))
  (my/add-word-to-vocabulary target))

(defun my/get-buffer-file-name (buffer)
  "Get underlying filename for BUFFER."
  (with-current-buffer buffer
    (pcase major-mode
      ('eww-mode (plist-get eww-data :url))
      ('dired-mode (dired-current-directory))
      (_ (buffer-file-name buffer)))))

(defun my/file-name (target)
  (my/get-buffer-file-name (cursorfree-buffer target)))

(phony-dictionary-put
 "filename" 'cursorfree--simple-modifier
 (lambda (&optional target)
   (setq target (or target (cursorfree-this)))
   (my/file-name target)))

;; TODO implement more register forms
(cl-defgeneric my/to-register-form (content)
  content)
(cl-defmethod my/to-register-form ((content buffer))
  (cons 'buffer content))

(cl-defgeneric my/from-register-form (register-form)
  register-form)
(cl-defmethod my/from-register-form ((register-form cons))
  (cond
   ((eq (car register-form) 'buffer) (cdr register-form))
   (t (cl-call-next-method))))

(cl-defstruct my/register-target
  character)

(defun my/make-register-target (character)
  (make-my/register-target :character character))

(cl-defmethod cursorfree-put ((register my/register-target) content)
  (set-register (my/register-target-character register) (my/to-register-form content))
  (message "Put value %S in register ?%s"
           content (string (my/register-target-character register))))

(cl-defmethod cursorfree-get ((target my/register-target))
  (my/from-register-form (get-register (my/register-target-character target))))

(cl-defstruct my/buffer-selector)

(defun my/make-buffer-selector ()
  (make-my/buffer-selector))

(cl-defmethod cursorfree-get ((_ my/buffer-selector))
  (window-normalize-buffer (read-buffer "Which buffer? " nil t)))

(phony-dictionary-put "relative" 'cursorfree--simple-modifier
  (lambda (&optional target)
    (setq target (or target (cursorfree-this)))
    (file-relative-name (cursorfree-get target))))

(phony-dictionary-put "nondirectory" 'cursorfree--simple-modifier
  (lambda (&optional target)
    (setq target (or target (cursorfree-this)))
    (car (last (seq-remove #'string-empty-p
                           (file-name-split
                            (cursorfree-get target)))))))

(phony-defun register-component ("register" (character letter))
  :contributes-to cursorfree-primitive
  (my/make-register-target character))

(phony-defun variable-component ("variable" (word word))
  :contributes-to cursorfree-primitive
  (my/make-speech-variable word))

(phony-defun cursorfree-thread ("thread"
                                 (from cursorfree-target)
                                 (modifier cursorfree--destination-modifiers)
                                 (to cursorfree-target))
  (cursorfree-do-bring from to modifier)
  (cursorfree-jump-end to))

(phony-defun cursorfree-escort ("escort"
                                 (from cursorfree-target)
                                 (modifier cursorfree--destination-modifiers)
                                 (to cursorfree-target))
  (cursorfree-do-move from to modifier)
  (cursorfree-jump-end to))

(phony-defun function-call-wrapper ("call" (name-target cursorfree-target))
  :contributes-to cursorfree-wrapper
  (lambda (target)
    (cursorfree-on-content-region target
      (lambda (region)
        (save-excursion
          (goto-char (car region))
          (cursorfree-wrap ?\( target)
          (insert (cursorfree-get name-target) " "))))))

(phony-dictionary-put
 "teal deer"
 'cursorfree--simple-action-verb
 (lambda (target) (tldr (cursorfree-get target))))

(require 's)

(phony-defun format-target ("format" (formatter formatter) (target cursorfree-target))
  (cursorfree--sweep target
    (cursorfree-put
     target (funcall formatter (cursorfree-get target)))))

(phony-dictionary-put
 "git clone"
 'cursorfree--simple-action-verb
 (lambda (target)
   (magit-clone-regular (cursorfree-get target)
                        "."
                        nil)))

(phony-dictionary-put
 "count words"
 'cursorfree--simple-action-verb
 (lambda (target)
   (cursorfree-on-content-region target
     (lambda (region)
       (message "%S words" (count-words (car region) (cdr region)))))
   (cursorfree-pulse target)))

(phony-defun query-replace-action ("query replace" (? (from cursorfree-target)))
  (setq from (if from (cursorfree-get from) (read-string "Query replace: ")))
  (query-replace from (read-string (format "Query replace %s with: " from))))

(phony-defun directory-hunt ("directory hunt" (? (from cursorfree-target)))
  (let ((string
         (if from
             (cursorfree-get from)
           (read-string "Search for in directory: "))))
    (grep-compute-defaults)
    (rgrep (regexp-quote string) "*" default-directory)))

(phony-defun project-hunt ("project hunt" (? (from cursorfree-target)))
  (interactive (list (read-string "Search for in project: ")))
  (let ((string
         (if from
             (cursorfree-get from)
           (read-string "Search for in project: "))))
    (project-find-regexp (regexp-quote string))))

(phony-defun project-replace-action ("project replace" (? (from cursorfree-target)))
  (setq from (if from (cursorfree-get from) (read-string "Query replace in project: ")))
  (let ((to (read-string (format "Replace %s with: " from) from)))
    (project-query-replace-regexp from to)))

(phony-defun my/cursorfree-bindings-browse ("browser" (? (target cursorfree-target)))
  (if target
      (eww (cursorfree-get target))
    (call-interactively #'eww)))

(cl-defstruct cursorfree-bindings--bookmark
  name)

(cl-defmethod cursorfree-bring ((bookmark cursorfree-bindings--bookmark) target)
  (if-let ((window (cursorfree-window target)))
      (with-selected-window window
        (bookmark-jump (cursorfree-bindings--bookmark-name bookmark)))
    (user-error "No window associated with %S" target)))

(cl-defmethod cursorfree-jump ((bookmark cursorfree-bindings--bookmark))
  (cursorfree-bring bookmark (selected-window)))

(phony-define-dictionary bookmark nil)

(defun my/load-bookmark-spoken-forms ()
  (phony-set-dictionary-alist
   'bookmark
   (seq-keep
    (lambda (bookmark)
      (when-let* ((written-form (car bookmark))
                  (spoken-form (alist-get 'cursorfree--spoken-form (cdr bookmark))))
        (cons spoken-form written-form)))
    bookmark-alist)))

(with-eval-after-load 'bookmark
  (my/load-bookmark-spoken-forms))

(define-advice bookmark-load (:after (&rest r))
  (my/load-bookmark-spoken-forms))

(phony-defun get-bookmark ("bookmark" (name bookmark))
  :contributes-to cursorfree-primitive
  (make-cursorfree-bindings--bookmark :name name))

(phony-defun bookmark-target "bookmark"
  (let ((written-form (read-string "Written form for bookmark: " (buffer-name)))
        (spoken-form (read-string "Spoken form for bookmark: ")))
    (bookmark-set written-form)
    (bookmark-prop-set written-form 'cursorfree--spoken-form spoken-form)
    (phony-dictionary-put spoken-form 'bookmark written-form)))

(cl-defstruct my/path-target
  path)

(cl-defgeneric my/cursorfree-path (target)
  (with-current-buffer (cursorfree-buffer target)
    (make-my/path-target :path default-directory)))

(cl-defmethod my/cursorfree-path ((target my/path-target))
  target)

(phony-defun directory "directory"
  :contributes-to cursorfree-primitive
  (make-my/path-target :path "."))

(phony-dictionary-put "filepath" 'cursorfree--simple-modifier
  (lambda (&optional target)
    (my/cursorfree-path (or target (cursorfree-this)))))

(cl-defmethod cursorfree-get ((target my/path-target))
  (find-file-noselect (oref target path)))

(cl-defmethod cursorfree-jump ((target my/path-target))
  (find-file (oref target path)))

(cl-defstruct (my/point-target
               (:include cursorfree--this-target)))

(defun my/make-point ()
  (cursorfree-make-target
   (cons (point) (point))
   :deletion-region (cons (point) (point))
   :constructor #'make-my/point-target))

(phony-defun make-point "point"
  :contributes-to cursorfree-primitive
  (my/make-point))

(cl-defmethod cursorfree-bring ((source my/point-target)
                                (target cursorfree-region))
  (cursorfree-jump target))

(cl-defmethod cursorfree-bring-before ((source my/point-target)
                                       (target cursorfree-region))
  (cursorfree-jump-beginning target))

(cl-defmethod cursorfree-bring-after ((source my/point-target)
                                      (target cursorfree-region))
  (cursorfree-jump-end target))

(phony-defun build-project ("build" (? (target cursorfree-target)))
  (setq target (or target (current-buffer)))
  (if (or (windowp target) (bufferp target))
      (with-current-buffer (cursorfree-buffer target)
        (pcase major-mode
          ('LaTeX-mode (TeX-command-master))
          (_ (project-compile))))
    (let ((default-directory (my/path-target-path
                              (my/cursorfree-path target))))
      (save-current-buffer
        (set-buffer (find-file-noselect (my/path-target-path (my/cursorfree-path target))))
        (project-compile)))))

(defun my/cursorfree-slice (from to)
  ;; TODO: Allow slicing from bottom up to invert target order
  (cursorfree-on-content-region from
    (lambda (region)
      (save-excursion
        (let (column-start column-end last-line regions)
          (goto-char (car region))
          (setq column-start (current-column))
          (goto-char (cdr (cursorfree-content-region to)))
          (setq column-end (current-column))
          (setq last-line (line-number-at-pos))
          (goto-char (car region))
          (while (< (line-number-at-pos) last-line)
            (push (cons (progn (move-to-column column-start) (point))
                        (progn (move-to-column column-end) (point)))
                  regions)
            (forward-line))
          (push (cons (progn (move-to-column column-start) (point))
                      (progn (move-to-column column-end) (point)))
                regions)
          (cursorfree--normalize-target
           (seq-map #'cursorfree-make-target (nreverse regions))))))))

(phony-defun cursorfree--infix-element-slice "slice"
  :contributes-to cursorfree--infix-element
  '((infix my/cursorfree-slice)))

(phony-dictionary-put "argument" 'cursorfree--simple-modifier
  (lambda (&optional target)
    (setq target (or target (cursorfree-this)))
    (cursorfree-on-content-region target
      (lambda (region)
        (save-excursion
          (goto-char (car region))
          (let (start
                end
                deletion-start
                deletion-end
                expanded-deletion-start)
            (skip-chars-backward "^({[,")
            (setq start (point))
            (setq deletion-start
                  (if (looking-back ",")
                      (progn
                        (setq expanded-deletion-start t)
                        (1- (point)))
                    (point)))
            (skip-chars-forward "^)}],")
            (setq end (point))
            (setq deletion-end
                  (if (and (not expanded-deletion-start)
                           (looking-at ","))
                      (1+ (point))
                    (point)))
            (cursorfree-make-target
             (cons start end)
             :deletion-region
             (cursorfree--guess-deletion-region
              (cons deletion-start deletion-end))
             :post-insertion-string ", "
             :pre-insertion-string ", ")))))))

(defun my/scope-next-target (target)
  (cursorfree--sweep target
    (my/scope-next target (map-elt (oref target properties) :scope-type) 1)))

(phony-defun transpose-scope ("transpose" (target cursorfree-target))
  (cursorfree-swap
   target
   (my/scope-next-target target)))

(phony-defun diff-buffers ("diff"
                           (first cursorfree-target)
                           "and"
                           (second cursorfree-target))
  (diff-buffers (cursorfree-buffer first) (cursorfree-buffer second)))

(phony-defun increment-number ("increment" (target cursorfree-target))
  (cursorfree--sweep target
    (when-let* ((string (cursorfree-get target))
                (number (string-to-number string)))
      (cursorfree-bring (number-to-string (1+ number))
                        target)))
  (setq cursorfree--target-that target))

(phony-defun decrement-number ("decrement" (target cursorfree-target))
  (cursorfree--sweep target
    (when-let* ((string (cursorfree-get target))
                (number (string-to-number string)))
      (cursorfree-bring (number-to-string (1- number))
                        target)))
  (setq cursorfree--target-that target))

(phony-defun alt-increment-number ("alt increment" (target cursorfree-target))
  (let ((counter 0))
    (cursorfree--sweep target
      (when-let* ((string (cursorfree-get target))
                  (number (string-to-number string)))
        (cursorfree-bring (number-to-string (+ number counter))
                          target)
        (cl-incf counter))))
  (setq cursorfree--target-that target))

(phony-dictionary-put "just" 'cursorfree--simple-modifier
                      (lambda (target)
                        (cursorfree--sweep target
                          (let ((content-region (cursorfree-content-region target)))
                            (cursorfree-make-target
                             content-region
                             :deletion-region content-region
                             :pre-insertion-string ""
                             :post-insertion-string "")))))

(defun my/align-regions (regions)
  (let* ((columns (mapcar (lambda (region)
                            (save-excursion
                              (goto-char (car region))
                              (current-column)))
                          regions))
         (minimum-column (apply #'min columns))
         (leftmost (mapcar (lambda (region)
                             (save-excursion
                               (goto-char (car region))
                               (skip-chars-backward " \t")
                               ;; Keep one space of padding if
                               ;; possible, unless we are at the
                               ;; beginning of the line.
                               (when (and (not (bolp)) (eq (char-after) ?\s))
                                 (forward-char))
                               (current-column)))
                           regions))
         (column (apply #'max minimum-column leftmost)))
    (dolist (region (seq-sort (lambda (x y) (< (car x) (car y))) regions))
      (save-excursion
        (goto-char (car region))
        (let ((diff (- column (current-column))))
          (cond
           ((> diff 0) (insert (make-string diff ?\s)))
           ((< diff 0) (delete-region (+ (point) diff) (point)))))))))

(phony-defun align-target ("align" cursorfree-target)
  (my/align-regions
   (seq-map #'cursorfree-content-region cursorfree-target)))

(cl-defmethod cursorfree-get ((x number))
  (number-to-string x))

(phony-defun my/print ("print" cursorfree-target)
  (let ((file (make-temp-file "document-" nil ".pdf")))
    (url-copy-file (cursorfree-get cursorfree-target) file t)
    (call-process "lp" nil nil nil file)
    (message "Sent document to printer")))

(defun my/location (target)
  (save-window-excursion
    (save-excursion
      (cursorfree-jump target)
      (format "%s:%s"
              (my/get-buffer-file-name (current-buffer))
              (line-number-at-pos)))))

(phony-defun my/location "location"
  :contributes-to cursorfree-modifier
  (lambda (&optional target)
    (setq target (or target (cursorfree-this)))
    (my/location target)))

(phony-defun my/raise-expression ("raiser" cursorfree-target)
  (cursorfree-bring
   cursorfree-target
   (cursorfree-outside cursorfree-target)))

(phony-defun my/highlight-word ("highlight" cursorfree-target)
  (save-excursion
    (when (search-forward (cursorfree-get cursorfree-target) nil t)
      (pulse-momentary-highlight-region (match-beginning 0) (match-end 0)))))

(provide 'emacslisten-garage-cursorfree-bindings)
;;; emacslisten-garage-cursorfree-bindings.el ends here
