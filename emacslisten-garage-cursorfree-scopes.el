;; -*- lexical-binding: t; -*-

(require 'cursorfree)
(require 'phony)

(defvar my/default-target-amalgamator #'cursorfree--targets-hull)

(phony-define-dictionary every-modifier
  '(("every" . t)))

(phony-defun this-scope ((scope-type scope-type-singular))
  :contributes-to cursorfree-modifier
  (lambda (&optional relative-to)
    (cursorfree-scopes--collect scope-type
      :relative-to (or relative-to (cursorfree-this)))))

(phony-define-dictionary direction-multiplier
  '(("next" . 1)
    ("preve" . -1)
    ("previous" . -1)))

(phony-defun relative-scope-singular ((? (index ordinal))
                                      (direction direction-multiplier)
                                      (scope-type scope-type-singular))
  :contributes-to cursorfree-modifier
  (setq index (or index 1))
  (lambda (&optional relative-to)
    (cursorfree-scopes--collect scope-type
      :relative-to (or relative-to (cursorfree-this))
      :offset (* index direction))))

(phony-defun relative-scope-count ((? every-modifier)
                                   (length number)
                                   (? (direction sequential-direction))
                                   (scope-type scope-type-plural))
  :contributes-to cursorfree-modifier
  (setq direction (or direction
                      (my/make-sequential-position :direction 'forward
                                                   :inclusive t)))
  (let* ((directionality (my/sequential-position-direction direction))
         (numeric-direction (pcase directionality ('forward 1) ('backward -1)))
         (inclusive (my/sequential-position-inclusive direction)))
    (lambda (&optional relative-to)
      (let ((my/default-target-amalgamator
             (if every-modifier #'cursorfree--make-parallel my/default-target-amalgamator)))
        (cursorfree-scopes--collect scope-type
          :relative-to (or relative-to (cursorfree-this))
          :length (* numeric-direction length)
          :offset (if inclusive 0 numeric-direction))))))

(cl-defstruct (cursorfree-scopes--bi-absolute-ordinal
               (:constructor cursorfree-scopes--make-bi-absolute-ordinal))
  (position 0 :type natnum)
  (starting-from 'first :type (choice 'first 'last)))

(phony-defun absolute-scope-ordinal ((position ordinal))
  :interactive nil
  (cursorfree-scopes--make-bi-absolute-ordinal
   :position (1- position)
   :starting-from 'first))

(phony-defun co-absolute-scope-ordinal ((? (position ordinal)) "last")
  :interactive nil
  (setq position (or position 1))
  (cursorfree-scopes--make-bi-absolute-ordinal
   :position (- (1- position))
   :starting-from 'last))

(phony-define-open-rule bi-absolute-scope-ordinal
  :alternatives (absolute-scope-ordinal co-absolute-scope-ordinal))

(phony-defun bi-absolute-scope-singular ((position bi-absolute-scope-ordinal)
                                          (scope-type scope-type-singular))
  :contributes-to cursorfree-modifier
  (lambda (&optional inside)
    (cursorfree-scopes--collect-absolute scope-type
      :inside inside
      :offset (cursorfree-scopes--bi-absolute-ordinal-position position)
      :starting-with (cursorfree-scopes--bi-absolute-ordinal-starting-from position))))

(phony-defun range-scope ((? every-modifier)
                          (first bi-absolute-scope-ordinal)
                          "past"
                          (last bi-absolute-scope-ordinal)
                          (scope-type scope-type-singular))
  :contributes-to cursorfree-modifier
  (lambda (&optional inside)
    (let ((my/default-target-amalgamator
           (if every-modifier #'cursorfree--make-parallel my/default-target-amalgamator)))
      (cursorfree-scopes--collect-range scope-type
        :inside inside
        :starting-with (cursorfree-scopes--bi-absolute-ordinal-starting-from first)
        :starting-offset (cursorfree-scopes--bi-absolute-ordinal-position first)
        :ending-with (cursorfree-scopes--bi-absolute-ordinal-starting-from last)
        :ending-offset (cursorfree-scopes--bi-absolute-ordinal-position last)))))

(phony-defun every-scope ("every" (scope-type scope-type-singular))
  :contributes-to cursorfree-modifier
  (lambda (&optional inside)
    (let ((my/default-target-amalgamator #'cursorfree--make-parallel))
      (cursorfree-scopes--collect-range scope-type
        :inside inside
        :starting-with 'first
        :starting-offset 0
        :ending-with 'last
        :ending-offset 0))))

(phony-define-dictionary first-last-words
  '(("first" . 1)
    ("last" . -1)))

(phony-defun extreme-scope-plural ((? every-modifier)
                                    (direction first-last-words)
                                    (length number)
                                    (scope-type scope-type-plural))
  :contributes-to cursorfree-modifier
  (lambda (&optional inside)
    (let ((my/default-target-amalgamator
           (if every-modifier #'cursorfree--make-parallel my/default-target-amalgamator)))
      (cursorfree-scopes--collect-absolute scope-type
        :inside inside
        :length (* direction length)
        :starting-with (if (= direction 1) 'first 'last)))))

(cl-defgeneric my/scope-current (scope-type &key relative-to))

(cl-defgeneric my/scope-next (scope scope-type n))

(cl-defgeneric my/scope-first (scope-type &key inside)
  "Get the first scope of SCOPE-TYPE in target INSIDE.
INSIDE may be nil, in which case some default target should be used.

The following expression must be guaranteed to eventually terminate:

  (let ((scope-type ...)
        (inside ...)
        (current (my/scope-first scope-type :inside inside))
        (last (my/scope-last scope-type :inside inside)))
    (while (not (equal current last))
      (setq current (my/scope-next current scope-type 1))))

Likewise, iterating backwards from the last scope backwards must
eventually reach the first scope.")

(cl-defgeneric my/scope-last (scope-type &key inside)
  "Get the last scope of SCOPE-TYPE in target INSIDE.
INSIDE may be nil, in which case some default target should be used.

The following expression must be guaranteed to eventually terminate:

  (let ((scope-type ...)
        (inside ...)
        (current (my/scope-first scope-type :inside inside))
        (last (my/scope-last scope-type :inside inside)))
    (while (not (equal current last))
      (setq current (my/scope-next current scope-type 1))))

Likewise, iterating backwards from the last scope backwards must
eventually reach the first scope.")

(cl-defgeneric my/scope-amalgamate-multiple (targets _scope-type)
  (if (length= targets 1)
      (car targets)
    (apply my/default-target-amalgamator targets)))

(cl-defgeneric my/scope-make-target (scope _scope-type)
  scope)

(cl-defun cursorfree-scopes--collect (scope-type
                                      &key
                                      relative-to
                                      (length 1)
                                      (offset 0)
                                      current-scope)
  (declare (indent defun))
  (cursorfree--sweep relative-to
    (let* ((current-scope (or current-scope (my/scope-current scope-type :relative-to relative-to)))
           collected-targets)
      (setq current-scope (my/scope-next current-scope scope-type offset))
      (push (my/scope-make-target current-scope scope-type) collected-targets)
      (dotimes (_ (1- (abs length)))
        (setq current-scope (my/scope-next current-scope scope-type (cl-signum length)))
        (push (my/scope-make-target current-scope scope-type) collected-targets))
      (my/scope-amalgamate-multiple (nreverse collected-targets) scope-type))))

(cl-defun cursorfree-scopes--collect-absolute (scope-type
                                               &key
                                               inside
                                               (length 1)
                                               (offset 0)
                                               starting-with)
  (declare (indent defun))
  (cursorfree--sweep inside
    (cursorfree-scopes--collect scope-type
      :current-scope (pcase starting-with
                       ('first (my/scope-first scope-type :inside inside))
                       ('last (my/scope-last scope-type :inside inside))
                       (_ (error "Not one of `first' or `last': %S" starting-with)))
      :length length
      :offset offset)))

(cl-defun cursorfree-scopes--collect-range (scope-type
                                            &key
                                            inside
                                            starting-with
                                            starting-offset
                                            ending-with
                                            ending-offset)
  (declare (indent defun))
  (cursorfree--sweep inside
    ;; The strategy here is to move a left bound and right bound step by
    ;; step into position.  During this stepping through, we can make
    ;; sanity checks such as not stepping outside of the first and last
    ;; possible scopes.  This also allows us to notice if the start and
    ;; end position are ordered the wrong way around.
    (let* ((first-scope (my/scope-first scope-type :inside inside))
           (last-scope (my/scope-last scope-type :inside inside))
           (left-going-right (eq starting-with 'first))
           (right-going-left (eq ending-with 'last))
           (left-bound (if left-going-right first-scope last-scope))
           (right-bound (if right-going-left last-scope first-scope))
           (swap-left-right (not right-going-left))
           (collected-targets nil))
      (when (not left-going-right)
        (setq starting-offset (- starting-offset)))
      (when right-going-left
        (setq ending-offset (- ending-offset)))
      (when (or (< starting-offset 0) (< ending-offset 0))
        (user-error "Range boundaries reach outside of allowed area"))

      ;; Move the left bound to its position.
      (dotimes (_ starting-offset)
        (when (equal left-bound (if left-going-right last-scope first-scope))
          (user-error "Beginning of ranged scope reaches outside the allowed area"))
        (setq left-bound
              (my/scope-next left-bound scope-type (if left-going-right 1 -1))))

      ;; Move the right bound to its position.
      (dotimes (_ ending-offset)
        (when (equal left-bound right-bound)
          (setq swap-left-right (not swap-left-right)))
        (when (equal right-bound (if right-going-left first-scope last-scope))
          (user-error "End of ranged scope reaches outside the allowed area"))
        (setq right-bound
              (my/scope-next right-bound scope-type (if right-going-left -1 1))))

      ;; If right bound occurs before left bound then put them in the
      ;; correct order.
      (when swap-left-right
        (cl-rotatef left-bound right-bound))

      ;; We now know left occurs before right, so collect targets until
      ;; right bound is reached.
      (push (my/scope-make-target left-bound scope-type) collected-targets)
      (while (not (equal left-bound right-bound))
        (setq left-bound (my/scope-next left-bound scope-type 1))
        (push (my/scope-make-target left-bound scope-type) collected-targets))
      (my/scope-amalgamate-multiple (nreverse collected-targets) scope-type))))

(defmacro cursorfree-scopes--with-point-at-beginning (region-target &rest body)
  (declare (indent defun))
  `(cursorfree-on-content-region ,region-target
     (lambda (region)
       (save-excursion
         (goto-char (car region))
         ,@body))))

(defmacro cursorfree-scopes--with-point-at-end (region-target &rest body)
  (declare (indent defun))
  `(cursorfree-on-content-region ,region-target
     (lambda (region)
       (save-excursion
         (goto-char (cdr region))
         ,@body))))

(defun cursorfree-scopes--set-scope-type (target scope-type)
  (cursorfree--sweep target
    (setf (map-elt (oref target properties) :scope-type) scope-type))
  target)

(cl-defstruct my/thing-scope-type
  thing)

(defun my/forward-block (n)
  (if (> n 0)
      (dotimes (_ n)
        (skip-chars-forward "[:space:]\n")
        (cursorfree-jump-end (cursorfree-block)))
    (dotimes (_ (- n))
      (skip-chars-backward "[:space:]\n")
      (cursorfree-jump-beginning (cursorfree-block)))))

(put 'cursorfree-scopes--block-thing 'forward-op #'my/forward-block)

(cl-defgeneric cursorfree-scopes--thing-default-scope-extent (_thing)
  (cursorfree-everything))

(cl-defmethod cursorfree-scopes--thing-default-scope-extent ((_thing (eql 'word)))
  (cursorfree-line))

(cl-defmethod cursorfree-scopes--thing-default-scope-extent ((_thing (eql 'char)))
  (cursorfree-token))

(cl-defmethod cursorfree-scopes--thing-default-scope-extent ((_thing (eql 'cursorfree-scopes--block-thing)))
  (cursorfree-visible))

(cl-defgeneric cursorfree-scopes--thing-target-post-transform (_thing target)
  "Destructive."
  target)

(cl-defmethod cursorfree-scopes--thing-target-post-transform ((_thing (eql 'cursorfree-scopes--block-thing)) target)
  (cursorfree-block target))

(cl-defgeneric cursorfree-scopes--bounds-of-first-thing (thing bounds)
  (save-excursion
    (goto-char (car bounds))
    (bounds-of-thing-at-point thing)))

(cl-defgeneric cursorfree-scopes--bounds-of-last-thing (thing bounds)
  (save-excursion
    (goto-char (cdr bounds))
    (bounds-of-thing-at-point thing)))

(cl-defmethod cursorfree-scopes--bounds-of-last-thing ((_thing (eql 'char)) bounds)
  (cons (1- (cdr bounds)) (cdr bounds)))

(cl-defmethod cursorfree-scopes--thing-target-post-transform ((_thing (eql 'char)) target)
  (setf (cursorfree-region-pre-insertion-string target) "")
  (setf (cursorfree-region-post-insertion-string target) "")
  (setf (cursorfree-region-deletion-region target)
        (cursorfree-region-content-region target))
  target)

(defun my/thing-at-point-target (scope-type relative-to)
  (when-let* ((thing (my/thing-scope-type-thing scope-type))
              (target (cursorfree--expand-to-thing thing relative-to))
              (post-transformed (cursorfree-scopes--thing-target-post-transform thing target)))
    (cursorfree-scopes--set-scope-type post-transformed scope-type)))

(cl-defmethod my/scope-current ((scope-type my/thing-scope-type) &key relative-to)
  (setq relative-to (or relative-to (cursorfree-this)))
  (let ((thing (my/thing-scope-type-thing scope-type)))
    (cursorfree--sweep relative-to
      (or (my/thing-at-point-target scope-type relative-to)
          ;; We represent a position between two things but not in one
          ;; of them as a cons-cell, the previous thing and the next
          ;; thing.
          ;; TODO: Make this its own type so we don't accidentally clash
          ;; will user target types.
          (cons (save-excursion
                  (cursorfree-jump relative-to)
                  (forward-thing thing -1)
                  (my/thing-at-point-target scope-type (my/make-point)))
                (save-excursion
                  (cursorfree-jump relative-to)
                  (forward-thing thing 1)
                  (my/thing-at-point-target scope-type (my/make-point))))))))

(cl-defmethod my/scope-next (scope (scope-type my/thing-scope-type) n)
  (when (consp scope)
    (setq scope (cond
                 ((= n 0) scope)
                 ((> n 0)
                  (cl-decf n)
                  (cdr scope))
                 ((< n 0)
                  (cl-incf n)
                  (car scope)))))
  (cursorfree-on-content-region (or scope (my/make-point))
    (lambda (region)
      (save-excursion
        (if (= n 0)
            scope
          (if (> n 0)
              (goto-char (cdr region))
            (goto-char (car region)))
          ;; Sometimes, the current-thing at the end of SCOPE will actually be the next thing
          (let ((current-bounds (bounds-of-thing-at-point (my/thing-scope-type-thing scope-type))))
            (when (and current-bounds
                       (not (and (= (car current-bounds) (car region))
                                 (= (cdr current-bounds) (cdr region)))))
              (setq n (- n (cl-signum n)))))
          (forward-thing (my/thing-scope-type-thing scope-type) n)
          (my/scope-current scope-type))))))

(cl-defmethod my/scope-first ((scope-type my/thing-scope-type) &key inside)
  (let* ((thing (my/thing-scope-type-thing scope-type))
         (inside (or inside (cursorfree-scopes--thing-default-scope-extent thing))))
    (cursorfree-on-content-region inside
      (lambda (region)
        (cursorfree-scopes--thing-target-post-transform
         thing
         (cursorfree-make-target
          (cursorfree-scopes--bounds-of-first-thing thing region)))))))

(cl-defmethod my/scope-last ((scope-type my/thing-scope-type) &key inside)
  (let* ((thing (my/thing-scope-type-thing scope-type))
         (inside (or inside (cursorfree-scopes--thing-default-scope-extent thing))))
    (cursorfree-on-content-region inside
      (lambda (region)
        (cursorfree-scopes--thing-target-post-transform
         thing
         (cursorfree-make-target
          (cursorfree-scopes--bounds-of-last-thing thing region)))))))

(cl-defstruct my/character-scope-type)

(cl-defmethod my/scope-current ((scope-type my/character-scope-type) &key relative-to)
  (setq relative-to (or relative-to (cursorfree-this)))
  (cursorfree-scopes--with-point-at-beginning relative-to
    (let ((region (cons (point) (1+ (point)))))
      (cursorfree-make-target
       region
       :deletion-region region
       :pre-insertion-string ""
       :post-insertion-string ""
       :properties `(:scope-type ,scope-type)))))

(cl-defmethod my/scope-next (scope (scope-type my/character-scope-type) n)
  (cursorfree-on-content-region scope
    (lambda (region)
      (save-excursion
        (goto-char (car region))
        (forward-char n)
        (my/scope-current scope-type)))))

(cl-defmethod my/scope-first ((scope-type my/character-scope-type) &key inside)
  (setq inside (or inside (cursorfree-token)))
  (cursorfree-scopes--with-point-at-beginning inside
    (my/scope-current scope-type)))

(cl-defmethod my/scope-last ((scope-type my/character-scope-type) &key inside)
  (setq inside (or inside (cursorfree-token)))
  (cursorfree-scopes--with-point-at-end inside
    (backward-char)
    (my/scope-current scope-type)))

(cl-defstruct my/line-scope-type)

(cl-defmethod my/scope-current ((scope-type my/line-scope-type) &key relative-to)
  (let ((target (cursorfree-line relative-to)))
    (cursorfree-scopes--set-scope-type target scope-type)))

(cl-defmethod my/scope-next (scope (scope-type my/line-scope-type) n)
  (cursorfree-on-content-region scope
    (lambda (region)
      (save-excursion
        (if (> n 0)
            (goto-char (cdr region))
          (goto-char (car region)))
        (forward-line n)
        (my/scope-current scope-type)))))

(cl-defmethod my/scope-first ((scope-type my/line-scope-type) &key inside)
  (setq inside (or inside (cursorfree-block)))
  (cursorfree-line (cursorfree-beginning inside)))

(cl-defmethod my/scope-last ((scope-type my/line-scope-type) &key inside)
  (setq inside (or inside (cursorfree-block)))
  (cursorfree-line (cursorfree-end inside)))

(defun my/identifier-parts (identifier)
  (s-split-words identifier))

(cl-defstruct my/token-scope-type)

(cl-defmethod my/scope-current ((scope-type my/token-scope-type) &key relative-to)
  (cursorfree-scopes--with-point-at-beginning (or relative-to (cursorfree-this))
    ;; If at a boundary and we are taking the token at point, we want
    ;; to take the preceding token as it tends to be the one most
    ;; recently written.  Otherwise, we want to take the token
    ;; immediately following the start of the RELATIVE-TO region.
    (let ((target (cursorfree-make-target (if relative-to
                                              (hatty-token-at nil nil t)
                                            (hatty-token-at)))))
      (map-put (oref target properties) :scope-type scope-type)
      target)))

(cl-defmethod my/scope-next (scope (scope-type my/token-scope-type) n)
  (let ((target (if (> n 0)
                    (cursorfree-scopes--with-point-at-end scope
                      (hatty-forward-token n)
                      (cursorfree-make-target (hatty-token-at)))
                  (cursorfree-scopes--with-point-at-beginning scope
                    (hatty-forward-token n)
                    (cursorfree-make-target (hatty-token-at nil nil t))))))
    (map-put (oref target properties) :scope-type scope-type)
    target))

(cl-defmethod my/scope-first ((scope-type my/token-scope-type) &key inside)
  (setq inside (or inside (cursorfree-line)))
  (cursorfree-scopes--with-point-at-beginning inside
    (my/scope-next (cursorfree-this) scope-type 1)))

(cl-defmethod my/scope-last ((scope-type my/token-scope-type) &key inside)
  (setq inside (or inside (cursorfree-line)))
  (cursorfree-scopes--with-point-at-end inside
    (my/scope-next (cursorfree-this) scope-type -1)))

(cl-defstruct my/sub-scope-type)

(cl-defmethod my/scope-current ((scope-type my/sub-scope-type) &key relative-to)
  (cursorfree-on-content-region relative-to
    (lambda (region)
      (save-excursion
        (goto-char (car region))
        (let ((start (point)))
          (goto-char (max (point-min) (- (point) 100)))
          (let ((chunks (my/identifier-parts (buffer-substring (point)
                                                               (min (point-max)
                                                                    (+ 200 (point)))))))
            (search-forward (pop chunks))
            (while (not (<= (match-beginning 0) start (match-end 0)))
              (search-forward (pop chunks)))
            (cursorfree-make-target
             (cons (match-beginning 0) (match-end 0)))))))))

(cl-defmethod my/scope-next (scope (scope-type my/sub-scope-type) n)
  (cl-block nil
    (cursorfree-on-content-region scope
      (lambda (region)
        (save-excursion
          (cond
           ((= n 0) scope)
           ((> n 0)
            (goto-char (cdr region))
            (dotimes (_ (abs n))
              (let ((parts (my/identifier-parts (buffer-substring (point)
                                                                  (min (point-max)
                                                                       (+ (point) 100))))))
                (unless parts (cl-return nil))
                (search-forward (car parts) nil t)))
            (cursorfree-make-target (cons (match-beginning 0)
                                          (match-end 0))))
           (t
            (goto-char (car region))
            (dotimes (_ (abs n))
              (let ((parts (my/identifier-parts (buffer-substring (max (point-min)
                                                                       (- (point) 100))
                                                                  (point)))))
                (unless parts (cl-return nil))
                (search-backward (car (last parts)) nil t)))
            (cursorfree-make-target (cons (match-beginning 0)
                                          (match-end 0))))))))))

(cl-defmethod my/scope-first ((scope-type my/sub-scope-type) &key inside)
  (setq inside (or inside (cursorfree-token)))
  (cursorfree-scopes--with-point-at-beginning inside
    (my/scope-next (cursorfree-make-target (cons (point) (point))) scope-type 1)))

(cl-defmethod my/scope-last ((scope-type my/sub-scope-type) &key inside)
  (setq inside (or inside (cursorfree-token)))
  (cursorfree-scopes--with-point-at-end inside
    (my/scope-next (cursorfree-make-target (cons (point) (point))) scope-type -1)))

(cl-defmethod my/scope-make-target (scope (scope-type my/sub-scope-type))
  (let* ((content (cursorfree-content-region scope)))
    (cursorfree-make-target
     content
     :deletion-region (cursorfree-on-content-region (cursorfree-token scope)
                        (lambda (region)
                          (save-excursion
                            (with-restriction (car region) (cdr region)
                              (let ((next-sub (my/scope-next scope scope-type 1))
                                    (previous-sub (my/scope-next scope scope-type -1)))
                                (cond
                                 (next-sub (cons (car content)
                                                 (car (cursorfree-content-region next-sub))))
                                 (previous-sub (cons (cdr (cursorfree-content-region previous-sub))
                                                     (cdr content)))
                                 (t content)))))))
     :properties `(:scope-type ,scope-type))))

(cl-defstruct my/list-scope-type)
(cl-defstruct my/list-scope
  list position)

;; TODO: Why are the keys named relative-to and from, respectively?
(cl-defgeneric my/list-scope-current-element (scope-type &key relative-to))
(cl-defgeneric my/list-scope-all-elements (scope-type &key from))
(cl-defgeneric my/list-scope-get-index (scope type))

(cl-defmethod my/scope-current ((scope-type my/list-scope-type) &key relative-to)
  (let ((list (my/list-scope-all-elements scope-type :from relative-to)))
    (make-my/list-scope
     :list list
     :position
     (seq-position list (my/list-scope-current-element scope-type :relative-to relative-to)))))

(cl-defmethod my/scope-next (scope (scope-type my/list-scope-type) n)
  (make-my/list-scope
   :list (my/list-scope-list scope)
   :position
   (+ (my/list-scope-position scope) n)))

(cl-defmethod my/scope-first ((scope-type my/list-scope-type) &key inside)
  (make-my/list-scope
   :list (my/list-scope-all-elements scope-type :from inside)
   :position 0))

(cl-defmethod my/scope-last ((scope-type my/list-scope-type) &key inside)
  (let ((list (my/list-scope-all-elements scope-type :from inside)))
    (make-my/list-scope
     :list list
     :position (1- (seq-length list)))))

(cl-defmethod my/scope-amalgamate-multiple (targets (scope-type my/list-scope-type))
  (cursorfree--normalize-target targets))

(cl-defmethod my/list-scope-get-index (scope (type my/list-scope-type))
  (my/list-scope-position scope))

(cl-defmethod my/scope-make-target (scope (scope-type my/list-scope-type))
  (seq-elt (my/list-scope-list scope) (my/list-scope-get-index scope scope-type)))

(cl-defstruct (my/cyclic-list-scope-type
               (:include my/list-scope-type)))

(cl-defmethod my/list-scope-get-index (scope (type my/cyclic-list-scope-type))
  (mod (my/list-scope-position scope)
       (seq-length (my/list-scope-list scope))))

(cl-defstruct (my/window-scope-type
               (:include my/cyclic-list-scope-type)))

(cl-defmethod my/list-scope-current-element ((scope-type my/window-scope-type) &key relative-to)
  (if relative-to (cursorfree-window relative-to) (selected-window)))

(cl-defmethod my/list-scope-all-elements ((scope-type my/window-scope-type) &key from)
  (with-selected-window (cursorfree-window (or from (cursorfree-this)))
    (window-list nil nil (frame-first-window))))

(cl-defstruct (my/tab-line-scope-type
               (:include my/cyclic-list-scope-type)))

(defun my/tab-line-buffer-list (&optional buffer)
  (with-current-buffer (window-normalize-buffer buffer)
    (seq-keep
     (lambda (tab) (or (and (bufferp tab) tab)
                       (alist-get 'buffer tab)))
     (funcall tab-line-tabs-function))))

(cl-defmethod my/list-scope-current-element ((scope-type my/tab-line-scope-type) &key relative-to)
  (if relative-to (cursorfree-buffer relative-to) (current-buffer)))

(cl-defmethod my/list-scope-all-elements ((scope-type my/tab-line-scope-type) &key from)
  (my/tab-line-buffer-list (or (and from (cursorfree-buffer from))
                               (current-buffer))))

(cl-defstruct (my/window-history-scope-type
               (:include my/cyclic-list-scope-type)))

(cl-defmethod my/list-scope-current-element ((scope-type my/window-history-scope-type) &key relative-to)
  (unless relative-to (setq relative-to (cursorfree-this)))
  (cursorfree-buffer relative-to))

(cl-defmethod my/list-scope-all-elements ((scope-type my/window-history-scope-type) &key from)
  (unless from (setq from (cursorfree-this)))
  (let ((current-buffer (my/list-scope-current-element scope-type :relative-to from)))
    (with-selected-window (cursorfree-window from)
      ;; Apparently the current buffer may be element of previous buffers.
      (append (remq current-buffer
                    (reverse (mapcar #'car (window-prev-buffers))))
              (list current-buffer)
              (window-next-buffers)))))

(cl-defstruct (my/recent-buffer-scope-type
               (:include my/list-scope-type)))

(cl-defmethod my/list-scope-all-elements ((scope-type my/recent-buffer-scope-type) &key _from)
  (my/buffer-history))

(cl-defstruct my/relative-absolute-scope-type
  relative-type absolute-type)

(cl-defstruct (my/scope-with-type
               (:constructor my/make-scope-with-type
                             (scope type)))
  scope type)

(cl-defmethod my/scope-first ((scope-type my/relative-absolute-scope-type) &key inside)
  (let ((type (my/relative-absolute-scope-type-absolute-type
               scope-type)))
    (my/make-scope-with-type
     (my/scope-first type :inside inside)
     type)))

(cl-defmethod my/scope-last ((scope-type my/relative-absolute-scope-type) &key inside)
  (let ((type (my/relative-absolute-scope-type-absolute-type
               scope-type)))
    (my/make-scope-with-type
     (my/scope-last type :inside inside)
     type)))

(cl-defmethod my/scope-current ((scope-type my/relative-absolute-scope-type) &key relative-to)
  (let ((type (my/relative-absolute-scope-type-relative-type
               scope-type)))
    (my/make-scope-with-type
     (my/scope-current type :relative-to relative-to)
     type)))

(cl-defmethod my/scope-next ((scope my/scope-with-type) _type n)
  (my/make-scope-with-type
   (my/scope-next
    (my/scope-with-type-scope scope)
    (my/scope-with-type-type scope)
    n)
   (my/scope-with-type-type scope)))

(cl-defmethod my/scope-make-target ((scope my/scope-with-type) _type)
  (my/scope-make-target
   (my/scope-with-type-scope scope)
   (my/scope-with-type-type scope)))

(cl-defstruct (my/recent-file-scope-type
               (:include my/list-scope-type)))

(cl-defmethod my/list-scope-all-elements ((scope-type my/recent-file-scope-type) &key _from)
  (my/recent-files))

(cl-defmethod my/scope-make-target (scope (scope-type my/recent-file-scope-type))
  (make-my/path-target :path (cl-call-next-method)))

(cl-defstruct (my/project-scope-type
               (:include my/list-scope-type)))

(cl-defmethod my/list-scope-all-elements ((scope-type my/project-scope-type) &key _from)
  (my/project-history))

(cl-defstruct my/project-target
  project)

(cl-defgeneric my/cursorfree-project (target)
  (with-current-buffer (cursorfree-buffer target)
    (make-my/project-target :project (project-current))))

(cl-defmethod my/cursorfree-project ((target my/project-target))
  target)

(cl-defmethod my/list-scope-current-element ((scope-type my/project-scope-type) &key relative-to)
  (unless relative-to (setq relative-to (current-buffer)))
  (my/project-target-project (my/cursorfree-project relative-to)))

(cl-defmethod my/scope-make-target (scope (scope-type my/project-scope-type))
  (make-my/project-target :project (cl-call-next-method)))

(cl-defmethod cursorfree-bring ((source my/project-target) target)
  (project--remember-dir (project-root (my/project-target-project source)))
  (cursorfree-bring (my/cursorfree-path source) (cursorfree-window target)))

(cl-defmethod cursorfree-jump ((project my/project-target))
  (cursorfree-bring project (selected-window)))

(cl-defmethod cursorfree-buffer ((project my/project-target))
  (find-file-noselect (my/path-target-path (my/cursorfree-path project))))

(cl-defmethod my/cursorfree-path ((target my/project-target))
  (make-my/path-target :path (project-root (my/project-target-project target))))

(cl-defstruct my/tab-bar-target
  index)

(cl-defmethod cursorfree-jump ((tab my/tab-bar-target))
  (tab-bar-select-tab (my/tab-bar-target-index tab)))

(cl-defmethod cursorfree-delete ((tab my/tab-bar-target))
  (tab-bar-close-tab (my/tab-bar-target-index tab)))

(cl-defstruct (my/tab-bar-scope-type
               (:include my/cyclic-list-scope-type)))

(cl-defmethod my/list-scope-all-elements ((scope-type my/tab-bar-scope-type) &key _from)
  (funcall tab-bar-tabs-function))

(cl-defmethod my/list-scope-current-element ((scope-type my/tab-bar-scope-type) &key _relative-to)
  (tab-bar--current-tab-find))

(cl-defmethod my/scope-make-target ((scope my/list-scope) (type my/tab-bar-scope-type))
  ;; Tabs are 1-indexed
  (make-my/tab-bar-target :index (1+ (my/list-scope-get-index scope type))))

(let ((scopes
       `(("line" "lines" ,(make-my/line-scope-type))
         ("block" "blocks" ,(make-my/thing-scope-type :thing 'cursorfree-scopes--block-thing))
         ("word" "words" ,(make-my/thing-scope-type :thing 'word))
         ("sentence" "sentences" ,(make-my/thing-scope-type :thing 'sentence))
         ("symbol" "symbols" ,(make-my/thing-scope-type :thing 'symbol))
         ("link" "links" ,(make-my/thing-scope-type :thing 'url))
         ("defun" "defuns" ,(make-my/thing-scope-type :thing 'defun))
         ("page" "pages" ,(make-my/thing-scope-type :thing 'page))
         ("paint" "paints" ,(make-my/thing-scope-type :thing 'cursorfree--paint))
         ("token" "tokens" ,(make-my/token-scope-type))
         ("car" "cars" ,(make-my/thing-scope-type :thing 'char))
         ("sub" "subs" ,(make-my/sub-scope-type))
         ("buffer" "buffers" ,(make-my/relative-absolute-scope-type
                               :relative-type (make-my/window-history-scope-type)
                               :absolute-type (make-my/recent-buffer-scope-type)))
         ("tab" "tabs" ,(make-my/tab-line-scope-type))
         ("split" "splits" ,(make-my/window-scope-type))
         ("work" "works" ,(make-my/tab-bar-scope-type))
         ("project" "projects" ,(make-my/project-scope-type))
         ("recent file" "recent files" ,(make-my/recent-file-scope-type)))))
  (phony-define-dictionary scope-type-singular
    (seq-map (llama cons (nth 0 %) (nth 2 %)) scopes))
  (phony-define-dictionary scope-type-plural
    (seq-map (llama cons (nth 1 %) (nth 2 %)) scopes)))

(phony-define-open-rule shorthand-scope-for-jump)

(phony-defun relative-scope-singular-for-shorthand-jump ((? (index ordinal))
                                                         (direction direction-multiplier)
                                                         (scope-type scope-type-singular))
  :contributes-to shorthand-scope-for-jump
  (setq index (or index 1))
  (cursorfree-scopes--collect scope-type
    :relative-to (cursorfree-this)
    :offset (* index direction)))

(phony-defun bi-absolute-scope-singular-for-shorthand-jump ((position bi-absolute-scope-ordinal)
                                                            (scope-type scope-type-singular))
  :contributes-to shorthand-scope-for-jump
  (cursorfree-scopes--collect-absolute scope-type
    :offset (cursorfree-scopes--bi-absolute-ordinal-position position)
    :starting-with (cursorfree-scopes--bi-absolute-ordinal-starting-from position)))

(phony-defun jump-scope-shorthand ((target shorthand-scope-for-jump))
  (cursorfree-jump target))

(provide 'emacslisten-garage-cursorfree-scopes)
;;; emacslisten-garage-cursorfree-scopes.el ends here
