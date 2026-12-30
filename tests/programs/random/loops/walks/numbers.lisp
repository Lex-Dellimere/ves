;;;; Random numbers of walks, out of the names, items and fields that a place in a function sees.

(defpackage :walks-numbers
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :shared-choices :walks-model)
  (:export #:scope #:make-scope #:scope-names #:scope-places #:scope-packs
           #:read-named #:make-written-number #:convert-expression #:make-masked-expression
           #:make-number #:make-number-pair))

(in-package :walks-numbers)

(defparameter *deepest-number* 3)

(defparameter *masks*
  (list 1 #xF #x7F #xF0 #xFFFE #xFF00 #x7FFFFFFF #x80000000 #xFFFFFFFE #xFFFFFF00))

(defparameter *common-makers*
  '((make-leaf . 30)
    (make-plain . 32)
    (make-held-sum . 4)
    (make-shift-by-number . 14)
    (make-shift-by-value . 3)
    (make-converted . 16)
    (make-min-or-max . 6)))

;; Each of the names is a cons of a name and its type, and their order decides the draws.
(defstruct scope
  names
  (places '())
  (packs '()))

(defun read-named (name)
  (read-value (make-value :name name)))

(defun make-written-number (number)
  (make-expression :text (format nil "~d" number)
                   :work (constantly number)))

(defun convert-expression (expression given wanted)
  (if (string= given wanted)
      expression
      (make-expression :text (format nil "wrap(~a, ~a)" (expression-text expression) wanted)
                       :work (lambda (state) (cut-number (work-out expression state) wanted)))))

(defun make-masked-expression (one mask)
  (make-expression :text (format nil "(~a & ~d)" (expression-text one) mask)
                   :work (lambda (state) (logand (work-out one state) mask))))

(defun read-item (list-name place)
  (make-expression
   :text (format nil "box.~a[~a]" list-name (expression-text place))
   :work (lambda (state)
           (aref (find-list (read-name state "box") list-name) (work-out place state)))))

(defun read-field (field-name place)
  (make-expression
   :text (format nil "box.packs[~a].~a" (expression-text place) field-name)
   :work (lambda (state)
           (let ((pack (find-pack (read-name state "box") (work-out place state))))
             (gethash field-name pack)))))

(defun draw-item (source type place)
  (destructuring-bind (name . given) (choose source *lists*)
    (convert-expression (read-item name place) given type)))

(defun draw-field (source type place)
  (destructuring-bind (name . given) (choose source *fields*)
    (convert-expression (read-field name place) given type)))

(defun draw-common-name (source type scope)
  (let* ((name (choose-one-of source "n" "m" "total"))
         (given (cdr (assoc name (scope-names scope) :test #'string=))))
    (convert-expression (read-named name) given type)))

(defun make-leaf (source type scope)
  (let ((same (loop for (name . given) in (scope-names scope)
                    when (string= given type)
                      collect name))
        (way (draw-fraction source)))
    (cond ((and same (< way 0.4d0))
           (read-named (choose source same)))
          ((and (scope-places scope) (< way 0.75d0))
           (draw-item source type (choose source (scope-places scope))))
          ((and (scope-packs scope) (< way 0.85d0))
           (draw-field source type (choose source (scope-packs scope))))
          (t
           (draw-common-name source type scope)))))

(defun make-number-pair (source type scope depth)
  (let* ((one (make-number source type scope depth))
         (two (make-number source type scope depth)))
    (values one two)))

(defun make-plain (source type scope depth)
  (multiple-value-bind (one two) (make-number-pair source type scope depth)
    (let* ((sign (choose source (cons "+%" *operator-signs*)))
           (text (format nil "(~a ~a ~a)" (expression-text one) sign (expression-text two)))
           (is-cast (and (find #\% sign) (< (find-width type) 64))))
      (make-expression
       :text (if is-cast (format nil "(~a as ~a)" text type) text)
       :work (lambda (state)
               (cut-number (apply-operator sign (work-out one state) (work-out two state))
                           type))))))

(defun make-held-sum (source type scope depth)
  "The sum, difference or product stops at the ends of its type."
  (multiple-value-bind (one two) (make-number-pair source type scope depth)
    (let* ((sign (choose source "+-*"))
           (operator (format nil "~c%" sign))
           (text (format nil "(~a ~c| ~a)" (expression-text one) sign (expression-text two))))
      (make-expression
       :text (format nil "(~a as ~a)" text type)
       :work (lambda (state)
               (hold-number (apply-operator operator (work-out one state) (work-out two state))
                            type))))))

(defun make-left-shift (one distance type)
  (make-expression
   :text (format nil "(~a << ~a)" (expression-text one) (expression-text distance))
   :work (lambda (state)
           (cut-number (ash (work-out one state) (work-out distance state)) type))))

(defun make-right-shift (one distance)
  (make-expression
   :text (format nil "(~a >> ~a)" (expression-text one) (expression-text distance))
   :work (lambda (state) (ash (work-out one state) (- (work-out distance state))))))

(defun make-shift-by-number (source type scope depth)
  (let* ((one (make-number source type scope depth))
         (distance (make-written-number (draw-range source 1 (find-width type)))))
    (if (is-chosen source 0.45d0)
        (make-left-shift one distance type)
        (make-right-shift one distance))))

(defun make-shift-by-value (source type scope depth)
  (let* ((one (make-number source type scope depth))
         (two (make-number source "u8" scope depth))
         (distance (make-masked-expression two (1- (find-width type)))))
    (if (is-chosen source 0.5d0)
        (make-left-shift one distance type)
        (make-right-shift one distance))))

(defun make-converted (source type scope depth)
  (let ((given (choose source (remove type *type-names* :test #'string=))))
    (convert-expression (make-number source given scope depth) given type)))

(defun make-min-or-max (source type scope depth)
  (multiple-value-bind (one two) (make-number-pair source type scope depth)
    (destructuring-bind (name . pick-end)
        (choose source (list (cons "min" #'min) (cons "max" #'max)))
      (make-expression
       :text (format nil "~a([~a, ~a])" name (expression-text one) (expression-text two))
       :work (lambda (state)
               (funcall pick-end (work-out one state) (work-out two state)))))))

(defun make-quotient (source type scope depth)
  (let* ((one (make-number source type scope depth))
         (divisor (choose-one-of source 3 7 10 100)))
    (if (is-chosen source 0.5d0)
        (make-expression
         :text (format nil "((~a / ~d) as ~a)" (expression-text one) divisor type)
         :work (lambda (state) (values (floor (work-out one state) divisor))))
        (make-expression
         :text (format nil "((~a % ~d) as ~a)" (expression-text one) divisor type)
         :work (lambda (state) (mod (work-out one state) divisor))))))

(defun make-masked (source type scope depth)
  "The sum often wraps at 32 bits before it is widened to 64."
  (let* ((given (if (string= type "u64")
                    (choose-one-of source "u32" "u32" type)
                    type))
         (one (make-plain source given scope depth))
         (fitting (remove-if-not (lambda (mask) (zerop (ash mask (- (find-width given)))))
                                 *masks*))
         (mask (choose source fitting)))
    (convert-expression (make-masked-expression one mask) given type)))

(defun print-both-widths (name distance type)
  (let ((text (format nil "((wrap(~a << ~d, ~a) *% 3) +% (wrap(~a, ~a) << ~d))"
                      name distance type name type distance)))
    (if (string= type "u32")
        (format nil "(~a as ~a)" text type)
        text)))

(defun make-both-widths (source type scope depth)
  "The value moves left at its own width and at a wider one."
  (declare (ignore depth))
  (let* ((given (choose-one-of source "u8" "u16"))
         (one (make-leaf source given scope))
         (distance (draw-range source 1 (find-width given))))
    (make-expression
     :text (print-both-widths (expression-text one) distance type)
     :work (lambda (state)
             (let* ((moved (ash (work-out one state) distance))
                    (low (cut-number moved given)))
               (cut-number (+ (* low 3) moved) type))))))

(defun make-high-part (source type scope depth)
  "The upper bits of a 64 bit sum hang on the carry of its lower half."
  (let* ((given (choose-one-of source "u8" "u16" "u32"))
         (one (make-number source "u64" scope depth))
         (two (make-number source given scope depth))
         (sign (choose-one-of source "+%" "-%" "*%"))
         (distance (choose-one-of source 31 32 33 40)))
    (make-expression
     :text (format nil "wrap((~a ~a ~a) >> ~d, ~a)"
                   (expression-text one) sign (expression-text two) distance type)
     :work (lambda (state)
             (let* ((exact (apply-operator sign (work-out one state) (work-out two state)))
                    (whole-sum (cut-number exact "u64")))
               (cut-number (ash whole-sum (- distance)) type))))))

(defun list-number-makers (type)
  (append *common-makers*
          (unless (is-signed type)
            '((make-quotient . 3) (make-masked . 6)))
          (when (member type '("u32" "u64") :test #'string=)
            '((make-both-widths . 4)))
          (when (member type '("u8" "u16" "u32") :test #'string=)
            '((make-high-part . 4)))))

(defun make-number (source type scope depth)
  "Numbers hold other numbers down to *deepest-number* levels."
  (if (>= depth *deepest-number*)
      (make-leaf source type scope)
      (let ((maker (choose-weighted source (list-number-makers type))))
        (if (eq maker 'make-leaf)
            (make-leaf source type scope)
            (funcall maker source type scope (1+ depth))))))
