;;;; Exact numbers and tests over the names in reach, each as its text in Ves and as work.

(defpackage :out-of-range-expressions
  (:use :cl :ves-base/seeded-random :word-model :out-of-range-model :out-of-range-writer)
  (:import-from :routines #:make-expression #:expression-text #:expression-work #:work-out)
  (:export #:operand #:make-operand #:operand-text #:operand-work #:operand-low #:operand-high
           #:work-out-operand #:make-literal #:make-variable #:drop-limits
           #:draw-name #:draw-leaf #:draw-exact #:draw-test))

(in-package :out-of-range-expressions)

(defparameter *largest-exact* (ash 1 61))

(defparameter *signs* '("<" "<=" ">" ">=" "==" "!="))

(defstruct operand
  "An exact number. Its limits come from the types alone."
  text
  work
  low
  high)

(defun work-out-operand (operand environment)
  (funcall (operand-work operand) environment))

(defun drop-limits (operand)
  (make-expression :text (operand-text operand) :work (operand-work operand)))

(defun make-literal (number)
  (make-operand :text (print-literal number)
                :work (constantly number)
                :low number
                :high number))

(defun make-variable (scope name)
  (let ((bound (find-bound scope name)))
    (make-operand :text name
                  :work (lambda (environment) (read-variable environment name))
                  :low (bound-low bound)
                  :high (bound-high bound))))

(defun draw-name (writer scope)
  (make-variable scope (choose (writer-source writer) (list-names scope))))

(defun draw-leaf (writer scope)
  (let ((source (writer-source writer)))
    (if (< (draw-fraction source) 0.15d0)
        (make-literal (choose source '(0 1 2 3 5 7 8 9 31 32 100 255 -1 -3)))
        (draw-name writer scope))))

(defun make-compound (text low high operation one two)
  "An operation on two operands."
  (make-operand :text text
                :work (lambda (environment)
                        (funcall operation
                                 (work-out-operand one environment)
                                 (work-out-operand two environment)))
                :low low
                :high high))

(defun make-with-number (sign one number operation low high)
  (make-compound (format nil "(~a ~a ~d)" (operand-text one) sign number)
                 low high operation one (make-literal number)))

(defun add-number (one number)
  (make-with-number "+" one number #'+
                    (+ (operand-low one) number) (+ (operand-high one) number)))

(defun subtract-number (one number)
  (make-with-number "-" one number #'-
                    (- (operand-low one) number) (- (operand-high one) number)))

(defun multiply-by-number (one number)
  (make-with-number "*" one number #'*
                    (* (operand-low one) number) (* (operand-high one) number)))

(defun divide-by-number (one number)
  (make-with-number "/" one number #'cut-quotient
                    (cut-quotient (operand-low one) number)
                    (cut-quotient (operand-high one) number)))

(defun find-rest-by-number (one number)
  (make-with-number "%" one number #'find-rest
                    (if (minusp (operand-low one)) (- 1 number) 0)
                    (1- number)))

(defun is-small-product (one number)
  (< (* (max (- (operand-low one)) (operand-high one)) number) *largest-exact*))

(defun draw-sum (writer scope depth one)
  "A sum or a difference with a second operand, or NIL when the limits are too large for one."
  (let* ((source (writer-source writer))
         (two (draw-exact writer scope (1- depth)))
         (largest (max (- (operand-low one)) (operand-high one)
                       (- (operand-low two)) (operand-high two))))
    (when (< largest *largest-exact*)
      (if (< (draw-fraction source) 0.5d0)
          (make-compound (format nil "(~a + ~a)" (operand-text one) (operand-text two))
                         (+ (operand-low one) (operand-low two))
                         (+ (operand-high one) (operand-high two))
                         #'+ one two)
          (make-compound (format nil "(~a - ~a)" (operand-text one) (operand-text two))
                         (- (operand-low one) (operand-high two))
                         (- (operand-high one) (operand-low two))
                         #'- one two)))))

(defun draw-extreme (writer one number)
  (let* ((word (choose (writer-source writer) '("min" "max")))
         (pick (if (string= word "min") #'min #'max)))
    (make-compound (format nil "~a([~a, ~a])" word (operand-text one) (print-literal number))
                   (funcall pick (operand-low one) number)
                   (funcall pick (operand-high one) number)
                   pick one (make-literal number))))

(defun draw-conversion (writer one)
  (let* ((source (writer-source writer))
         (type (choose source '("u8" "u16" "i8" "i32" "u32")))
         (word (choose source '("wrap" "clamp")))
         (convert (if (string= word "wrap") #'wrap-to #'clamp-to)))
    (make-operand :text (format nil "~a(~a, ~a)" word (operand-text one) type)
                  :work (lambda (environment)
                          (funcall convert (work-out-operand one environment) type))
                  :low (find-type-low type)
                  :high (find-type-high type))))

(defun make-masked (scope name mask)
  (let ((value (make-variable scope name)))
    (make-operand :text (format nil "(~a & ~d)" name mask)
                  :work (lambda (environment)
                          (logand (work-out-operand value environment) mask))
                  :low 0
                  :high mask)))

(defun make-shifted (scope name distance)
  (let ((value (make-variable scope name)))
    (make-operand :text (format nil "(~a >> ~d)" name distance)
                  :work (lambda (environment)
                          (ash (work-out-operand value environment) (- distance)))
                  :low 0
                  :high (ash (operand-high value) (- distance)))))

(defun draw-bit-part (writer scope one)
  "Some bits of a name that is never below zero, or the operand itself when there is none."
  (let* ((source (writer-source writer))
         (names (loop for bound in scope
                      when (>= (bound-low bound) 0)
                        collect (bound-name bound)))
         (name (choose source (or names '(nil)))))
    (if name
        (let ((mask (choose source '(1 3 7 15 31)))
              (distance (choose source '(1 2 4))))
          (if (< (draw-fraction source) 0.6d0)
              (make-masked scope name mask)
              (make-shifted scope name distance)))
        one)))

(defun draw-operation (writer scope depth way)
  (let* ((source (writer-source writer))
         (one (draw-exact writer scope (1- depth)))
         (number (choose source '(1 2 3 4 7 8 16 100))))
    (cond
      ((= (operand-low one) (operand-high one)) one)
      ((< way 0.4d0) (add-number one number))
      ((< way 0.52d0) (subtract-number one number))
      ((and (< way 0.58d0) (is-small-product one number)) (multiply-by-number one number))
      ((< way 0.64d0) (divide-by-number one number))
      ((< way 0.7d0) (find-rest-by-number one number))
      (t (or (and (< way 0.8d0) (draw-sum writer scope depth one))
             (cond
               ((< way 0.88d0) (draw-extreme writer one number))
               ((< way 0.94d0) (draw-conversion writer one))
               (t (draw-bit-part writer scope one))))))))

(defun draw-exact (writer scope depth)
  (let ((way (draw-fraction (writer-source writer))))
    (if (or (<= depth 0) (< way 0.25d0))
        (draw-leaf writer scope)
        (draw-operation writer scope depth way))))

(defun list-inside (numbers operand)
  "The numbers strictly inside the limits of the operand."
  (loop for number in numbers
        when (< (operand-low operand) number (operand-high operand))
          collect number))

(defun has-name (text)
  (some (lambda (letter) (char<= #\a letter #\z)) text))

(defun draw-other-leaf (writer scope left)
  "A leaf, or a name in place of a number that is not inside the limits of the left side."
  (let ((leaf (draw-leaf writer scope)))
    (if (and (= (operand-low leaf) (operand-high leaf))
             (not (< (operand-low left) (operand-low leaf) (operand-high left))))
        (draw-name writer scope)
        leaf)))

(defun draw-right-side (writer scope left inside)
  "A number inside the limits of the left side, or a leaf that can differ from it."
  (let* ((source (writer-source writer))
         (right (if (and (< (draw-fraction source) 0.65d0) inside)
                    (make-literal (choose source inside))
                    (draw-other-leaf writer scope left))))
    (if (or (has-name (operand-text right)) inside)
        right
        (draw-name writer scope))))

(defun make-comparison (sign left right)
  (make-expression
   :text (format nil "~a ~a ~a" (operand-text left) sign (operand-text right))
   :work (lambda (environment)
           (compare-numbers sign
                            (work-out-operand left environment)
                            (work-out-operand right environment)))))

(defun join-tests (writer scope one)
  "The test with a second one behind and or or."
  (let* ((source (writer-source writer))
         (word (choose source '("and" "or")))
         (two (draw-test writer scope))
         (is-both (string= word "and")))
    (make-expression
     :text (format nil "(~a) ~a (~a)" (expression-text one) word (expression-text two))
     :work (lambda (environment)
             (if is-both
                 (and (work-out one environment) (work-out two environment))
                 (or (work-out one environment) (work-out two environment)))))))

(defun draw-test (writer scope)
  (let* ((source (writer-source writer))
         (left (if (< (draw-fraction source) 0.6d0)
                   (draw-leaf writer scope)
                   (draw-exact writer scope 1)))
         (sign (choose source *signs*))
         (inside (list-inside '(0 1 2 3 5 7 8 9 16 31 32 100 -1) left)))
    (when (= (operand-low left) (operand-high left))
      (setf left (draw-name writer scope))
      (setf inside (or (list-inside '(1 2 3 5 7 8 9) left)
                       (list (operand-low left)))))

    (let* ((right (draw-right-side writer scope left inside))
           (test (make-comparison sign left right)))
      (if (< (draw-fraction source) 0.2d0)
          (join-tests writer scope test)
          test))))
