;;;; Expressions and tests over numbers with small ranges, as text and as work on their names.

(defpackage :tight-parts
  (:use :cl :ves-base/seeded-random :more-random :routines :steps)
  (:export #:ranged #:make-ranged #:ranged-name #:ranged-low #:ranged-high
           #:maker #:make-maker #:maker-source #:maker-names #:maker-types #:maker-set-count
           #:give-up #:call-while-defined #:make-tight-expression #:make-test))

(in-package :tight-parts)

(defstruct ranged
  name
  low
  high)

;; The types hold the ranges of the three numbers under the names of their types.
(defstruct maker
  source
  names
  types
  (set-count 0))

;; The work of a part takes an alist from names to numbers.

(defun give-up ()
  "Ends the work of a function which has no value for these numbers."
  (throw 'undefined nil))

(defun call-while-defined (function)
  "What the function gives, or nil when some part of it has no value."
  (catch 'undefined
    (funcall function)))

(defun divide-toward-zero (left right)
  (when (zerop right)
    (give-up))

  (values (truncate left right)))

(defun find-remainder (left right)
  (- left (* (divide-toward-zero left right) right)))

(defun hold-inside (number bounds)
  (min (max number (ranged-low bounds)) (ranged-high bounds)))

(defun wrap-inside (number bounds)
  (+ (ranged-low bounds)
     (mod (- number (ranged-low bounds))
          (1+ (- (ranged-high bounds) (ranged-low bounds))))))

(defun shift-down (number distance)
  (ash number (- distance)))

(defparameter *sums*
  (list (cons "+" #'+)
        (cons "-" #'-)
        (cons "*" #'*)
        (cons "/" #'divide-toward-zero)
        (cons "%" #'find-remainder)))

(defparameter *bit-operators*
  (list (cons "&" #'logand)
        (cons "|" #'logior)
        (cons "^" #'logxor)
        (cons ">>" #'shift-down)
        (cons "<<" #'ash)))

(defparameter *orders*
  (list (cons "<" #'<)
        (cons "<=" #'<=)
        (cons ">" #'>)
        (cons ">=" #'>=)
        (cons "==" #'=)
        (cons "!=" #'/=)))

(defun find-operator (mark operators)
  (rest (assoc mark operators :test #'string=)))

(defun draw-mark (source operators)
  (choose source (mapcar #'car operators)))

(defun join-work (function left right)
  (lambda (given)
    (funcall function (work-out left given) (work-out right given))))

(defun read-ranged (ranged)
  (let ((name (ranged-name ranged)))
    (make-expression :text name
                     :work (lambda (given) (rest (assoc name given :test #'string=))))))

(defun make-name-part (maker)
  (read-ranged (choose (maker-source maker) (maker-names maker))))

(defun make-small (maker)
  (make-fixed (draw-range (maker-source maker) 1 9)))

(defun make-atom (maker)
  (if (< (draw-fraction (maker-source maker)) 0.8d0)
      (make-name-part maker)
      (make-small maker)))

(defun make-bit-operation (maker left)
  (let* ((source (maker-source maker))
         (mark (draw-mark source *bit-operators*))
         (right (if (member mark '("&" "|" "^") :test #'string=)
                    (make-atom maker)
                    (make-small maker))))
    (when (member mark '("<<" ">>") :test #'string=)
      (setf right (make-fixed (draw-range source 1 4))))

    (make-expression :text (format nil "(~a ~a ~a)"
                                   (expression-text left) mark (expression-text right))
                     :work (join-work (find-operator mark *bit-operators*) left right))))

(defun make-limited-operation (maker left bounds end limit)
  "An operator that holds or wraps what it gives inside of the bounds."
  (let* ((right (make-atom maker))
         (mark (choose (maker-source maker) '("+" "-" "*")))
         (work (join-work (find-operator mark *sums*) left right)))
    (make-expression :text (format nil "(~a ~a~a ~a)"
                                   (expression-text left) mark end (expression-text right))
                     :work (lambda (given) (funcall limit (funcall work given) bounds)))))

(defun make-name-operation (maker)
  "An operator that works in the type of the name on its left."
  (let* ((source (maker-source maker))
         (bounds (choose source (maker-names maker)))
         (left (read-ranged bounds)))
    (case (draw-below source 3)
      (0 (make-bit-operation maker left))
      (1 (make-limited-operation maker left bounds "|" #'hold-inside))
      (t (make-limited-operation maker left bounds "%" #'wrap-inside)))))

(defun make-conversion (maker left)
  (let* ((source (maker-source maker))
         (bounds (choose source (maker-types maker))))
    (destructuring-bind (word limit)
        (choose source (list (list "clamp" #'hold-inside) (list "wrap" #'wrap-inside)))
      (make-expression :text (format nil "~a(~a, ~a)"
                                     word (expression-text left) (ranged-name bounds))
                       :work (lambda (given) (funcall limit (work-out left given) bounds))))))

(defun make-pick (maker left right)
  (destructuring-bind (word pick)
      (choose (maker-source maker) (list (list "max" #'max) (list "min" #'min)))
    (make-expression :text (format nil "~a([~a, ~a])"
                                   word (expression-text left) (expression-text right))
                     :work (join-work pick left right))))

(defun make-negation (left)
  (make-expression :text (format nil "(0 - ~a)" (expression-text left))
                   :work (lambda (given) (- (work-out left given)))))

(defun make-sum (maker left right)
  (let ((mark (choose (maker-source maker) '("+" "+" "-" "-" "*" "/" "%"))))
    (make-expression :text (format nil "(~a ~a ~a)"
                                   (expression-text left) mark (expression-text right))
                     :work (join-work (find-operator mark *sums*) left right))))

(defun make-compound (maker depth way)
  "The second part is drawn for every way, also for those that leave it out."
  (let* ((left (make-tight-expression maker (1- depth)))
         (right (if (< (draw-fraction (maker-source maker)) 0.4d0)
                    (make-tight-expression maker (1- depth))
                    (make-atom maker))))
    (case way
      (3 (make-conversion maker left))
      (4 (make-pick maker left right))
      (5 (make-negation left))
      (t (make-sum maker left right)))))

(defun make-tight-expression (maker depth)
  (let ((source (maker-source maker)))
    (if (or (zerop depth) (< (draw-fraction source) 0.15d0))
        (make-name-part maker)
        (let ((way (draw-below source 10)))
          (if (< way 3)
              (make-name-operation maker)
              (make-compound maker depth way))))))

(defun make-joined-test (maker depth)
  (let* ((left (make-test maker (1- depth)))
         (right (make-test maker (1- depth)))
         (word (choose (maker-source maker) '("and" "or" "not"))))
    (cond
      ((string= word "and")
       (make-expression :text (format nil "(~a and ~a)"
                                      (expression-text left) (expression-text right))
                        :work (lambda (given)
                                (and (work-out left given) (work-out right given)))))
      ((string= word "or")
       (make-expression :text (format nil "(~a or ~a)"
                                      (expression-text left) (expression-text right))
                        :work (lambda (given)
                                (or (work-out left given) (work-out right given)))))
      (t (make-expression :text (format nil "(not (~a))" (expression-text left))
                          :work (lambda (given) (not (work-out left given))))))))

(defun make-order-test (maker)
  (let* ((source (maker-source maker))
         (left (if (< (draw-fraction source) 0.6d0)
                   (make-name-part maker)
                   (make-tight-expression maker 1)))
         (right (if (< (draw-fraction source) 0.7d0)
                    (make-atom maker)
                    (make-tight-expression maker 1)))
         (mark (draw-mark source *orders*)))
    (make-expression :text (format nil "~a ~a ~a"
                                   (expression-text left) mark (expression-text right))
                     :work (join-work (find-operator mark *orders*) left right))))

(defun make-test (maker depth)
  (if (and (plusp depth) (< (draw-fraction (maker-source maker)) 0.45d0))
      (make-joined-test maker depth)
      (make-order-test maker)))
