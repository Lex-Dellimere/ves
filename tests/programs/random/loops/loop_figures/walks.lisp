;;;; Draws functions with one loop each, whose first or last number is known late, with their most
;;;; rounds.

(defpackage :loop-figures-walks
  (:use :cl :ves-base/seeded-random)
  (:export #:*list-length* #:*functions-of-each* #:parameter #:parameter-name
           #:parameter-base-type #:parameter-low #:parameter-high #:edge-text #:walk
           #:walk-name #:walk-parameters #:walk-first-edge #:walk-last-edge #:walk-goes-down
           #:walk-line #:most-rounds #:draw-walks))

(in-package :loop-figures-walks)

(defparameter *list-length* 256)

(defparameter *functions-of-each* 8)

(defstruct parameter
  "A number of a type with a rule, from low to high."
  name
  base-type
  low
  high)

(defstruct edge
  "The start or the end of a range as text, with the least and the most that it can be."
  text
  low
  high)

(defstruct walk
  "One function with one loop. The line is that of the loop in the whole program."
  name
  parameters
  first-edge
  last-edge
  goes-down
  line)

(defun most-rounds (walk)
  (max 0 (1+ (- (edge-high (walk-last-edge walk)) (edge-low (walk-first-edge walk))))))

(defun draw-parameter (source name)
  (let* ((base-type (choose source '("u8" "u8" "u16" "u32" "usize")))
         (low (choose source '(0 1 1 2 5 17)))
         (high (+ low (choose source '(1 3 14 31 62 63 100)))))
    (make-parameter :name name :base-type base-type :low low :high high)))

(defun make-fixed-edge (number)
  (make-edge :text (format nil "~d" number) :low number :high number))

(defun make-plain-edge (parameter)
  (make-edge :text (parameter-name parameter)
             :low (parameter-low parameter)
             :high (parameter-high parameter)))

(defun make-less-edge (parameter amount)
  "The parameter less an amount, which it never falls below."
  (make-edge :text (format nil "(~a - ~d)" (parameter-name parameter) amount)
             :low (- (parameter-low parameter) amount)
             :high (- (parameter-high parameter) amount)))

(defun make-more-edge (parameter amount)
  (make-edge :text (format nil "(~a + ~d)" (parameter-name parameter) amount)
             :low (+ (parameter-low parameter) amount)
             :high (+ (parameter-high parameter) amount)))

(defun make-smaller-edge (parameter limit)
  (make-edge :text (format nil "min([~a, ~d])" (parameter-name parameter) limit)
             :low (min (parameter-low parameter) limit)
             :high (min (parameter-high parameter) limit)))

(defun make-larger-edge (parameter limit)
  (make-edge :text (format nil "max([~a, ~d])" (parameter-name parameter) limit)
             :low (max (parameter-low parameter) limit)
             :high (max (parameter-high parameter) limit)))

(defun make-shared-edge (parameter divisor)
  (make-edge :text (format nil "(~a / ~d)" (parameter-name parameter) divisor)
             :low (floor (parameter-low parameter) divisor)
             :high (floor (parameter-high parameter) divisor)))

(defun list-edges (parameter)
  (append (list (make-plain-edge parameter)
                (make-plain-edge parameter)
                (make-more-edge parameter 1)
                (make-more-edge parameter 9)
                (make-smaller-edge parameter 40)
                (make-larger-edge parameter 6)
                (make-shared-edge parameter 2)
                (make-shared-edge parameter 3))
          (when (plusp (parameter-low parameter))
            (list (make-less-edge parameter 1)
                  (make-less-edge parameter 1)
                  (make-less-edge parameter 1)))))

(defun draw-edges (source start end)
  "The start is known late, or the end, or both."
  (let ((late-start (choose source (list-edges start)))
        (late-end (choose source (list-edges end))))
    (ecase (draw-below source 4)
      (0 (values late-start (make-fixed-edge (choose source '(63 100 180 200)))))
      ((1 2) (values (make-fixed-edge (choose source '(0 0 0 1 3))) late-end))
      (3 (values late-start late-end)))))

(defun draw-walk (source index)
  (let ((start (draw-parameter source "start"))
        (end (draw-parameter source "end")))
    (multiple-value-bind (first-edge last-edge) (draw-edges source start end)
      (make-walk :name (format nil "walk~d" index)
                 :parameters (list start end)
                 :first-edge first-edge
                 :last-edge last-edge
                 :goes-down (zerop (draw-below source 4))))))

(defun draw-walks (seed)
  (let ((source (make-chance (format nil "loop figures ~d" seed))))
    (loop for index below *functions-of-each*
          collect (draw-walk source index))))
