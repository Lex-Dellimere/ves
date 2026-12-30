;;;; Drawn bytes with one bit changed, beside the random numbers of the base.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :base (merge-pathnames "../base.lisp" *load-truename*))

(defpackage :seeded-random
  (:use :cl :octets)
  (:import-from :ves-base #:make-chance #:draw-bits #:draw-bytes #:draw-below #:draw-range
                #:draw-fraction #:choose #:choose-many)
  (:export #:make-chance #:draw-bits #:draw-bytes #:draw-below #:draw-range #:draw-fraction
           #:choose #:choose-many #:draw-damaged))

(in-package :seeded-random)

(defun draw-damaged (chance octets &optional (size (length octets)))
  "A copy with one drawn bit changed in its first size bytes."
  (let ((place (draw-below chance size)))
    (flip-bit octets (+ (* 8 place) (draw-below chance 8)))))

(provide :seeded-random)
