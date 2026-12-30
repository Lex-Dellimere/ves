;;;; The projective points that Crypto::P256Points leaves when it multiplies.

(require :p-256 (merge-pathnames "p_256.lisp" *load-truename*))

(defpackage :p-256-comb
  (:use :cl :p-256)
  (:export #:find-last-point-of-base #:find-last-point))

(in-package :p-256-comb)

(defparameter *nothing* (list 0 1 0)
  "The point at infinity.")

(defun widen-point (point)
  (if point
      (list (point-x-coordinate point) (point-y-coordinate point) 1)
      *nothing*))

(defun add-wide-points (one two)
  "The complete projective sum of EUROCRYPT 2016, equation 1, for a = -3."
  (destructuring-bind (one-x one-y one-z) one
    (destructuring-bind (two-x two-y two-z) two
      (let* ((x-product (* one-x two-x))
             (y-product (* one-y two-y))
             (z-product (* one-z two-z))
             (x-with-y (+ (* one-x two-y) (* two-x one-y)))
             (x-with-z (+ (* one-x two-z) (* two-x one-z)))
             (y-with-z (+ (* one-y two-z) (* two-y one-z)))
             (distance (* 3 (- x-with-z (* *curve-constant* z-product))))
             (low (+ y-product distance))
             (high (- y-product distance))
             (rest (* 3 (- (* *curve-constant* x-with-z) x-product (* 3 z-product))))
             (slope (* 3 (- x-product z-product))))
        (list (mod (- (* x-with-y low) (* y-with-z rest)) *prime*)
              (mod (+ (* slope rest) (* high low)) *prime*)
              (mod (+ (* y-with-z high) (* x-with-y slope)) *prime*))))))

(defun double-repeatedly (point count)
  (dotimes (step count point)
    (setf point (add-wide-points point point))))

(defun find-digit (scalar place row-count)
  "The bits of a scalar that stand at one place in all of its rows."
  (loop with row-size = (floor 256 row-count)
        for row below row-count
        sum (ash (ldb (byte 1 (+ (* row row-size) place)) scalar) row)))

(defun follow-comb (scalar row-count choices)
  "Doubles and adds one choice for each place, from the highest one down."
  (loop with total = *nothing*
        for place from (1- (floor 256 row-count)) downto 0
        for chosen = (elt choices (find-digit scalar place row-count))
        do (setf total (add-wide-points (add-wide-points total total) chosen))
        finally (return total)))

(defun list-choices-of-base ()
  (loop for index below 16
        for scalar = (loop for tooth below 4
                           when (logbitp tooth index)
                             sum (ash 1 (* 64 tooth)))
        collect (widen-point (multiply-point scalar *base*))))

(defun find-last-point-of-base (scalar)
  "x, y and z of a multiple of the base point before the division."
  (follow-comb scalar 4 (list-choices-of-base)))

(defun find-last-point (scalar point)
  "x, y and z of a multiple of any other point before the division."
  (let* ((first (widen-point point))
         (far (double-repeatedly first 128)))
    (follow-comb scalar 2 (list *nothing* first far (add-wide-points far first)))))

(provide :p-256-comb)
