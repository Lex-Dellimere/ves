;;;; The wide point that the library leaves when it multiplies the base point of edwards25519.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :edwards-25519 (merge-pathnames "edwards_25519.lisp" *load-truename*))

(defpackage :edwards-comb
  (:use :cl :octets :edwards-25519)
  (:export #:find-last-divisor))

(in-package :edwards-comb)

(defconstant +tooth-count+ 4)
(defconstant +tooth-distance+ 64)

(defun pick-teeth (index)
  "The sum of the base points whose bits stand in index, each 64 doublings above the last."
  (let ((scalar (loop for tooth below +tooth-count+
                      when (logbitp tooth index)
                        sum (ash 1 (* +tooth-distance+ tooth)))))
    (widen-point (multiply-point scalar *base*))))

(defun make-table ()
  (coerce (loop for index below (ash 1 +tooth-count+)
                collect (pick-teeth index))
          'vector))

(defun double-wide-point (point)
  (destructuring-bind (x-coordinate y-coordinate z-coordinate product) point
    (declare (ignore product))

    (let* ((x-square (mod (expt x-coordinate 2) *prime*))
           (y-square (mod (expt y-coordinate 2) *prime*))
           (whole (+ x-square y-square))
           (gap (- whole (expt (+ x-coordinate y-coordinate) 2)))
           (over (- x-square y-square))
           (under (+ (* 2 z-coordinate z-coordinate) over)))
      (list (mod (* gap under) *prime*)
            (mod (* over whole) *prime*)
            (mod (* under over) *prime*)
            (mod (* gap whole) *prime*)))))

(defun find-digit (scalar place)
  "The bits of a scalar that stand at one place under all four teeth."
  (loop for tooth below +tooth-count+
        sum (ash (ldb (byte 1 (+ (* +tooth-distance+ tooth) place)) scalar) tooth)))

(defun find-last-divisor (scalar)
  "The coordinate z before the division, as 32 bytes."
  (loop with table = (make-table)
        with total = (widen-point *neutral*)
        for place from (1- +tooth-distance+) downto 0
        for chosen = (aref table (find-digit scalar place))
        do (setf total (add-wide-points (double-wide-point total) chosen))
        finally (return (write-little (third total) 32))))

(provide :edwards-comb)
