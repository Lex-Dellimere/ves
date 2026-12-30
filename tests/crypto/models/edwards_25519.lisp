;;;; The curve edwards25519 of RFC 8032, section 5.1. The point 0, 1 is the neutral one.

(require :modular (merge-pathnames "modular.lisp" *load-truename*))
(require :octets (merge-pathnames "octets.lisp" *load-truename*))

(defpackage :edwards-25519
  (:use :cl :modular :octets)
  (:export #:point #:make-point #:point-x-coordinate #:point-y-coordinate #:is-same-point
           #:add-points #:multiply-point #:negate-point #:encode-point #:decode-point
           #:widen-point #:add-wide-points
           #:*prime* #:*order* #:*base* #:*neutral* #:*small-points*))

(in-package :edwards-25519)

(defstruct (point (:constructor make-point (x-coordinate y-coordinate)))
  x-coordinate y-coordinate)

(defparameter *prime* (- (expt 2 255) 19))

(defparameter *order* (+ (expt 2 252) 27742317777372353535851937790883648493))

(defparameter *curve-factor* (mod (* -121665 (invert-modulo 121666 *prime*)) *prime*))

(defparameter *root-of-minus-one* (raise-modulo 2 (floor *prime* 4) *prime*))

(defparameter *neutral* (make-point 0 1))

(defun is-same-point (one two)
  (and (= (point-x-coordinate one) (point-x-coordinate two))
       (= (point-y-coordinate one) (point-y-coordinate two))))

(defun widen-point (point)
  "The four coordinates of RFC 8032, section 5.1.4, which add without a division."
  (let ((x-coordinate (point-x-coordinate point))
        (y-coordinate (point-y-coordinate point)))
    (list x-coordinate y-coordinate 1 (mod (* x-coordinate y-coordinate) *prime*))))

(defun narrow-point (wide)
  (destructuring-bind (x-coordinate y-coordinate z-coordinate product) wide
    (declare (ignore product))

    (let ((inverse (invert-modulo z-coordinate *prime*)))
      (make-point (mod (* x-coordinate inverse) *prime*)
                  (mod (* y-coordinate inverse) *prime*)))))

(defun add-wide-points (one two)
  (destructuring-bind (one-x one-y one-z one-product) one
    (destructuring-bind (two-x two-y two-z two-product) two
      (let* ((less (mod (* (- one-y one-x) (- two-y two-x)) *prime*))
             (more (mod (* (+ one-y one-x) (+ two-y two-x)) *prime*))
             (cross (mod (* 2 *curve-factor* one-product two-product) *prime*))
             (double (mod (* 2 one-z two-z) *prime*))
             (gap (- more less))
             (under (- double cross))
             (over (+ double cross))
             (whole (+ more less)))
        (list (mod (* gap under) *prime*)
              (mod (* over whole) *prime*)
              (mod (* under over) *prime*)
              (mod (* gap whole) *prime*))))))

(defun add-points (one two)
  (narrow-point (add-wide-points (widen-point one) (widen-point two))))

(defun multiply-point (scalar point)
  (let ((total (widen-point *neutral*))
        (power (widen-point point)))
    (dotimes (bit (integer-length scalar))
      (when (logbitp bit scalar)
        (setf total (add-wide-points total power)))

      (setf power (add-wide-points power power)))

    (narrow-point total)))

(defun negate-point (point)
  (make-point (mod (- (point-x-coordinate point)) *prime*)
              (point-y-coordinate point)))

(defun encode-point (point)
  (write-little (logior (point-y-coordinate point)
                        (ash (ldb (byte 1 0) (point-x-coordinate point)) 255))
                32))

(defun find-x-coordinate (y-coordinate)
  "One of the two x that belong to a y, or nil when there is none, RFC 8032 section 5.1.3."
  (let* ((square (* y-coordinate y-coordinate))
         (top (mod (1- square) *prime*))
         (bottom (mod (1+ (* *curve-factor* square)) *prime*))
         (power (raise-modulo (* top bottom) (floor (- *prime* 5) 8) *prime*))
         (first (mod (* top power) *prime*)))
    (loop for x-coordinate in (list first (mod (* first *root-of-minus-one*) *prime*))
          when (zerop (mod (- (* bottom x-coordinate x-coordinate) top) *prime*))
            return x-coordinate)))

(defun decode-point (octets)
  "The point of an encoding, or nil when it is not the one right encoding of a point."
  (let* ((number (read-little octets))
         (y-coordinate (ldb (byte 255 0) number))
         (sign (ldb (byte 1 255) number))
         (x-coordinate (and (< y-coordinate *prime*) (find-x-coordinate y-coordinate))))
    (cond ((null x-coordinate) nil)
          ((= (ldb (byte 1 0) x-coordinate) sign) (make-point x-coordinate y-coordinate))
          ((zerop x-coordinate) nil)
          (t (make-point (- *prime* x-coordinate) y-coordinate)))))

(defparameter *base*
  (decode-point (write-little (mod (* 4 (invert-modulo 5 *prime*)) *prime*) 32)))

(defun find-point-of-order-8 ()
  (loop for height from 2
        for point = (decode-point (write-little height 32))
        for small = (and point (multiply-point *order* point))
        when (and small (not (is-same-point (multiply-point 4 small) *neutral*)))
          return small))

(defparameter *small-points*
  (loop with point = (find-point-of-order-8)
        for scalar below 8
        collect (multiply-point scalar point)))

(provide :edwards-25519)
