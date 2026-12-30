;;;; The scalars and the ladder of X25519, RFC 7748 section 5.

(require :modular (merge-pathnames "modular.lisp" *load-truename*))
(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :edwards-25519 (merge-pathnames "edwards_25519.lisp" *load-truename*))

(defpackage :x-25519
  (:use :cl :modular :octets)
  (:import-from :edwards-25519 #:*prime* #:point-y-coordinate)
  (:export #:clamp-scalar #:convert-point #:find-ladder-end))

(in-package :x-25519)

(defconstant +ladder-factor+ 121665)

(defun clamp-scalar (octets)
  "A multiple of 8 with bit 254 as its highest one."
  (let ((number (read-little octets)))
    (setf (ldb (byte 3 0) number) 0)
    (setf (ldb (byte 2 254) number) 1)

    number))

(defun convert-point (point)
  "The 32 bytes that stand in X25519 for a point of edwards25519, RFC 7748 section 4.1."
  (let ((y-coordinate (point-y-coordinate point)))
    (write-little (mod (* (1+ y-coordinate) (invert-modulo (- 1 y-coordinate) *prime*)) *prime*)
                  32)))

(defun step-ladder (base doubled added)
  "Doubles one pair of x and z and adds the other to it."
  (destructuring-bind ((doubled-x doubled-z) (added-x added-z)) (list doubled added)
    (let* ((total (mod (expt (+ doubled-x doubled-z) 2) *prime*))
           (less (mod (expt (- doubled-x doubled-z) 2) *prime*))
           (cross (mod (* (- added-x added-z) (+ doubled-x doubled-z)) *prime*))
           (other (mod (* (+ added-x added-z) (- doubled-x doubled-z)) *prime*))
           (gap (- total less)))
      (values (list (mod (* total less) *prime*)
                    (mod (* gap (+ total (* +ladder-factor+ gap))) *prime*))
              (list (mod (expt (+ cross other) 2) *prime*)
                    (mod (* base (expt (- cross other) 2)) *prime*))))))

(defun find-ladder-end (private public)
  "The coordinates x and z that the ladder leaves before the division, as bytes."
  (let* ((scalar (clamp-scalar private))
         (base (ldb (byte 255 0) (read-little public)))
         (doubled (list 1 0))
         (added (list base 1)))
    (loop for place from 254 downto 0
          do (if (logbitp place scalar)
                 (multiple-value-setq (added doubled) (step-ladder base added doubled))
                 (multiple-value-setq (doubled added) (step-ladder base doubled added))))

    (values (write-little (first doubled) 32)
            (write-little (second doubled) 32))))

(provide :x-25519)
