;;;; The integer types, their edge values and exact arithmetic in their bounds.

(in-package :operators)

(defstruct (integer-type (:conc-name type-))
  name
  is-signed
  bits)

(defparameter *integer-types*
  (loop for is-signed in '(nil t)
        append (loop for bits in '(8 16 32 64)
                     collect (make-integer-type
                              :name (format nil "~:[u~;i~]~D" is-signed bits)
                              :is-signed is-signed
                              :bits bits))))

(defun find-least (integer-type)
  (if (type-is-signed integer-type)
      (- (ash 1 (1- (type-bits integer-type))))
      0))

(defun find-most (integer-type)
  (if (type-is-signed integer-type)
      (1- (ash 1 (1- (type-bits integer-type))))
      (1- (ash 1 (type-bits integer-type)))))

(defun wrap-value (value integer-type)
  (let ((low (ldb (byte (type-bits integer-type) 0) value)))
    (if (and (type-is-signed integer-type) (logbitp (1- (type-bits integer-type)) low))
        (- low (ash 1 (type-bits integer-type)))
        low)))

(defun clamp-value (value integer-type)
  (max (find-least integer-type) (min (find-most integer-type) value)))

(defun divide-toward-zero (left right)
  (values (truncate left right)))

(defun find-remainder (left right)
  (rem left right))

(defun list-edges (integer-type)
  (let ((least (find-least integer-type))
        (most (find-most integer-type))
        (middle (ecase (type-bits integer-type)
                  (8 77)
                  (16 12345)
                  (32 123456789)
                  (64 1234567890123456789))))
    (if (type-is-signed integer-type)
        (list least (1+ least) (- middle) -3 -1 0 1 2 10 middle (1- most) most)
        (list 0 1 2 7 10 middle (floor most 2) (1+ (floor most 2)) (1- most) most))))
