;;;; Random divisors with the values to divide, and the exact totals that a program has to print.
(defpackage :division-cases
  (:use :common-lisp)
  (:export #:choose-division #:describe-division #:division-divisor #:division-kind
           #:division-least #:division-most #:division-values #:find-total))

(in-package :division-cases)

(defstruct division
  kind
  least
  most
  divisor
  values)

(defparameter *known-divisors*
  '(3 5 6 7 9 10 11 12 13 14 25 28 60 100 125 641 1000 3600 10000 65535 65537 86400 1000000
    16000000 1000000000 6700417 #xFFFFFFFF #x80000000))

(defparameter *register-bits* '(8 16 31 31 32 32 63)
  "A power of two with so many bits is the first number that a register of some kind can't hold.")

(defun choose (items chance)
  (nth (random (length items) chance) items))

(defun choose-between (least most chance)
  (+ least (random (1+ (- most least)) chance)))

(defun holds-by-chance (percent chance)
  (< (random 100 chance) percent))

(defun choose-most (room chance)
  "The largest value of a type with ROOM bits for the size, often all of them. Sometimes it is the
first number that a register can't hold."
  (let* ((bits (choose (list room room (choose-between 4 room chance)) chance))
         (most (1- (ash 1 bits))))
    (cond ((holds-by-chance 20 chance)
           (min (ash 1 (choose *register-bits* chance))
                (1- (ash 1 room))))
          ((holds-by-chance 30 chance)
           (choose-between (max (ash most -1) 3) most chance))
          (t most))))

(defun choose-least (most room chance)
  (max (choose (list (- -1 most) (- most) (- (choose-between 1 most chance))) chance)
       (- (ash 1 room))))

(defun draw-divisor (most room chance)
  "A well known divisor, one near the largest value, or one of any length."
  (let ((way (random 100 chance)))
    (cond ((< way 40) (choose *known-divisors* chance))
          ((< way 55) (choose-between (max (floor most 4) 1) most chance))
          (t (random (ash 1 (choose-between 2 room chance)) chance)))))

(defun choose-divisor (most room chance)
  (let* ((drawn (draw-divisor most room chance))
         (divisor (if (holds-by-chance 20 chance)
                      (ash drawn (choose-between 1 8 chance))
                      drawn)))
    (max 1 (min divisor most))))

(defun list-values (least most divisor chance)
  "Values around the multiples of the divisor, at the ends and in between."
  (let ((values (list 0 1 -1 most (1- most) least (1+ least))))
    (dolist (end (list least most divisor (- divisor)))
      (let ((last-multiple (* divisor (truncate end divisor))))
        (setf values (list* (1- last-multiple) last-multiple (1+ last-multiple) values))))

    (loop repeat 20
          for multiple = (* divisor
                            (choose-between (floor least divisor) (floor most divisor) chance))
          do (setf values (list* (1- multiple)
                                 multiple
                                 (1+ multiple)
                                 (choose-between least most chance)
                                 values)))

    (mapcar (lambda (value) (max least (min value most))) values)))

(defun choose-division (chance)
  (let* ((width (choose '(32 32 64 64 64) chance))
         (is-signed (holds-by-chance 40 chance))
         (room (if is-signed (1- width) width))
         (most (choose-most room chance))
         (least (if is-signed (choose-least most room chance) 0))
         (divisor (choose-divisor most room chance)))
    (make-division :kind (format nil "~a~d" (if is-signed "i" "u") width)
                   :least least
                   :most most
                   :divisor divisor
                   :values (list-values least most divisor chance))))

(defun mix (total value)
  "The same steps as mix in program.lisp, on 64 bits."
  (ldb (byte 64 0)
       (+ (* (logxor total (ldb (byte 64 0) value)) #x9E3779B97F4A7C15)
          (ash total -29))))

(defun find-total (division)
  (reduce (lambda (total value)
            (multiple-value-bind (quotient rest) (truncate value (division-divisor division))
              (mix (mix total quotient) rest)))
          (division-values division)
          :initial-value 0))

(defun describe-division (division)
  (format nil "~a ~d..~d divided by ~d"
          (division-kind division)
          (division-least division)
          (division-most division)
          (division-divisor division)))
