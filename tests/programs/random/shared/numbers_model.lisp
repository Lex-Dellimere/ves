;;;; Numbers as Ves counts them: whole, scaled and float kinds, with exact rounding.

(defpackage :numbers-model
  (:use :cl)
  (:export #:number-kind #:number-kind-p #:number-kind-name #:number-kind-form
           #:number-kind-bits #:number-kind-is-signed #:number-kind-low #:number-kind-high
           #:number-kind-scale #:find-base-kind #:is-float-kind #:make-ruled-kind
           #:*address-bits* #:*whole-kinds* #:*scaled-kinds* #:*f32* #:*f64* #:find-whole-kind
           #:*signed-word-end* #:*word-most* #:set-address-bits
           #:find-float-shape #:float-shape-digits #:float-shape-least-power
           #:float-shape-most-power
           #:unclear
           #:fits-word #:cut-bits #:wrap-to-kind #:limit-number #:limit-to-kind
           #:divide-toward-zero #:find-remainder #:shift-to-nearest
           #:is-infinite #:is-not-a-number #:is-minus #:round-to-float #:calculate-float
           #:limit-float #:scale-to-whole #:find-float-bits #:make-float-of-bits
           #:list-open-marks #:has-remainder))

(in-package :numbers-model)

(defparameter *signed-word-end* (ash 1 63))

(defparameter *word-most* (1- (ash 1 64)))

(defparameter *address-bits*
  (if (search "64" (or (sb-ext:posix-getenv "TARGET") "LinuxX86_64"))
      64
      32))

(define-condition unclear (error)
  ()
  (:documentation "The reference leaves the result open, as max of 0.0 and -0.0 does."))

(defstruct number-kind
  name
  form
  bits
  is-signed
  low
  high
  (scale 0)
  ;; Nil when the kind is its own base.
  base)

(defstruct float-shape
  digits
  least-power
  most-power)

(defparameter *float-shapes*
  (list (cons 32 (make-float-shape :digits 24 :least-power -149 :most-power 104))
        (cons 64 (make-float-shape :digits 53 :least-power -1074 :most-power 971))))

(defun find-float-shape (bits)
  (cdr (assoc bits *float-shapes*)))

(defun find-base-kind (kind)
  (or (number-kind-base kind) kind))

(defun is-float-kind (kind)
  (eq (number-kind-form kind) :float))

(defun make-whole-kind (name bits is-signed)
  (make-number-kind :name name
                    :form :whole
                    :bits bits
                    :is-signed is-signed
                    :low (if is-signed (- (ash 1 (1- bits))) 0)
                    :high (1- (ash 1 (if is-signed (1- bits) bits)))))

(defun make-scaled-kind (name bits scale)
  (make-number-kind :name name
                    :form :scaled
                    :bits bits
                    :is-signed t
                    :low (- (ash 1 (1- bits)))
                    :high (1- (ash 1 (1- bits)))
                    :scale scale))

(defun find-largest-float (bits)
  (let ((shape (find-float-shape bits)))
    (scale-float (coerce (1- (ash 1 (float-shape-digits shape))) 'double-float)
                 (float-shape-most-power shape))))

(defun make-float-kind (name bits)
  (let ((largest (find-largest-float bits)))
    (make-number-kind :name name
                      :form :float
                      :bits bits
                      :is-signed t
                      :low (- largest)
                      :high largest)))

(defun make-ruled-kind (name base low high)
  "A named type that holds the part of its base from low to high."
  (let ((kind (copy-number-kind base)))
    (setf (number-kind-name kind) name)
    (setf (number-kind-low kind) low)
    (setf (number-kind-high kind) high)
    (setf (number-kind-base kind) base)

    kind))

(defun list-whole-kinds ()
  (append (loop for bits in '(8 16 32 64)
                append (list (make-whole-kind (format nil "u~d" bits) bits nil)
                             (make-whole-kind (format nil "i~d" bits) bits t)))
          (list (make-whole-kind "usize" *address-bits* nil)
                (make-whole-kind "isize" *address-bits* t))))

(defparameter *whole-kinds* (list-whole-kinds))

(defun set-address-bits (bits)
  "Gives usize and isize the width of where the programs run."
  (setf *address-bits* bits)
  (setf *whole-kinds* (list-whole-kinds)))

(defparameter *scaled-kinds*
  (list (make-scaled-kind "fraction16" 16 15)
        (make-scaled-kind "fraction32" 32 31)
        (make-scaled-kind "fixed32" 32 16)))

(defparameter *f32* (make-float-kind "f32" 32))

(defparameter *f64* (make-float-kind "f64" 64))

(defun find-whole-kind (name)
  "The whole kind of this name, or nil."
  (find name *whole-kinds* :key #'number-kind-name :test #'string=))

(defun fits-word (low high)
  "True when one word of 64 bits, signed or not, holds all from low to high."
  (if (minusp low)
      (and (<= (- *signed-word-end*) low)
           (< high *signed-word-end*))
      (<= high *word-most*)))

(defun cut-bits (number width is-signed)
  (let ((low (ldb (byte width 0) number)))
    (if (and is-signed (logbitp (1- width) low))
        (- low (ash 1 width))
        low)))

(defun wrap-to-kind (number kind)
  (let ((low (number-kind-low kind))
        (high (number-kind-high kind)))
    (if (<= low number high)
        number
        (+ low (mod (- number low) (1+ (- high low)))))))

(defun limit-number (number low high)
  (cond
    ((< number low) low)
    ((> number high) high)
    (t number)))

(defun limit-to-kind (number kind)
  (limit-number number (number-kind-low kind) (number-kind-high kind)))

(defun divide-toward-zero (left right)
  (values (truncate left right)))

(defun find-remainder (left right)
  (rem left right))

(defun shift-to-nearest (number lost)
  "The number divided by 2^lost as a whole number, ties to even."
  (if (<= lost 0)
      (ash number (- lost))
      (values (round number (ash 1 lost)))))

(defun is-infinite (value)
  (and (floatp value)
       (sb-ext:float-infinity-p value)))

(defun is-not-a-number (value)
  (and (floatp value)
       (sb-ext:float-nan-p value)))

(defun is-minus (value)
  "True for numbers below zero and for the float -0.0."
  (if (floatp value)
      (minusp (float-sign value))
      (minusp value)))

(defun find-binary-power (size digits)
  "The power of two that leaves this many binary digits of a positive rational before the point."
  (let ((power (- (integer-length (numerator size))
                  (integer-length (denominator size))
                  digits)))
    (loop while (>= (/ size (expt 2 power)) (ash 1 digits))
          do (incf power))

    (loop while (< (/ size (expt 2 power)) (ash 1 (1- digits)))
          do (decf power))

    power))

(defun round-positive (size bits)
  (let* ((shape (find-float-shape bits))
         (digits (float-shape-digits shape))
         (power (max (find-binary-power size digits) (float-shape-least-power shape)))
         (whole (values (round (/ size (expt 2 power))))))
    (when (= whole (ash 1 digits))
      (setf whole (ash whole -1))
      (incf power))

    (if (> power (float-shape-most-power shape))
        sb-ext:double-float-positive-infinity
        (scale-float (coerce whole 'double-float) power))))

(defun round-to-float (value bits)
  "The float of 32 or 64 bits nearest to a rational, ties to even, or an infinity."
  (cond
    ((zerop value) 0d0)
    ((minusp value) (- (round-positive (- value) bits)))
    (t (round-positive value bits))))

(defun multiply-or-divide (sign one two bits)
  (let* ((left (rational one))
         (right (rational two))
         (made (round-to-float (if (string= sign "*") (* left right) (/ left right)) bits))
         (direction (if (eq (is-minus one) (is-minus two)) 1d0 -1d0)))
    (float-sign direction made)))

(defun add-floats (one two bits)
  (let ((total (+ (rational one) (rational two))))
    (cond
      ((/= total 0) (round-to-float total bits))
      ((and (is-minus one) (is-minus two)) -0d0)
      (t 0d0))))

(defun calculate-float (sign one two bits)
  "One sign two for finite floats, where sign is +, -, * or /."
  (cond
    ((find sign '("*" "/") :test #'string=) (multiply-or-divide sign one two bits))
    ((string= sign "-") (add-floats one (- two) bits))
    (t (add-floats one two bits))))

(defun limit-float (value kind)
  (limit-number value (number-kind-low kind) (number-kind-high kind)))

(defun scale-to-whole (value scale)
  "A float times 2^scale as a whole number, ties to even. An infinity stays one."
  (if (is-infinite value)
      value
      (values (round (* (rational value) (ash 1 scale))))))

(defun narrow-to-single (value)
  (let* ((wide (coerce value 'double-float))
         (narrow (sb-int:with-float-traps-masked (:overflow :underflow :inexact)
                   (coerce wide 'single-float))))
    (when (and (sb-ext:float-infinity-p narrow) (not (is-infinite wide)))
      (error "~a is too large for f32" value))

    narrow))

(defun find-double-bits (value)
  (let ((wide (coerce value 'double-float)))
    (logior (ash (ldb (byte 32 0) (sb-kernel:double-float-high-bits wide)) 32)
            (sb-kernel:double-float-low-bits wide))))

(defun find-float-bits (value bits)
  "The pattern of a float of 32 or 64 bits, as a number without sign."
  (if (= bits 32)
      (ldb (byte 32 0) (sb-kernel:single-float-bits (narrow-to-single value)))
      (find-double-bits value)))

(defun make-single-of-bits (pattern)
  (let ((single (sb-kernel:make-single-float (cut-bits pattern 32 t))))
    (sb-int:with-float-traps-masked (:invalid)
      (coerce single 'double-float))))

(defun make-float-of-bits (pattern bits)
  "The double float that holds what the pattern of 32 or 64 bits stands for."
  (if (= bits 32)
      (make-single-of-bits pattern)
      (sb-kernel:make-double-float (cut-bits (ash pattern -32) 32 t)
                                   (ldb (byte 32 0) pattern))))

(defun list-open-marks (low high value)
  "The comparisons with a written value that a type of low to high leaves open (V0501)."
  (append (when (and (< low value) (<= value high))
            (list "<" ">="))
          (when (and (<= low value) (< value high))
            (list "<=" ">"))
          (when (and (<= low value high) (< low high))
            (list "==" "!="))))

(defun has-remainder (low high divisor)
  "Whether a remainder may change a number of the type. If not, it is refused (V0501)."
  (>= (max (- low) high) (abs divisor)))
