;;;; Numbers of 32 bits, and how the core adds, shifts and extends them.

(defpackage :words
  (:use :cl)
  (:export #:word #:half #:shift-kind
           #:to-word #:invert-word #:read-signed #:to-signed #:extend-sign
           #:add-with-carry #:shift-word #:rotate-right #:name-shift #:expand-immediate
           #:reverse-bytes #:reverse-bytes-of-halves #:reverse-bits
           #:write-hex #:write-fixed #:find-earliest))

(in-package :words)

(deftype word () '(unsigned-byte 32))
(deftype half () '(unsigned-byte 16))
(deftype shift-kind () "Left, right, signed right, around, and around through the carry." '(mod 5))

(declaim (inline to-word invert-word read-signed to-signed extend-sign add-with-carry rotate-right))

(defun to-word (number)
  (declare (type (signed-byte 64) number))
  (ldb (byte 32 0) number))

(defun invert-word (value)
  (declare (type word value))
  (logxor value #xFFFFFFFF))

(defun read-signed (value size)
  "The signed number in the lowest bits of a value."
  (declare (type (unsigned-byte 32) value)
           (type (integer 1 32) size))

  (let ((field (ldb (byte size 0) value)))
    (if (logbitp (1- size) field)
        (- field (ash 1 size))
        field)))

(defun to-signed (value)
  (read-signed value 32))

(defun extend-sign (value size)
  (to-word (read-signed value size)))

(defun add-with-carry (one two carry)
  "The sum, its carry and whether it is wrong as a signed sum."
  (declare (type word one two)
           (type bit carry))

  (let* ((total (+ one two carry))
         (result (to-word total)))
    (values result
            (ldb (byte 1 32) total)
            (ldb (byte 1 31) (logand (logxor one result) (logxor two result))))))

(defun rotate-right (value amount)
  (declare (type word value)
           (type (mod 32) amount))
  (logior (ash value (- amount))
          (ldb (byte 32 0) (ash value (- 32 amount)))))

(defun shift-left (value amount)
  (declare (type word value)
           (type (integer 1 255) amount))

  (if (> amount 32)
      (values 0 0)
      (let ((wide (ash value amount)))
        (values (ldb (byte 32 0) wide) (ldb (byte 1 32) wide)))))

(defun shift-right (value amount)
  (declare (type word value)
           (type (integer 1 255) amount))

  (if (> amount 32)
      (values 0 0)
      (values (ash value (- amount)) (ldb (byte 1 0) (ash value (- 1 amount))))))

(defun shift-right-signed (value amount)
  (declare (type word value)
           (type (integer 1 255) amount))

  (let ((amount (min amount 32))
        (whole (to-signed value)))
    (values (to-word (ash whole (- amount)))
            (logand 1 (ash whole (- 1 amount))))))

(defun turn-right (value amount)
  (declare (type word value)
           (type (integer 1 255) amount))

  (let ((result (rotate-right value (mod amount 32))))
    (values result (ldb (byte 1 31) result))))

(defun shift-word (kind value amount carry)
  "The value shifted by an amount from 0 to 255, and the carry."
  (declare (type shift-kind kind)
           (type word value)
           (type (unsigned-byte 8) amount)
           (type bit carry))

  (if (zerop amount)
      (values value carry)
      (ecase kind
        (0 (shift-left value amount))
        (1 (shift-right value amount))
        (2 (shift-right-signed value amount))
        (3 (turn-right value amount))
        (4 (values (logior (ash carry 31) (ash value -1)) (logand value 1))))))

(defun name-shift (kind amount)
  "The kind and the amount that the shift field of an instruction means."
  (cond ((plusp amount) (values kind amount))
        ((= kind 3) (values 4 1))
        ((zerop kind) (values 0 0))
        (t (values kind 32))))

(defun repeat-byte (value pattern)
  (ecase pattern
    (0 value)
    (1 (* value #x00010001))
    (2 (* value #x01000100))
    (3 (* value #x01010101))))

(defun expand-immediate (field)
  "The number that 12 bits of an instruction stand for, and its carry, or no carry when it stays."
  (if (zerop (ldb (byte 2 10) field))
      (values (repeat-byte (ldb (byte 8 0) field) (ldb (byte 2 8) field)) nil)
      (let ((result (rotate-right (logior #x80 (ldb (byte 7 0) field)) (ldb (byte 5 7) field))))
        (values result (ldb (byte 1 31) result)))))

(defun reverse-bytes (value)
  (declare (type word value))
  (logior (ash (ldb (byte 8 0) value) 24)
          (ash (ldb (byte 8 8) value) 16)
          (ash (ldb (byte 8 16) value) 8)
          (ldb (byte 8 24) value)))

(defun reverse-bytes-of-halves (value)
  (rotate-right (reverse-bytes value) 16))

(defun reverse-bits (value)
  (declare (type word value))

  (let ((result 0))
    (declare (type word result))

    (dotimes (place 32 result)
      (setf result (logior (to-word (ash result 1)) (ldb (byte 1 place) value))))))

(defun write-hex (number)
  (format nil "~:[~;-~]0x~(~x~)" (minusp number) (abs number)))

(defun find-earliest (times)
  "The earliest of some times, each of which may be NIL for never. NIL when all are."
  (let ((known (remove nil times)))
    (and known
         (reduce #'min known))))

(defun write-fixed (number digits)
  "A number with so many digits behind the point. A half goes to the even digit."
  (let* ((scale (expt 10 digits))
         (scaled (round (* (rational number) scale))))
    (multiple-value-bind (whole rest) (truncate (abs scaled) scale)
      (format nil "~:[~;-~]~D~:[.~V,'0D~;~]" (minusp number) whole (zerop digits) digits rest))))
