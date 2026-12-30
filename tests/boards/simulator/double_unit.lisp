;;;; The coprocessor for f64 of the RP2350, after section 3.6.2 of its data sheet.

(defpackage :double-unit
  (:use :cl :words)
  (:export #:make-double-unit #:write-pair #:do-step #:read-pair #:read-state))

(in-package :double-unit)

(defparameter *chance* (make-random-state t) "The entries of the two tables differ in each run.")

(defun join-words (low high)
  (logior low (ash high 32)))

(defstruct number-parts
  (fraction 0)
  (power 0)
  (is-negative nil)
  (kind :zero))

(defstruct tables
  "First values of a reciprocal and an inverse root. The data sheet leaves them out."
  reciprocal-bits
  root-bits
  (reciprocals (make-hash-table))
  (roots (make-hash-table)))

(defstruct (unit (:constructor make-double-unit))
  (tables (draw-tables))
  (left (make-number-parts))
  (right (make-number-parts))
  (larger :none)
  (is-busy nil))

(defun draw-tables ()
  (make-tables :reciprocal-bits (+ 7 (random 2 *chance*))
               :root-bits (+ 6 (random 3 *chance*))))

(defun draw-beside (exact)
  "An entry of a table, up to 2^-11 off, below 2^31."
  (let ((miss (/ (- (random 2001 *chance*) 1000) (* 1000 (ash 1 11)))))
    (min (1- (ash 1 31)) (floor (* exact (1+ miss))))))

(defun find-middle (value step-bits)
  (+ (ash (ash value (- step-bits)) step-bits) (ash 1 (1- step-bits))))

(defun look-up (table middle exact)
  (or (gethash middle table)
      (setf (gethash middle table) (draw-beside (funcall exact middle)))))

(defun find-first-reciprocal (unit)
  (let* ((tables (unit-tables unit))
         (fraction (number-parts-fraction (unit-right unit)))
         (middle (find-middle fraction (- 62 (tables-reciprocal-bits tables)))))
    (look-up (tables-reciprocals tables) middle
             (lambda (value) (/ (ash 1 93) value)))))

(defun find-first-root (unit)
  (let* ((tables (unit-tables unit))
         (fraction (number-parts-fraction (unit-left unit)))
         (middle (find-middle fraction (- 62 (tables-root-bits tables)))))
    (look-up (tables-roots tables) middle
             (lambda (value) (/ (ash 1 93) (isqrt (ash value 62)))))))

(defun take-apart (float)
  "A power of 0 counts as zero, whatever the fraction."
  (let ((power (ldb (byte 11 52) float))
        (low (ldb (byte 52 0) float)))
    (make-number-parts :fraction (logior (ash 1 62) (ash low 10))
                       :power power
                       :is-negative (logbitp 63 float)
                       :kind (cond ((zerop power) :zero)
                                   ((< power 2047) :plain)
                                   ((zerop low) :endless)
                                   (t :lost)))))

(defun compare-parts (unit)
  (let* ((left (unit-left unit))
         (right (unit-right unit))
         (one (list (number-parts-power left) (number-parts-fraction left)))
         (two (list (number-parts-power right) (number-parts-fraction right))))
    (setf (unit-larger unit)
          (cond ((equal one two) :none)
                ((or (> (first one) (first two))
                     (and (= (first one) (first two)) (> (second one) (second two))))
                 :left)
                (t :right)))))

(defun shift-out (value count)
  "Shifts right, and keeps in the lowest bit whether a bit was lost."
  (logior (ash value (- count))
          (if (zerop (ldb (byte count 0) value)) 0 1)))

(defun add-parts (unit)
  (let* ((is-right (eq (unit-larger unit) :right))
         (large (if is-right (unit-right unit) (unit-left unit)))
         (small (if is-right (unit-left unit) (unit-right unit)))
         (distance (min 63 (- (number-parts-power large) (number-parts-power small))))
         (moved (shift-out (number-parts-fraction small) distance))
         (part (if (eq (number-parts-kind small) :zero) 0 moved))
         (same (eq (number-parts-is-negative large) (number-parts-is-negative small))))
    (setf (number-parts-fraction (unit-left unit))
          (funcall (if same #'+ #'-) (number-parts-fraction large) part))
    (setf (number-parts-power (unit-left unit)) (number-parts-power large))))

(defun halve-power (unit)
  (let* ((left (unit-left unit))
         (power (- (number-parts-power left) 1023)))
    (when (oddp power)
      (setf (number-parts-fraction left) (ash (number-parts-fraction left) 1)))

    (setf (number-parts-power left) (+ 1023 (floor power 2)))))

(defun round-parts (unit)
  "Brings the highest bit to place 62, and leaves 53 bits, ties to even."
  (let* ((left (unit-left unit))
         (fraction (number-parts-fraction left))
         (distance (- (integer-length fraction) 63)))
    (unless (zerop fraction)
      (let* ((exact (/ fraction (expt 2 distance)))
             (rounded (ash (round exact 1024) 10))
             (is-over (logbitp 63 rounded)))
        (setf (number-parts-fraction left) (if is-over (ash rounded -1) rounded))
        (incf (number-parts-power left) (+ distance (if is-over 1 0)))))))

(defun write-pair (unit code place low high)
  "mcrr p4, code, low, high, place."
  (let ((left (unit-left unit))
        (right (unit-right unit))
        (word (join-words low high)))
    (flet ((put (offset)
             (setf (number-parts-fraction left) word)
             (incf (number-parts-power left) offset)))
      (cond ((equal (list code place) '(1 0)) (setf (unit-left unit) (take-apart word)))
            ((equal (list code place) '(1 1)) (setf (unit-right unit) (take-apart word)))
            ((equal (list code place) '(2 0))
             (setf (number-parts-fraction left) (if (zerop word) 0 1)))
            ((equal (list code place) '(3 0))
             (let ((lowest (logand 1 (number-parts-fraction left))))
               (put (+ 2 (- (number-parts-power right) 1023)))
               (setf (number-parts-fraction left) (logior word lowest))))
            ((equal (list code place) '(4 0)) (put (+ 5 (- 1023 (number-parts-power right)))))
            ((equal (list code place) '(5 0)) (put 2))
            (t (error "no write ~D ~D" code place))))

    (setf (unit-is-busy unit) t)))

(defun clear-parts (unit)
  (setf (unit-left unit) (make-number-parts))
  (setf (unit-right unit) (make-number-parts))
  (setf (unit-larger unit) :none))

(defun do-step (unit first second place)
  "cdp p4, first, c0, c0, place, second. The first of them ends any operation."
  (let ((step (list first second place)))
    (cond ((equal step '(0 0 0)) (clear-parts unit))
          ((equal step '(0 0 1)) (compare-parts unit))
          ((equal step '(1 0 1)) (add-parts unit))
          ((equal step '(2 0 1)) (halve-power unit))
          ((equal step '(8 1 0)) (round-parts unit))
          (t (error "no step ~A" step)))

    (setf (unit-is-busy unit) (not (equal step '(0 0 0))))))

(defun pack (is-negative parts)
  (let ((power (number-parts-power parts))
        (sign (if is-negative (ash 1 63) 0)))
    (cond ((or (zerop (number-parts-fraction parts)) (< power 1)) sign)
          ((> power 2046) (logior sign (ash 2047 52)))
          (t (logior sign
                     (ash power 52)
                     (ldb (byte 52 10) (number-parts-fraction parts)))))))

(defparameter *lost* #x7FF8000000000000)
(defparameter *endless* (ash 2047 52))

(defun with-sign (is-negative value)
  (if is-negative (logior (ash 1 63) value) value))

(defun pack-sum (unit)
  (let* ((left (unit-left unit))
         (right (unit-right unit))
         (one (number-parts-kind left))
         (two (number-parts-kind right))
         (same (eq (number-parts-is-negative left) (number-parts-is-negative right)))
         (is-right (eq (unit-larger unit) :right))
         (is-negative (number-parts-is-negative (if is-right right left))))
    (cond ((or (eq one :lost) (eq two :lost)) *lost*)
          ((and (eq one :endless) (eq two :endless) (not same)) *lost*)
          ((eq one :endless) (with-sign (number-parts-is-negative left) *endless*))
          ((eq two :endless) (with-sign (number-parts-is-negative right) *endless*))
          ((and (eq one :zero) (eq two :zero))
           (with-sign (and same (number-parts-is-negative left)) 0))
          ((zerop (number-parts-fraction left)) 0)
          (t (pack is-negative left)))))

(defun pack-scaled (unit nothing endless)
  "A product or a quotient. nothing and endless tell from two kinds what gives 0 or an infinity."
  (let* ((left (unit-left unit))
         (right (unit-right unit))
         (one (number-parts-kind left))
         (two (number-parts-kind right))
         (is-negative (not (eq (number-parts-is-negative left) (number-parts-is-negative right))))
         (is-nothing (funcall nothing one two))
         (is-endless (funcall endless one two)))
    (cond ((or (eq one :lost) (eq two :lost) (and is-nothing is-endless)) *lost*)
          (is-nothing (with-sign is-negative 0))
          (is-endless (with-sign is-negative *endless*))
          (t (pack is-negative left)))))

(defun pack-product (unit)
  (pack-scaled unit
               (lambda (one two) (or (eq one :zero) (eq two :zero)))
               (lambda (one two) (or (eq one :endless) (eq two :endless)))))

(defun pack-quotient (unit)
  (pack-scaled unit
               (lambda (one two) (or (eq one :zero) (eq two :endless)))
               (lambda (one two) (or (eq one :endless) (eq two :zero)))))

(defun pack-root (unit)
  (let* ((left (unit-left unit))
         (is-negative (number-parts-is-negative left)))
    (case (number-parts-kind left)
      (:lost *lost*)
      (:zero (with-sign is-negative 0))
      (:endless (if is-negative *lost* *endless*))
      (t (if is-negative *lost* (pack nil left))))))

(defun read-result (unit code)
  (case code
    (1 (pack-sum unit))
    (5 (pack-product unit))
    (7 (pack-quotient unit))
    (9 (pack-root unit))
    (t (error "no result ~D" code))))

(defun read-middle (unit code place)
  "A read in the middle of an operation."
  (let ((left (number-parts-fraction (unit-left unit)))
        (right (number-parts-fraction (unit-right unit))))
    (cond ((= place 4) (ash left (- code)))
          ((= place 5) (ash right (- code)))
          ((equal (list code place) '(2 1))
           (join-words (find-first-reciprocal unit) (to-word (ash right -31))))
          ((equal (list code place) '(4 1))
           (join-words (find-first-root unit) (ash left -32)))
          (t (error "no read ~D ~D" code place)))))

(defun read-pair (unit code place stays-busy)
  "mrrc p4, or mrrc2 p4 when the unit stays busy. Only the last read may end an operation, since the
data sheet doesn't say what a plain read does in the middle."
  (cond ((and (zerop place) stays-busy) (error "the last read leaves the unit busy"))
        ((zerop place)
         (setf (unit-is-busy unit) nil)
         (read-result unit code))
        ((not stays-busy) (error "a read in the middle can end the operation"))
        (t (read-middle unit code place))))

(defun read-state (unit)
  "mrc2 p4 of the flags. The highest bit says whether the unit is busy."
  (if (unit-is-busy unit) (ash 1 31) 0))
