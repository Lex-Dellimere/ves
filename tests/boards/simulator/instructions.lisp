;;;; What the decoders of short and long instructions share. A decoder gives an action, which is a
;;;; function that carries the instruction out on a core.

(defpackage :instructions
  (:use :cl :words :core-state :core-exceptions)
  (:export #:action #:reject-code #:find-literal-base
           #:make-load #:make-signed-load #:make-store #:make-access #:make-transfer-of-many
           #:make-jump #:make-hint #:keep-in-range #:calculate))

(in-package :instructions)

(defmacro action ((core) &body body)
  "A function of the core whose result nobody uses."
  `(lambda (,core)
     (declare (type core ,core)
              (ignorable ,core)
              (optimize (speed 1) (safety 1) (debug 0)))
     ,@body
     nil))

(defun reject-code (address code)
  (raise-fault +undefined+ nil "the undefined instruction ~(~x~) at ~A" code (write-hex address)))

(defun find-literal-base (address)
  "The value of register 15 in an address that an instruction works out."
  (logandc2 (+ address 4) 3))

;;; Loads and stores. Find-place gives the address, which may still leave the 32 bits.

(defun make-load (size number find-place)
  (declare (type function find-place)
           (type (mod 16) number))

  (action (core)
    (let ((place (to-word (the fixnum (funcall find-place core)))))
      (write-register core number (read-memory core place size)))))

(defun make-signed-load (size number find-place)
  (declare (type function find-place)
           (type (mod 16) number)
           (type (member 1 2 4) size))

  (action (core)
    (let ((place (to-word (the fixnum (funcall find-place core)))))
      (write-register core number (extend-sign (read-memory core place size) (* size 8))))))

(defun make-store (size number find-place)
  (declare (type function find-place)
           (type (mod 16) number)
           (type (member 1 2 4) size))

  (action (core)
    (let ((place (to-word (the fixnum (funcall find-place core)))))
      (write-memory core place size (ldb (byte (* size 8) 0) (register core number))))))

(defun make-access (stores size is-signed number find-place)
  (cond (stores (make-store size number find-place))
        (is-signed (make-signed-load size number find-place))
        (t (make-load size number find-place))))

;;; Lists of registers

(defun list-registers (field)
  (loop for number from 0 below 16
        when (logbitp number field)
          collect number))

(defun load-many (core numbers start values)
  "Reads all words before it changes a register, since a fault in the middle leaves them alone."
  (declare (type (simple-array word (16)) values)
           (type fixnum start))

  (loop for nil in numbers
        for index of-type (mod 17) from 0
        do (setf (aref values index) (read-memory core (to-word (+ start (* index 4))) 4))))

(defun find-start (before step)
  "The lowest address of a list of registers."
  (declare (type word before)
           (type (integer -64 64) step))

  (let ((start (+ before step)))
    (unless (zerop (logand start 3))
      (raise-fault +unaligned+ nil
                   "a list of registers at an address that is no multiple of 4"))

    start))

(defun check-stack (core base start)
  (declare (type (signed-byte 34) start))
  (when (and (= base 13) (< (to-word start) (core-stack-limit core)))
    (stop-run "the stack would reach ~A, below its limit" (write-hex start))))

(defun make-load-of-many (base numbers first-step last-step)
  "The steps lead from the base to the lowest address, and to what the base holds afterwards. The
base stays when last-step is NIL."
  (declare (type (integer -64 64) first-step)
           (type (or null (integer -64 64)) last-step))

  (let ((count (length numbers)))
    (action (core)
      (let* ((before (register core base))
             (start (find-start before first-step))
             (values (make-array 16 :element-type 'word :initial-element 0)))
        (declare (dynamic-extent values))
        (pass-cycles core count)
        (load-many core numbers start values)

        (when last-step
          (setf (register core base) (to-word (+ before last-step))))

        (loop for number of-type (mod 16) in numbers
              for index of-type (mod 17) from 0
              do (if (= number 15)
                     (branch-to core (aref values index))
                     (setf (register core number) (aref values index))))))))

(defun make-store-of-many (base numbers first-step last-step)
  (declare (type (integer -64 64) first-step)
           (type (or null (integer -64 64)) last-step))

  (let ((count (length numbers)))
    (action (core)
      (let* ((before (register core base))
             (start (find-start before first-step)))
        (pass-cycles core count)
        (check-stack core base start)

        (loop for number of-type (mod 16) in numbers
              for place of-type fixnum from start by 4
              do (write-memory core (to-word place) 4 (register core number)))

        (when last-step
          (setf (register core base) (to-word (+ before last-step))))))))

(defun make-transfer-of-many (base field &key loads goes-down writes-back)
  "Moves the registers of a field to or from the words above a base, or below it."
  (let* ((numbers (list-registers field))
         (size (* 4 (length numbers)))
         (first-step (if goes-down (- size) 0))
         (last-step (and writes-back (if goes-down (- size) size))))
    (if loads
        (make-load-of-many base numbers first-step last-step)
        (make-store-of-many base numbers first-step last-step))))

;;; Jumps and hints

(defun make-jump (address step)
  "A jump to an address so many bytes behind the instruction after the next."
  (let ((target (to-word (+ address 4 step))))
    (action (core)
      (setf (register core 15) target)
      (pass-cycles core 1))))

(defun make-hint (kind)
  "WFE and WFI let the core wait. The other hints do nothing."
  (let ((waits (or (= kind 2) (= kind 3))))
    (action (core)
      (when waits
        (setf (progress-is-waiting (core-progress core)) t)))))

;;; Calculations

(defun keep-in-range (core value size is-unsigned)
  "Holds a value inside a number of bits, and notes in Q that it did not fit."
  (declare (type (signed-byte 62) value)
           (type (integer 0 32) size))

  (let* ((low (if is-unsigned 0 (- (ash 1 (1- size)))))
         (high (1- (if is-unsigned (ash 1 size) (ash 1 (1- size)))))
         (held (max low (min high value))))
    (unless (= held value)
      (setf (flags-saturated (core-flags core)) 1))

    (to-word held)))

(defun calculate-bits (kind one two)
  (declare (type word one two))

  (case kind
    (0 (logand one two))
    (1 (logandc2 one two))
    (2 (logior one two))
    (3 (logior one (invert-word two)))
    (4 (logxor one two))
    (t (raise-fault +undefined+ nil "calculation ~D" kind))))

(defun calculate-sum (kind one two carry)
  (declare (type word one two))

  (case kind
    (8 (add-with-carry one two 0))
    (10 (add-with-carry one two carry))
    (11 (add-with-carry one (invert-word two) carry))
    (13 (add-with-carry one (invert-word two) 1))
    (14 (add-with-carry (invert-word one) two 1))
    (t (raise-fault +undefined+ nil "calculation ~D" kind))))

(defun calculate (core kind one two carry keeps-flags)
  "Does the calculation that a 4 bit code of the long forms names. Carry comes from the shift of
the second number, and goes into the flags where the calculation has none of its own."
  (declare (type core core)
           (type (mod 16) kind)
           (type word one two)
           (type bit carry))

  (if (< kind 8)
      (let ((result (calculate-bits kind one two)))
        (when keeps-flags
          (update-signs core result)
          (setf (flags-carry (core-flags core)) carry))

        result)
      (multiple-value-bind (result carry overflow)
          (calculate-sum kind one two (flags-carry (core-flags core)))
        (when keeps-flags
          (update-sums core result carry overflow))

        result)))
