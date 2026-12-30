;;;; A model of a RISC-V processor that follows every byte of the input through a Linux program.

(defpackage :riscv-machine
  (:use :cl :riscv-expansion :marked-memory :riscv-image)
  (:export #:leak #:leak-place #:run #:run-written #:run-step-count #:follow-input))

(in-package :riscv-machine)

(defparameter *stack-top* #x7FFF0000)

(defparameter *most-steps* 20000000)

(defparameter *write-call* 64)

(defparameter *read-call* 63)

(defparameter *exit-call* 94)

(defparameter *missing-call* -38)

(define-condition leak (error)
  ((use :initarg :use :reader leak-use)
   (place :initarg :place :reader leak-place))
  (:report (lambda (leak stream)
             (format stream "~a at #x~x depends on the input" (leak-use leak) (leak-place leak)))))

(defstruct registers
  "A mark says that the value was made from the input."
  (numbers (make-array 32 :initial-element 0))
  (marks (make-array 32 :initial-element nil)))

(defstruct process
  "The input that is left, the output so far, and whether the program has ended."
  input
  (output (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
  has-ended)

(defstruct machine
  "The width is 32 or 64 bits."
  width
  place
  memory
  process
  (registers (make-registers)))

(defstruct run
  written
  step-count)

(defun register-value (machine register)
  (aref (registers-numbers (machine-registers machine)) register))

(defun has-mark (machine register)
  (aref (registers-marks (machine-registers machine)) register))

(defun keep-value (machine register value is-marked)
  "Register 0 stays 0."
  (unless (zerop register)
    (let ((registers (machine-registers machine)))
      (setf (aref (registers-numbers registers) register)
            (ldb (byte (machine-width machine) 0) value))
      (setf (aref (registers-marks registers) register) is-marked))))

(defun need-plain (machine use &rest registers)
  "What the time depends on may not come from the input."
  (when (some (lambda (register) (has-mark machine register)) registers)
    (error 'leak :use use :place (machine-place machine))))

(defun find-target (code)
  (ldb (byte 5 7) code))

(defun find-kind (code)
  (ldb (byte 3 12) code))

(defun find-one (code)
  (ldb (byte 5 15) code))

(defun find-two (code)
  (ldb (byte 5 20) code))

(defun find-number (code)
  (read-signed (ash code -20) 12))

(defun add-to-register (machine register distance)
  "An address, which wraps at the width."
  (ldb (byte (machine-width machine) 0) (+ (register-value machine register) distance)))

(defun widen-word (machine value width)
  "On a wide processor a result of 32 bits fills the register with its sign."
  (if (< width (machine-width machine))
      (read-signed value width)
      value))

(defun calculate (kind left right width is-other-form)
  "What the arithmetic unit gives. The other form subtracts, or shifts with the sign."
  (let ((distance (logand right (1- width)))
        (low-bits (ldb (byte width 0) left)))
    (ecase kind
      (0 (if is-other-form (- left right) (+ left right)))
      (1 (ash low-bits distance))
      (2 (if (< (read-signed left width) (read-signed right width)) 1 0))
      (3 (if (< left right) 1 0))
      (4 (logxor left right))
      (5 (ash (if is-other-form (read-signed left width) low-bits) (- distance)))
      (6 (logior left right))
      (7 (logand left right)))))

(defun divide (kind left right width)
  "A division by 0 gives all bits, and its rest is the left side."
  (let* ((is-signed (evenp kind))
         (one (if is-signed (read-signed left width) (ldb (byte width 0) left)))
         (two (if is-signed (read-signed right width) (ldb (byte width 0) right))))
    (multiple-value-bind (quotient rest)
        (if (zerop two) (values -1 one) (truncate one two))
      (if (< kind 6) quotient rest))))

(defun multiply (kind left right width)
  (let ((signed-left (read-signed left width))
        (signed-right (read-signed right width))
        (plain-left (ldb (byte width 0) left))
        (plain-right (ldb (byte width 0) right)))
    (ecase kind
      (0 (* signed-left signed-right))
      (1 (ash (* signed-left signed-right) (- width)))
      (2 (ash (* signed-left plain-right) (- width)))
      (3 (ash (* plain-left plain-right) (- width))))))

(defun run-calculation (machine code width)
  "Two registers go into a third."
  (let* ((one (find-one code))
         (two (find-two code))
         (kind (find-kind code))
         (left (register-value machine one))
         (right (register-value machine two))
         (value (cond
                  ((/= (ash code -25) 1) (calculate kind left right width (logbitp 30 code)))
                  ((< kind 4) (multiply kind left right width))
                  (t (need-plain machine "a division" one two)
                     (divide kind left right width)))))
    (keep-value machine
                (find-target code)
                (widen-word machine value width)
                (or (has-mark machine one) (has-mark machine two)))))

(defun run-number-calculation (machine code width)
  "A register and a number in the instruction go into a register."
  (let* ((one (find-one code))
         (kind (find-kind code))
         (is-shift (member kind '(1 5)))
         (number (if is-shift
                     (ldb (byte (integer-length (1- width)) 20) code)
                     (ldb (byte (machine-width machine) 0) (find-number code))))
         (value (calculate kind
                           (register-value machine one)
                           number
                           width
                           (and (= kind 5) (logbitp 30 code)))))
    (keep-value machine
                (find-target code)
                (widen-word machine value width)
                (has-mark machine one))))

(defun run-load (machine code)
  (let* ((one (find-one code))
         (kind (find-kind code))
         (size (ash 1 (logand kind 3))))
    (need-plain machine "a load address" one)

    (multiple-value-bind (number is-marked)
        (load-number (machine-memory machine)
                     (add-to-register machine one (find-number code))
                     size)
      (keep-value machine
                  (find-target code)
                  (if (logbitp 2 kind) number (read-signed number (* 8 size)))
                  is-marked))))

(defun run-store (machine code)
  (let ((one (find-one code))
        (two (find-two code))
        (distance (read-signed (logior (ash (ash code -25) 5) (find-target code)) 12)))
    (need-plain machine "a store address" one)
    (store-number (machine-memory machine)
                  (add-to-register machine one distance)
                  (ash 1 (find-kind code))
                  (register-value machine two)
                  (has-mark machine two))))

(defun find-jump-distance (code)
  (read-signed (logior (ash (ldb (byte 1 31) code) 20)
                       (ash (ldb (byte 8 12) code) 12)
                       (ash (ldb (byte 1 20) code) 11)
                       (ash (ldb (byte 10 21) code) 1))
               21))

(defun find-branch-distance (code)
  (read-signed (logior (ash (ldb (byte 1 31) code) 12)
                       (ash (ldb (byte 1 7) code) 11)
                       (ash (ldb (byte 6 25) code) 5)
                       (ash (ldb (byte 4 8) code) 1))
               13))

(defun is-taken (kind left right width)
  "The odd kinds are the opposite of the even ones before them."
  (let ((holds (ecase (ash kind -1)
                 (0 (= left right))
                 (2 (< (read-signed left width) (read-signed right width)))
                 (3 (< left right)))))
    (if (oddp kind) (not holds) holds)))

(defun run-branch (machine code next-place)
  "The place at which the program goes on."
  (let ((one (find-one code))
        (two (find-two code)))
    (need-plain machine "a branch" one two)

    (if (is-taken (find-kind code)
                  (register-value machine one)
                  (register-value machine two)
                  (machine-width machine))
        (+ (machine-place machine) (find-branch-distance code))
        next-place)))

(defun run-register-jump (machine code next-place)
  (let ((one (find-one code)))
    (need-plain machine "a jump" one)

    (let ((goal (logandc2 (add-to-register machine one (find-number code)) 1)))
      (keep-value machine (find-target code) next-place nil)

      goal)))

(defun run-near-jump (machine code next-place)
  (keep-value machine (find-target code) next-place nil)

  (+ (machine-place machine) (find-jump-distance code)))

(defun give-input (machine place most)
  "What a read does. All that comes in gets a mark."
  (let* ((process (machine-process machine))
         (input (process-input process))
         (count (min most (length input))))
    (dotimes (index count)
      (write-byte-at (machine-memory machine) (+ place index) (aref input index) t))

    (setf (process-input process) (subseq input count))

    count))

(defun take-output (machine place size)
  (dotimes (index size size)
    (vector-push-extend (read-byte-at (machine-memory machine) (+ place index))
                        (process-output (machine-process machine)))))

(defun run-system-call (machine code)
  (unless (= code #x73)
    (error "the program stops itself at #x~x" (machine-place machine)))

  (need-plain machine "a system call" 17)

  (let ((call (register-value machine 17)))
    (if (= call *exit-call*)
        (setf (process-has-ended (machine-process machine)) t)
        (let ((place (register-value machine 11))
              (size (register-value machine 12)))
          (need-plain machine "an argument of a system call" 10 11 12)
          (keep-value machine
                      10
                      (cond
                        ((= call *write-call*) (take-output machine place size))
                        ((= call *read-call*) (give-input machine place size))
                        (t *missing-call*))
                      nil)))))

(defun run-upper-number (machine code base)
  (keep-value machine
              (find-target code)
              (+ base (read-signed (logandc2 code #xFFF) 32))
              nil))

(defun run-instruction (machine code next-place)
  "The place at which the program goes on."
  (let ((width (machine-width machine)))
    (case (ldb (byte 7 0) code)
      (#x6F (run-near-jump machine code next-place))
      (#x67 (run-register-jump machine code next-place))
      (#x63 (run-branch machine code next-place))
      (t (ecase (ldb (byte 7 0) code)
           (#x37 (run-upper-number machine code 0))
           (#x17 (run-upper-number machine code (machine-place machine)))
           (#x03 (run-load machine code))
           (#x23 (run-store machine code))
           (#x13 (run-number-calculation machine code width))
           (#x1B (run-number-calculation machine code 32))
           (#x33 (run-calculation machine code width))
           (#x3B (run-calculation machine code 32))
           (#x73 (run-system-call machine code)))
         next-place))))

(defun run-step (machine)
  (let* ((memory (machine-memory machine))
         (place (machine-place machine))
         (half (load-number memory place 2))
         (is-whole (= (logand half 3) 3))
         (code (if is-whole
                   (load-number memory place 4)
                   (expand-instruction half (= (machine-width machine) 64)))))
    (setf (machine-place machine)
          (run-instruction machine code (+ place (if is-whole 4 2))))))

(defun lay-out-arguments (machine words)
  "The count of the words, the place of each, and the words themselves, from the stack pointer on."
  (let* ((memory (machine-memory machine))
         (size (/ (machine-width machine) 8))
         (text-place (+ *stack-top* (* size (+ 8 (length words))))))
    (store-number memory *stack-top* size (length words) nil)

    (loop for word in words
          for place from (+ *stack-top* size) by size
          do (store-number memory place size text-place nil)
             (loop for letter across word
                   do (write-byte-at memory text-place (char-code letter) nil)
                      (incf text-place))
             (incf text-place))

    (keep-value machine 2 *stack-top* nil)))

(defun start-machine (image-bytes input words)
  (let* ((image (read-image image-bytes))
         (memory (make-memory))
         (machine (make-machine :width (if (image-is-wide image) 64 32)
                                :place (image-entry image)
                                :memory memory
                                :process (make-process :input input))))
    (load-image image memory)
    (lay-out-arguments machine words)

    machine))

(defun follow-input (image-bytes input &optional (words '("program")))
  "Runs the program to its end. A leak is a time that depends on the input."
  (let* ((machine (start-machine image-bytes input words))
         (process (machine-process machine)))
    (loop for step-count from 1 to *most-steps*
          do (run-step machine)
          until (process-has-ended process)
          finally (if (process-has-ended process)
                      (return (make-run :written (process-output process)
                                        :step-count step-count))
                      (error "the program takes more than ~d steps" *most-steps*)))))
