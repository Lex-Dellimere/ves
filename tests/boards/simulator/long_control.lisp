;;;; The instructions of 32 bits that jump, wait for memory, and reach the special registers.

(defpackage :long-control
  (:use :cl :words :core-state :instructions)
  (:export #:decode-control))

(in-package :long-control)

(defun reject-halves (address one two)
  (reject-code address (logior (ash one 16) two)))

;;; Jumps

(defun read-far-step (one two)
  "The step of 25 bits. Two of them are kept as whether they differ from the sign."
  (let* ((sign (ldb (byte 1 10) one))
         (first (logxor 1 (ldb (byte 1 13) two) sign))
         (second (logxor 1 (ldb (byte 1 11) two) sign)))
    (read-signed (logior (ash sign 24)
                         (ash first 23)
                         (ash second 22)
                         (ash (ldb (byte 10 0) one) 12)
                         (ash (ldb (byte 11 0) two) 1))
                 25)))

(defun make-call (address step)
  (let ((target (to-word (+ address 4 step)))
        (link (logior (+ address 4) 1)))
    (action (core)
      (setf (register core 14) link)
      (setf (register core 15) target)
      (pass-cycles core 1))))

(defun decode-far-jump (address one two)
  (unless (logbitp 12 two)
    (reject-halves address one two))

  (if (logbitp 14 two)
      (make-call address (read-far-step one two))
      (make-jump address (read-far-step one two))))

(defun read-near-step (one two)
  "The step of 21 bits of a jump with a condition."
  (read-signed (logior (ash (ldb (byte 1 10) one) 20)
                       (ash (ldb (byte 1 11) two) 19)
                       (ash (ldb (byte 1 13) two) 18)
                       (ash (ldb (byte 6 0) one) 12)
                       (ash (ldb (byte 11 0) two) 1))
               21))

(defun make-conditional-jump (address condition step)
  (let ((target (to-word (+ address 4 step))))
    (action (core)
      (when (test-condition (core-flags core) condition)
        (setf (register core 15) target)
        (pass-cycles core 1)))))

;;; Barriers

(defun finish-stores (core)
  "A DSB empties the write buffer. One more instruction may run before the fault is taken."
  (let ((late (record-late (core-record core)))
        (next (1+ (progress-executed (core-progress core)))))
    (when late
      (setf (late-fault-due late) (min (late-fault-due late) next))
      (setf (late-fault-is-flushed late) t))))

(defun fetch-again (core)
  "After an ISB the core takes at once what a DSB has brought."
  (let ((late (record-late (core-record core))))
    (when (and late (late-fault-is-flushed late))
      (setf (late-fault-due late) (progress-executed (core-progress core))))))

(defun decode-barrier (address one two)
  (case (ldb (byte 4 4) two)
    (2 (action (core)
         (setf (core-monitor core) nil)))
    (4 (action (core)
         (finish-stores core)))
    (5 (action (core)))
    (6 (action (core)
         (fetch-again core)))
    (t (reject-halves address one two))))

;;; Special registers

(defun write-plain-flags (core value)
  "A program may write its flags. Inside an exception the write does nothing here."
  (when (zerop (current-exception core))
    (write-flags (core-flags core) value))

  (setf (flags-block-state (core-flags core)) 0))

(defun raise-basepri (masks level)
  "BASEPRI_MAX, which only makes the mask more urgent."
  (when (and (plusp level)
             (or (zerop (masks-basepri masks)) (< level (masks-basepri masks))))
    (setf (masks-basepri masks) level)))

(defun write-control (core value)
  (setf (core-control core) (ldb (byte 4 0) value))

  (when (logbitp 1 value)
    (stop-run "the program uses the process stack, which the simulator does not hold")))

(defun write-stack-limit (core value)
  (unless (core-is-v8 core)
    (stop-run "a write to the special register 10"))

  (setf (core-stack-limit core) (logandc2 value 7)))

(defun check-stack-pointer (value)
  (unless (zerop (ldb (byte 2 0) value))
    (stop-run "the stack pointer is no multiple of 4"))

  value)

(defun write-special (core number value)
  (let ((masks (core-masks core)))
    (case number
      ((0 1 2 3) (write-plain-flags core value))
      (8 (setf (register core 13) (check-stack-pointer value)))
      (9 (setf (core-process-stack core) (check-stack-pointer value)))
      (10 (write-stack-limit core value))
      (16 (hold-interrupts core (ldb (byte 1 0) value)))
      (17 (setf (masks-basepri masks) (logand value #xF0)))
      (18 (raise-basepri masks (logand value #xF0)))
      (19 (setf (masks-faultmask masks) (ldb (byte 1 0) value)))
      (20 (write-control core value))
      (t (stop-run "a write to the special register ~D" number)))))

(defun read-program-state (core number)
  "The registers APSR, IPSR and their joined forms."
  (logior (if (< number 4) (logand (read-flags core) #xF80F0000) 0)
          (if (oddp number) (current-exception core) 0)))

(defun read-stack-limit (core)
  (unless (core-is-v8 core)
    (stop-run "a read of the special register 10"))

  (core-stack-limit core))

(defun read-special (core number)
  (let ((masks (core-masks core)))
    (case number
      ((0 1 2 3 4 5 6 7) (read-program-state core number))
      (8 (register core 13))
      (9 (core-process-stack core))
      (10 (read-stack-limit core))
      (16 (masks-primask masks))
      ((17 18) (masks-basepri masks))
      (19 (masks-faultmask masks))
      (20 (core-control core))
      (t (stop-run "a read of the special register ~D" number)))))

(defun make-special-write (number source)
  "MSR."
  (action (core)
    (write-special core number (register core source))))

(defun make-special-read (number target)
  "MRS."
  (action (core)
    (setf (register core target) (read-special core number))))

(defun decode-control (address one two)
  (let ((condition (ldb (byte 4 6) one))
        (number (ldb (byte 8 0) two)))
    (if (or (logbitp 12 two) (logbitp 14 two))
        (decode-far-jump address one two)
        (if (< condition 14)
            (make-conditional-jump address condition (read-near-step one two))
            (case (ldb (byte 7 4) one)
              ((#x38 #x39) (make-special-write number (ldb (byte 4 0) one)))
              ((#x3E #x3F) (make-special-read number (ldb (byte 4 8) two)))
              (#x3A (make-hint number))
              (#x3B (decode-barrier address one two))
              (t (reject-halves address one two)))))))
