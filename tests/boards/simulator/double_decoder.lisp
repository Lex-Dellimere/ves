;;;; The instructions that reach the coprocessor for f64 of the RP2350, number 4.

(defpackage :double-decoder
  (:use :cl :words :core-state :instructions :double-unit)
  (:export #:is-double-code #:decode-double-code))

(in-package :double-decoder)

(defun is-double-code (one two)
  (and (= (logand one #xEC00) #xEC00)
       (= (ldb (byte 4 8) two) 4)))

(defun make-pair-move (one two)
  "MCRR, MRRC and MRRC2."
  (let ((low (ldb (byte 4 12) two))
        (high (ldb (byte 4 0) one))
        (code (ldb (byte 4 4) two))
        (place (ldb (byte 4 0) two))
        (stays-busy (logbitp 12 one)))
    (if (logbitp 4 one)
        (action (core)
          (let ((found (read-pair (core-double-unit core) code place stays-busy)))
            (setf (register core low) (ldb (byte 32 0) found))
            (setf (register core high) (ldb (byte 32 32) found))))
        (action (core)
          (write-pair (core-double-unit core)
                      code
                      place
                      (register core low)
                      (register core high))))))

(defun make-step (one two)
  "CDP."
  (let ((first (ldb (byte 4 4) one))
        (second (ldb (byte 3 5) two))
        (place (ldb (byte 4 0) two)))
    (action (core)
      (do-step (core-double-unit core) first second place))))

(defun make-state-read (two)
  "MRC2 of the flags of a comparison."
  (let ((target (ldb (byte 4 12) two)))
    (action (core)
      (setf (register core target) (read-state (core-double-unit core))))))

(defun has-equal-registers (one two)
  (= (ldb (byte 4 12) two) (ldb (byte 4 0) one)))

(defun find-double-action (address one two)
  (let ((is-second-form (logbitp 12 one))
        (is-pair (= (logand one #xEFE0) #xEC40)))
    (cond ((and is-pair (logbitp 4 one) (has-equal-registers one two))
           (reject-code address (logior (ash one 16) two)))
          ((and is-pair (or (logbitp 4 one) (not is-second-form)))
           (make-pair-move one two))
          ((and (= (logand one #xFF0F) #xEE00) (= (logand two #xF010) 0))
           (make-step one two))
          ((and (= one #xFE10) (= (logand two #x00FF) #x30))
           (make-state-read two))
          (t (reject-code address (logior (ash one 16) two))))))

(defun check-access (core)
  "Bits 8 and 9 of CPACR open the coprocessor."
  (unless (and (core-double-unit core)
               (= (ldb (byte 2 8) (float-unit-access (core-float-unit core))) 3))
    (raise-fault +no-coprocessor+ nil "an instruction for coprocessor 4 while it is closed")))

(defun decode-double-code (address one two)
  (let ((act (find-double-action address one two)))
    (declare (type function act))

    (action (core)
      (check-access core)
      (funcall act core))))
