;;;; The instructions of the single precision float unit.

(defpackage :float-decoder
  (:use :cl :words :core-state :core-exceptions :single-floats :instructions)
  (:export #:decode-float-code))

(in-package :float-decoder)

(defun reject-halves (address one two)
  (reject-code address (logior (ash one 16) two)))

(defun read-first-target (one two)
  "The number of the single that an instruction writes."
  (logior (ash (ldb (byte 4 12) two) 1) (ldb (byte 1 6) one)))

(defun read-first-source (one two)
  (logior (ash (ldb (byte 4 0) one) 1) (ldb (byte 1 7) two)))

(defun read-second-source (two)
  (logior (ash (ldb (byte 4 0) two) 1) (ldb (byte 1 5) two)))

;;; Loads, stores and moves

(defun move-singles (core first count place loads)
  (declare (type fixnum place)
           (type (unsigned-byte 8) count))

  (loop repeat count
        for index of-type (unsigned-byte 9) from first
        for at of-type fixnum from place by 4
        do (if loads
               (setf (single core index) (read-memory core (to-word at) 4))
               (write-memory core (to-word at) 4 (single core index)))))

(defun make-float-access (address one two first count)
  "VLDR and VSTR."
  (let* ((base (ldb (byte 4 0) one))
         (size (* 4 (ldb (byte 8 0) two)))
         (step (if (logbitp 7 one) size (- size)))
         (loads (logbitp 4 one))
         (literal-base (find-literal-base address)))
    (declare (type (signed-byte 12) step))

    (action (core)
      (let ((start (if (= base 15) literal-base (register core base))))
        (move-singles core first count (to-word (+ start step)) loads)))))

(defun make-float-list (one two first)
  "VLDM and VSTM."
  (let* ((base (ldb (byte 4 0) one))
         (count (ldb (byte 8 0) two))
         (size (* 4 count))
         (goes-down (logbitp 8 one))
         (writes-back (logbitp 5 one))
         (loads (logbitp 4 one)))
    (action (core)
      (let* ((before (register core base))
             (start (if goes-down (- before size) before)))
        (move-singles core first count start loads)

        (when writes-back
          (setf (register core base) (to-word (if goes-down start (+ before size)))))

        (pass-cycles core count)))))

(defun decode-float-memory (address one two is-double)
  (let ((first (if is-double (ash (ldb (byte 4 12) two) 1) (read-first-target one two))))
    (if (and (logbitp 8 one) (not (logbitp 5 one)))
        (make-float-access address one two first (if is-double 2 1))
        (make-float-list one two first))))

(defun decode-pair-move (one two is-double)
  "VMOV between two registers and two singles."
  (let ((low (ldb (byte 4 12) two))
        (high (ldb (byte 4 0) one))
        (first (if is-double (ash (ldb (byte 4 0) two) 1) (read-second-source two))))
    (if (logbitp 4 one)
        (action (core)
          (setf (register core low) (single core first))
          (setf (register core high) (single core (1+ first))))
        (action (core)
          (setf (single core first) (register core low))
          (setf (single core (1+ first)) (register core high))))))

(defun read-float-status (core target)
  "VMRS. Register 15 stands for the flags of the core."
  (let ((status (float-unit-status (core-float-unit core)))
        (flags (core-flags core)))
    (if (= target 15)
        (setf (flags-negative flags) (ldb (byte 1 31) status)
              (flags-zero flags) (ldb (byte 1 30) status)
              (flags-carry flags) (ldb (byte 1 29) status)
              (flags-overflow flags) (ldb (byte 1 28) status))
        (setf (register core target) status))))

(defun decode-status-move (one two)
  (let ((number (ldb (byte 4 12) two)))
    (if (logbitp 4 one)
        (action (core)
          (read-float-status core number))
        (action (core)
          (setf (float-unit-status (core-float-unit core)) (register core number))))))

(defun decode-single-move (one two)
  "VMOV between a register and a single."
  (let ((number (ldb (byte 4 12) two))
        (place (read-first-source one two)))
    (if (logbitp 4 one)
        (action (core)
          (setf (register core number) (single core place)))
        (action (core)
          (setf (single core place) (register core number))))))

(defun decode-register-move (address one two is-double)
  (let ((kind (ldb (byte 3 5) one)))
    (cond (is-double (reject-halves address one two))
          ((zerop kind) (decode-single-move one two))
          ((and (= kind 7) (= (ldb (byte 4 0) one) 1)) (decode-status-move one two))
          (t (reject-halves address one two)))))

;;; Calculations with three singles

(defun make-calculation (target first second calculate-single)
  "Calculate-single gets both sources and what the target holds."
  (declare (type function calculate-single)
           (type (mod 32) target first second))

  (action (core)
    (setf (single core target)
          (the word (values (funcall calculate-single
                                     (single core first)
                                     (single core second)
                                     (single core target)))))))

(defun multiply-and-add (one two more)
  (add-singles more (multiply-singles one two)))

(defun find-calculation (kind changes)
  "The calculation of a code. Changes says that it flips the sign of a part."
  (ecase kind
    (0 (if changes
           (lambda (one two more) (multiply-and-add (flip-sign one) two more))
           #'multiply-and-add))
    (1 (if changes
           (lambda (one two more) (multiply-and-add (flip-sign one) two (flip-sign more)))
           (lambda (one two more) (multiply-and-add one two (flip-sign more)))))
    (2 (if changes
           (lambda (one two more)
             (declare (ignore more))
             (flip-sign (multiply-singles one two)))
           (lambda (one two more)
             (declare (ignore more))
             (multiply-singles one two))))
    (3 (if changes
           (lambda (one two more)
             (declare (ignore more))
             (add-singles one (flip-sign two)))
           (lambda (one two more)
             (declare (ignore more))
             (add-singles one two))))
    (8 (lambda (one two more)
         (declare (ignore more))
         (divide-singles one two)))
    (9 (if changes
           (lambda (one two more) (fuse-singles (flip-sign one) two (flip-sign more)))
           (lambda (one two more) (fuse-singles one two (flip-sign more)))))
    (10 (if changes
            (lambda (one two more) (fuse-singles (flip-sign one) two more))
            #'fuse-singles))))

;;; Calculations with one single

(defun expand-float (field)
  "The single that 8 bits of an instruction stand for."
  (logior (ash (ldb (byte 1 7) field) 31)
          (if (logbitp 6 field) #x3E000000 #x40000000)
          (ash (ldb (byte 6 0) field) 19)))

(defun make-change (target source change)
  (declare (type function change))

  (action (core)
    (setf (single core target) (the word (values (funcall change (single core source)))))))

(defun make-comparison (target source)
  "VCMP. A source of NIL compares with zero."
  (declare (type (or null (mod 32)) source))

  (action (core)
    (let ((flags (compare-singles (single core target) (if source (single core source) 0))))
      (setf (ldb (byte 4 28) (float-unit-status (core-float-unit core))) flags))))

(defun find-change (kind sort)
  "The change that a code names, or NIL. Sort is the field of two bits in the second half."
  (let ((is-high (= sort 3)))
    (case kind
      (0 (if is-high
             (lambda (bits) (ldb (byte 31 0) (the word bits)))
             #'identity))
      (1 (if is-high #'find-root (lambda (bits) (flip-sign bits))))
      ((6 7) (lambda (bits) (round-single bits is-high)))
      (8 (if is-high
             (lambda (bits) (convert-from-integer (to-signed bits)))
             #'convert-from-integer))
      (12 (lambda (bits) (convert-to-integer bits nil is-high)))
      (13 (lambda (bits) (convert-to-integer bits t is-high)))
      (t nil))))

(defun decode-one-source (address one two target)
  (let* ((kind (ldb (byte 4 0) one))
         (sort (ldb (byte 2 6) two))
         (source (read-second-source two))
         (change (find-change kind sort)))
    (cond ((evenp sort)
           (let ((number (expand-float (logior (ash kind 4) (ldb (byte 4 0) two)))))
             (action (core)
               (setf (single core target) number))))
          ((= kind 4) (make-comparison target source))
          ((= kind 5) (make-comparison target nil))
          (change (make-change target source change))
          (t (reject-halves address one two)))))

;;; Which instruction a code names

(defun is-float-memory (one)
  (or (= (ldb (byte 4 8) one) 13)
      (and (= (ldb (byte 3 9) one) 6)
           (/= (ldb (byte 4 5) one) 2))))

(defun is-choice (one two is-double)
  "VMINNM and VMAXNM."
  (and (= (logand one #xFFB0) #xFE80)
       (not is-double)
       (not (logbitp 4 two))))

(defun decode-choice (one two)
  (let ((wants-smaller (logbitp 6 two)))
    (make-calculation (read-first-target one two)
                      (read-first-source one two)
                      (read-second-source two)
                      (lambda (first second more)
                        (declare (ignore more))
                        (choose-single first second wants-smaller)))))

(defun decode-float-data (address one two is-double)
  (let ((kind (logand (ldb (byte 4 4) one) #xB))
        (target (read-first-target one two)))
    (when (or (= (ldb (byte 4 12) one) 15)
              (and is-double (/= kind 11)))
      (reject-halves address one two))

    (if (= kind 11)
        (decode-one-source address one two target)
        (make-calculation target
                          (read-first-source one two)
                          (read-second-source two)
                          (find-calculation kind (logbitp 6 two))))))

(defun find-float-action (address one two)
  (let ((is-double (logbitp 8 two)))
    (cond ((is-float-memory one) (decode-float-memory address one two is-double))
          ((= (ldb (byte 7 5) one) #x62) (decode-pair-move one two is-double))
          ((is-choice one two is-double) (decode-choice one two))
          ((/= (ldb (byte 4 8) one) 14) (reject-halves address one two))
          ((logbitp 4 two) (decode-register-move address one two is-double))
          (t (decode-float-data address one two is-double)))))

(defun decode-float-code (address one two)
  "The action switches the float state of the core on, or faults while the unit is off."
  (let ((coprocessor (ldb (byte 4 8) two)))
    (unless (or (= coprocessor 10) (= coprocessor 11))
      (raise-fault +no-coprocessor+ nil "an instruction for coprocessor ~D" coprocessor)))

  (let ((act (find-float-action address one two)))
    (declare (type function act))

    (action (core)
      (unless (= (ldb (byte 4 20) (float-unit-access (core-float-unit core))) 15)
        (raise-fault +no-coprocessor+ nil "a float instruction while the unit is off"))

      (setf (core-control core) (logior (core-control core) 4))
      (funcall act core))))
