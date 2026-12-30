;;;; The instructions of 32 bits that load and store. Each decoder gets both halves of a code.

(defpackage :long-memory
  (:use :cl :words :core-state :core-exceptions :instructions)
  (:export #:decode-long-many #:decode-long-pair #:decode-long-access))

(in-package :long-memory)

(defun reject-halves (address one two)
  (reject-code address (logior (ash one 16) two)))

(defun decode-long-many (address one two)
  (let ((kind (ldb (byte 2 7) one)))
    (unless (or (= kind 1) (= kind 2))
      (reject-halves address one two))

    (make-transfer-of-many (ldb (byte 4 0) one)
                           two
                           :loads (logbitp 4 one)
                           :goes-down (= kind 2)
                           :writes-back (logbitp 5 one))))

;;; Pairs of words

(defun find-pair (start step goes-before)
  (declare (type word start)
           (type (signed-byte 12) step))

  (let ((place (to-word (if goes-before (+ start step) start))))
    (unless (zerop (logand place 3))
      (raise-fault +unaligned+ nil "a pair at ~A" (write-hex place)))

    place))

(defun load-pair (core place first second)
  (let ((low (read-memory core place 4))
        (high (read-memory core (to-word (+ place 4)) 4)))
    (setf (register core first) low)
    (setf (register core second) high)))

(defun store-pair (core place first second)
  (write-memory core place 4 (register core first))
  (write-memory core (to-word (+ place 4)) 4 (register core second)))

(defun make-pair-access (address one two)
  "LDRD and STRD."
  (let* ((base (ldb (byte 4 0) one))
         (first (ldb (byte 4 12) two))
         (second (ldb (byte 4 8) two))
         (size (* 4 (ldb (byte 8 0) two)))
         (step (if (logbitp 7 one) size (- size)))
         (goes-before (logbitp 8 one))
         (writes-back (logbitp 5 one))
         (transfer (if (logbitp 4 one) #'load-pair #'store-pair))
         (literal-base (find-literal-base address)))
    (declare (type function transfer))

    (action (core)
      (let* ((start (if (= base 15) literal-base (register core base)))
             (place (find-pair start step goes-before)))
        (pass-cycles core 1)
        (funcall transfer core place first second)

        (when writes-back
          (setf (register core base) (to-word (+ start step))))))))

;;; Jumps through a table, and loads that keep a place for one store

(defun make-table-jump (address base index has-halves)
  (let ((here (+ address 4))
        (size (if has-halves 2 1)))
    (action (core)
      (let* ((start (if (= base 15) here (register core base)))
             (place (to-word (+ start (* (register core index) size)))))
        (setf (register core 15) (to-word (+ here (* 2 (read-memory core place size)))))
        (pass-cycles core 2)))))

(defun make-exclusive-load (base number size step)
  (declare (type (unsigned-byte 10) step))

  (action (core)
    (let ((place (to-word (+ (register core base) step))))
      (setf (register core number) (read-memory core place size))
      (setf (core-monitor core) place))))

(defun make-exclusive-store (base number result size step)
  (declare (type (unsigned-byte 10) step)
           (type (member 1 2 4) size))

  (action (core)
    (let* ((place (to-word (+ (register core base) step)))
           (holds (eql (core-monitor core) place)))
      (setf (core-monitor core) nil)

      (when holds
        (write-memory core place size (ldb (byte (* 8 size) 0) (register core number))))

      (setf (register core result) (if holds 0 1)))))

(defun decode-exclusive-word (one two)
  "LDREX and STREX, with a step in the code."
  (let ((base (ldb (byte 4 0) one))
        (number (ldb (byte 4 12) two))
        (step (* 4 (ldb (byte 8 0) two))))
    (if (logbitp 4 one)
        (make-exclusive-load base number 4 step)
        (make-exclusive-store base number (ldb (byte 4 8) two) 4 step))))

(defun decode-exclusive-part (one two size)
  (let ((base (ldb (byte 4 0) one))
        (number (ldb (byte 4 12) two)))
    (if (logbitp 4 one)
        (make-exclusive-load base number size 0)
        (make-exclusive-store base number (ldb (byte 4 0) two) size 0))))

(defun decode-ordered-access (one two size)
  "LDA and STL, which are plain accesses on one core."
  (let ((base (ldb (byte 4 0) one)))
    (make-access (not (logbitp 4 one))
                 size
                 nil
                 (ldb (byte 4 12) two)
                 (lambda (core)
                   (register core base)))))

(defun decode-single-access (address one two)
  "The accesses whose second half says what they are."
  (ecase (ldb (byte 4 4) two)
    ((4 12) (decode-exclusive-part one two 1))
    ((5 13) (decode-exclusive-part one two 2))
    (14 (decode-exclusive-part one two 4))
    (8 (decode-ordered-access one two 1))
    (9 (decode-ordered-access one two 2))
    (10 (decode-ordered-access one two 4))
    ((0 1 2 3 6 7 11 15) (reject-halves address one two))))

(defun is-table-jump (one two)
  (and (= (ldb (byte 4 4) one) 13)
       (< (ldb (byte 4 4) two) 2)))

(defun decode-long-pair (address one two)
  (cond ((or (logbitp 8 one) (logbitp 5 one)) (make-pair-access address one two))
        ((is-table-jump one two)
         (make-table-jump address (ldb (byte 4 0) one) (ldb (byte 4 0) two) (logbitp 4 two)))
        ((logbitp 7 one) (decode-single-access address one two))
        (t (decode-exclusive-word one two))))

;;; Single registers

(defun make-moving-load (size is-signed number base step goes-before)
  "A load that changes its base register too. The base stays when the load ends in a fault."
  (declare (type (signed-byte 9) step)
           (type (mod 16) base number)
           (type (member 1 2 4) size))

  (action (core)
    (let* ((start (register core base))
           (moved (to-word (+ start step)))
           (value (read-memory core (if goes-before moved start) size)))
      (setf (register core base) moved)

      (handler-bind ((core-fault (lambda (fault)
                                   (declare (ignore fault))
                                   (setf (register core base) start))))
        (write-register core number (if is-signed (extend-sign value (* 8 size)) value))))))

(defun make-moving-store (size number base step goes-before)
  (declare (type (signed-byte 9) step)
           (type (mod 16) base number)
           (type (member 1 2 4) size))

  (action (core)
    (let* ((start (register core base))
           (moved (to-word (+ start step))))
      (when (and (= base 13) (< moved (core-stack-limit core)))
        (stop-run "the stack would run below its limit"))

      (write-memory core
                    (if goes-before moved start)
                    size
                    (ldb (byte (* 8 size) 0) (register core number)))
      (setf (register core base) moved))))

(defun decode-short-step (address one two size is-signed)
  "A step of 8 bits, which may go into the base register."
  (let* ((base (ldb (byte 4 0) one))
         (number (ldb (byte 4 12) two))
         (loads (logbitp 4 one))
         (goes-before (logbitp 10 two))
         (writes-back (logbitp 8 two))
         (step (* (ldb (byte 8 0) two) (if (logbitp 9 two) 1 -1))))
    (declare (type (signed-byte 9) step))

    (cond ((not (or goes-before writes-back)) (reject-halves address one two))
          ((and writes-back loads)
           (make-moving-load size is-signed number base step goes-before))
          (writes-back (make-moving-store size number base step goes-before))
          (t (make-access (not loads) size is-signed number (lambda (core)
                                                              (+ (register core base) step)))))))

(defun decode-long-step (one two size is-signed)
  "A step of 12 bits."
  (let ((base (ldb (byte 4 0) one))
        (step (ldb (byte 12 0) two)))
    (make-access (not (logbitp 4 one))
                 size
                 is-signed
                 (ldb (byte 4 12) two)
                 (lambda (core)
                   (+ (register core base) step)))))

(defun decode-index (address one two size is-signed)
  "A step in a register, shifted by up to 3 places."
  (let ((base (ldb (byte 4 0) one))
        (index (ldb (byte 4 0) two))
        (amount (ldb (byte 2 4) two)))
    (unless (zerop (ldb (byte 5 6) two))
      (reject-halves address one two))

    (make-access (not (logbitp 4 one))
                 size
                 is-signed
                 (ldb (byte 4 12) two)
                 (lambda (core)
                   (+ (register core base) (ash (register core index) amount))))))

(defun decode-literal (address one two size is-signed)
  (let* ((step (ldb (byte 12 0) two))
         (place (+ (find-literal-base address) (if (logbitp 7 one) step (- step)))))
    (make-access nil size is-signed (ldb (byte 4 12) two) (lambda (core)
                                                            (declare (ignore core))
                                                            place))))

(defun make-preload ()
  "A hint to a cache, which this core does not have."
  (action (core)))

(defun decode-long-access (address one two)
  (let ((size (ash 1 (ldb (byte 2 5) one)))
        (loads (logbitp 4 one))
        (is-signed (logbitp 8 one)))
    (cond ((= size 8) (reject-halves address one two))
          ((and loads (= (ldb (byte 4 12) two) 15) (< size 4)) (make-preload))
          ((and loads (= (ldb (byte 4 0) one) 15)) (decode-literal address one two size is-signed))
          ((logbitp 7 one) (decode-long-step one two size is-signed))
          ((logbitp 11 two) (decode-short-step address one two size is-signed))
          (t (decode-index address one two size is-signed)))))
