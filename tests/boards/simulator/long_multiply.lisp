;;;; The instructions of 32 bits that multiply and divide.

(defpackage :long-multiply
  (:use :cl :words :core-state :instructions)
  (:export #:decode-multiply #:decode-long-multiply))

(in-package :long-multiply)

(defun reject-halves (address one two)
  (reject-code address (logior (ash one 16) two)))

(declaim (inline read-half multiply-signed multiply-unsigned))

(defun read-half (value takes-top)
  "One half of a word, as a signed number."
  (declare (type word value))
  (read-signed (if takes-top (ash value -16) value) 16))

(defun multiply-signed (one two)
  (declare (type word one two))
  (* (to-signed one) (to-signed two)))

(defun multiply-unsigned (one two)
  (declare (type word one two))
  (* one two))

(defun add-products-of-halves (one two crosses subtracts)
  "The product of the low halves, and that of the high halves added or taken away."
  (declare (type word one two))

  (let* ((other (if crosses (rotate-right two 16) two))
         (low (* (read-half one nil) (read-half other nil)))
         (high (* (read-half one t) (read-half other t))))
    (if subtracts (- low high) (+ low high))))

;;; Results of 32 bits. Each calculation gets both factors and the number to add.

(defun make-product (one two more target calculate-result)
  "Register 15 as the number to add means none."
  (declare (type function calculate-result))

  (action (core)
    (setf (register core target)
          (funcall calculate-result
                   (register core one)
                   (register core two)
                   (if (= more 15) 0 (register core more))))))

(defun make-watched-product (one two more target calculate-product)
  "A signed product and sum that notes in Q when it leaves 32 bits."
  (declare (type function calculate-product))

  (action (core)
    (let* ((product (funcall calculate-product (register core one) (register core two)))
           (added (if (= more 15) 0 (to-signed (register core more))))
           (total (+ (the (signed-byte 48) product) added)))
      (unless (typep total '(signed-byte 32))
        (setf (flags-saturated (core-flags core)) 1))

      (setf (register core target) (to-word total)))))

(defun add-product (one two more)
  (declare (type word one two more))
  (ldb (byte 32 0) (+ (* one two) more)))

(defun subtract-product (one two more)
  (declare (type word one two more))
  (ldb (byte 32 0) (- more (* one two))))

(defun find-top-product (rounds subtracts)
  "The high word of a sum with a product of 64 bits."
  (let ((rounding (if rounds (ash 1 31) 0)))
    (lambda (one two more)
      (let ((product (multiply-signed one two))
            (base (ash (to-signed more) 32)))
        (ldb (byte 32 32) (+ base (if subtracts (- product) product) rounding))))))

(defun add-differences (one two more)
  "USADA8."
  (declare (type word one two more))

  (let ((total more))
    (dotimes (index 4 (ldb (byte 32 0) total))
      (incf total (abs (- (ldb (byte 8 (* 8 index)) one) (ldb (byte 8 (* 8 index)) two)))))))

(defun find-product-of-halves (sort)
  "SMLAxy: bit 1 takes the top of the first factor, and bit 0 that of the second."
  (let ((first-top (logbitp 1 sort))
        (second-top (logbitp 0 sort)))
    (lambda (one two)
      (* (read-half one first-top) (read-half two second-top)))))

(defun find-product-with-half (sort)
  "SMLAWy."
  (let ((takes-top (logbitp 0 sort)))
    (lambda (one two)
      (declare (type word one two))
      (ash (* (to-signed one) (read-half two takes-top)) -16))))

(defun find-dual-product (crosses subtracts)
  "SMLAD and SMLSD."
  (lambda (one two)
    (add-products-of-halves one two crosses subtracts)))

(defun decode-multiply (one two)
  (let* ((first (ldb (byte 4 0) one))
         (second (ldb (byte 4 0) two))
         (more (ldb (byte 4 12) two))
         (target (ldb (byte 4 8) two))
         (sort (ldb (byte 4 4) two))
         (is-odd (oddp sort)))
    (flet ((plain (calculate-result)
             (make-product first second more target calculate-result))
           (watched (calculate-product)
             (make-watched-product first second more target calculate-product)))
      (ecase (ldb (byte 3 4) one)
        (0 (plain (if (= sort 1) #'subtract-product #'add-product)))
        (1 (watched (find-product-of-halves sort)))
        (2 (watched (find-dual-product is-odd nil)))
        (3 (watched (find-product-with-half sort)))
        (4 (watched (find-dual-product is-odd t)))
        (5 (plain (find-top-product is-odd nil)))
        (6 (plain (find-top-product is-odd t)))
        (7 (plain #'add-differences))))))

;;; Divisions, and results of 64 bits

(defun make-division (one two target divide)
  "A division by zero gives 0."
  (declare (type function divide))

  (action (core)
    (let ((divisor (register core two)))
      (pass-cycles core 8)
      (setf (register core target)
            (if (zerop divisor) 0 (funcall divide (register core one) divisor))))))

(defun divide-signed (one two)
  (to-word (truncate (to-signed one) (to-signed two))))

(defun divide-unsigned (one two)
  (declare (type word one two))
  (values (truncate one two)))

(defun make-long-product (one two low high calculate-total)
  "Calculate-total gets both factors and what stood in the two registers of the result."
  (declare (type function calculate-total))

  (action (core)
    (let ((total (funcall calculate-total
                          (register core one)
                          (register core two)
                          (register core low)
                          (register core high))))
      (declare (type integer total))
      (setf (register core low) (ldb (byte 32 0) total))
      (setf (register core high) (ldb (byte 32 32) total)))))

(defun join-words (low high)
  (declare (type word low high))
  (logior (ash high 32) low))

(defun find-long-total (kind sort)
  "The calculation that a long multiplication names, or NIL."
  (flet ((add-to-pair (multiply)
           (lambda (one two low high)
             (+ (funcall multiply one two) (join-words low high)))))
    (cond ((= kind 0) (lambda (one two low high)
                        (declare (ignore low high))
                        (multiply-signed one two)))
          ((= kind 2) (lambda (one two low high)
                        (declare (ignore low high))
                        (multiply-unsigned one two)))
          ((and (= kind 4) (= sort 0)) (add-to-pair #'multiply-signed))
          ((and (= kind 6) (= sort 0)) (add-to-pair #'multiply-unsigned))
          ((and (= kind 6) (= sort 6)) (lambda (one two low high)
                                         (+ (multiply-unsigned one two) low high)))
          ((and (= kind 4) (= (ash sort -2) 2)) (add-to-pair (find-product-of-halves sort)))
          ((and (<= 4 kind 5) (= (ash sort -1) 6))
           (add-to-pair (find-dual-product (oddp sort) (= kind 5))))
          (t nil))))

(defun decode-division (address one two divide)
  (unless (= (ldb (byte 4 4) two) 15)
    (reject-halves address one two))

  (make-division (ldb (byte 4 0) one) (ldb (byte 4 0) two) (ldb (byte 4 8) two) divide))

(defun decode-long-product (address one two)
  (let ((calculate-total (find-long-total (ldb (byte 3 4) one) (ldb (byte 4 4) two))))
    (unless calculate-total
      (reject-halves address one two))

    (make-long-product (ldb (byte 4 0) one)
                       (ldb (byte 4 0) two)
                       (ldb (byte 4 12) two)
                       (ldb (byte 4 8) two)
                       calculate-total)))

(defun decode-long-multiply (address one two)
  (case (ldb (byte 3 4) one)
    (1 (decode-division address one two #'divide-signed))
    (3 (decode-division address one two #'divide-unsigned))
    (t (decode-long-product address one two))))
