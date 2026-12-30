;;;; What a word means as a whole number, as steps of 1/65536 and as a float of 32 bits.

(defpackage :word-numbers
  (:use :cl :ves-expected :ves-base/patterns)
  (:export #:is-long #:read-number-word #:read-fixed-word #:read-single-word))

(in-package :word-numbers)

(defparameter *no-value* (mask-word -7))

(defun is-whole (word)
  (match-whole "[+-]?\\d+" word))

(defun is-decimal (word)
  (match-whole "[+-]?(\\d+\\.?\\d*|\\.\\d+)" word))

(defun is-long (word)
  "Whether the word is a whole number with a size below 2 to the 63."
  (and (is-whole word)
       (< (abs (parse-integer word)) (ash 1 63))))

(defun read-number-word (word)
  (if (and (is-whole word)
           (<= (- (ash 1 63)) (parse-integer word) (1- (ash 1 63))))
      (mask-word (parse-integer word))
      *no-value*))

(defun parse-exact (word)
  (let* ((digits (remove-if-not #'digit-char-p word))
         (point (position #\. word))
         (places (if point (- (length word) point 1) 0))
         (size (/ (parse-integer digits) (expt 10 places))))
    (if (char= (char word 0) #\-)
        (- size)
        size)))

(defun read-fixed-word (word)
  (let ((steps (and (is-decimal word)
                    (round (* (parse-exact word) 65536)))))
    (if (and steps (< (1- (- (ash 1 31))) steps (ash 1 31)))
        (mask-word steps)
        *no-value*)))

(defun read-float-value (bits)
  (rational (sb-kernel:make-single-float (read-signed bits 32))))

(defun find-nearest-bits (exact)
  "The float next to the value, the even one of two that are as near."
  (let* ((near (read-single-bits exact))
         (nearest nil)
         (distance nil))
    (loop for bits from (max (1- near) 0) to (1+ near)
          when (< (logand bits #x7FFFFFFF) #x7F800000)
            do (let ((away (abs (- (read-float-value bits) exact))))
                 (when (or (null nearest)
                           (< away distance)
                           (and (= away distance) (evenp bits) (oddp nearest)))
                   (setf nearest bits)
                   (setf distance away))))

    nearest))

(defun read-single-word (word)
  (if (is-decimal word)
      (logior (find-nearest-bits (parse-exact word))
              (if (char= (char word 0) #\-) #x80000000 0))
      *no-value*))
