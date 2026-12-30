;;;; Reads the options that put a device on pins of a board. Each board has its own names for pins.

(defpackage :partner-options
  (:use :cl :options :cut-device :line-chip)
  (:export #:read-cut-device #:read-line-chip))

(in-package :partner-options)

(defun split-words (text)
  (uiop:split-string text :separator ","))

(defun read-bits (text)
  (loop for letter across text
        collect (or (digit-char-p letter 2)
                    (refuse "~A holds more than the bits 0 and 1" text))))

(defun read-cut-device (text read-pin)
  "A partner from DATA,CLOCK,BITS@MS. Read-pin makes the number of a pin from its name."
  (let* ((end (or (position #\@ text) (refuse "~A is no DATA,CLOCK,BITS@MS" text)))
         (words (split-words (subseq text 0 end))))
    (unless (= (length words) 3)
      (refuse "~A is no DATA,CLOCK,BITS@MS" text))

    (destructuring-bind (data clock bits) words
      (connect-cut-device (funcall read-pin data)
                          (funcall read-pin clock)
                          (read-bits bits)
                          (/ (read-number (subseq text (1+ end))) 1000)))))

(defun read-line-chip (text read-pin)
  "A partner from DATA,CLOCK."
  (let ((words (split-words text)))
    (unless (= (length words) 2)
      (refuse "~A is no DATA,CLOCK" text))

    (connect-line-chip (funcall read-pin (first words))
                       (funcall read-pin (second words)))))
