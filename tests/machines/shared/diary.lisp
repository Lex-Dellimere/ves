;;;; Reads the flights that the rocket's computer has written into its flash.

(defpackage :machine-diary
  (:use :cl :machine-board)
  (:export #:line-time #:line-height #:line-stage #:read-diary))

(in-package :machine-diary)

(defconstant +first-flight+ #x100000 "Where the flights begin in the flash.")
(defconstant +flight-size+ 65536)
(defconstant +places+ 16)
(defconstant +mark+ #xF11E1701)
(defconstant +blank+ #xFFFFFFFF)
(defconstant +line-size+ 16)
(defconstant +first-line+ 4 "The lines before this one hold the number of the flight.")

(defstruct line
  "time is in milliseconds since the launch, and height in metres."
  time
  height
  stage)

(defun read-word (octets place)
  (loop for index below 4
        sum (ash (aref octets (+ place index)) (* 8 index))))

(defun make-signed (word)
  (if (logbitp 31 word) (- word (ash 1 32)) word))

(defun find-number (octets)
  "The number of a flight, or 0 where none is."
  (if (= (read-word octets 0) +mark+)
      (read-word octets 4)
      0))

(defun read-newest (chip)
  "The bytes of the flight with the greatest number."
  (let ((flights (loop for place below +places+
                       collect (read-flash chip
                                           (+ +first-flight+ (* place +flight-size+))
                                           +flight-size+))))
    (reduce (lambda (one other) (if (> (find-number other) (find-number one)) other one))
            flights)))

(defun read-line-at (octets place)
  (make-line :time (read-word octets place)
             :height (/ (make-signed (read-word octets (+ place 4))) 100.0)
             :stage (logand (read-word octets (+ place 12)) 15)))

(defun read-diary (chip)
  "The lines of the newest flight, the earliest first."
  (let ((octets (read-newest chip)))
    (if (zerop (find-number octets))
        '()
        (loop for place from (* +first-line+ +line-size+) below +flight-size+ by +line-size+
              unless (= (read-word octets (+ place 12)) +blank+)
                collect (read-line-at octets place)))))
