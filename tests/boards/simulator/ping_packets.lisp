;;;; Builds and checks the pings that the tests of the USB network card send.

(defpackage :ping-packets
  (:use :cl :octets)
  (:export #:build-ping #:is-internet #:has-same-words #:is-answer-to))

(in-package :ping-packets)

(defconstant +address-size+ 14 "The two card addresses and the kind of a frame.")
(defconstant +front-size+ 20 "The front of an Internet packet.")
(defconstant +message-front+ 8)
(defconstant +first-word+ (+ +address-size+ +front-size+ 4)
  "The number and the data of a ping stand from here on.")
(defconstant +whole-sum+ #xFFFF)

(defun make-exact (&rest numbers)
  (coerce numbers 'octets))

(defparameter *laptop-card* (make-exact 2 0 0 0 7 2))
(defparameter *board-card* (make-exact 2 0 0 0 7 1))
(defparameter *internet-kind* (make-exact 8 0))
(defparameter *addresses* (make-exact 10 7 0 2 10 7 0 1) "The laptop asks the board.")

(defun join-octets (&rest parts)
  (apply #'concatenate 'octets parts))

(defun split-half (number)
  "The two bytes of a number, the highest first."
  (make-exact (ldb (byte 8 8) number) (ldb (byte 8 0) number)))

(defun sum-words (data)
  "The sum of RFC 1071, which is 0xFFFF over data that carries its own right sum."
  (let ((total (loop for octet across data
                     for index from 0
                     sum (if (evenp index) (ash octet 8) octet))))
    (loop while (> total #xFFFF)
          do (setf total (+ (ldb (byte 16 0) total) (ash total -16))))

    total))

(defun put-sum (data place)
  "Writes the sum of the data to a place that holds zeros."
  (replace data (split-half (logxor (sum-words data) #xFFFF)) :start1 place))

(defun build-message (number data)
  (put-sum (join-octets (make-exact 8 0 0 0) (split-half 77) (split-half number) data) 2))

(defun build-front (number size)
  (put-sum (join-octets (make-exact #x45 0)
                        (split-half size)
                        (split-half number)
                        (make-exact 0 0 64 1 0 0)
                        *addresses*)
           10))

(defun build-ping (number data)
  "The frame of a ping with this number and data."
  (let ((message (build-message number data)))
    (join-octets *board-card*
                 *laptop-card*
                 *internet-kind*
                 (build-front number (+ +front-size+ (length message)))
                 message)))

(defun is-internet (frame)
  (equalp (subseq frame 12 14) *internet-kind*))

(defun has-same-words (answer question)
  "Compares the number and the data, which an answer repeats."
  (equalp (subseq answer +first-word+) (subseq question +first-word+)))

(defun is-whole (data)
  (= (sum-words data) +whole-sum+))

(defun is-answer-to (answer question)
  (let ((message (+ +address-size+ +front-size+)))
    (and (>= (length answer) (+ message +message-front+))
         (equalp (subseq answer 0 12) (join-octets *laptop-card* *board-card*))
         (is-whole (subseq answer +address-size+ message))
         (is-whole (subseq answer message))
         (zerop (aref answer message))
         (has-same-words answer question))))
