;;;; A misuse of the library beside the right program, and lines that many of them share.

(defpackage :misuses
  (:use :cl)
  (:export #:misuse #:make-misuse #:misuse-name #:misuse-code #:misuse-right #:misuse-wrong
           #:*moved* #:*sealed* #:*broken* #:*other-type* #:*unused* #:*secret* #:*no-proof*
           #:write-zeros #:write-secret-bytes))

(in-package :misuses)

(defstruct (misuse (:constructor make-misuse (name code right wrong)))
  "The lines of two programs. The compiler must build the right one, and refuse the wrong one with
the code."
  name code right wrong)

(defparameter *moved* "V0521")
(defparameter *sealed* "V0218")
(defparameter *broken* "V0413")
(defparameter *no-proof* "V0412")
(defparameter *other-type* "V0510")
(defparameter *unused* "V0215")
(defparameter *secret* "V1102")

(defun write-zeros (count)
  (format nil "map(0..~D, (_) -> 0)" (1- count)))

(defun write-secret-bytes (count)
  (format nil "bytes: secret [u8; ~D] = map(0..~D, (_) -> 7)" count (1- count)))

(provide :misuses)
