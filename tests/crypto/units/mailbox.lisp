;;;; A unit that no chip has. It gives a program its questions word by word and takes its answers.

(require :octets (merge-pathnames "../models/octets.lisp" *load-truename*))
(require :served-units (merge-pathnames "served_units.lisp" *load-truename*))

(defpackage :mailbox
  (:use :cl :octets :served-units)
  (:export #:make-mailbox #:mailbox-unit #:read-given #:is-program-working))

(in-package :mailbox)

(defconstant +base+ #x5FFFF000)

(defstruct (letters (:constructor make-letters (sent)))
  "given holds the words of the program, the last one first."
  sent (place 0) (given '()) (is-over nil))

(defstruct (mailbox (:constructor join-mailbox (letters unit)))
  letters unit)

(defun give-word (letters)
  "Zeros follow the last question."
  (let* ((sent (letters-sent letters))
         (first (min (letters-place letters) (length sent)))
         (end (min (+ first 4) (length sent))))
    (incf (letters-place letters) 4)

    (read-little (subseq sent first end))))

(defun read-register (letters place)
  (case place
    (0 (give-word letters))
    (4 (- (length (letters-sent letters)) (letters-place letters)))
    (t (refuse-place "mailbox" "reads" place))))

(defun write-register (letters place word)
  (case place
    (8 (push (write-little word 4) (letters-given letters)))
    (12 (setf (letters-is-over letters) t))
    (t (refuse-place "mailbox" "writes" place))))

(defun make-mailbox (sent)
  "sent is a whole number of words."
  (let ((letters (make-letters sent)))
    (join-mailbox letters
                  (make-unit :name "mailbox"
                             :base +base+
                             :size #x100
                             :read (lambda (place) (read-register letters place))
                             :write (lambda (place word) (write-register letters place word))
                             :is-over (lambda () (letters-is-over letters))))))

(defun read-given (mailbox)
  "The bytes that the program has answered."
  (join-list (reverse (letters-given (mailbox-letters mailbox)))))

(defun is-program-working (mailbox)
  "Whether the program has taken all questions and has not begun to answer."
  (let ((letters (mailbox-letters mailbox)))
    (and (= (letters-place letters) (length (letters-sent letters)))
         (null (letters-given letters)))))

(provide :mailbox)
