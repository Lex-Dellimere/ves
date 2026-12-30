;;;; Looks for pieces of four bytes of a secret.

(require :octets (merge-pathnames "../models/octets.lisp" *load-truename*))

(defpackage :pieces
  (:use :cl :octets)
  (:export #:list-pieces #:count-pieces))

(in-package :pieces)

(defconstant +piece+ 4)

(defun read-piece (octets place)
  (read-little (subseq octets place (+ place +piece+))))

(defun list-pieces (secret)
  "A number for the four bytes at each place of the secret."
  (loop for place from 0 to (- (length secret) +piece+)
        collect (read-piece secret place)))

(defun count-pieces (memory pieces)
  "At how many places of the memory one of the pieces stands."
  (let ((known (make-hash-table)))
    (dolist (piece pieces)
      (setf (gethash piece known) t))

    (loop for place from 0 to (- (length memory) +piece+)
          count (gethash (read-piece memory place) known))))

(provide :pieces)
