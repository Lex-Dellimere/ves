;;;; The one time code of RFC 8439 section 2.5, with whole numbers.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))

(defpackage :poly-1305
  (:use :cl :octets)
  (:export #:compute-poly-1305 #:+prime+ #:+factor-mask+))

(in-package :poly-1305)

(defconstant +prime+ (- (expt 2 130) 5))

(defconstant +factor-mask+ #x0FFFFFFC0FFFFFFC0FFFFFFC0FFFFFFF)

(defun read-blocks (message)
  "Each block of 16 bytes as a number, with a 1 behind its last byte."
  (loop for start from 0 below (length message) by 16
        for end = (min (+ start 16) (length message))
        collect (read-little (join-octets (subseq message start end) #(1)))))

(defun compute-poly-1305 (key message)
  (let ((factor (logand (read-little (subseq key 0 16)) +factor-mask+))
        (total 0))
    (dolist (block (read-blocks message))
      (setf total (mod (* (+ total block) factor) +prime+)))

    (write-little (mod (+ total (read-little (subseq key 16))) (expt 2 128)) 16)))

(provide :poly-1305)
