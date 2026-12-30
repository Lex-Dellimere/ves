;;;; The numbers of the works of the prime curves, and the forms of keys that they take.

(require :octets (merge-pathnames "../../models/octets.lisp" *load-truename*))
(require :p-256 (merge-pathnames "../../models/p_256.lisp" *load-truename*))

(defpackage :prime-curve-works
  (:use :cl :octets :p-256)
  (:export #:+generate+ #:+generate-with-reseed+ #:+generate-with-reseeds+
           #:+compute-8-words+ #:+compute-12-words+ #:+read-key+ #:+find-key+ #:+agree+
           #:+verify+ #:+verify-encoded+ #:+sign+ #:+encode+ #:+make-signing-key+
           #:+make-agreement-key+ #:+find-key-of-any-scalar+
           #:*refused* #:pack-key #:shorten-key #:flip-key #:parse-number))

(in-package :prime-curve-works)

(defconstant +generate+ 1)
(defconstant +generate-with-reseed+ 2)
(defconstant +generate-with-reseeds+ 3)
(defconstant +compute-8-words+ 5)
(defconstant +compute-12-words+ 6)
(defconstant +read-key+ 7)
(defconstant +find-key+ 8)
(defconstant +agree+ 9)
(defconstant +verify+ 10)
(defconstant +verify-encoded+ 11)
(defconstant +sign+ 12)
(defconstant +encode+ 13)
(defconstant +make-signing-key+ 14)
(defconstant +make-agreement-key+ 15)
(defconstant +find-key-of-any-scalar+ 16)

(defparameter *refused* (encode-text "refused"))

(defun pack-key (x-coordinate y-coordinate)
  "The 65 bytes of a whole key."
  (join-octets #(4) (pack-numbers x-coordinate y-coordinate)))

(defun shorten-key (key)
  "The 33 bytes that stand for a whole key."
  (join-octets (vector (+ 2 (mod (aref key 64) 2))) (subseq key 1 33)))

(defun flip-key (key)
  "The whole key with the same x and the other y."
  (join-octets (subseq key 0 33)
               (pack-numbers (- *prime* (read-big (subseq key 33))))))

(defun parse-number (text)
  "The 32 bytes of a number in hex digits."
  (pack-numbers (parse-integer text :radix 16)))

(provide :prime-curve-works)
