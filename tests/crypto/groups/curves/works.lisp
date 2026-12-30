;;;; The numbers of the works in programs/curves.ves.

(defpackage :curve-works
  (:use :cl)
  (:export #:+agree+ #:+find-exchange-key+ #:+iterate+ #:+agree-and-extract+
           #:+make-signing-key+ #:+sign-without-random+ #:+sign+ #:+verify+ #:+verify-pieces+
           #:+field+ #:+scalars+ #:+decode+ #:+make-exchange-key-alone+
           #:+make-signing-key-alone+ #:+make-random-octets-alone+ #:+combine+))

(in-package :curve-works)

(defconstant +agree+ 1)
(defconstant +find-exchange-key+ 2)
(defconstant +iterate+ 3)
(defconstant +agree-and-extract+ 4)
(defconstant +make-signing-key+ 5)
(defconstant +sign-without-random+ 6)
(defconstant +sign+ 7)
(defconstant +verify+ 8)
(defconstant +verify-pieces+ 9)
(defconstant +field+ 10)
(defconstant +scalars+ 11)
(defconstant +decode+ 12)
(defconstant +make-exchange-key-alone+ 13)
(defconstant +make-signing-key-alone+ 14)
(defconstant +make-random-octets-alone+ 15)
(defconstant +combine+ 16)

(provide :curve-works)
