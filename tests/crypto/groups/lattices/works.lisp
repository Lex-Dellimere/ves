;;;; The numbers of the works of ML-KEM and ML-DSA.

(defpackage :lattice-works
  (:use :cl)
  (:export #:+make-row+ #:+make-key-alone+ #:+verify-with-key-again+
           #:*kem-levels* #:*signature-levels* #:find-kem-work #:find-verify-work
           #:find-verify-parts-work))

(in-package :lattice-works)

(defconstant +make-row+ 16)
(defconstant +make-key-alone+ 17)
(defconstant +verify-with-key-again+ 46)

(defconstant +first-verify+ 40)
(defconstant +first-verify-parts+ 43)

(defparameter *kem-levels* '(512 768 1024))
(defparameter *signature-levels* '(44 65 87))

(defparameter *kem-works*
  '("generate" "encapsulate" "decapsulate" "open with seed" "read key"))

(defun find-kem-work (name level)
  "Each work has a number for each level."
  (+ 1
     (* (length *kem-levels*) (position name *kem-works* :test #'string=))
     (position level *kem-levels*)))

(defun find-verify-work (level)
  (+ +first-verify+ (position level *signature-levels*)))

(defun find-verify-parts-work (level)
  "The message comes in parts."
  (+ +first-verify-parts+ (position level *signature-levels*)))

(provide :lattice-works)
