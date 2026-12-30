;;;; The curve P-256 of SP 800-186 with points of two coordinates. nil is the point at infinity.

(require :modular (merge-pathnames "modular.lisp" *load-truename*))
(require :octets (merge-pathnames "octets.lisp" *load-truename*))

(defpackage :p-256
  (:use :cl :modular :octets)
  (:export #:point #:make-point #:point-x-coordinate #:point-y-coordinate
           #:add-points #:multiply-point #:negate-point #:pack-numbers
           #:*prime* #:*order* #:*base* #:*curve-constant*))

(in-package :p-256)

(defstruct point x-coordinate y-coordinate)

(defparameter *prime* (+ (- (expt 2 256) (expt 2 224)) (expt 2 192) (expt 2 96) -1))

(defparameter *order* #xFFFFFFFF00000000FFFFFFFFFFFFFFFFBCE6FAADA7179E84F3B9CAC2FC632551)

(defparameter *curve-constant*
  #x5AC635D8AA3A93E7B3EBBD55769886BC651D06B0CC53B0F63BCE3C3E27D2604B)

(defparameter *base*
  (make-point :x-coordinate #x6B17D1F2E12C4247F8BCE6E563A440F277037D812DEB33A0F4A13945D898C296
              :y-coordinate #x4FE342E2FE1A7F9B8EE7EB4A7C0F9E162BCE33576B315ECECBB6406837BF51F5))

(defun find-slope (one two)
  "The slope of the line through two points, or of the tangent when they are the same."
  (if (= (point-x-coordinate one) (point-x-coordinate two))
      (* (- (* 3 (expt (point-x-coordinate one) 2)) 3)
         (invert-modulo (* 2 (point-y-coordinate one)) *prime*))
      (* (- (point-y-coordinate two) (point-y-coordinate one))
         (invert-modulo (- (point-x-coordinate two) (point-x-coordinate one)) *prime*))))

(defun are-opposite (one two)
  (and (= (point-x-coordinate one) (point-x-coordinate two))
       (zerop (mod (+ (point-y-coordinate one) (point-y-coordinate two)) *prime*))))

(defun follow-line (one two)
  "The sum of two points whose line meets the curve in a third one."
  (let* ((slope (mod (find-slope one two) *prime*))
         (first (point-x-coordinate one))
         (x-coordinate (mod (- (* slope slope) first (point-x-coordinate two)) *prime*))
         (rise (* slope (- first x-coordinate))))
    (make-point :x-coordinate x-coordinate
                :y-coordinate (mod (- rise (point-y-coordinate one)) *prime*))))

(defun add-points (one two)
  (cond ((null one) two)
        ((null two) one)
        ((are-opposite one two) nil)
        (t (follow-line one two))))

(defun multiply-point (scalar point)
  (let ((total nil))
    (dotimes (bit (integer-length scalar) total)
      (when (logbitp bit scalar)
        (setf total (add-points total point)))

      (setf point (add-points point point)))))

(defun negate-point (point)
  (make-point :x-coordinate (point-x-coordinate point)
              :y-coordinate (- *prime* (point-y-coordinate point))))

(defun pack-numbers (&rest numbers)
  "32 bytes for each number, the highest one first."
  (join-list (loop for number in numbers
                   collect (write-big number 32))))

(provide :p-256)
