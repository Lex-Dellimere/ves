;;;; Numbers that look random and are the same in each run from the same start.

(defpackage :noise
  (:use :cl :octets)
  (:export #:noise #:start-noise #:next-number #:next-below #:make-noisy-octets))

(in-package :noise)

(deftype wide () '(unsigned-byte 64))

(defstruct (noise (:constructor start-noise (state)))
  "The generator SplitMix64."
  (state 0 :type wide))

(defun mix (value shift factor)
  (declare (type wide value factor)
           (type (integer 1 63) shift))
  (ldb (byte 64 0) (* factor (logxor value (ash value (- shift))))))

(defun next-number (noise)
  "A number of 64 bits."
  (let* ((state (ldb (byte 64 0) (+ (noise-state noise) #x9E3779B97F4A7C15)))
         (once (mix state 30 #xBF58476D1CE4E5B9))
         (twice (mix once 27 #x94D049BB133111EB)))
    (setf (noise-state noise) state)
    (logxor twice (ash twice -31))))

(defun next-below (noise limit)
  (mod (next-number noise) limit))

(defun make-noisy-octets (noise size)
  (let ((data (make-octets size)))
    (loop for place from 0 below size by 8
          for number = (next-number noise)
          do (loop for index from 0 below (min 8 (- size place))
                   do (setf (aref data (+ place index)) (ldb (byte 8 (* 8 index)) number))))

    data))
