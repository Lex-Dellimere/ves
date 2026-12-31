;;;; Short forms for the draws that random programs make all the time.

(defpackage :more-random
  (:use :cl :ves-base/seeded-random)
  (:export #:is-chosen #:choose-one-of #:draw-uniform))

(in-package :more-random)

(defun is-chosen (source share)
  "True for this share of the draws, which is a double float from 0 to 1."
  (< (draw-fraction source) share))

(defun choose-one-of (source &rest items)
  (choose source items))

(defun draw-uniform (source low high)
  "uniform(low, high) of Python."
  (+ low (* (- high low) (draw-fraction source))))
