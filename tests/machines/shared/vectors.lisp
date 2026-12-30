;;;; Vectors of three double floats as lists, and noise.

(defpackage :machine-vectors
  (:use :cl :ves-base)
  (:export #:cross #:multiply #:scale #:add-scaled #:make-unit #:transpose #:to-degrees #:to-radians
           #:noise-source #:make-noise-source #:start-noise #:draw-noise))

(in-package :machine-vectors)

(defun cross (one other)
  (destructuring-bind (one-x one-y one-z) one
    (destructuring-bind (other-x other-y other-z) other
      (list (- (* one-y other-z) (* one-z other-y))
            (- (* one-z other-x) (* one-x other-z))
            (- (* one-x other-y) (* one-y other-x))))))

(defun multiply (one other)
  (reduce #'+ (mapcar #'* one other)))

(defun scale (vector factor)
  (mapcar (lambda (part) (* part factor)) vector))

(defun add-scaled (vector other factor)
  (mapcar (lambda (part change) (+ part (* change factor))) vector other))

(defun make-unit (vector)
  (scale vector (/ (sqrt (multiply vector vector)))))

(defun transpose (rows)
  (apply #'mapcar #'list rows))

(defun to-degrees (radians)
  (* radians (/ 180d0 pi)))

(defun to-radians (degrees)
  (* degrees (/ pi 180d0)))

(defstruct noise-source
  "Two numbers come out of each draw, and spare holds the second one."
  chance
  (spare nil :type (or null double-float)))

(defun start-noise (seed)
  (make-noise-source :chance (make-chance seed)))

(defun draw-noise (source spread)
  "A number around 0 with a normal distribution."
  (let ((spare (noise-source-spare source))
        (chance (noise-source-chance source)))
    (cond
      (spare
       (setf (noise-source-spare source) nil)
       (* spare spread))
      (t
       (let ((angle (* (draw-fraction chance) 2 pi))
             (size (sqrt (* -2 (log (- 1d0 (draw-fraction chance)))))))
         (setf (noise-source-spare source) (* (sin angle) size))
         (* (cos angle) size spread))))))
