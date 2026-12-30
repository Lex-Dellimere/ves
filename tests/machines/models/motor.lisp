;;;; A brushless motor with a load on its shaft, seen from its magnet. In amperes, volts, ohms,
;;;; henries, radians a second and newton metres.

(defpackage :machine-motor
  (:use :cl)
  (:export #:motor #:make-motor #:motor-along #:motor-across #:motor-shaft #:motor-is-held
           #:motor-load #:move-motor #:find-currents #:count-turns))

(in-package :machine-motor)

(defconstant +part+ 5d-6 "The seconds of one part of a move. The windings need 300 microseconds.")

(defconstant +sine-of-sixty+ 0.8660254037844386d0)

(defstruct motor
  "magnet is in volts for each radian a second of the electric angle. shaft is in turns, and offset
is the electric angle, in turns, at which shaft is 0."
  (resistance 10d0)
  (inductance 0.003d0)
  (magnet 0.02d0)
  (inertia 5d-5)
  (drag 2d-5)
  (pole-pairs 7)
  (offset 0.3d0)
  (along 0d0)
  (across 0d0)
  (speed 0d0)
  (shaft 0.07d0)
  (load 0d0)
  (is-held nil))

(defun find-electric (motor)
  "In radians."
  (* 2 pi (+ (motor-offset motor) (* (motor-pole-pairs motor) (motor-shaft motor)))))

(defun turn-to-magnet (motor volts)
  "The voltages of three windings around their middle, as the parts along and across the magnet."
  (destructuring-bind (first second third) volts
    (let ((alone (- first (/ (+ first second third) 3)))
          (beside (/ (- second third) (* 2 +sine-of-sixty+)))
          (sine (sin (find-electric motor)))
          (cosine (cos (find-electric motor))))
      (values (+ (* alone cosine) (* beside sine))
              (- (* beside cosine) (* alone sine))))))

(defun move-currents (motor volts)
  (multiple-value-bind (along-volts across-volts) (turn-to-magnet motor volts)
    (let* ((along (motor-along motor))
           (across (motor-across motor))
           (turning (* (motor-speed motor) (motor-pole-pairs motor)))
           (reach (* turning (motor-inductance motor)))
           (rate (/ +part+ (motor-inductance motor))))
      (incf (motor-along motor)
            (* rate (- (+ along-volts (* reach across)) (* along (motor-resistance motor)))))
      (incf (motor-across motor)
            (* rate (- across-volts
                       (* across (motor-resistance motor))
                       (* reach along)
                       (* turning (motor-magnet motor))))))))

(defun stop-currents (motor)
  (setf (motor-along motor) 0d0
        (motor-across motor) 0d0))

(defun find-torque (motor)
  "The load pulls one way, as a weight on a drum does."
  (- (* 1.5d0 (motor-pole-pairs motor) (motor-magnet motor) (motor-across motor))
     (* (motor-drag motor) (motor-speed motor))
     (motor-load motor)))

(defun turn-shaft (motor)
  (cond
    ((motor-is-held motor)
     (setf (motor-speed motor) 0d0))
    (t
     (incf (motor-speed motor) (* +part+ (/ (find-torque motor) (motor-inertia motor))))
     (incf (motor-shaft motor) (* +part+ (/ (motor-speed motor) (* 2 pi)))))))

(defun move-motor (motor volts seconds)
  "volts is a list of the voltages of the three windings, or nil while the bridge is off."
  (loop repeat (round seconds +part+)
        do (if volts
               (move-currents motor volts)
               (stop-currents motor))
           (turn-shaft motor)))

(defun find-currents (motor)
  "What flows into the first and the second winding."
  (let* ((sine (sin (find-electric motor)))
         (cosine (cos (find-electric motor)))
         (alone (- (* (motor-along motor) cosine) (* (motor-across motor) sine)))
         (beside (+ (* (motor-along motor) sine) (* (motor-across motor) cosine))))
    (values alone (- (* beside +sine-of-sixty+) (/ alone 2)))))

(defun count-turns (motor)
  "In turns a second."
  (/ (motor-speed motor) (* 2 pi)))
