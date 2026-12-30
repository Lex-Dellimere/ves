;;;; A drone of half a kilogram in the air. All in SI units, with north, east and down as the axes
;;;; of the ground, and forward, right and down as those of the machine.

(defpackage :machine-drone
  (:use :cl :machine-vectors)
  (:export #:drone #:make-resting-drone #:drone-height #:move-drone #:measure-motion
           #:find-roll #:find-pitch))

(in-package :machine-drone)

(defconstant +gravity+ 9.81d0)
(defconstant +mass+ 0.5d0)
(defconstant +full-thrust+ 4.2d0 "Of one motor.")
(defconstant +lever+ 0.078d0 "How far a motor stands from each of the two axes through the middle.")
(defconstant +reaction+ 0.016d0 "The torque of a propeller for each newton of its thrust.")
(defconstant +drag+ 0.6d0 "For each kilogram.")
(defconstant +motor-lag+ 0.03d0)
(defconstant +steps+ 4 "How many steps the air makes in one move.")
(defparameter *inertia* '(0.0035d0 0.0035d0 0.006d0))
(defparameter *sensor-offset* '(1.4d0 -0.9d0 0.5d0) "In degrees a second.")

(defparameter *still* '(0d0 0d0 0d0))
(defparameter *level* '((1d0 0d0 0d0) (0d0 1d0 0d0) (0d0 0d0 1d0)))

(defstruct drone
  "Each row of turned says how one axis of the ground lies in the machine. gust is how strongly the
air pushes its spin around."
  noise
  (gust 0d0)
  (thrust (list 0d0 0d0 0d0 0d0))
  (turned *level*)
  (spin *still*)
  (speed *still*)
  (blow *still*)
  (height 0d0))

(defun make-resting-drone (seed gust)
  (make-drone :noise (start-noise seed) :gust (coerce gust 'double-float)))

(defun lie-down (drone)
  (setf (drone-turned drone) *level*
        (drone-spin drone) *still*
        (drone-speed drone) *still*
        (drone-blow drone) *still*
        (drone-height drone) 0d0))

(defun find-pull (drone)
  "The acceleration over the ground: weight, thrust and drag."
  (let ((lift (/ (reduce #'+ (drone-thrust drone)) +mass+)))
    (loop for weight in (list 0d0 0d0 +gravity+)
          for (nil nil down) in (drone-turned drone)
          for speed in (drone-speed drone)
          collect (- weight (* down lift) (* speed +drag+)))))

(defun find-torque (thrust)
  "The motors are front left, front right, rear left and rear right. The first and the last turn
clockwise, seen from above."
  (destructuring-bind (one two three four) thrust
    (list (* (- (+ one three) two four) +lever+)
          (* (- (+ one two) three four) +lever+)
          (* (- (+ two three) one four) +reaction+))))

(defun straighten (rows)
  "Small steps bend the three rows, which have to stay at right angles."
  (let* ((first-row (make-unit (first rows)))
         (overlap (multiply first-row (second rows)))
         (second-row (make-unit (add-scaled (second rows) first-row (- overlap)))))
    (list first-row second-row (cross first-row second-row))))

(defun turn-drone (drone seconds)
  (let* ((spin (drone-spin drone))
         (swing (cross spin (mapcar #'* spin *inertia*)))
         (next (loop for turn in spin
                     for push in (find-torque (drone-thrust drone))
                     for back in swing
                     for inertia in *inertia*
                     for blow in (drone-blow drone)
                     collect (+ turn (* (+ (/ (- push back) inertia) blow) seconds)))))
    (setf (drone-spin drone) next)
    (setf (drone-turned drone)
          (straighten (mapcar (lambda (row) (add-scaled row (cross row next) seconds))
                              (drone-turned drone))))))

(defun pass-step (drone powers seconds)
  (setf (drone-thrust drone)
        (loop for thrust in (drone-thrust drone)
              for power in powers
              for wanted = (* power power +full-thrust+)
              collect (+ thrust (/ (* (- wanted thrust) seconds) +motor-lag+))))
  (setf (drone-speed drone) (add-scaled (drone-speed drone) (find-pull drone) seconds))

  (let ((falling (third (drone-speed drone))))
    (decf (drone-height drone) (* falling seconds))

    (if (and (<= (drone-height drone) 0) (>= falling 0))
        (lie-down drone)
        (turn-drone drone seconds))))

(defun move-drone (drone powers seconds)
  "powers are the parts of the full power of the four motors, from 0 to 1."
  (setf (drone-blow drone)
        (loop for blow in (drone-blow drone)
              collect (+ (* blow 0.98d0)
                         (draw-noise (drone-noise drone) (* (drone-gust drone) 0.08d0)))))

  (loop repeat +steps+
        do (pass-step drone powers (/ seconds +steps+))))

;;; What a sensor in the middle of the drone feels

(defun feel-push (drone)
  "In g, forward, right and down. A sensor feels all but the weight."
  (let* ((weight (list 0d0 0d0 (- +gravity+)))
         (felt (if (plusp (drone-height drone))
                   (mapcar #'+ (find-pull drone) weight)
                   weight)))
    (loop for axis in (transpose (drone-turned drone))
          collect (/ (multiply axis felt) +gravity+))))

(defun add-noise (drone vector spread)
  (loop for part in vector
        collect (+ part (draw-noise (drone-noise drone) spread))))

(defun feel-turning (drone)
  "In degrees a second, with the offset of the sensor."
  (loop for turn in (drone-spin drone)
        for offset in *sensor-offset*
        collect (+ (to-degrees turn) offset)))

(defun measure-motion (drone)
  "What a sensor with noise says: the pushes in g and the turns in degrees a second."
  (let* ((push (add-noise drone (feel-push drone) 0.02d0))
         (turning (add-noise drone (feel-turning drone) 0.2d0)))
    (values push turning)))

(defun find-roll (drone)
  "In degrees, above 0 to the right."
  (destructuring-bind (forward right down) (third (drone-turned drone))
    (declare (ignore forward))
    (to-degrees (atan right down))))

(defun find-pitch (drone)
  "In degrees, above 0 with the nose up."
  (to-degrees (asin (max -1d0 (min 1d0 (- (first (third (drone-turned drone)))))))))
