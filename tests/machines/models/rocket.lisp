;;;; A hobby rocket in the standard atmosphere, with a motor and two parachutes. In metres, seconds,
;;;; kilograms and newtons.

(defpackage :machine-rocket
  (:use :cl :machine-vectors)
  (:export #:make-standing-rocket #:launch-rocket #:open-parachute #:move-rocket
           #:rocket-height #:rocket-highest #:find-climb #:feel-motion #:feel-pressure))

(in-package :machine-rocket)

(defconstant +gravity+ 9.80665d0)
(defconstant +mass+ 0.6d0)
(defconstant +thrust+ 45d0)
(defconstant +drag+ 0.0004d0 "The force at one metre a second, which grows with its square.")
(defconstant +ground-pressure+ 98000d0)
(defconstant +small-speed+ 20d0 "How fast it falls under the small parachute.")
(defconstant +large-speed+ 8d0)
(defparameter *turning-offset* '(1.1d0 -0.8d0 0.4d0) "In degrees a second.")

(defstruct rocket
  "lean is the angle between the nose and up, in radians. The rocket flies where its nose points
until a parachute opens. felt is its push in g, and falling-speed that of its parachute."
  noise
  burning-time
  (height 0d0)
  (speed 0d0)
  (lean 0.07d0)
  (turning 0d0)
  (felt 1d0)
  (age 0d0)
  (has-left nil)
  (falling-speed nil)
  (highest 0d0))

(defun make-standing-rocket (seed burning-time)
  (make-rocket :noise (start-noise seed) :burning-time burning-time))

(defun launch-rocket (rocket)
  (setf (rocket-has-left rocket) t))

(defun find-climb (rocket)
  "How fast the height grows."
  (if (rocket-falling-speed rocket)
      (rocket-speed rocket)
      (* (rocket-speed rocket) (cos (rocket-lean rocket)))))

(defun open-parachute (rocket size)
  "size is :small or :large. One that is open already changes nothing."
  (let ((falling-speed (if (eq size :small) +small-speed+ +large-speed+))
        (present (rocket-falling-speed rocket)))
    (when (or (null present) (< falling-speed present))
      (setf (rocket-speed rocket) (find-climb rocket)
            (rocket-falling-speed rocket) falling-speed))))

(defun find-force (rocket)
  "Of the motor and the air, along the nose."
  (let ((speed (rocket-speed rocket)))
    (- (if (< (rocket-age rocket) (rocket-burning-time rocket)) +thrust+ 0d0)
       (* +drag+ speed (abs speed)))))

(defun fly-on (rocket seconds)
  (let ((up (cos (rocket-lean rocket))))
    (setf (rocket-felt rocket) (/ (find-force rocket) +mass+ +gravity+))
    (incf (rocket-speed rocket) (* (- (rocket-felt rocket) up) +gravity+ seconds))
    (setf (rocket-turning rocket)
          (if (> (rocket-speed rocket) 5)
              (/ (* +gravity+ (sin (rocket-lean rocket))) (rocket-speed rocket))
              0d0))
    (incf (rocket-lean rocket) (* (rocket-turning rocket) seconds))
    (incf (rocket-height rocket) (* (rocket-speed rocket) up seconds))))

(defun hang-on (rocket seconds)
  "The speed comes to that of the parachute within a quarter of a second."
  (let ((missing (- (- (rocket-falling-speed rocket)) (rocket-speed rocket))))
    (incf (rocket-speed rocket) (* missing 4 seconds))
    (incf (rocket-height rocket) (* (rocket-speed rocket) seconds))
    (setf (rocket-felt rocket) 1d0
          (rocket-turning rocket) 0d0)))

(defun lie-still (rocket)
  (setf (rocket-height rocket) 0d0
        (rocket-speed rocket) 0d0
        (rocket-turning rocket) 0d0
        (rocket-felt rocket) 1d0))

(defun move-rocket (rocket seconds)
  (when (rocket-has-left rocket)
    (if (rocket-falling-speed rocket)
        (hang-on rocket seconds)
        (fly-on rocket seconds))

    (incf (rocket-age rocket) seconds)
    (setf (rocket-highest rocket) (max (rocket-highest rocket) (rocket-height rocket)))

    (when (and (<= (rocket-height rocket) 0) (> (rocket-age rocket) 1))
      (lie-still rocket))))

(defun add-noise (rocket vector spread)
  (loop for part in vector
        collect (+ part (draw-noise (rocket-noise rocket) spread))))

(defun feel-motion (rocket)
  "The pushes in g and the turns in degrees a second, forward, right and down. Down points out of
the motor."
  (let ((push (list 0.03d0 0d0 (- (* 1.02d0 (rocket-felt rocket)))))
        (turning (list 0d0 (- (to-degrees (rocket-turning rocket))) 0d0)))
    (values (add-noise rocket push 0.01d0)
            (add-noise rocket (mapcar #'+ turning *turning-offset*) 0.15d0))))

(defun feel-pressure (rocket)
  "In pascals."
  (let ((part-left (expt (- 1 (/ (rocket-height rocket) 44330.77d0)) 5.25588d0)))
    (+ (* +ground-pressure+ part-left) (draw-noise (rocket-noise rocket) 0.7d0))))
