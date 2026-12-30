;;;; A robot with two geared motors that are not alike, and an encoder at each. It starts at 0 and
;;;; looks along x, and headings grow clockwise as seen from above. All lengths are in millimetres.

(defpackage :machine-two-wheels
  (:use :cl :machine-vectors)
  (:export #:motor #:make-motor #:motor-is-held #:find-phase #:two-wheels #:make-two-wheels
           #:two-wheels-left #:two-wheels-right #:two-wheels-x #:two-wheels-y #:two-wheels-heading
           #:move-two-wheels))

(in-package :machine-two-wheels)

(defconstant +wheel-distance+ 100d0)
(defconstant +step-length+ (/ (* 43 pi) 1400))

(defstruct motor
  "top is the speed at full power, lag the seconds until the motor has most of it, and friction the
part of the power below which it stands."
  (top 450d0)
  (lag 0.08d0)
  (friction 0.05d0)
  (is-held nil)
  (speed 0d0)
  (way 0d0))

(defstruct two-wheels
  left
  right
  (x 0d0)
  (y 0d0)
  (heading 0d0))

(defun find-wanted-speed (motor power)
  "power goes from -1 to 1."
  (let ((rest (max 0 (- (abs power) (motor-friction motor)))))
    (* (signum power) rest (motor-top motor))))

(defun turn-motor (motor power seconds)
  "Gives the way of its wheel."
  (let ((change (/ (* (- (find-wanted-speed motor power) (motor-speed motor)) seconds)
                   (motor-lag motor))))
    (setf (motor-speed motor)
          (if (motor-is-held motor) 0d0 (+ (motor-speed motor) change)))

    (let ((way (* (motor-speed motor) seconds)))
      (incf (motor-way motor) way)
      way)))

(defun find-phase (motor)
  "The levels of A and B while A leads."
  (nth (mod (floor (motor-way motor) +step-length+) 4)
       '((0 0) (1 0) (1 1) (0 1))))

(defun move-two-wheels (robot left-power right-power seconds)
  (let* ((left (turn-motor (two-wheels-left robot) left-power seconds))
         (right (turn-motor (two-wheels-right robot) right-power seconds))
         (way (/ (+ left right) 2)))
    (incf (two-wheels-heading robot) (/ (- left right) +wheel-distance+))
    (incf (two-wheels-x robot) (* way (cos (two-wheels-heading robot))))
    (incf (two-wheels-y robot) (* way (sin (two-wheels-heading robot))))))
