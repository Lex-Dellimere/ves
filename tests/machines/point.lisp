;;;; Turns the compass of the example in the field of the Earth, on the simulated Pico 2 with its
;;;; two sensors and with iron beside them.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "../boards/simulator/load_simulator.lisp" *load-truename*))
(ves-loader:load-parts "shared/board" "shared/vectors" "chips/motion_sensor"
                       "chips/compass_chip" "shared/claims")

(defpackage :point
  (:use :cl :ves-base :machine-board :machine-vectors :machine-motion-sensor :machine-compass-chip
        :machine-claims))

(in-package :point)

(defconstant +weight-address+ #x68)
(defconstant +light-pin+ 25)
(defconstant +lesson+ 9000 "The milliseconds in which the person turns the board around.")

(defconstant +pose+ 500 "The milliseconds that the board holds still after the lesson.")

(defparameter *earth* '(20d0 0d0 45d0) "To north, east and down, in microtesla.")

(defparameter *poses*
  '((0 0 0) (45 0 0) (5 0 0) (355 0 0) (180 0 0) (0 30 -30) (90 30 -30) (0 0 0) (0 0 0))
  "The heading, the roll and the pitch, one after the other when the lesson is over.")

(defstruct plan
  "A magnet lies beside the compass from the pose magnet-at on. With restarts-at the board loses its
power for a moment and starts again."
  milliseconds
  chip
  magnet-at
  restarts-at)

(defstruct moment
  time
  has-light)

(defstruct story
  "cable is what the board has told the computer."
  moments
  cable)

;;; The board in the field

(defun turn-pair (first second degrees)
  "Turns two directions, the second one toward the first."
  (let ((cosine (cos (to-radians degrees)))
        (sine (sin (to-radians degrees))))
    (values (+ (* cosine first) (* sine second))
            (- (* cosine second) (* sine first)))))

(defun look-from (pose ground)
  "A direction of the ground along X, Y and Z of chips that lie on their backs."
  (destructuring-bind (yaw roll pitch) pose
    (destructuring-bind (north east down) ground
      (multiple-value-bind (ahead aside) (turn-pair north east yaw)
        (multiple-value-bind (below forward) (turn-pair down ahead pitch)
          (multiple-value-bind (right under) (turn-pair aside below roll)
            (list forward (- right) (- under))))))))

(defun find-pose (now)
  "The heading, the roll and the pitch. In the lesson the board turns, rolls and nods far faster
than a hand could do it."
  (let ((seconds (/ now 1000d0)))
    (if (< now +lesson+)
        (list (* seconds 650) (* seconds 169) (* seconds 403))
        (nth (floor (- now +lesson+) +pose+) *poses*))))

(defun add-iron (field)
  (destructuring-bind (x y z) field
    (list (+ (* 1.1d0 x) (* 0.05d0 y) (* -0.04d0 z) 60)
          (+ (* 0.05d0 x) (* 0.95d0 y) (* 0.03d0 z) -35)
          (+ (* -0.04d0 x) (* 0.03d0 y) z 20))))

(defun find-start (pose)
  "The millisecond in which a pose begins."
  (+ +lesson+ (* pose +pose+)))

(defun has-magnet (plan now)
  (let ((pose (plan-magnet-at plan)))
    (and pose (>= now (find-start pose)))))

(defun find-field (plan now)
  (let ((field (add-iron (look-from (find-pose now) *earth*))))
    (if (has-magnet plan now)
        (add-scaled field '(1 1 0) 40)
        field)))

(defun join-sensors (board weight compass)
  (join-i2c-device board +weight-address+ weight)

  (when compass
    (join-i2c-device board (compass-chip-address compass) (compass-chip-target compass))))

(defun point-plan (plan program)
  "Gives what a person sees in each millisecond."
  (let ((board (make-board program))
        (weight (make-motion-sensor))
        (compass (and (plan-chip plan) (make-compass-chip (plan-chip plan))))
        (moments '()))
    (join-sensors board weight compass)
    (start-board board)

    (dotimes (now (plan-milliseconds plan))
      (when (eql now (plan-restarts-at plan))
        (setf board (restart-board board)))

      (push-sensor weight (scale (look-from (find-pose now) '(0 0 1)) -1))

      (when compass
        (measure-field compass now (find-field plan now)))

      (run-step board (* (1+ now) 1d-3))
      (push (make-moment :time now :has-light (is-high board +light-pin+)) moments))

    (make-story :moments (nreverse moments) :cable (read-cable board))))

(defun describe-moment (moment)
  (format nil "at ~D light ~D" (moment-time moment) (if (moment-has-light moment) 1 0)))

;;; Claims

(defun find-moments (moments from to)
  (remove-if-not (lambda (moment) (<= from (moment-time moment) to)) moments))

(defun is-lit-between (moments from to)
  (every #'moment-has-light (find-moments moments from to)))

(defun find-pose-moments (moments pose)
  "Those after the board has come to rest."
  (find-moments moments (+ (find-start pose) 100) (1- (find-start (1+ pose)))))

(defun is-lit (moments pose)
  (every #'moment-has-light (find-pose-moments moments pose)))

(defun is-dark (moments pose)
  (notany #'moment-has-light (find-pose-moments moments pose)))

(defun count-lit (moments from to)
  (count-if #'moment-has-light (find-moments moments from to)))

(defun count-blinks (moments from to)
  "How often the light goes on in this time."
  (loop for (one later) on (find-moments moments from to)
        count (and later (moment-has-light later) (not (moment-has-light one)))))

(defun check-headings (moments)
  (list
   (claim "the light is on while the board points north" (is-lit moments 0))
   (claim "it is off at north-east" (is-dark moments 1))
   (claim "5 degrees to each side are north enough" (and (is-lit moments 2) (is-lit moments 3)))
   (claim "it is off at south" (is-dark moments 4))
   (claim "a board that leans by 30 degrees finds north as well" (is-lit moments 5))
   (claim "and leaves the light off at east" (is-dark moments 6))))

(defun has-told (story words)
  (search words (story-cable story)))

(defun check-older-chip (story)
  (check-lesson (story-moments story)))

(defun check-newer-chip (story)
  (append
   (check-headings (story-moments story))
   (list
    (claim "the board says which side has to point to the ground"
           (has-told story "to the ground and turn the board"))
    (claim "it says that the lesson is kept" (has-told story "the lesson is over and kept"))
    (claim "after a new start it finds north without a lesson"
           (is-lit-between (story-moments story) 13200 13499)))))

(defun check-lesson (moments)
  (append
   (list
    (claim "in the lesson the light is on for a longer part of each second"
           (< (count-lit moments 1000 1999) (count-lit moments 4000 4999)))
    (claim "a magnet makes it blink once a second"
           (= (count-blinks moments (+ (find-start 7) 100) (1- (find-start 9))) 1)))
   (check-headings moments)))

(defun check-no-compass (story)
  (list
   (claim "without a compass the light blinks five times a second"
          (= (count-blinks (story-moments story) 1000 1999) 5))))

(defparameter *scenes*
  (list
   (make-scene :name "older_chip"
               :plan (make-plan :milliseconds 13500 :chip :l :magnet-at 7)
               :check #'check-older-chip)
   (make-scene :name "newer_chip"
               :plan (make-plan :milliseconds 13500 :chip :p :restarts-at 12500)
               :check #'check-newer-chip)
   (make-scene :name "no_compass"
               :plan (make-plan :milliseconds 2000)
               :check #'check-no-compass)))

(defun main (&key jobs show words)
  (with-work-folder (folder)
    (let ((program (build-example "sensor/compass" folder)))
      (judge-scenes (choose-scenes words *scenes*)
                    (lambda (plan) (point-plan plan program))
                    "claims about the compass hold"
                    :jobs jobs
                    :read-moments #'story-moments
                    :show (and show #'describe-moment)))))

(run-driver #'main
            :about "Turns the compass on the simulated Pico 2."
            :words "older_chip, newer_chip or no_compass, or none for all"
            :options '(("--jobs N" :whole nil "how many scenes run at a time")
                       ("--show" :flag nil "prints each millisecond")))
