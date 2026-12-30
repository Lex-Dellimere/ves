;;;; Sends the robot of the example on its errand, on the simulated Pico 2 with two motors and their
;;;; encoders.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "../boards/simulator/load_simulator.lisp" *load-truename*))
(ves-loader:load-parts "shared/board" "shared/vectors" "models/two_wheels" "shared/claims")

(defpackage :roll
  (:use :cl :ves-base :machine-board :machine-vectors :machine-two-wheels :machine-claims))

(in-package :roll)

(defparameter *left-motor-pins* '(2 3) "Forward and backward.")
(defparameter *right-motor-pins* '(4 5))
(defparameter *left-encoder-pins* '(10 11))
(defparameter *right-encoder-pins* '(12 13))
(defconstant +awake-pin+ 6)
(defconstant +button-pin+ 15)
(defconstant +light-pin+ 25)
(defconstant +parts+ 10 "The parts of a millisecond in which the encoders move.")

(defstruct plan
  "The button is pressed after a tenth of a second. held-at is the millisecond in which something
holds the left wheel."
  milliseconds
  held-at
  has-crossed-encoder)

(defstruct moment
  time
  x
  y
  left
  right
  has-light)

(defstruct story
  moments
  robot
  cable)

(defun find-power (chip pins)
  "A motor driver that sleeps turns nothing."
  (if (is-high chip +awake-pin+)
      (- (find-high-share chip (first pins)) (find-high-share chip (second pins)))
      0d0))

(defun show-encoder (chip motor pins)
  (loop for level in (find-phase motor)
        for pin in pins
        do (set-level chip pin level)))

(defun show-encoders (chip robot plan)
  (show-encoder chip (two-wheels-left robot) *left-encoder-pins*)
  (show-encoder chip
                (two-wheels-right robot)
                (if (plan-has-crossed-encoder plan)
                    (reverse *right-encoder-pins*)
                    *right-encoder-pins*)))

(defun press-button (chip now)
  (set-level chip +button-pin+ (if (<= 100 now 150) 0 1)))

(defun roll-millisecond (chip robot plan now)
  "Gives the power of both motors."
  (let ((left (find-power chip *left-motor-pins*))
        (right (find-power chip *right-motor-pins*)))
    (dotimes (part +parts+)
      (move-two-wheels robot left right (/ 1d-3 +parts+))
      (show-encoders chip robot plan)
      (run-step chip (* (+ now (/ (1+ part) +parts+)) 1d-3)))

    (list left right)))

(defun roll-plan (plan program)
  (let ((chip (make-board program))
        (robot (make-two-wheels :left (make-motor :top 480d0 :lag 0.06d0)
                                :right (make-motor :top 400d0 :lag 0.1d0 :friction 0.08d0)))
        (moments '()))
    (show-encoders chip robot plan)
    (start-board chip)

    (dotimes (now (plan-milliseconds plan))
      (press-button chip now)

      (when (eql now (plan-held-at plan))
        (setf (motor-is-held (two-wheels-left robot)) t))

      (destructuring-bind (left right) (roll-millisecond chip robot plan now)
        (push (make-moment :time now
                           :x (two-wheels-x robot)
                           :y (two-wheels-y robot)
                           :left left
                           :right right
                           :has-light (is-high chip +light-pin+))
              moments)))

    (make-story :moments (nreverse moments) :robot robot :cable (read-cable chip))))

(defun describe-moment (moment)
  (format nil "at ~D x ~,1F y ~,1F left ~,2F right ~,2F light ~D"
          (moment-time moment)
          (moment-x moment)
          (moment-y moment)
          (moment-left moment)
          (moment-right moment)
          (if (moment-has-light moment) 1 0)))

;;; Claims

(defun find-moments (story from to)
  (remove-if-not (lambda (moment) (<= from (moment-time moment) to)) (story-moments story)))

(defun has-told (story words)
  (search words (story-cable story)))

(defun is-still (moment)
  (and (zerop (moment-left moment)) (zerop (moment-right moment))))

(defun find-way (moment x y)
  "Millimetres to a place."
  (sqrt (+ (expt (- (moment-x moment) x) 2) (expt (- (moment-y moment) y) 2))))

(defun comes-near (story x y)
  (some (lambda (moment) (< (find-way moment x y) 10)) (story-moments story)))

(defun find-degrees (robot)
  "The heading from -180 to 180."
  (- (mod (+ (to-degrees (two-wheels-heading robot)) 180) 360) 180))

(defun check-square (story)
  (let ((end (first (last (story-moments story)))))
    (list
     (claim "before the button is pressed the motors have no power"
            (every #'is-still (find-moments story 0 99)))
     (claim "the light is on during the drive"
            (every #'moment-has-light (find-moments story 200 4000)))
     (claim "the robot comes to each corner of its square"
            (and (comes-near story 300 0) (comes-near story 300 300) (comes-near story 0 300)))
     (claim "it is back within a centimetre" (< (find-way end 0 0) 10))
     (claim "and looks ahead as at the start" (< (abs (find-degrees (story-robot story))) 4))
     (claim "then its motors have no power and its light is off"
            (and (is-still end) (not (moment-has-light end)))))))

(defun check-held (story)
  (list
   (claim "a wheel that is held has no power after 0.8 seconds"
          (every #'is-still (find-moments story 2300 3000)))
   (claim "the board says which one" (has-told story "something holds the left wheel"))
   (claim "and its light blinks"
          (let ((lights (mapcar #'moment-has-light (find-moments story 2500 2999))))
            (and (some #'identity lights) (notevery #'identity lights))))))

(defun check-crossed (story)
  (let ((end (first (last (story-moments story)))))
    (list
     (claim "crossed wires of an encoder are named"
            (has-told story "change two wires of the right motor or its encoder"))
     (claim "and the robot stands before it has gone 10 centimetres"
            (and (is-still end) (< (find-way end 0 0) 100))))))

(defparameter *scenes*
  (list
   (make-scene :name "square"
               :plan (make-plan :milliseconds 16000)
               :check #'check-square)
   (make-scene :name "held"
               :plan (make-plan :milliseconds 3000 :held-at 1500)
               :check #'check-held)
   (make-scene :name "crossed"
               :plan (make-plan :milliseconds 1500 :has-crossed-encoder t)
               :check #'check-crossed)))

(defun main (&key jobs show words)
  (with-work-folder (folder)
    (let ((program (build-example "robot/square" folder)))
      (judge-scenes (choose-scenes words *scenes*)
                    (lambda (plan) (roll-plan plan program))
                    "claims about the robot hold"
                    :jobs jobs
                    :read-moments #'story-moments
                    :show (and show #'describe-moment)))))

(run-driver #'main
            :about "Drives a robot with two wheels on the simulated Pico 2."
            :words "square, held or crossed, or none for all"
            :options '(("--jobs N" :whole nil "how many scenes run at a time")
                       ("--show" :flag nil "prints each millisecond")))
