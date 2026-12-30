;;;; Leans the spirit level of the example, on the simulated Pico 2 with its MPU-6050.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "../boards/simulator/load_simulator.lisp" *load-truename*))
(ves-loader:load-parts "shared/board" "chips/motion_sensor" "shared/claims")

(defpackage :lean
  (:use :cl :ves-base :machine-board :machine-motion-sensor :machine-claims))

(in-package :lean)

(defconstant +address+ #x68)
(defconstant +light-pin+ 25)

(defstruct plan
  "events is a list of milliseconds and what happens in them: :join, :cut, or how many degrees the
table leans."
  milliseconds
  events
  (identity #x68))

(defstruct moment
  time
  has-light)

(defun follow-events (chip sensor plan now angle)
  "Gives the angle of the table."
  (loop for (time event) in (plan-events plan)
        when (= time now)
          do (case event
               (:join (join-i2c-device chip +address+ sensor))
               (:cut (cut-i2c-device chip +address+))
               (t (setf angle event))))
  angle)

(defun lean-plan (plan program)
  "Gives what a person sees in each millisecond."
  (let ((chip (make-board program))
        (sensor (make-motion-sensor :identity (plan-identity plan)))
        (angle 0)
        (moments '()))
    (run-machine chip
                 (plan-milliseconds plan)
                 (lambda (now)
                   (setf angle (follow-events chip sensor plan now angle))
                   (lean-sensor sensor angle))
                 (lambda (now busy)
                   (declare (ignore busy))
                   (push (make-moment :time now :has-light (is-high chip +light-pin+)) moments)))

    (nreverse moments)))

(defun describe-moment (moment)
  (format nil "at ~D light ~D" (moment-time moment) (if (moment-has-light moment) 1 0)))

;;; Claims

(defun find-moments (moments from to)
  (remove-if-not (lambda (moment) (<= from (moment-time moment) to)) moments))

(defun is-lit (moments from to)
  (every #'moment-has-light (find-moments moments from to)))

(defun is-dark (moments from to)
  (notany #'moment-has-light (find-moments moments from to)))

(defun count-blinks (moments from to)
  "How often the light goes on in this time."
  (loop for (one later) on (find-moments moments from to)
        count (and later (moment-has-light later) (not (moment-has-light one)))))

(defun check-table (moments)
  (list
   (claim "without a sensor the light blinks five times a second"
          (= (count-blinks moments 0 999) 5))
   (claim "once the sensor is joined, the light stays on" (is-lit moments 1600 1999))
   (claim "it goes out when the board leans by 10 degrees" (is-dark moments 2020 2499))
   (claim "2 degrees are level enough" (is-lit moments 2520 2999))
   (claim "a wire that comes loose makes it blink again"
          (= (count-blinks moments 3010 4009) 5))
   (claim "and the sensor is found again" (is-lit moments 4600 4999))))

(defun check-other-chip (moments)
  (list
   (claim "another chip makes the light blink slowly" (= (count-blinks moments 500 4499) 2))))

(defparameter *scenes*
  (list
   (make-scene :name "table"
               :plan (make-plan :milliseconds 5000
                                :events '((1000 :join) (2000 10) (2500 2) (3000 :cut) (4010 :join)))
               :check #'check-table)
   (make-scene :name "other_chip"
               :plan (make-plan :milliseconds 4500 :events '((0 :join)) :identity #x72)
               :check #'check-other-chip)))

(defun main (&key jobs show words)
  (with-work-folder (folder)
    (let ((program (build-example "sensor/spirit_level" folder)))
      (judge-scenes (choose-scenes words *scenes*)
                    (lambda (plan) (lean-plan plan program))
                    "claims about the spirit level hold"
                    :jobs jobs
                    :show (and show #'describe-moment)))))

(run-driver #'main
            :about "Leans the spirit level on the simulated Pico 2."
            :words "table or other_chip, or none for both"
            :options '(("--jobs N" :whole nil "how many scenes run at a time")
                       ("--show" :flag nil "prints each millisecond")))
