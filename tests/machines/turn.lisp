;;;; Turns the motor of the example, on the simulated Pico 2 with its bridge and its sensors.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "../boards/simulator/load_simulator.lisp" *load-truename*))
(ves-loader:load-parts "shared/board" "shared/vectors" "models/motor" "chips/shaft_sensor"
                       "shared/claims")

(defpackage :turn
  (:use :cl :ves-base :machine-board :machine-vectors :machine-motor :machine-shaft-sensor
        :machine-claims))

(in-package :turn)

(defparameter *winding-pins* '(2 3 4))
(defconstant +power-pin+ 6)
(defconstant +switch-pin+ 7)
(defconstant +light-pin+ 25)
(defconstant +step+ 5d-5 "Seconds, a period of the pulses.")
(defconstant +steps-of-millisecond+ 20)
(defconstant +supply+ 12d0)
(defconstant +middle+ 1.65d0 "The volts of a current sensor without a current.")
(defconstant +volts-for-ampere+ 0.5d0)
(defconstant +supply-part+ 11)
(defconstant +noise+ 0.002d0 "Volts.")
(defconstant +cycles-of-step+ 7500)

(defstruct plan
  "events is a list of milliseconds and what happens in them. load is in newton metres."
  milliseconds
  events
  (load 0d0)
  has-dead-sensor)

(defstruct bench
  chip
  motor
  encoder
  noise
  has-dead-sensor)

(defstruct moment
  "Turns a second, amperes, and the most instructions that a step took."
  time
  turns
  along
  across
  has-power
  has-light
  busy)

(defun join-encoder (chip encoder)
  (join-spi-device chip
                   (lambda () (begin-word encoder))
                   (lambda (octet) (trade-word-octet encoder octet))))

(defun make-bench-of (plan program)
  (let* ((chip (make-board program))
         (encoder (make-shaft-sensor))
         (bench (make-bench :chip chip
                            :motor (make-motor :load (plan-load plan))
                            :encoder encoder
                            :noise (start-noise 7)
                            :has-dead-sensor (plan-has-dead-sensor plan))))
    (join-encoder chip encoder)
    (set-level chip +switch-pin+ 1)
    (show-sensors bench)
    bench))

(defun find-sensor-volts (bench current)
  (+ +middle+ (* current +volts-for-ampere+) (draw-noise (bench-noise bench) +noise+)))

(defun show-sensors (bench)
  (multiple-value-bind (first second) (find-currents (bench-motor bench))
    (set-volts (bench-chip bench)
               (list (find-sensor-volts bench first)
                     (find-sensor-volts bench (if (bench-has-dead-sensor bench) 0 second))
                     (/ +supply+ +supply-part+)
                     0d0
                     0.706d0)))

  (setf (shaft-sensor-shaft (bench-encoder bench)) (motor-shaft (bench-motor bench))))

(defun find-volts (chip)
  "What the bridge gives the windings, or nil while it is off."
  (and (is-high chip +power-pin+)
       (loop for pin in *winding-pins*
             collect (* +supply+ (find-high-share chip pin)))))

(defun follow-event (bench event)
  (ecase event
    (:switch-on (set-level (bench-chip bench) +switch-pin+ 0))
    (:switch-off (set-level (bench-chip bench) +switch-pin+ 1))
    (:cut-encoder (setf (shaft-sensor-is-cut (bench-encoder bench)) t))
    (:mend-encoder (setf (shaft-sensor-is-cut (bench-encoder bench)) nil))
    (:hold-shaft (setf (motor-is-held (bench-motor bench)) t))))

(defun follow-events (bench plan step)
  (multiple-value-bind (now rest) (floor step +steps-of-millisecond+)
    (when (zerop rest)
      (loop for (time event) in (plan-events plan)
            when (= time now)
              do (follow-event bench event)))))

(defun see-moment (bench now busy)
  (let ((chip (bench-chip bench))
        (motor (bench-motor bench)))
    (make-moment :time now
                 :turns (count-turns motor)
                 :along (motor-along motor)
                 :across (motor-across motor)
                 :has-power (is-high chip +power-pin+)
                 :has-light (is-high chip +light-pin+)
                 :busy busy)))

(defun turn-plan (plan program)
  "Gives what a person sees in each millisecond."
  (let ((bench (make-bench-of plan program))
        (busiest 0)
        (moments '()))
    (run-steps (bench-chip bench)
               (* (plan-milliseconds plan) +steps-of-millisecond+)
               +step+
               (lambda (step) (follow-events bench plan step))
               (lambda (step busy)
                 (move-motor (bench-motor bench) (find-volts (bench-chip bench)) +step+)
                 (show-sensors bench)
                 (setf busiest (max busiest busy))

                 (multiple-value-bind (now rest) (floor step +steps-of-millisecond+)
                   (when (= rest (1- +steps-of-millisecond+))
                     (push (see-moment bench now busiest) moments)
                     (setf busiest 0)))))

    (nreverse moments)))

(defun describe-moment (moment)
  (format nil "at ~D turns ~,2F along ~,3F across ~,3F power ~D light ~D busy ~D"
          (moment-time moment)
          (moment-turns moment)
          (moment-along moment)
          (moment-across moment)
          (if (moment-has-power moment) 1 0)
          (if (moment-has-light moment) 1 0)
          (moment-busy moment)))

;;; Claims

(defun find-moments (moments from to)
  (remove-if-not (lambda (moment) (<= from (moment-time moment) to)) moments))

(defun turns-as-asked (moments)
  (every (lambda (moment) (< 4.9 (moment-turns moment) 5.1)) moments))

(defun has-no-power (moments)
  (notany #'moment-has-power moments))

(defun count-blinks (moments)
  "How often the light goes on in the moments."
  (loop for (one later) on moments
        count (and later (moment-has-light later) (not (moment-has-light one)))))

(defun find-largest (moments read-part)
  (reduce #'max (mapcar (lambda (moment) (abs (funcall read-part moment))) moments)))

(defun check-work (moments)
  (list
   (claim "the motor has no power before the switch is on"
          (has-no-power (find-moments moments 0 19)))
   (claim "the survey turns it there and back"
          (some #'moment-has-power (find-moments moments 1000 6000)))
   (claim "and ends by itself" (has-no-power (find-moments moments 6700 7040)))
   (claim "after the switch was off, the motor turns five times a second"
          (turns-as-asked (find-moments moments 7500 7999)))
   (claim "the current lies across the magnet"
          (< (find-largest (find-moments moments 7500 7999) #'moment-along) 0.05))
   (claim "without the encoder the power is gone in a millisecond"
          (has-no-power (find-moments moments 8002 8199)))
   (claim "it stays away when the encoder comes back"
          (has-no-power (find-moments moments 8200 8299)))
   (claim "the switch brings it back" (turns-as-asked (find-moments moments 8900 8999)))
   (claim "a shaft that is held gets the most current that the settings allow"
          (< 0.55 (find-largest (find-moments moments 9500 10900) #'moment-across) 0.65))
   (claim "and loses its power after two seconds" (has-no-power (find-moments moments 11200 11300)))
   (claim "each step ends within its period"
          (< (find-largest moments #'moment-busy) +cycles-of-step+))))

(defun check-belt (moments)
  (list
   (claim "a survey with a load on the shaft finds nothing"
          (has-no-power (find-moments moments 7200 11000)))
   (claim "and the light blinks seven times"
          (= (count-blinks (find-moments moments 7600 10599)) 7))))

(defun check-dead-sensor (moments)
  (list
   (claim "a survey with a dead current sensor ends before the motor turns"
          (has-no-power (find-moments moments 2500 6000)))
   (claim "and the light blinks six times"
          (= (count-blinks (find-moments moments 2600 5599)) 6))))

(defparameter *scenes*
  (list
   (make-scene :name "work"
               :plan (make-plan :milliseconds 11300
                                :events '((20 :switch-on) (7000 :switch-off) (7050 :switch-on)
                                          (8000 :cut-encoder) (8200 :mend-encoder)
                                          (8300 :switch-off) (8350 :switch-on)
                                          (9000 :hold-shaft)))
               :check #'check-work)
   (make-scene :name "belt"
               :plan (make-plan :milliseconds 11000 :events '((20 :switch-on)) :load 0.02d0)
               :check #'check-belt)
   (make-scene :name "dead_sensor"
               :plan (make-plan :milliseconds 6000 :events '((20 :switch-on)) :has-dead-sensor t)
               :check #'check-dead-sensor)))

(defun main (&key jobs show words)
  (with-work-folder (folder)
    (let ((program (build-example "brushless/camera_motor" folder)))
      (judge-scenes (choose-scenes words *scenes*)
                    (lambda (plan) (turn-plan plan program))
                    "claims about the motor hold"
                    :jobs jobs
                    :show (and show #'describe-moment)))))

(run-driver #'main
            :about "Turns the motor on the simulated Pico 2."
            :words "work, belt or dead_sensor, or none for all"
            :options '(("--jobs N" :whole nil "how many turns run at a time")
                       ("--show" :flag nil "prints each millisecond")))
