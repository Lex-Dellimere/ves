;;;; Flies the drone of the example on the simulated Pico 2, with its radio, its sensor and the air.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "../boards/simulator/load_simulator.lisp" *load-truename*))
(ves-loader:load-parts "shared/board" "shared/vectors" "models/drone" "chips/flight_sensor"
                       "shared/octets" "shared/claims")

(defpackage :fly
  (:use :cl :ves-base :machine-board :machine-drone :machine-flight-sensor :machine-octets
        :machine-claims))

(in-package :fly)

(defparameter *motor-pins* '(2 3 4 5) "Front left, front right, rear left, rear right.")
(defconstant +light-pin+ 25)
(defconstant +radio-speed+ 420000)
(defconstant +radio-pause+ 4 "Milliseconds from one frame of the radio to the next.")
(defconstant +radio-start+ 5)

(defstruct plan
  "sticks is a list of (milliseconds roll pitch throttle yaw is-on), the earliest first, and each
stays until the next one. silent, cut-sensor and held-select are nil or a list of two times."
  milliseconds
  sticks
  (seed 1)
  (gust 0)
  silent
  cut-sensor
  held-select)

(defstruct moment
  "What a person sees in one millisecond: degrees, metres, and thousandths of the power."
  time
  roll
  pitch
  height
  powers
  has-light
  busy)

(defun is-in (span now)
  (and span (<= (first span) now) (< now (second span))))

(defun find-sticks (plan now)
  (rest (find-if (lambda (sticks) (<= (first sticks) now)) (plan-sticks plan) :from-end t)))

(defun find-power (chip pin)
  "A speed controller takes 1 to 2 milliseconds as none to all, and stops without pulses."
  (max 0d0 (min 1d0 (- (* (find-high-time chip pin) 1000) 1))))

(defun find-powers (chip)
  (loop for pin in *motor-pins*
        collect (find-power chip pin)))

(defun speak-radio (chip plan now)
  (when (and (>= now +radio-start+)
             (zerop (mod now +radio-pause+))
             (not (is-in (plan-silent plan) now)))
    (send-octets chip :uart1 (make-stick-frame (find-sticks plan now)))))

(defun see-moment (chip drone now busy)
  (make-moment :time now
               :roll (find-roll drone)
               :pitch (find-pitch drone)
               :height (drone-height drone)
               :powers (loop for power in (find-powers chip) collect (round (* power 1000)))
               :has-light (is-high chip +light-pin+)
               :busy busy))

(defun fly-plan (plan program)
  "Gives what a person sees in each millisecond."
  (let* ((chip (make-board program))
         (drone (make-resting-drone (plan-seed plan) (plan-gust plan)))
         (sensor (start-sensor (lambda () (read-seconds chip))))
         (moments '()))

    (join-serial chip :uart1 +radio-speed+)
    (join-spi-device chip
                     (lambda () (begin-order sensor))
                     (lambda (octet) (trade-octet sensor octet)))

    (run-machine chip
                 (plan-milliseconds plan)
                 (lambda (now)
                   (setf (flight-sensor-is-cut sensor) (is-in (plan-cut-sensor plan) now)
                         (flight-sensor-is-held sensor) (is-in (plan-held-select plan) now))
                   (multiple-value-call #'show-motion sensor (measure-motion drone))
                   (speak-radio chip plan now))
                 (lambda (now busy)
                   (move-drone drone (find-powers chip) 1d-3)
                   (push (see-moment chip drone now busy) moments)))

    (nreverse moments)))

(defun describe-moment (moment)
  (format nil "at ~D roll ~,1F pitch ~,1F height ~,2F powers~{ ~D~} light ~D busy ~D"
          (moment-time moment)
          (moment-roll moment)
          (moment-pitch moment)
          (moment-height moment)
          (moment-powers moment)
          (if (moment-has-light moment) 1 0)
          (moment-busy moment)))

;;; Claims

(defun find-moments (moments from to)
  (remove-if-not (lambda (moment) (<= from (moment-time moment) to)) moments))

(defun is-still (moment)
  (every #'zerop (moment-powers moment)))

(defun is-turning (moment)
  (every #'plusp (moment-powers moment)))

(defun is-level (moment)
  (and (< (abs (moment-roll moment)) 4) (< (abs (moment-pitch moment)) 4)))

(defun find-last (moments)
  (first (last moments)))

(defun check-lean (moments)
  (let ((leaning (find-last (find-moments moments 0 1300)))
        (end (find-last moments))
        (busiest (reduce #'max moments :key #'moment-busy)))
    (list
     (claim "the propellers stand still while the switch is off"
            (every #'is-still (find-moments moments 0 440)))
     (claim "they turn within 20 ms of the switch"
            (every #'is-turning (find-moments moments 470 2000)))
     (claim "the light says so" (every #'moment-has-light (find-moments moments 470 2000)))
     (claim "the drone lifts off" (plusp (moment-height leaning)))
     (claim "it leans to the right by 20 degrees as asked" (< 16 (moment-roll leaning) 24))
     (claim "and comes back level" (is-level end))
     (claim (format nil "a millisecond needs ~D of its 150000 instructions" busiest)
            (< busiest 50000)))))

(defun check-cut-sensor (moments)
  (list
   (claim "the propellers turn until the wire breaks"
          (every #'is-turning (find-moments moments 500 700)))
   (claim "33 ms later they stand still" (every #'is-still (find-moments moments 733 2000)))
   (claim "also when the wire is whole again"
          (every #'is-still (find-moments moments 800 2000)))))

(defun check-held-select (moments)
  (let ((flight (find-moments moments 700 740)))
    (list
     (claim "the propellers turn until the select line touches ground"
            (every #'is-turning (find-moments moments 500 700)))
     (claim "33 ms later they stand still" (every #'is-still (find-moments moments 733 1000)))
     (claim "and the drone has not leaned by then" (every #'is-level flight)))))

(defun check-lost-radio (moments)
  (let ((before (find-last (find-moments moments 0 1290)))
        (end (find-last moments)))
    (list
     (claim "the drone flies on for half a second" (> (moment-roll before) 12))
     (claim "then it comes level" (is-level end))
     (claim "with its propellers turning" (every #'is-turning (find-moments moments 500 2000)))
     (claim "and sinks" (< (reduce #'+ (moment-powers end)) (reduce #'+ (moment-powers before)))))))

(defun check-switch-left-on (moments)
  (list
   (claim "a switch that is on at the start starts nothing" (every #'is-still moments))
   (claim "the light blinks twice, which says so"
          (and (every #'moment-has-light (find-moments moments 380 440))
               (notany #'moment-has-light (find-moments moments 460 890))))))

(defparameter *start* '((0 0 0 0 0 nil) (450 0 0 0 0 t) (480 0 0 700 0 t))
  "Off for 450 milliseconds, then on, and then up.")

(defparameter *scenes*
  (list
   (make-scene :name "lean"
               :plan (make-plan :milliseconds 1700
                                :gust 10
                                :sticks (append *start* '((900 667 0 560 0 t) (1300 0 0 560 0 t))))
               :check #'check-lean)
   (make-scene :name "cut_sensor"
               :plan (make-plan :milliseconds 1000 :sticks *start* :cut-sensor '(700 800))
               :check #'check-cut-sensor)
   (make-scene :name "held_select"
               :plan (make-plan :milliseconds 1000 :sticks *start* :held-select '(700 1000))
               :check #'check-held-select)
   (make-scene :name "lost_radio"
               :plan (make-plan :milliseconds 1700
                                :sticks (append *start* '((700 500 0 560 0 t)))
                                :silent '(800 1700))
               :check #'check-lost-radio)
   (make-scene :name "switch_left_on"
               :plan (make-plan :milliseconds 900 :sticks '((0 0 0 0 0 t)))
               :check #'check-switch-left-on)))

(defun main (&key jobs show words)
  (with-work-folder (folder)
    (let ((program (build-example "flight/drone" folder)))
      (judge-scenes (choose-scenes words *scenes*)
                    (lambda (plan) (fly-plan plan program))
                    "claims about the drone hold"
                    :jobs jobs
                    :show (and show #'describe-moment)))))

(run-driver #'main
            :about "Flies the drone on the simulated Pico 2."
            :words "lean, cut_sensor, held_select, lost_radio or switch_left_on, or none for all"
            :options '(("--jobs N" :whole nil "how many flights run at a time")
                       ("--show" :flag nil "prints each millisecond")))
