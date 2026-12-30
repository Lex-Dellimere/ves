;;;; Launches the rocket of the example, with its flight computer on the simulated Pico 2.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "../boards/simulator/load_simulator.lisp" *load-truename*))
(ves-loader:load-parts "shared/board" "shared/vectors" "models/rocket" "chips/flight_sensor"
                       "chips/barometer" "shared/diary" "shared/claims")

(defpackage :launch
  (:use :cl :ves-base :machine-board :machine-rocket :machine-flight-sensor :machine-barometer
        :machine-diary :machine-claims))

(in-package :launch)

(defconstant +switch-pin+ 7)
(defconstant +first-pin+ 14)
(defconstant +second-pin+ 15)
(defconstant +push-select+ 17)
(defconstant +air-select+ 20)
(defconstant +buzzer-pin+ 21)
(defconstant +whole+ 1.72d0 "Volts behind a whole igniter, with a battery of 7.4 volts.")

(defstruct plan
  "All times are in milliseconds, and burning-time in seconds."
  milliseconds
  launch-at
  (burning-time 0.6d0)
  restart-at
  ask-at
  (is-on t)
  (igniters (list +whole+ +whole+)))

(defstruct moment
  "What a person sees in one millisecond."
  time
  height
  climb
  has-first
  has-second
  is-loud
  busy)

(defstruct flight
  "highest is the true height, diary holds the lines in flash, and cable what the computer has
read."
  moments
  highest
  diary
  cable)

(defun point-to-nose (vector)
  "The X of the chip points to the nose, its Y to the right and its Z forward."
  (destructuring-bind (forward right down) vector
    (list (- down) right forward)))

(defun join-sensors (chip sensor barometer)
  (join-spi-device chip
                   (lambda () (begin-order sensor))
                   (lambda (octet) (trade-octet sensor octet))
                   :select +push-select+)
  (join-spi-device chip
                   (lambda () (begin-air-order barometer))
                   (lambda (octet) (trade-air-octet barometer octet))
                   :select +air-select+))

(defun join-wires (chip plan)
  (set-level chip +switch-pin+ (if (plan-is-on plan) 0 nil))
  (set-volts chip (append (plan-igniters plan) (list 3.3d0 0d0 0.706d0)))

  (when (plan-ask-at plan)
    (type-on-cable chip (/ (plan-ask-at plan) 1000d0) "l")))

(defun use-charges (chip rocket)
  (when (is-high chip +first-pin+)
    (open-parachute rocket :small))

  (when (is-high chip +second-pin+)
    (open-parachute rocket :large)))

(defun see-moment (chip rocket now busy)
  (make-moment :time now
               :height (rocket-height rocket)
               :climb (find-climb rocket)
               :has-first (is-high chip +first-pin+)
               :has-second (is-high chip +second-pin+)
               :is-loud (is-high chip +buzzer-pin+)
               :busy busy))

(defun launch-plan (plan program)
  (let* ((chip (make-board program))
         (rocket (make-standing-rocket 3 (plan-burning-time plan)))
         (tell-seconds (lambda () (read-seconds chip)))
         (sensor (start-sensor tell-seconds :turn #'point-to-nose))
         (barometer (start-barometer tell-seconds))
         (moments '()))
    (join-sensors chip sensor barometer)
    (join-wires chip plan)
    (start-board chip)

    (dotimes (now (plan-milliseconds plan))
      (when (eql now (plan-launch-at plan))
        (launch-rocket rocket))

      (when (eql now (plan-restart-at plan))
        (setf chip (restart-board chip)))

      (multiple-value-call #'show-motion sensor (feel-motion rocket))
      (show-pressure barometer (feel-pressure rocket))

      (let ((busy (run-step chip (* (1+ now) 1d-3))))
        (use-charges chip rocket)
        (move-rocket rocket 1d-3)
        (push (see-moment chip rocket now busy) moments)))

    (make-flight :moments (nreverse moments)
                 :highest (rocket-highest rocket)
                 :diary (read-diary chip)
                 :cable (read-cable chip))))

(defun describe-moment (moment)
  (format nil "at ~D height ~,1F climb ~,1F first ~D second ~D loud ~D busy ~D"
          (moment-time moment)
          (moment-height moment)
          (moment-climb moment)
          (if (moment-has-first moment) 1 0)
          (if (moment-has-second moment) 1 0)
          (if (moment-is-loud moment) 1 0)
          (moment-busy moment)))

;;; Claims

(defun find-moments (flight from to)
  (remove-if-not (lambda (moment) (<= from (moment-time moment) to)) (flight-moments flight)))

(defun count-tones (flight from to)
  "How often the buzzer begins in this time."
  (loop for (one later) on (find-moments flight from to)
        count (and later (moment-is-loud later) (not (moment-is-loud one)))))

(defun find-first (flight reader)
  "The first moment in which a charge has current, or nil."
  (find-if reader (flight-moments flight)))

(defun fires-nothing (flight)
  (notany (lambda (moment) (or (moment-has-first moment) (moment-has-second moment)))
          (flight-moments flight)))

(defun is-near (value wanted room)
  (<= (abs (- value wanted)) room))

(defun check-charges (flight)
  (let* ((moments (flight-moments flight))
         (first-one (find-first flight #'moment-has-first))
         (second-one (find-first flight #'moment-has-second)))
    (list
     (claim "the first charge fires at the top"
            (and first-one (> (moment-height first-one) (* 0.95 (flight-highest flight)))))
     (claim "the second one at least two seconds later"
            (and first-one second-one
                 (>= (- (moment-time second-one) (moment-time first-one)) 2000)))
     (claim "each gets current for one second"
            (and (is-near (count-if #'moment-has-first moments) 1000 1)
                 (is-near (count-if #'moment-has-second moments) 1000 1)))
     (claim "and never both at a time"
            (notany (lambda (moment) (and (moment-has-first moment) (moment-has-second moment)))
                    moments)))))

(defun check-diary (flight)
  (let* ((lines (flight-diary flight))
         (highest (reduce #'max lines :key #'line-height :initial-value 0)))
    (list
     (claim "the diary has 20 lines a second"
            (loop for (one later) on lines
                  always (or (null later) (<= 50 (- (line-time later) (line-time one)) 55))))
     (claim "it knows the greatest height to 3 percent"
            (is-near highest (flight-highest flight) (* 0.03 (flight-highest flight))))
     (claim "it ends with the landing" (< (abs (line-height (first (last lines)))) 3)))))

(defun is-row (line)
  "A row of the table holds seven numbers."
  (and (= (count #\, line) 6)
       (every (lambda (sign) (find sign "0123456789-,")) line)))

(defun read-times (text)
  "The first number of each row."
  (loop for line in (split-lines text)
        when (is-row line)
          collect (parse-integer line :junk-allowed t)))

(defun check-cable (flight)
  (let ((sent (read-times (flight-cable flight)))
        (kept (mapcar #'line-time (flight-diary flight))))
    (claim (format nil "the computer on the cable gets all ~D moments" (length kept))
           (and kept (equal sent kept)))))

(defun check-flight (flight)
  (let ((busiest (reduce #'max (find-moments flight 4200 20000) :key #'moment-busy)))
    (append
     (list (claim "one long tone says that the rocket is ready"
                  (every #'moment-is-loud (find-moments flight 3010 4000))))
     (check-charges flight)
     (check-diary flight)
     (list
      (check-cable flight)
      (claim (format nil "a millisecond needs ~D of its 150000 instructions" busiest)
             (< busiest 75000))))))

(defun check-restart (flight)
  (let ((first-one (find-first flight #'moment-has-first))
        (lines (flight-diary flight)))
    (list
     (claim "nothing fires while the computer starts again"
            (every (lambda (moment) (not (moment-has-first moment))) (find-moments flight 0 16000)))
     (claim "the clock and the barometer fire the first charge"
            (and first-one (is-near (moment-time first-one) 16200 400)))
     (claim "the diary goes on in the same flight"
            (and (find-if (lambda (line) (< (line-time line) 1400)) lines)
                 (find-if (lambda (line) (> (line-time line) 11000)) lines))))))

(defun check-broken-igniter (flight)
  (list
   (claim "six tones tell of an igniter that is broken" (= (count-tones flight 2990 5990) 6))
   (claim "and nothing fires" (fires-nothing flight))))

(defun check-switched-off (flight)
  (list
   (claim "one tone says that the switch is off" (= (count-tones flight 2990 5990) 1))
   (claim "and a launch fires nothing" (fires-nothing flight))))

(defparameter *scenes*
  (list
   (make-scene :name "flight"
               :plan (make-plan :milliseconds 33000 :launch-at 4200 :ask-at 30500)
               :check #'check-flight)
   (make-scene :name "restart"
               :plan (make-plan :milliseconds 17500
                                :launch-at 4200
                                :burning-time 1.4d0
                                :restart-at 5700)
               :check #'check-restart)
   (make-scene :name "broken_igniter"
               :plan (make-plan :milliseconds 6000 :igniters (list +whole+ 0d0))
               :check #'check-broken-igniter)
   (make-scene :name "switched_off"
               :plan (make-plan :milliseconds 6000 :launch-at 3000 :is-on nil)
               :check #'check-switched-off)))

(defun main (&key jobs show words)
  (with-work-folder (folder)
    (let ((program (build-example "rocket/flight_computer" folder)))
      (judge-scenes (choose-scenes words *scenes*)
                    (lambda (plan) (launch-plan plan program))
                    "claims about the rocket hold"
                    :jobs jobs
                    :read-moments #'flight-moments
                    :show (and show #'describe-moment)))))

(run-driver #'main
            :about "Launches the rocket with its computer on the simulated Pico 2."
            :words "flight, restart, broken_igniter or switched_off, or none for all"
            :options '(("--jobs N" :whole nil "how many flights run at a time")
                       ("--show" :flag nil "prints each millisecond")))
