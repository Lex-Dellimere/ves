;;;; Drives the cart of the example through a room, on the simulated Pico 2 with its lidar.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "../boards/simulator/load_simulator.lisp" *load-truename*))
(ves-loader:load-parts "shared/board" "shared/vectors" "shared/octets" "models/room"
                       "shared/claims")

(defpackage :drive
  (:use :cl :ves-base :machine-board :machine-vectors :machine-room :machine-claims))

(in-package :drive)

(defparameter *left-pins* '(2 3) "Forward and backward.")
(defparameter *right-pins* '(4 5))
(defconstant +awake-pin+ 6)
(defconstant +lidar-speed+ 230400)
(defconstant +lidar-start+ 20 "Milliseconds until the sensor sends.")

(defstruct plan
  "place is where the cart starts, in metres, and it looks along x. cut-lidar is the millisecond in
which the cable breaks, or nil."
  milliseconds
  place
  has-black-wall
  cut-lidar)

(defstruct moment
  "Degrees, thousandths of the power, and the millimetres from the lidar to the nearest wall."
  time
  angle
  left
  right
  is-awake
  nearest)

(defun find-power (chip pins)
  "A motor driver that sleeps turns nothing."
  (if (is-high chip +awake-pin+)
      (- (find-high-share chip (first pins)) (find-high-share chip (second pins)))
      0d0))

(defun hear-lidar (chip lidar plan now)
  (let ((packets (turn-lidar lidar 1/1000))
        (is-cut (and (plan-cut-lidar plan) (>= now (plan-cut-lidar plan)))))
    (when (and (>= now +lidar-start+) (not is-cut))
      (dolist (packet packets)
        (send-octets chip :uart1 packet)))))

(defun find-thousandths (power)
  (round (* power 1000)))

(defun see-moment (chip hall cart now)
  (make-moment :time now
               :angle (to-degrees (cart-angle cart))
               :left (find-thousandths (find-power chip *left-pins*))
               :right (find-thousandths (find-power chip *right-pins*))
               :is-awake (is-high chip +awake-pin+)
               :nearest (find-thousandths (find-nearest hall cart))))

(defun drive-plan (plan program)
  "Gives what a person sees in each millisecond."
  (destructuring-bind (x y) (plan-place plan)
    (let* ((chip (make-board program))
           (hall (make-hall :has-black-wall (plan-has-black-wall plan)))
           (cart (make-cart :x x :y y))
           (lidar (start-lidar hall cart))
           (moments '()))

      (join-serial chip :uart1 +lidar-speed+)

      (run-machine chip
                   (plan-milliseconds plan)
                   (lambda (now) (hear-lidar chip lidar plan now))
                   (lambda (now busy)
                     (declare (ignore busy))
                     (move-cart cart
                                (find-power chip *left-pins*)
                                (find-power chip *right-pins*)
                                1d-3)
                     (push (see-moment chip hall cart now) moments)))

      (nreverse moments))))

(defun describe-moment (moment)
  (format nil "at ~D angle ~,1F left ~D right ~D awake ~D nearest ~D"
          (moment-time moment)
          (moment-angle moment)
          (moment-left moment)
          (moment-right moment)
          (if (moment-is-awake moment) 1 0)
          (moment-nearest moment)))

;;; Claims

(defun find-moments (moments from to)
  (remove-if-not (lambda (moment) (<= from (moment-time moment) to)) moments))

(defun goes-ahead (moment)
  (and (moment-is-awake moment) (= (moment-left moment) (moment-right moment))))

(defun goes-far (moment)
  (and (goes-ahead moment) (plusp (moment-left moment))))

(defun is-turning (moment)
  (and (moment-is-awake moment) (minusp (* (moment-left moment) (moment-right moment)))))

(defun is-still (moment)
  (and (zerop (moment-left moment)) (zerop (moment-right moment))))

(defun gets-slower (moments)
  "Noise may move the power by a fiftieth."
  (loop for (one later) on (mapcar #'moment-left (remove-if-not #'goes-ahead moments))
        while later
        always (<= later (+ one 20))))

(defun check-wall (moments)
  "The lidar has 8 millimetres of noise, and the cart believes the nearest point of many."
  (let ((first-turn (find-if #'is-turning moments))
        (end (first (last moments))))
    (list
     (claim "the cart drives once it knows its surroundings"
            (goes-ahead (first (find-moments moments 200 5000))))
     (claim "it gets slower before the wall" (gets-slower (find-moments moments 200 1000)))
     (claim "it turns away at about 40 centimetres"
            (and first-turn (<= 360 (moment-nearest first-turn) 440)))
     (claim "to the side with more room" (and first-turn (plusp (moment-left first-turn))))
     (claim "and drives on" (and (goes-ahead end) (> (moment-angle end) 30)))
     (claim "it never comes closer to a wall than 30 centimetres"
            (every (lambda (moment) (>= (moment-nearest moment) 300)) moments)))))

(defun check-cut-lidar (moments)
  (list
   (claim "the cart drives until the cable breaks"
          (every #'goes-ahead (find-moments moments 300 500)))
   (claim "300 milliseconds later its wheels stand still"
          (every #'is-still (find-moments moments 800 5000)))))

(defun check-black-wall (moments)
  (list
   (claim "the cart never drives toward a wall that gives no light back"
          (loop for moment in moments
                never (and (goes-ahead moment)
                           (plusp (moment-left moment))
                           (< (abs (moment-angle moment)) 60))))
   (claim "it turns away from it" (some #'is-turning moments))
   (claim "and drives on where it can see" (some #'goes-far (last moments 500)))))

(defparameter *scenes*
  (list
   (make-scene :name "wall"
               :plan (make-plan :milliseconds 5000 :place '(2.8d0 1d0))
               :check #'check-wall)
   (make-scene :name "cut_lidar"
               :plan (make-plan :milliseconds 1200 :place '(1d0 1.5d0) :cut-lidar 500)
               :check #'check-cut-lidar)
   (make-scene :name "black_wall"
               :plan (make-plan :milliseconds 4000 :place '(2d0 1.5d0) :has-black-wall t)
               :check #'check-black-wall)))

(defun main (&key jobs show words)
  (with-work-folder (folder)
    (let ((program (build-example "lidar/cart" folder)))
      (judge-scenes (choose-scenes words *scenes*)
                    (lambda (plan) (drive-plan plan program))
                    "claims about the cart hold"
                    :jobs jobs
                    :show (and show #'describe-moment)))))

(run-driver #'main
            :about "Drives the cart on the simulated Pico 2."
            :words "wall, cut_lidar or black_wall, or none for all"
            :options '(("--jobs N" :whole nil "how many drives run at a time")
                       ("--show" :flag nil "prints each millisecond")))
