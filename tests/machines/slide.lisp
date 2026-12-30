;;;; Moves the slide of the example, with its program on the simulated Pico 2.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "../boards/simulator/load_simulator.lisp" *load-truename*))
(ves-loader:load-parts "shared/board" "shared/claims")

(defpackage :slide
  (:use :cl :ves-base :machine-board :machine-claims))

(in-package :slide)

(defconstant +step-pin+ 2)
(defconstant +direction-pin+ 3)
(defconstant +driver-pin+ 4)
(defconstant +switch-pin+ 7)
(defconstant +button-pin+ 8)
(defconstant +light-pin+ 25)
(defconstant +least-microseconds+ 1.9d0
  "For the levels of the DRV8825, the slowest of the drivers.")

(defstruct plan
  "place is where the slide stands at the start, in steps from the switch. presses are lists of the
two milliseconds between which the button is down. push is a millisecond and the steps by which
somebody moves the slide then. switch is :well, :never or :cut."
  milliseconds
  (place 1000)
  (presses '())
  push
  (switch :well))

(defstruct slide
  "rises are the times of the last step and direction changes in microseconds. gaps holds a list of
the time and the length of each pause between two steps, the last one first."
  place
  (is-forward nil)
  (rose-at 0d0)
  (fell-at 0d0)
  (turned-at 0d0)
  (shortest-level 1d9)
  (gaps '()))

(defstruct moment
  time
  place
  has-light
  busy)

(defstruct story
  "What happened: the moments, the slide at the end, and what the computer on the cable has read."
  moments
  slide
  cable)

(defun note-level (slide microseconds)
  "Keeps the shortest time for which one of the wires was steady."
  (setf (slide-shortest-level slide) (min (slide-shortest-level slide) microseconds)))

(defun take-rise (slide now)
  (note-level slide (- now (slide-fell-at slide)))
  (note-level slide (- now (slide-turned-at slide)))
  (push (list now (- now (slide-rose-at slide))) (slide-gaps slide))
  (setf (slide-rose-at slide) now)
  (incf (slide-place slide) (if (slide-is-forward slide) 1 -1)))

(defun take-fall (slide now)
  (note-level slide (- now (slide-rose-at slide)))
  (setf (slide-fell-at slide) now))

(defun take-turn (slide now is-forward)
  (note-level slide (- now (slide-rose-at slide)))
  (setf (slide-is-forward slide) is-forward
        (slide-turned-at slide) now))

(defun take-change (slide seconds pin level)
  (let ((now (* seconds 1d6)))
    (cond
      ((= pin +direction-pin+) (take-turn slide now (= level 1)))
      ((/= pin +step-pin+) nil)
      ((= level 1) (take-rise slide now))
      (t (take-fall slide now)))))

(defun is-pressed (plan slide)
  "The switch opens when the slide presses it, and a cut wire looks the same."
  (ecase (plan-switch plan)
    (:well (<= (slide-place slide) 0))
    (:never nil)
    (:cut t)))

(defun is-button-down (plan now)
  (some (lambda (press) (<= (first press) now (second press))) (plan-presses plan)))

(defun set-pins (chip plan slide now)
  (set-level chip +switch-pin+ (if (is-pressed plan slide) nil 0))
  (set-level chip +button-pin+ (if (is-button-down plan now) 0 nil))

  (when (eql now (first (plan-push plan)))
    (incf (slide-place slide) (second (plan-push plan)))))

(defun move-plan (plan program)
  (let ((chip (make-board program))
        (slide (make-slide :place (plan-place plan)))
        (seen 0)
        (moments '()))
    (run-machine chip
                 (plan-milliseconds plan)
                 (lambda (now) (set-pins chip plan slide now))
                 (lambda (now busy)
                   (loop for (seconds pin level) in (read-pin-changes chip seen)
                         do (take-change slide seconds pin level)
                            (incf seen))

                   (push (make-moment :time now
                                      :place (slide-place slide)
                                      :has-light (is-high chip +light-pin+)
                                      :busy busy)
                         moments)))

    (make-story :moments (nreverse moments) :slide slide :cable (read-cable chip))))

(defun describe-moment (moment)
  (format nil "at ~D place ~D light ~D busy ~D"
          (moment-time moment)
          (moment-place moment)
          (if (moment-has-light moment) 1 0)
          (moment-busy moment)))

;;; Claims

(defun find-place-at (story time)
  (moment-place (find time (story-moments story) :key #'moment-time)))

(defun find-moments (story from to)
  (remove-if-not (lambda (moment) (<= from (moment-time moment) to)) (story-moments story)))

(defun is-near (value wanted room)
  (<= (abs (- value wanted)) room))

(defun count-blinks (story from to)
  "How often the light goes on in this time."
  (loop for (one later) on (find-moments story from to)
        count (and later (moment-has-light later) (not (moment-has-light one)))))

(defun list-gaps (story from to)
  "The pauses between two steps in microseconds, between two milliseconds."
  (loop for (time gap) in (slide-gaps (story-slide story))
        when (<= (* from 1000) time (* to 1000))
          collect gap))

(defun check-slide (story)
  (let ((gaps (list-gaps story 3300 4300))
        (busiest (reduce #'max (story-moments story) :key #'moment-busy)))
    (list
     (claim "the light flickers during the search" (> (count-blinks story 100 1000) 7))
     (claim "and stays on once the slide is ready"
            (every #'moment-has-light (find-moments story 2400 7900)))
     (claim "the slide stands 5 millimetres from its switch"
            (is-near (find-place-at story 2400) 400 1))
     (claim "a press sends it to the other end" (is-near (find-place-at story 5200) 16400 1))
     (claim "and the next one back" (is-near (find-place-at story 7900) 400 1))
     (claim (format nil "at full speed the steps come after ~,1F to ~,1F microseconds"
                    (reduce #'min gaps) (reduce #'max gaps))
            (and (> (length gaps) 7900) (> (reduce #'min gaps) 90) (< (reduce #'max gaps) 160)))
     (claim (format nil "both wires are steady for ~,1F microseconds at least"
                    (slide-shortest-level (story-slide story)))
            (> (slide-shortest-level (story-slide story)) +least-microseconds+))
     (claim (format nil "a millisecond needs ~D of its 150000 instructions" busiest)
            (< busiest 75000)))))

(defun check-no-switch (story)
  (list
   (claim "without a switch the slide stops after the longest way"
          (= (- 17000 (find-place-at story 6400)) 18000))
   (claim "and the light blinks twice" (= (count-blinks story 3990 6390) 2))))

(defun check-cut-wire (story)
  (list
   (claim "with a cut wire the slide moves 10 millimetres away and stops"
          (= (find-place-at story 5900) 1800))
   (claim "and the light blinks three times" (= (count-blinks story 2990 5390) 3))))

(defun check-search-again (story)
  (list
   (claim "a slide that somebody has pushed finds its place again, whoever presses the button"
          (is-near (find-place-at story 7400) 400 1))
   (claim "and tells by how many steps it was off"
          (some (lambda (steps) (contains (format nil "came ~D steps away" steps)
                                          (story-cable story)))
                '(-63 -64 -65)))))

(defparameter *scenes*
  (list
   (make-scene :name "slide"
               :plan (make-plan :milliseconds 8000 :presses '((2500 2600) (5300 5400)))
               :check #'check-slide)
   (make-scene :name "no_switch"
               :plan (make-plan :milliseconds 6500 :place 17000 :switch :never)
               :check #'check-no-switch)
   (make-scene :name "cut_wire"
               :plan (make-plan :milliseconds 6000 :switch :cut)
               :check #'check-cut-wire)
   (make-scene :name "search_again"
               :plan (make-plan :milliseconds 7500
                                :presses '((2500 4700) (5200 5300))
                                :push '(2400 64))
               :check #'check-search-again)))

(defun main (&key jobs show words)
  (with-work-folder (folder)
    (let ((program (build-example "stepper/slider" folder)))
      (judge-scenes (choose-scenes words *scenes*)
                    (lambda (plan) (move-plan plan program))
                    "claims about the slide hold"
                    :jobs jobs
                    :read-moments #'story-moments
                    :show (and show #'describe-moment)))))

(run-driver #'main
            :about "Moves the slide with its program on the simulated Pico 2."
            :words "slide, no_switch, cut_wire or search_again, or none for all"
            :options '(("--jobs N" :whole nil "how many scenes run at a time")
                       ("--show" :flag nil "prints each millisecond")))
