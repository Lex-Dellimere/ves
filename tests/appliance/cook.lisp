;;;; Cooks with the microwave on the simulated Pico 2 and checks its relay, digits, fan and tones.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))
(ves-loader:load-parts "oven_board")

(defpackage :cook
  (:use :cl :ves-base :ves-tests :oven-board))

(in-package :cook)

(defconstant +relay-delay+ 8)

(defstruct scene
  name
  milliseconds
  drives
  presses
  options
  check)

(defstruct (claim (:constructor claim (words holds)))
  words
  holds)

(defun is-between (low value high)
  (and value (<= low value high)))

(defun find-place (time)
  "Gives how many milliseconds after a crossing the contacts move, when the pin changes at time."
  (mod (+ time +relay-delay+) +half-wave+))

(defun moves-at-peak (time)
  (is-between 4 (find-place time) 6))

(defun moves-at-zero (time)
  (or (>= (find-place time) 9) (<= (find-place time) 1)))

(defun is-pulse (pulse from to)
  "Tells whether a pulse begins up to 40 milliseconds after from, and ends as close after to."
  (and (is-between from (pulse-from pulse) (+ from 40))
       (is-between to (pulse-to pulse) (+ to 40))))

(defun is-long-tone (pulse)
  (and (pulse-to pulse)
       (is-between 498 (- (pulse-to pulse) (pulse-from pulse)) 502)))

(defun check-short-run (result)
  (let* ((heats (find-pulses result +relay+))
         (heat (first heats))
         (tones (last (find-pulses result +buzzer+) 3)))
    (list
     (claim "the board says that it is ready" (has-said result "the oven is ready"))
     (claim "the digits show the 2" (string= (find-shown result 480) "   2"))
     (claim "then the time" (string= (find-shown result 700) " 0.02"))
     (claim "and at last the end" (string= (find-shown result 2800) "End "))
     (claim "it heats once for two seconds" (and (= (length heats) 1) (is-pulse heat 510 2510)))
     (claim "the relay closes at a peak" (moves-at-peak (pulse-from heat)))
     (claim "and opens at a crossing" (moves-at-zero (pulse-to heat)))
     (claim "the fan runs with it" (and (is-high-at result +fan+ 1000)
                                        (not (is-high-at result +fan+ 2700))))
     (claim "so does the lamp" (and (is-high-at result +lamp+ 1000)
                                    (not (is-high-at result +lamp+ 2700))))
     (claim "three long tones end it" (every #'is-long-tone tones))
     (claim "and a line in the log" (has-said result "the food is ready")))))

(defun check-open-door (result)
  (let ((heats (find-pulses result +relay+)))
    (list
     (claim "it heats twice" (= (length heats) 2))
     (claim "an open door ends the heat within 12 ms"
            (is-between 1700 (pulse-to (first heats)) 1712))
     (claim "the lamp is on" (is-high-at result +lamp+ 1800))
     (claim "a shut door doesn't bring the heat back, Start does"
            (is-between 2210 (pulse-from (second heats)) 2250))
     (claim "the time stands still" (string= (find-shown result 2100) " 0.04"))
     (claim "and blinks" (string= (find-shown result 1990) "    "))
     (claim "it goes on later" (string= (find-shown result 3100) " 0.03")))))

(defun check-broken-switch (result)
  (let ((heats (find-pulses result +relay+)))
    (list
     (claim "the board says that the switches are broken"
            (has-said result "the switches of the door are broken"))
     (claim "the digits say so too" (string= (find-shown result 1700) "Err "))
     (claim "a switch that works again changes nothing" (string= (find-shown result 2250) "Err "))
     (claim "nor does a loss of power" (string= (find-shown result 2900) "Err "))
     (claim "Stop at the start clears it" (has-said result "the switches of the door are mended"))
     (claim "and only then it heats" (and (= (length heats) 1)
                                          (is-between 4110 (pulse-from (first heats)) 4150))))))

(defun check-low-power (result)
  (let ((heats (find-pulses result +relay+)))
    (list
     (claim "the digits show the power" (string= (find-shown result 890) "  20"))
     (claim "then the time" (string= (find-shown result 1200) " 0.10"))
     (claim "it heats for 8 of 30 seconds" (and (= (length heats) 1)
                                                (is-pulse (first heats) 1010 9010)))
     (claim "the fan runs on" (is-high-at result +fan+ 9300)))))

(defun check-lost-mains (result)
  (let ((heats (find-pulses result +relay+)))
    (list
     (claim "nothing starts without the mains" (string= (find-shown result 700) "   9"))
     (claim "it heats when they are there" (is-between 1110 (pulse-from (first heats)) 1150))
     (claim "and stops soon after them" (is-between 1700 (pulse-to (first heats)) 1860))
     (claim "the time stands still" (string= (find-shown result 2100) " 0.09")))))

(defparameter *shut-door* (set-switches 0 :shut :shut))

(defparameter *scenes*
  (list
   (make-scene
    :name "short_run"
    :milliseconds 5700
    :drives (append *shut-door* (give-mains 20 5700))
    :presses (list (make-press :2 400) (make-press :start 500))
    :check #'check-short-run)
   (make-scene
    :name "open_door"
    :milliseconds 3200
    :drives (append *shut-door*
                    (set-switches 1700 :open :shut)
                    (set-switches 1720 :open :open)
                    (set-switches 1900 :shut :open)
                    (set-switches 1915 :shut :shut)
                    (give-mains 20 3200))
    :presses (list (make-press :5 400)
                   (make-press :start 500)
                   (make-press :start 1800)
                   (make-press :start 2200))
    :check #'check-open-door)
   (make-scene
    :name "broken_switch"
    :milliseconds 4300
    :drives (append *shut-door*
                    (set-switches 500 :shut :open)
                    (set-switches 1900 :shut :shut)
                    (give-mains 20 4300))
    :presses (list (make-press :2 2000)
                   (make-press :start 2100)
                   (make-press :2 2700)
                   (make-press :start 2800)
                   (make-press :stop 3000 3500)
                   (make-press :2 4000)
                   (make-press :start 4100))
    :options '("--resets" "2" "--run-pin" "2300" "--run-pin" "3000")
    :check #'check-broken-switch)
   (make-scene
    :name "low_power"
    :milliseconds 9400
    :drives (append *shut-door* (give-mains 20 9400))
    :presses (list (make-press :1 300)
                   (make-press :0 400)
                   (make-press :power 500)
                   (make-press :power 600)
                   (make-press :power 700)
                   (make-press :power 800 900)
                   (make-press :start 1000))
    :check #'check-low-power)
   (make-scene
    :name "lost_mains"
    :milliseconds 2200
    :drives (append *shut-door* (give-mains 900 1700))
    :presses (list (make-press :9 400) (make-press :start 500) (make-press :start 1100))
    :check #'check-lost-mains)))

(defun choose-scenes (names)
  (if names
      (loop for name in names
            collect (or (find name *scenes* :key #'scene-name :test #'string=)
                        (error "there is no scene ~A" name)))
      *scenes*))

(defun run-scene (scene program lateness)
  (run-with-keys program
                 (scene-milliseconds scene)
                 (scene-drives scene)
                 (scene-presses scene)
                 lateness
                 (scene-options scene)))

(defun count-claims (tally scene result)
  (dolist (claim (funcall (scene-check scene) result))
    (let ((line (format nil "~A: ~A" (scene-name scene) (claim-words claim))))
      (if (claim-holds claim)
          (count-good tally line)
          (count-bad tally line)))))

(defun main (&key jobs words)
  (prepare-simulator)

  (with-work-folder (folder)
    (let* ((scenes (choose-scenes words))
           (program (build-oven folder))
           (lateness (find-lateness program *shut-door*))
           (results (run-jobs (lambda (scene) (run-scene scene program lateness))
                              scenes
                              :jobs jobs))
           (tally (make-tally)))
      (loop for scene in scenes
            for result in results
            do (count-claims tally scene result))

      (report-tally tally "claims about the microwave hold"))))

(run-driver #'main
            :about "Cooks with the microwave on the simulated Pico 2."
            :words "short_run, open_door, broken_switch, low_power or lost_mains, or none for all"
            :options '(("--jobs N" :whole nil "how many scenes run at a time")))
