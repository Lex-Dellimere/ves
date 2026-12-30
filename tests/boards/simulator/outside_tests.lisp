;;;; What a caller of the simulated Pico 2 can put around the chip: sbcl --script outside_tests.lisp

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(load (merge-pathnames "load_simulator.lisp" *load-truename*))

(defpackage :outside-tests
  (:use :cl :ves-base)
  (:shadowing-import-from :pico2 #:start-program)
  (:import-from :chip-state
                #:chip-world #:chip-turns #:world-spi-device #:world-i2c-targets #:world-partners
                #:read-seconds #:chip-clock #:clock-ticks #:make-tick-count #:held)
  (:import-from :chip-clocks #:count-steps)
  (:import-from :chip-timers #:find-alarm-time #:round-steps)
  (:import-from :cut-device #:connect-cut-device)
  (:import-from :sensors #:make-target)
  (:import-from :pulses #:find-pulses #:describe-pulse)
  (:import-from :uf2-image #:load-uf2)
  (:import-from :usb-host #:host-received)
  (:import-from :pico2 #:make-pico2 #:run-to #:find-host))

(in-package :outside-tests)

(defconstant +millisecond+ 1d-3)

(defun build-program (name folder)
  "A chip with a program of tests/boards in its flash, which has not started yet."
  (let ((copy (join-path folder name)))
    (copy-folder (project-path "tests/boards" name) copy :except '("build"))

    (let ((outcome (run-program (list (find-compiler) "build" copy) :seconds 60)))
      (unless (has-succeeded outcome)
        (error "~A does not build: ~A" name (outcome-errors outcome))))

    (let ((chip (make-pico2)))
      (load-uf2 chip (join-path copy "build/program.uf2"))
      chip)))

(defun run-in-pieces (chip milliseconds)
  "Gives why the chip stopped before its time, or NIL. The time of the chip moves with each piece."
  (loop for count from 1 to milliseconds
        for reason = (run-to chip (* count +millisecond+))
        when reason
          return reason
        unless (<= 0 (- (read-seconds chip) (* count +millisecond+)) 1d-5)
          return (format nil "after ~D ms the chip is at ~F s" count (read-seconds chip))))

(defun read-log (chip)
  (decode-text (host-received (find-host chip))))

(defun check-spi-device (folder)
  "A device that sends each byte back with one more."
  (let ((chip (build-program "pico2_buses" folder)))
    (setf (world-spi-device (chip-world chip))
          (lambda (chip octet)
            (declare (ignore chip))
            (mod (1+ octet) 256)))
    (start-program chip)

    (or (run-in-pieces chip 400)
        (unless (contains "spi 166 91" (read-log chip))
          (format nil "the program says ~S" (read-log chip))))))

(defun add-hundred (registers place octet)
  (setf (aref registers place) (+ octet 100)))

(defun check-i2c-targets (folder)
  "One that adds 100 to each byte it gets takes the place of the memory, and one is new."
  (let ((chip (build-program "pico2_buses" folder)))
    (setf (world-i2c-targets (chip-world chip))
          (list #x50 (make-target :after-write #'add-hundred)
                #x51 (make-target)))
    (start-program chip)

    (or (run-in-pieces chip 400)
        (let ((said (read-log chip)))
          (unless (and (contains "written 1 read 1: 101 103 0" said)
                       (contains "a device that is not there: 1" said))
            (format nil "the program says ~S" said))))))

(defun check-pulses (folder)
  (let ((chip (build-program "pico2_buses" folder)))
    (start-program chip)

    (or (run-in-pieces chip 100)
        (describe-difference (join-texts '("pin 2: 16.0 kHz, high for 25.0 percent"
                                           "pin 3: 16.0 kHz, high for 90.0 percent")
                                         (string #\Newline))
                             (join-texts (mapcar #'describe-pulse (find-pulses chip))
                                         (string #\Newline))))))

(defconstant +light+ 25 "The pin of the light, which the program drives high after 500 ms.")
(defconstant +free-pin+ 24)

(defun check-fight-for-a-pin (folder)
  "A device that holds a pin low, while the program drives it high, ends the run."
  (let ((chip (build-program "pico2_blink" folder))
        (wanted "the chip drives pin 25 high while a device pulls it low"))
    (setf (world-partners (chip-world chip))
          (list (connect-cut-device +light+ +free-pin+ '(0) 0.6d0)))
    (start-program chip)

    (let ((reason (run-in-pieces chip 900)))
      (unless (equal reason wanted)
        (format nil "the run ends with ~S" reason)))))

(defconstant +tenth+ 1d-4 "A tenth of a millisecond.")
(defconstant +most-looks+ 10 "More than one reaction needs. After 200 the simulator moves time on.")

(defun check-looks-of-a-sleeper (folder)
  "A program that sleeps between its looks at the timer does not wait by looking."
  (let ((chip (build-program "pico2_gap" folder)))
    (start-program chip)

    (loop for count from 1 to 3000
          for reason = (run-to chip (* count +tenth+))
          when reason
            return reason
          when (> (chip-turns chip) +most-looks+)
            return (format nil "~D looks at the timer count at ~F s"
                           (chip-turns chip) (* count +tenth+)))))

(defparameter *parts-of-a-step* '(0d0 1d-7 0.25d0 0.5d0 0.9999d0 0.9999995d0 0.99999999d0)
  "The last two are read as a whole step, since a sum of times can lie a little below one.")

(defun find-count-of-alarm (chip steps wanted)
  "The count at which an alarm for a count rings, when the timer has made so many steps by now."
  (setf (cdr (assoc :timer0 (clock-ticks (chip-clock chip))))
        (make-tick-count :steps steps :since (read-seconds chip)))
  (setf (held chip :timer0 #x10) wanted)

  (round-steps (count-steps chip :timer0 (find-alarm-time chip :timer0 0))))

(defun check-alarms-ring-at-their-count (folder)
  "A program that finds its alarm rung too early would sleep and set no other."
  (let ((chip (build-program "pico2_gap" folder)))
    (start-program chip)

    (or (run-to chip 0.01d0)
        (loop for part in *parts-of-a-step*
              for count = (find-count-of-alarm chip (+ 20000 part) 20010)
              unless (= count 20010)
                return (format nil "an alarm for 20010 rings at ~D, set at ~F"
                               count (+ 20000 part))))))

(defun main ()
  (with-work-folder (folder)
    (report-tally (check-all (lambda (check) (funcall check folder))
                             '(check-spi-device check-i2c-targets check-pulses
                               check-fight-for-a-pin
                               check-looks-of-a-sleeper
                               check-alarms-ring-at-their-count)
                             :jobs 1
                             :name (lambda (check) (string-downcase check)))
                  "checks hold")))

(run-driver #'main
            :about "Tests what can be put around the simulated Pico 2. VES names the compiler.")
