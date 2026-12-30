;;;; The microwave on the simulated Pico 2, with what is joined to its pins: keys, digits, two door
;;;; switches and the mains. Times are in milliseconds.

(defpackage :oven-board
  (:use :cl :ves-base :ves-tests)
  (:export #:make-press #:set-switches #:give-mains #:build-oven #:find-lateness #:run-with-keys
           #:find-pulses #:pulse-from #:pulse-to #:is-high-at #:find-shown #:has-said
           #:+relay+ #:+buzzer+ #:+lamp+ #:+fan+ #:+half-wave+))

(in-package :oven-board)

(defparameter *example* (project-path "examples/appliance/microwave"))

(defparameter *line-pins* '(2 3 4 5))
(defparameter *segment-pins* '(6 7 8 9 10 11 12 13))
(defparameter *column-pins* '(14 15 16 17))
(defconstant +upper-switch+ 18)
(defconstant +lower-switch+ 19)
(defconstant +crossing+ 20)
(defconstant +relay+ 21)
(defconstant +buzzer+ 22)
(defconstant +lamp+ 25)
(defconstant +fan+ 26)
(defconstant +pin-count+ 30)

(defconstant +half-wave+ 10)
(defconstant +point+ #x80)
(defconstant +patience+ 600 "The seconds that a run may take on a busy computer.")

(defparameter *signs*
  '((#x00 . " ") (#x3F . "0") (#x06 . "1") (#x5B . "2") (#x4F . "3") (#x66 . "4") (#x6D . "5")
    (#x7D . "6") (#x07 . "7") (#x7F . "8") (#x6F . "9") (#x79 . "E") (#x50 . "r") (#x54 . "n")
    (#x5E . "d") (#x40 . "-")))

(defparameter *keys*
  '((:1 0 0) (:2 0 1) (:3 0 2) (:power 0 3) (:4 1 0) (:5 1 1) (:6 1 2) (:7 2 0) (:8 2 1) (:9 2 2)
    (:stop 2 3) (:0 3 1) (:start 3 3))
  "The row and the column of each key.")

(defstruct drive
  "Sets a pin from outside."
  pin
  level
  time)

(defstruct (press (:constructor make-press (key from &optional (to (+ from 40)))))
  key
  from
  to)

(defstruct change
  pin
  level
  time)

(defstruct result
  changes
  words)

(defstruct pulse
  "to is nil for one that lasts until the end."
  from
  to)

;;; What comes from outside

(defun set-switches (time upper lower)
  "A switch that is shut joins its pin to the ground."
  (list (make-drive :pin +upper-switch+ :level (if (eq upper :shut) 0 1) :time time)
        (make-drive :pin +lower-switch+ :level (if (eq lower :shut) 0 1) :time time)))

(defun give-mains (from to)
  (loop for time from from below to by +half-wave+
        collect (make-drive :pin +crossing+ :level 1 :time time)
        collect (make-drive :pin +crossing+ :level 0 :time (+ time 1/2))))

(defun write-drive (drive)
  (format nil "~D=~D@~,4F" (drive-pin drive) (drive-level drive) (drive-time drive)))

(defun write-drives (drives)
  (loop for drive in drives
        collect "--drive"
        collect (write-drive drive)))

;;; What the simulator says

(defun read-change (line)
  "Reads a line such as: pin 6 high at 267 ms. Gives nil for any other."
  (let ((words (split-words line)))
    (when (and (equal (first words) "pin") (= (length words) 6))
      (make-change :pin (parse-integer (second words))
                   :level (if (string= (third words) "high") 1 0)
                   :time (parse-integer (fifth words))))))

(defun read-result (text)
  (loop for line in (split-lines text)
        for change = (read-change line)
        when change collect change into changes
        unless change collect line into words
        finally (return (make-result :changes changes :words words))))

(defun build-oven (folder)
  "Builds the example in the folder and gives its program."
  (copy-folder *example* folder :except '("build"))

  (let ((outcome (run-program (list (find-compiler) "build" folder) :seconds +patience+)))
    (unless (has-succeeded outcome)
      (error "the microwave does not build: ~A" (outcome-errors outcome)))

    (join-path folder "build/program")))

(defun run-board (program milliseconds drives &optional options)
  (let ((outcome (run-program (append (call-simulator "run_pico2.lisp" program "--pins"
                                                      "--milliseconds"
                                                      (format nil "~,4F" milliseconds))
                                      options
                                      (write-drives drives))
                              :seconds +patience+)))
    (unless (has-succeeded outcome)
      (error "the simulator failed: ~A" (outcome-errors outcome)))

    (read-result (outcome-output outcome))))

;;; The rows take turns, so a key joins its column to the ground only while its row is low.

(defun find-falls (result pin)
  "Gives the times at which a pin goes low."
  (loop for change in (result-changes result)
        when (and (= (change-pin change) pin) (zerop (change-level change)))
          collect (change-time change)))

(defun find-lateness (program drives)
  "The simulator rounds each time. Gives how long after the rounded time a row begins."
  (let* ((line (second *line-pins*))
         (rounded (first (find-falls (run-board program 400 drives) line)))
         (early (- rounded 1/2))
         (late (+ rounded 1/2)))
    (loop repeat 4
          for middle = (/ (+ early late) 2)
          do (if (find-falls (run-board program middle drives) line)
                 (setf late middle)
                 (setf early middle)))

    (- late rounded)))

(defun find-key (name)
  (or (rest (assoc name *keys*)) (error "there is no key ~A" name)))

(defun drive-press (press rows lateness)
  "The board reads a row at the end of its millisecond, and the drive has half of one on each side."
  (destructuring-bind (row column) (find-key (press-key press))
    (loop with pin = (nth column *column-pins*)
          for time in (find-falls rows (nth row *line-pins*))
          for begin = (+ time lateness 1/2)
          when (<= (press-from press) time (press-to press))
            collect (make-drive :pin pin :level 0 :time begin)
            and collect (make-drive :pin pin :level 1 :time (+ begin 1)))))

(defun run-with-keys (program milliseconds drives presses lateness options)
  "Runs once to learn when each row is low, and then again with the keys."
  (let* ((last-time (+ 10 (reduce #'max presses :key #'press-to)))
         (rows (run-board program last-time drives options))
         (key-drives (loop for press in presses
                           append (drive-press press rows lateness))))
    (run-board program milliseconds (append drives key-drives) options)))

;;; What a person sees

(defun find-pulses (result pin)
  "Gives the times in which a pin is high."
  (loop with pulses = '()
        for change in (result-changes result)
        when (= (change-pin change) pin)
          do (cond ((plusp (change-level change))
                    (push (make-pulse :from (change-time change)) pulses))
                   (pulses
                    (setf (pulse-to (first pulses)) (change-time change))))
        finally (return (nreverse pulses))))

(defun is-high-at (result pin time)
  (some (lambda (pulse)
          (and (<= (pulse-from pulse) time)
               (or (null (pulse-to pulse)) (< time (pulse-to pulse)))))
        (find-pulses result pin)))

(defun gather-segments (levels)
  (loop for pin in *segment-pins*
        for place from 0
        sum (ash (aref levels pin) place)))

(defun name-segments (segments)
  (let ((sign (rest (assoc (logandc2 segments +point+) *signs*))))
    (concatenate 'string (or sign "?") (if (logtest segments +point+) "." ""))))

(defun find-shown (result time)
  "Gives the text on the four digits, with a point behind the digit that has one."
  (let ((levels (make-array +pin-count+ :initial-element 0))
        (shown (make-array 4 :initial-element 0)))
    (loop for change in (result-changes result)
          for pin = (change-pin change)
          for digit = (position pin *line-pins*)
          while (<= (change-time change) time)
          do (setf (aref levels pin) (change-level change))
          when (and digit (zerop (change-level change)))
            do (setf (aref shown digit) (gather-segments levels)))

    (join-texts (map 'list #'name-segments shown))))

(defun has-said (result words)
  (find words (result-words result) :test #'string=))
