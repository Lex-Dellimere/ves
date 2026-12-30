;;;; Sends pings to a simulated Pico 2 with a USB network card and sees that each comes back.

(defpackage :ping-run
  (:use :cl :words :octets :noise :core-state :core-run :chip-state :usb-host :uf2-image :pico2
        :rp2040 :options :network-blocks :network-host :ping-packets)
  (:import-from :rp2040-bus #:make-bus-side)
  (:export #:run-pings))

(in-package :ping-run)

(defparameter *usage*
  "send_pings.lisp PROGRAM [--seed N] [--count N] [--most N] [--size N] [--trouble pull|pause]
                        [--pico]

PROGRAM is build/program of a project, with program.uf2 beside it. Sends so many pings with up to
--most bytes of data, or all with --size bytes. The trouble comes once a third of them are back: the
cable is pulled for 0.3 s, or the laptop does not read for as long. With --pico the board is a
Pico 1 of revision B0 or B1, beside a busy device at an old hub.")

(defconstant +outage+ 0.3d0)
(defconstant +most-lost+ 40)
(defconstant +end+ 20d0)
(defparameter *small-sizes* '(0 1 5 6 7 20 21 22 55 56 57 85 86 120 184))
(defparameter *frames-in-block* '(1 1 2 3 9 20))

(defstruct wishes
  "What the options ask for. Size is NIL for pings of many sizes."
  (seed 1 :type (integer 0))
  (count 100 :type (integer 0))
  (most 1472 :type (integer 0))
  (size nil :type (or null (integer 0)))
  (trouble nil :type (or null string)))

(defstruct tally
  "Sent holds each frame that went out. Answered counts those before the one that comes back next."
  (sent (make-array 64 :adjustable t :fill-pointer 0) :type vector)
  (answered 0 :type (integer 0))
  (lost 0 :type (integer 0))
  (first-at nil :type moment)
  (last-at 0d0 :type double-float))

(defstruct laptop
  "A computer that only sends pings, on the clock of the board. Waiting is a ping that found no room
in the last block."
  (wishes nil :type wishes)
  (dice nil :type noise)
  (tally (make-tally) :type tally)
  (outage (make-outage) :type outage)
  (host nil :type (or null host))
  (waiting nil :type (or null octets))
  (has-had-trouble nil :type boolean))

(defun count-sent (tally)
  (length (tally-sent tally)))

;;; The pings that go out

(defun choose-item (dice items)
  (nth (next-below dice (length items)) items))

(defun choose-size (laptop)
  (let* ((wishes (laptop-wishes laptop))
         (dice (laptop-dice laptop))
         (most (wishes-most wishes)))
    (or (wishes-size wishes)
        (choose-item dice (list* (next-below dice (1+ most)) most *small-sizes*)))))

(defun find-next-ping (laptop)
  (or (laptop-waiting laptop)
      (setf (laptop-waiting laptop)
            (build-ping (count-sent (laptop-tally laptop))
                        (make-noisy-octets (laptop-dice laptop) (choose-size laptop))))))

(defun send-waiting-ping (laptop)
  (let ((ping (laptop-waiting laptop)))
    (vector-push-extend ping (tally-sent (laptop-tally laptop)))
    (setf (laptop-waiting laptop) nil)
    ping))

(defun choose-frame-count (laptop)
  (if (wishes-size (laptop-wishes laptop))
      (reduce #'max *frames-in-block*)
      (choose-item (laptop-dice laptop) *frames-in-block*)))

(defun take-pings (laptop)
  "The pings of the next block."
  (let ((tally (laptop-tally laptop)))
    (unless (tally-first-at tally)
      (setf (tally-first-at tally) (read-host-time (laptop-host laptop))))

    (loop with room = (- +largest-block+ +front-size+)
          repeat (choose-frame-count laptop)
          while (< (count-sent tally) (wishes-count (laptop-wishes laptop)))
          for needed = (+ (length (find-next-ping laptop)) +most-padding+)
          while (<= needed room)
          do (decf room needed)
          collect (send-waiting-ping laptop))))

;;; The answers that come back

(defun pass-over-lost (tally frame)
  "Counts the pings before the one that this frame answers as lost."
  (let ((place (position-if (lambda (question) (has-same-words frame question))
                            (tally-sent tally)
                            :start (tally-answered tally))))
    (when place
      (incf (tally-lost tally) (- place (tally-answered tally)))
      (setf (tally-answered tally) place))))

(defun check-answer (tally frame)
  (let ((number (tally-answered tally)))
    (when (= number (count-sent tally))
      (stop-run "an answer to nothing"))

    (unless (is-answer-to frame (aref (tally-sent tally) number))
      (stop-run "answer ~D is wrong and has ~D bytes" number (length frame)))))

(defun has-trouble (laptop kind)
  (equal (wishes-trouble (laptop-wishes laptop)) kind))

(defun take-answer (laptop frame)
  (let ((tally (laptop-tally laptop)))
    (when (is-internet frame)
      (when (and (has-trouble laptop "pause") (laptop-has-had-trouble laptop))
        (pass-over-lost tally frame))

      (check-answer tally frame)
      (incf (tally-answered tally))
      (setf (tally-last-at tally) (read-host-time (laptop-host laptop)))

      (when (= (tally-answered tally) (wishes-count (laptop-wishes laptop)))
        (stop-run "all are back")))))

;;; Trouble

(defun is-time-for-trouble (laptop)
  (let ((tally (laptop-tally laptop)))
    (and (wishes-trouble (laptop-wishes laptop))
         (not (laptop-has-had-trouble laptop))
         (< (floor (wishes-count (laptop-wishes laptop)) 3)
            (tally-answered tally)
            (count-sent tally)))))

(defun pull-cable (laptop)
  (let ((now (read-host-time (laptop-host laptop)))
        (outage (laptop-outage laptop)))
    (setf (outage-pull-at outage) now)
    (setf (outage-back-at outage) (+ now +outage+))))

(defun choose-ping-pause (laptop seconds)
  "The seconds until the laptop looks at the card again."
  (cond ((not (is-time-for-trouble laptop)) seconds)
        (t
         (setf (laptop-has-had-trouble laptop) t)

         (cond ((has-trouble laptop "pause") +outage+)
               (t
                (pull-cable laptop)
                seconds)))))

(defun forget-pings (laptop)
  "What was under way when the cable was pulled is lost, and the count begins anew."
  (let ((tally (laptop-tally laptop)))
    (when (plusp (count-sent tally))
      (setf (tally-lost tally) (- (count-sent tally) (tally-answered tally)))
      (setf (fill-pointer (tally-sent tally)) 0)
      (setf (tally-answered tally) 0)
      (setf (laptop-waiting laptop) nil))))

;;; The run and what it tells

(defun make-ping-user (laptop)
  (make-user :begin (lambda () (forget-pings laptop))
             :take-frames (lambda () (take-pings laptop))
             :give-frame (lambda (frame) (take-answer laptop frame))
             :choose-pause (lambda (seconds) (choose-ping-pause laptop seconds))))

(defun make-board (options)
  (if (find-option options "--pico")
      (make-pico :bus-side (make-bus-side :revision 1 :is-busy t :has-old-hub t))
      (make-pico2)))

(defun run-laptop (laptop chip program)
  "Gives why the run ended."
  (setf (laptop-host laptop)
        (connect-network-host chip
                              (make-ping-user laptop)
                              (laptop-outage laptop)
                              (make-broadcast-stream)))
  (setf (world-end (chip-world chip)) +end+)
  (load-uf2 chip (concatenate 'string program ".uf2"))
  (start-program chip)

  (handler-case (run-core (chip-core chip) +never+)
    (run-stopped (stop)
      (stop-reason stop))))

(defun has-passed (laptop)
  (let ((tally (laptop-tally laptop))
        (wishes (laptop-wishes laptop)))
    (and (= (tally-answered tally) (wishes-count wishes))
         (if (wishes-trouble wishes)
             (<= 1 (tally-lost tally) +most-lost+)
             (zerop (tally-lost tally))))))

(defun measure-speed (tally)
  "Millions of bits in a second, each way."
  (let ((bits (* 8 (reduce #'+ (tally-sent tally) :key #'length)))
        (seconds (- (tally-last-at tally) (or (tally-first-at tally) 0d0))))
    (/ bits (max seconds 1d-9) 1d6)))

(defun print-result (laptop reason stream)
  (let ((tally (laptop-tally laptop)))
    (format stream "~:[FAIL~;ok  ~] ~A: ~D of ~D back, ~D lost, ~A Mbit/s each way, ~A~%"
            (has-passed laptop)
            (or (wishes-trouble (laptop-wishes laptop)) "pings")
            (tally-answered tally)
            (count-sent tally)
            (tally-lost tally)
            (write-fixed (measure-speed tally) 2)
            reason)))

(defun read-trouble (text)
  (if (member text '("pull" "pause") :test #'string=)
      text
      (error 'usage-error :text *usage*)))

(defparameter *options*
  '(("--seed" . read-integer)
    ("--count" . read-integer)
    ("--most" . read-integer)
    ("--size" . read-integer)
    ("--trouble" . read-trouble)
    ("--pico" . nil)))

(defun read-wishes (options)
  (make-wishes :seed (find-option options "--seed" 1)
               :count (find-option options "--count" 100)
               :most (find-option options "--most" 1472)
               :size (find-option options "--size")
               :trouble (find-option options "--trouble")))

(defun run-pings (words stream)
  "Gives exit code 1 when a ping is lost that should not be."
  (multiple-value-bind (options programs) (read-options words *options*)
    (unless (= (length programs) 1)
      (error 'usage-error :text *usage*))

    (let* ((wishes (read-wishes options))
           (laptop (make-laptop :wishes wishes :dice (start-noise (wishes-seed wishes))))
           (reason (run-laptop laptop (make-board options) (first programs))))
      (print-result laptop reason stream)
      (if (has-passed laptop) 0 1))))
