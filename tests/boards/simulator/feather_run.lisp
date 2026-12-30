;;;; Runs a program for the Feather on the simulated core and prints what a person would see.

(defpackage :feather-run
  (:use :cl :words :octets :core-state :core-run :elf-image :plain-machine :feather :options
        :partner-options)
  (:export #:run-feather))

(in-package :feather-run)

(defparameter *usage*
  "run_feather.lisp PROGRAM [--milliseconds N] [--edges PIN]

PROGRAM is build/program of a project for the Feather. A pin is named as PB6. The run ends at the
time given, 100 ms when none is given, or when the program stops. The exit code is that of the
program.

  --edges PIN           prints the edges of a pin
  --cut-device DATA,CLOCK,BITS@MS
                        a device on two pins was cut off with these bits still to send
  --line-chip DATA,CLOCK
                        the line chip of a network answers over MDIO on two pins")

(defun read-pin (name)
  (or (find-pin name)
      (refuse "~A is no pin" name)))

(defun read-cut-device-on-pins (text)
  (read-cut-device text #'read-pin))

(defun read-line-chip-on-pins (text)
  (read-line-chip text #'read-pin))

(defun read-milliseconds (text)
  "Seconds, from a number of milliseconds."
  (/ (read-number text) 1000))

(defparameter *options*
  '(("--milliseconds" . read-milliseconds)
    ("--cut-device" . read-cut-device-on-pins)
    ("--line-chip" . read-line-chip-on-pins)
    ("--edges" . read-pin)))

(defun find-reason (machine)
  (handler-case (run-core (machine-core machine) +never+)
    (run-stopped (stop)
      (stop-reason stop))))

(defun print-edges (feather wanted stream)
  (loop for (seconds pin level) across (feather-edges feather)
        when (eql pin wanted)
          do (format stream "~A ~:[low~;high~] at ~A us~%"
                     (name-pin pin) (= level 1) (write-fixed (* seconds 1d6) 0))))

(defun print-output (feather options stream)
  (write-string (decode-text (machine-printed (feather-machine feather))) stream)
  (print-edges feather (find-option options "--edges") stream)

  (loop for text across (feather-notes feather)
        do (write-line text stream)))

(defun find-exit-code (reason)
  "The code that a program ended with, or NIL when something else ended the run."
  (let ((start (length "exit ")))
    (when (and (> (length reason) start) (string= reason "exit " :end1 start))
      (parse-integer reason :start start))))

(defun describe-end (machine reason)
  (if (string= reason "the time is over")
      reason
      (format nil "~A, at ~A"
              reason
              (name-address (machine-image machine) (register (machine-core machine) 15)))))

(defun run-feather (words stream)
  "Does what the words behind the command ask for, and gives the exit code."
  (multiple-value-bind (options programs) (read-options words *options*)
    (unless (= (length programs) 1)
      (error 'usage-error :text *usage*))

    (let* ((feather (make-feather (first programs)
                                  (find-option options "--milliseconds" 0.1d0)
                                  (append (find-options options "--cut-device")
                                          (find-options options "--line-chip"))))
           (reason (find-reason (feather-machine feather))))
      (print-output feather options stream)

      (or (find-exit-code reason)
          (progn (write-line (describe-end (feather-machine feather) reason) stream)
                 0)))))
