;;;; The watchdog, and the ways in which the chip starts again.

(defpackage :watchdog
  (:use :cl :words :core-state :chip-state :chip-parts)
  (:export #:+watchdog-reset+ #:+loader-reset+ #:+run-reset+ #:+power-cut+
           #:attach-watchdog))

(in-package :watchdog)

(defparameter +watchdog-reset+ "the watchdog resets the chip")
(defparameter +loader-reset+ "the chip restarts into its USB loader")
(defparameter +run-reset+ "the RUN pin resets the chip")
(defparameter +power-cut+ "the power fails")

(defconstant +restart-mark+ #xB007C0D3)

(defstruct watchdog
  (due nil :type moment))

(defun read-wishes (chip)
  "The eight words that a program leaves for the boot ROM."
  (loop for index from 0 below 8
        collect (held chip :watchdog (+ #x0C (* index 4)))))

(defun wants-loader (words)
  (equal (nthcdr 4 words)
         (list +restart-mark+
               (logxor +restart-mark+ (ldb (byte 32 0) (- +restart-mark+)))
               2
               +restart-mark+)))

(defun asks-for-loader (chip words)
  (let ((own-way (model-wants-loader (chip-model chip))))
    (if own-way
        (funcall own-way chip words)
        (wants-loader words))))

(defun bite (chip)
  "The watchdog resets what PSM.WDSEL names. The boot ROM reads what the program left."
  (let ((stages (held chip :psm 8))
        (words (read-wishes chip)))
    (unless (= (logior stages 1 #xC) #x1FFFFFF)
      (stop-run "the watchdog resets only the stages ~A" (write-hex stages)))

    (when (asks-for-loader chip words)
      (stop-run +loader-reset+))

    (when (= (fifth words) +restart-mark+)
      (stop-run "the chip restarts with a wrong wish: ~{~A~^, ~}" (mapcar #'write-hex words)))

    (stop-run +watchdog-reset+)))

(defun feed (chip watchdog)
  (let* ((cycles (ldb (byte 9 0) (held chip :ticks #x34)))
         (step (/ cycles (clock-reference-hertz (chip-clock chip))))
         (steps (ldb (byte 24 0) (held chip :watchdog 4)))
         (due (+ (read-seconds chip) (* steps step))))
    (setf (watchdog-due watchdog) due)
    (ask-for-time chip due)))

(defun check-tick (chip)
  (when (or (not (logbitp 0 (held chip :ticks #x30)))
            (zerop (ldb (byte 9 0) (held chip :ticks #x34))))
    (stop-run "the watchdog starts without its tick")))

(defun control-watchdog (chip watchdog new value)
  (setf (watchdog-due watchdog) nil)

  (when (logbitp 31 value)
    (setf (held chip :watchdog 8) 2)
    (bite chip))

  (when (logbitp 30 new)
    (check-tick chip)
    (feed chip watchdog)))

(defun follow-watchdog (chip watchdog offset new value)
  (cond ((= offset 0) (control-watchdog chip watchdog new value))
        ((and (= offset 4) (watchdog-due watchdog)) (feed chip watchdog))))

(defun pass-watchdog (chip watchdog now)
  (let ((due (watchdog-due watchdog)))
    (when (and due (>= now due))
      (setf (held chip :watchdog 8) 1)
      (bite chip))

    due))

(defun attach-watchdog (chip)
  (let ((watchdog (make-watchdog)))
    (add-part chip
              (make-part :key :watchdog
                         :follow-write (lambda (offset old new value)
                                         (declare (ignore old))
                                         (follow-watchdog chip watchdog offset new value))
                         :pass-time (lambda (now) (pass-watchdog chip watchdog now))))))
