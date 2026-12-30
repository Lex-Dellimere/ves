;;;; The converter, which measures the voltage at a pin, with its buffer of eight samples.

(defpackage :converter
  (:use :cl :words :core-state :chip-state :chip-parts :chip-clocks :chip-pins :dma-channels)
  (:export #:attach-converter))

(in-package :converter)

(defconstant +depth+ 8)
(defconstant +hertz+ 48d6)
(defconstant +steps+ 96 "The steps of its clock that a sample takes.")
(defconstant +request+ 48)
(defconstant +warmth-channel+ 4)

(defstruct converter
  "Due is when the present sample ends, and channel what it measures. Has-lost tells that a sample
found no room."
  (due nil :type moment)
  (result 0 :type (unsigned-byte 12))
  (samples '() :type list)
  (channel 0 :type (mod 16))
  (has-lost nil :type boolean))

(defun read-word (chip offset)
  (held chip :adc offset))

(defun is-ready (chip converter)
  "Between two samples at a pace the converter waits, and is ready."
  (let ((due (converter-due converter)))
    (or (null due)
        (> (- due (read-seconds chip)) (/ 97 +hertz+)))))

(defun find-period (chip)
  "The time from one sample to the next while the converter goes on by itself."
  (let* ((pause (read-word chip #x10))
         (steps (if (zerop pause)
                    0
                    (+ 1 (ldb (byte 16 8) pause) (/ (ldb (byte 8 0) pause) 256d0)))))
    (/ (max steps +steps+) +hertz+)))

;;; Samples

(defun measure-volts (chip channel)
  (let ((volts (or (nth channel (world-volts (chip-world chip))) 0d0)))
    (min 4095 (round (* (/ volts 3.3d0) 4096)))))

(defun keep-sample (chip converter)
  "A sample that finds no room is lost, which only a transfer that still runs notices."
  (cond ((< (length (converter-samples converter)) +depth+)
         (add-item (converter-samples converter) (converter-result converter)))
        (t
         (setf (converter-has-lost converter) t)

         (when (is-tied-to chip +request+)
           (stop-run "the converter lost a sample: its buffer was full")))))

(defun pass-converter (chip converter now)
  (let ((due (converter-due converter)))
    (when (and due (>= now (- due 1d-12)))
      (setf (converter-result converter) (measure-volts chip (converter-channel converter)))

      (when (logbitp 0 (read-word chip 8))
        (keep-sample chip converter))

      (setf (converter-due converter)
            (and (logbitp 3 (read-word chip 0))
                 (+ due (find-period chip)))))

    (converter-due converter)))

;;; Registers

(defun read-control (chip converter)
  (let ((control (read-word chip 0)))
    (logior (logandc2 control 4)
            (if (and (is-ready chip converter) (logbitp 0 control)) #x100 0))))

(defun read-buffer-state (chip converter)
  (let ((count (length (converter-samples converter))))
    (logior (logand (read-word chip 8) #x0F00100F)
            (ash count 16)
            (if (zerop count) #x100 0)
            (if (= count +depth+) #x200 0)
            (if (converter-has-lost converter) #x800 0))))

(defun read-sample (converter)
  (unless (converter-samples converter)
    (stop-run "the converter's buffer is read while it is empty"))

  (pop (converter-samples converter)))

(defun read-converter (chip converter offset)
  (case offset
    (0 (read-control chip converter))
    (4 (converter-result converter))
    (8 (read-buffer-state chip converter))
    (12 (read-sample converter))))

(defun check-start (chip value)
  (let ((clock (read-clock chip :converter))
        (channel (ldb (byte 4 12) value)))
    (when (> (abs (- clock +hertz+)) 1d3)
      (stop-run "the converter runs at ~A MHz in place of 48" (write-fixed (/ clock 1d6) 3)))

    (unless (logbitp 0 value)
      (stop-run "the converter starts while it is off"))

    (when (and (= channel +warmth-channel+) (not (logbitp 1 value)))
      (stop-run "the converter measures the warmth while its sensor is off"))

    (when (and (< channel +warmth-channel+)
               (logtest (read-pad chip (+ 26 channel)) #x4C))
      (stop-run "pin ~D has its input or a pull on while the converter reads it"
                (+ 26 channel)))))

(defun start-sample (chip converter value)
  (check-start chip value)
  (setf (converter-due converter)
        (+ (read-seconds chip) (/ +steps+ (read-clock chip :converter))))
  (setf (converter-channel converter) (ldb (byte 4 12) value))
  (ask-for-time chip (converter-due converter)))

(defun control-converter (chip converter value kind)
  (when (and (zerop kind) (not (logbitp 3 value)) (is-ready chip converter))
    (setf (converter-due converter) nil))

  (when (and (logtest value 12) (member kind '(0 2)) (null (converter-due converter)))
    (start-sample chip converter value)))

(defun write-converter (chip converter store)
  "The plain registers keep what is written here too."
  (let ((value (stored-value store)))
    (case (stored-offset store)
      (0 (control-converter chip converter value (stored-kind store)))
      (8 (when (logbitp 11 value)
           (setf (converter-has-lost converter) nil))))

    nil))

(defun attach-converter (chip)
  (let ((converter (make-converter)))
    (add-part chip
              (make-part :key :adc
                         :reset (lambda () (setf converter (make-converter)))
                         :read (lambda (offset) (read-converter chip converter offset))
                         :write (lambda (store) (write-converter chip converter store))
                         :pass-time (lambda (now) (pass-converter chip converter now))
                         :read-requests (lambda ()
                                          (if (and (logbitp 3 (read-word chip 8))
                                                   (converter-samples converter))
                                              (ash 1 +request+)
                                              0))))))
