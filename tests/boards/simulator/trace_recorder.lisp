;;;; Keeps what a program on the simulated board does. A trace has one event in a line, with its
;;;; time in seconds since the start of the chip.

(defpackage :trace-recorder
  (:use :cl :words :octets :core-state :register-table :chip-state :chip-pins :serial-port
        :chip-registers :pulses :board-inputs :quoted-text)
  (:export #:recorder #:make-recorder #:follow-chip #:note-words #:write-trace))

(in-package :trace-recorder)

(defconstant +longest-part+ 256)
(defconstant +pause+ 3 "A port that is quiet for longer than so many bytes begins a new line.")
(defparameter *ways-to-write* #("set" "flip" "raise" "clear"))
(defparameter *port-names* '(:uart0 "UART0" :uart1 "UART1" :usb "USB"))

(defstruct part
  "Bytes that a port has sent and that stand in no line yet, and when the last one ended."
  (data (make-output) :type vector)
  (seconds 0d0 :type double-float))

(defstruct recorder
  "Events are (time . words). Known holds the value that each register gave last."
  (chip nil :type (or null chip))
  (events (make-array 64 :adjustable t :fill-pointer 0) :type vector)
  (parts '() :type list)
  (known (make-hash-table :test #'equal) :type hash-table)
  (pulses '() :type list))

(defun keep-event (recorder seconds words)
  (vector-push-extend (cons seconds words) (recorder-events recorder)))

(defun note-words (recorder control &rest arguments)
  (keep-event recorder
              (read-seconds (recorder-chip recorder))
              (apply #'format nil control arguments)))

;;; Registers

(defun is-left-out (key address)
  "The clock has no lines, since each line has the time, the USB port none, whose text is kept, and
the divider none, since a program calculates with it."
  (case key
    ((:usb :usb-device-dpram :divider) t)
    ((:timer0 :timer1) (member (logand address #xFFF) '(#x24 #x28)))))

(defun name-place (chip address)
  "The key of the device at an address, the name of its register, and what the address does with a
value."
  (multiple-value-bind (device offset way) (find-register chip address)
    (values (device-key device) (name-register device offset) way)))

(defun find-place (recorder address)
  "The name of a register, or NIL for one that is left out, and how the address writes to it."
  (let ((chip (recorder-chip recorder)))
    (multiple-value-bind (key name way)
        (funcall (or (model-name-place (chip-model chip)) #'name-place) chip address)
      (values (and (not (is-left-out key address)) name)
              way))))

(defun note-read (recorder address value)
  "A register that gives the same value again has no second line."
  (let ((name (find-place recorder address))
        (known (recorder-known recorder)))
    (when (and name (not (eql (gethash name known) value)))
      (setf (gethash name known) value)
      (note-words recorder "read ~A ~A" name (write-hex value)))))

(defun note-write (recorder address value)
  (multiple-value-bind (name way) (find-place recorder address)
    (when name
      (note-words recorder "~A ~A ~A" (svref *ways-to-write* way) name (write-hex value)))))

;;; Pins and pulses

(defun note-pin (recorder pin level)
  "Only what the program drives a pin to is its doing."
  (when (find-driven-level (recorder-chip recorder) pin)
    (note-words recorder "pin ~D ~:[low~;high~]" pin (= level 1))))

(defun is-same-pulse (one two)
  (and (= (pulse-hertz one) (pulse-hertz two))
       (= (pulse-share one) (pulse-share two))))

(defun note-lost-pulses (recorder found)
  (let ((lost (set-difference (mapcar #'pulse-pin (recorder-pulses recorder))
                              (mapcar #'pulse-pin found))))
    (dolist (pin (sort lost #'<))
      (note-words recorder "pulse ~D off" pin))))

(defun note-pulses (recorder)
  (let ((found (find-pulses (recorder-chip recorder))))
    (note-lost-pulses recorder found)

    (dolist (pulse found)
      (let ((earlier (find (pulse-pin pulse) (recorder-pulses recorder) :key #'pulse-pin)))
        (unless (and earlier (is-same-pulse pulse earlier))
          (note-words recorder "pulse ~D ~A hertz ~A percent"
                      (pulse-pin pulse)
                      (write-fixed (pulse-hertz pulse) 1)
                      (write-fixed (* (pulse-share pulse) 100) 1)))))

    (setf (recorder-pulses recorder) found)))

(defun changes-pulses (chip address)
  (loop for key in '(:pwm :io-bank0)
          thereis (= (ash address -15) (ash (device-start (find-device chip key)) -15))))

;;; Ports

(defun end-part (recorder port)
  "Makes a line of the bytes that a port has sent, with the time of the last one."
  (let ((part (getf (recorder-parts recorder) port)))
    (when part
      (keep-event recorder
                  (part-seconds part)
                  (format nil "send ~A ~A"
                          (getf *port-names* port)
                          (quote-octets (part-data part))))
      (remf (recorder-parts recorder) port))))

(defun ends-pause (recorder port now)
  "Whether a UART was quiet for more than three bytes before the one that ends at this time."
  (let ((part (getf (recorder-parts recorder) port)))
    (and part
         (not (eq port :usb))
         (> (- now (part-seconds part))
            (* (1+ +pause+)
               (find-other-octet-time (recorder-chip recorder) port now))))))

(defun find-part-of (recorder port)
  (or (getf (recorder-parts recorder) port)
      (setf (getf (recorder-parts recorder) port) (make-part))))

(defun keep-octet (recorder port octet now)
  (let ((part (find-part-of recorder port)))
    (append-octet (part-data part) octet)
    (setf (part-seconds part) now)

    (when (or (= (length (part-data part)) +longest-part+)
              (and (= octet 10) (is-text (part-data part))))
      (end-part recorder port))))

(defun hear-data (recorder port data)
  (let ((now (read-seconds (recorder-chip recorder))))
    (when (ends-pause recorder port now)
      (end-part recorder port))

    (loop for octet across data
          do (keep-octet recorder port octet now))))

;;; The chip

(defun follow-chip (recorder chip)
  "Listens to a chip: the first one, and each one that a restart makes of it."
  (setf (recorder-chip recorder) chip)
  (clrhash (recorder-known recorder))
  (setf (recorder-pulses recorder) '())
  (setf (chip-listeners chip)
        (make-listeners :read (lambda (address value) (note-read recorder address value))
                        :write (lambda (address value) (note-write recorder address value))
                        :after-write (lambda (address)
                                       (when (changes-pulses chip address)
                                         (note-pulses recorder)))
                        :pin (lambda (pin level) (note-pin recorder pin level))
                        :data (lambda (port data) (hear-data recorder port data)))))

(defun list-input-events (inputs end)
  "The inputs that came before the end, as events with the words behind their time."
  (loop for input in inputs
        for text = (string-trim '(#\Space #\Tab #\Newline #\Return) (input-line input))
        when (<= (input-seconds input) end)
          collect (cons (input-seconds input)
                        (string-left-trim " " (subseq text (position #\Space text))))))

(defun write-trace (recorder inputs reason)
  "The whole trace. Reason says why the chip stopped, and is empty when it did not."
  (let ((end (read-seconds (recorder-chip recorder))))
    (loop for port in (list :uart0 :uart1 :usb)
          do (end-part recorder port))

    (let ((events (stable-sort (append (list-input-events inputs end)
                                       (coerce (recorder-events recorder) 'list))
                               #'< :key #'car))
          (last-words (if (string= reason "")
                          "end"
                          (format nil "end ~A"
                                  (quote-octets (sb-ext:string-to-octets reason))))))
      (format nil "~:{~A ~A~%~}"
              (loop for (seconds . words) in (append events (list (cons end last-words)))
                    collect (list (write-fixed seconds 9) words))))))
