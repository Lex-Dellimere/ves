;;;; A Cortex-M core with flash, RAM and devices that only keep what is written. It answers
;;;; semihosting calls and the few system calls of a Linux program, so that the core can be compared
;;;; with QEMU.

(defpackage :plain-machine
  (:use :cl :words :octets :core-state :core-registers :core-run :elf-image)
  (:export #:machine #:make-bare-machine #:make-linux-machine #:machine-core #:machine-image
           #:machine-printed #:machine-logged #:machine-devices #:machine-read-port
           #:machine-write-port #:machine-pass-time #:machine-note-text))

(in-package :plain-machine)

(defstruct area
  (start 0 :type word)
  (data nil :type octets))

(defstruct machine
  "Areas is sorted with the highest first. Next-room is where a Linux program gets more memory.
Read-port takes the address of a device and gives a word, or NIL when the plain register answers.
Write-port takes an address, a size and a value, and tells whether it did the store. Pass-time gives
the cycle of the next event."
  (image nil :type image)
  (areas '() :type list)
  (devices (make-hash-table) :type hash-table)
  (printed (make-output) :type vector)
  (logged (make-output) :type vector)
  (next-room #x60000000 :type word)
  (read-port (constantly nil) :type function)
  (write-port (constantly nil) :type function)
  (pass-time (constantly +never+) :type function)
  (note-text #'identity :type function)
  (core nil :type (or null core)))

(defun add-area (machine start data)
  (setf (machine-areas machine)
        (sort (cons (make-area :start start :data data) (machine-areas machine))
              #'>
              :key #'area-start)))

;;; Memory

(defun find-area (machine address size)
  (declare (type word address)
           (type (member 1 2 4) size))

  (dolist (area (machine-areas machine))
    (declare (type area area))

    (when (<= (area-start area)
              address
              (- (+ (area-start area) (length (area-data area))) size))
      (return area))))

(defun is-device (address)
  (<= #x40000000 address #x5FFFFFFF))

(defun is-core-register (address)
  (<= #xE0000000 address #xE00FFFFF))

(defun read-bytes (machine address size)
  (declare (type word address))

  (let ((area (find-area machine address size)))
    (cond (area (read-little (area-data area) (- address (area-start area)) size))
          ((is-core-register address) (read-core-register (machine-core machine) address))
          ((is-device address)
           (or (funcall (machine-read-port machine) address)
               (gethash address (machine-devices machine) 0)))
          (t (raise-fault +precise-bus+ address "a read of ~A" (write-hex address))))))

(defun write-core-memory (core address size value)
  (if (= size 4)
      (write-core-register core address value)
      (write-core-byte core address value)))

(defun write-bytes (machine address size value)
  (declare (type word address value))

  (let ((area (find-area machine address size)))
    (cond (area (write-little (area-data area) (- address (area-start area)) size value))
          ((is-core-register address)
           (write-core-memory (machine-core machine) address size value))
          ((is-device address)
           (unless (funcall (machine-write-port machine) address size value)
             (setf (gethash address (machine-devices machine)) value)))
          (t (raise-fault +precise-bus+ address "a write to ~A" (write-hex address))))))

(defun make-machine-bus (machine)
  "No device raises an interrupt line."
  (make-bus :fetch-half (lambda (address) (read-bytes machine address 2))
            :read-bytes (lambda (address size) (read-bytes machine address size))
            :write-bytes (lambda (address size value) (write-bytes machine address size value))
            :note-text (lambda (text) (funcall (machine-note-text machine) text))
            :finish-exception #'identity
            :refresh-lines (constantly nil)
            :pass-time (lambda () (funcall (machine-pass-time machine)))))

;;; Semihosting

(defun print-text (machine place)
  "Prints the letters from the place on, up to a 0."
  (loop for at from place
        for octet = (read-bytes machine at 1)
        until (zerop octet)
        do (append-octet (machine-printed machine) octet)))

(defun answer-semihost (machine core)
  (let ((kind (register core 0))
        (place (register core 1)))
    (case kind
      (3 (append-octet (machine-printed machine) (read-bytes machine place 1)))
      (4 (print-text machine place))
      (#x20 (stop-run "exit ~D" (read-bytes machine (+ place 4) 4)))
      (#x18 (stop-run "exit 0"))
      (t (setf (register core 0) 0)))))

;;; System calls of Linux. The clock runs 100 million cycles in a second.

(defconstant +second+ 1000000000)

(defun write-output (machine core)
  (let ((output (if (= (register core 0) 2) (machine-logged machine) (machine-printed machine)))
        (count (register core 2)))
    (dotimes (index count)
      (append-octet output (read-bytes machine (+ (register core 1) index) 1)))

    (setf (register core 0) count)))

(defun give-room (machine core)
  (let ((start (machine-next-room machine))
        (size (* 4096 (ceiling (register core 1) 4096))))
    (add-area machine start (make-octets size))
    (setf (register core 0) start)
    (setf (machine-next-room machine) (+ start size 4096))))

(defun write-words (machine place words)
  (loop for word in words
        for at from place by 4
        do (write-bytes machine at 4 word)))

(defun tell-time (machine core is-wide)
  (multiple-value-bind (seconds rest) (floor (* (core-cycles core) 10) +second+)
    (write-words machine
                 (register core 1)
                 (if is-wide (list seconds 0 rest 0) (list seconds rest)))
    (setf (register core 0) 0)))

(defun sleep-until (machine core is-wide)
  (let* ((place (register core 2))
         (seconds (read-bytes machine place 4))
         (rest (read-bytes machine (+ place (if is-wide 8 4)) 4))
         (end (ceiling (+ (* seconds +second+) rest) 10)))
    (pass-cycles core (max 0 (- end (core-cycles core))))
    (setf (register core 0) 0)))

(defun answer-system (machine core)
  (let ((call (register core 7)))
    (case call
      (4 (write-output machine core))
      ((1 248) (stop-run "exit ~D" (ldb (byte 8 0) (register core 0))))
      ((90 192) (give-room machine core))
      (263 (tell-time machine core nil))
      (403 (tell-time machine core t))
      (265 (sleep-until machine core nil))
      (407 (sleep-until machine core t))
      (t (stop-run "the system call ~D" call)))))

;;; Machines

(defun attach-core (machine is-v8)
  (let ((core (make-core :bus (make-machine-bus machine) :is-v8 is-v8)))
    (unless is-v8
      (setf (float-unit-context (core-float-unit core)) #xC0000000))

    (attach-code core)
    (setf (machine-core machine) core)))

(defun fill-segment (segment)
  "The data of a segment with zeros up to its size in memory."
  (let ((data (make-octets (max (segment-held segment) (length (segment-data segment))))))
    (replace data (segment-data segment))))

(defun make-linux-machine (path is-v8)
  (let* ((machine (make-machine :image (load-image path)))
         (core (attach-core machine is-v8)))
    (dolist (segment (image-segments (machine-image machine)))
      (add-area machine (segment-start segment) (fill-segment segment)))

    (add-area machine #x7F000000 (make-octets #x1000000))
    (setf (register core 13) #x7FFF0000)
    (setf (register core 15) (logandc2 (image-entry (machine-image machine)) 1))
    (setf (float-unit-access (core-float-unit core)) (ash 15 20))
    (setf (core-system core) (lambda (core number)
                               (declare (ignore number))
                               (answer-system machine core)))
    machine))

(defun make-bare-machine (path is-v8)
  (let* ((machine (make-machine :image (load-image path)))
         (core (attach-core machine is-v8))
         (segments (image-segments (machine-image machine)))
         (first (segment-load (first segments))))
    (dolist (segment segments)
      (add-area machine (segment-load segment) (segment-data segment)))

    (add-area machine #x20000000 (make-octets #x20000))
    (add-area machine #x38000000 (make-octets #x400000))
    (setf (controls-vectors (core-controls core)) first)
    (setf (register core 13) (read-bytes machine first 4))
    (setf (register core 15) (logandc2 (read-bytes machine (+ first 4) 4) 1))
    (setf (core-semihost core) (lambda (core number)
                                 (declare (ignore number))
                                 (answer-semihost machine core)))
    machine))
