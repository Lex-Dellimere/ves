;;;; A Feather as the ports of its chip see it: every pin has a level, and a pull up outside, as the
;;;; lines of a bus have. The other devices only keep what is written.

(defpackage :feather
  (:use :cl :words :core-state :plain-machine :partners)
  (:export #:make-feather #:feather-machine #:feather-notes #:feather-edges
           #:find-pin #:name-pin))

(in-package :feather)

(defconstant +hertz+ 16000000)
(defconstant +ports+ #x40020000)
(defconstant +port-size+ #x400)
(defconstant +port-count+ 9)
(defconstant +pins-of-a-port+ 16)
(defconstant +pin-count+ 144)

(defconstant +modes+ 0)
(defconstant +open-drains+ 4)
(defconstant +inputs+ 16)
(defconstant +outputs+ 20)
(defconstant +set-and-clear+ 24)
(defconstant +output-mode+ 1)

(defun make-pin-bits (bit)
  (make-array +pin-count+ :element-type 'bit :initial-element bit))

(defstruct (feather (:constructor make-board))
  "Levels holds the level of each pin, and pulled has a 1 where a partner holds a pin low. Edges are
lists of the seconds, the pin and its new level, and notes are texts."
  (machine nil :type machine)
  (end 0d0 :type double-float)
  (levels (make-pin-bits 1) :type (simple-bit-vector 144))
  (pulled (make-pin-bits 0) :type (simple-bit-vector 144))
  (partners '() :type list)
  (wires nil :type (or null wires))
  (edges (make-array 64 :adjustable t :fill-pointer 0) :type vector)
  (notes (make-array 8 :adjustable t :fill-pointer 0) :type vector))

;;; The names of the pins

(defun name-pin (pin)
  (multiple-value-bind (port place) (floor pin +pins-of-a-port+)
    (format nil "P~A~D" (code-char (+ (char-code #\A) port)) place)))

(defun find-pin (name)
  "The number of a pin such as PB6, or NIL."
  (loop for pin from 0 below +pin-count+
        when (string= name (name-pin pin))
          return pin))

;;; Levels

(defun find-core (feather)
  (machine-core (feather-machine feather)))

(defun read-seconds (feather)
  (/ (coerce (core-cycles (find-core feather)) 'double-float) +hertz+))

(defun read-register (feather port offset)
  (gethash (+ +ports+ (* port +port-size+) offset)
           (machine-devices (feather-machine feather))
           0))

(defun find-driven-level (feather pin)
  "The level that the program gives a pin, or NIL. A pin that serves a device lets go."
  (multiple-value-bind (port place) (floor pin +pins-of-a-port+)
    (let ((mode (ldb (byte 2 (* place 2)) (read-register feather port +modes+)))
          (level (ldb (byte 1 place) (read-register feather port +outputs+)))
          (is-open (logbitp place (read-register feather port +open-drains+))))
      (when (and (= mode +output-mode+)
                 (not (and is-open (= level 1))))
        level))))

(defun find-level (feather pin)
  (let ((driven (find-driven-level feather pin))
        (is-pulled (= 1 (sbit (feather-pulled feather) pin))))
    (when (and is-pulled (eql driven 1))
      (stop-run "the chip drives ~A high while a device pulls it low" (name-pin pin)))

    (cond (is-pulled 0)
          (driven)
          (t 1))))

(defun change-pin (feather pin)
  (let ((level (find-level feather pin)))
    (unless (= level (sbit (feather-levels feather) pin))
      (setf (sbit (feather-levels feather) pin) level)
      (vector-push-extend (list (read-seconds feather) pin level) (feather-edges feather))
      (tell-partners (feather-partners feather) (feather-wires feather) pin level))))

(defun pull-pin (feather pin is-low)
  (setf (sbit (feather-pulled feather) pin) (if is-low 1 0))
  (change-pin feather pin))

;;; The registers of the ports

(defun find-port (address)
  "The port that an address belongs to and the offset there, or NIL."
  (multiple-value-bind (port offset) (floor (- address +ports+) +port-size+)
    (when (< -1 port +port-count+)
      (values port offset))))

(defun gather-inputs (feather port)
  (loop for place from 0 below +pins-of-a-port+
        for pin from (* port +pins-of-a-port+)
        sum (ash (sbit (feather-levels feather) pin) place)))

(defun read-port (feather address)
  (multiple-value-bind (port offset) (find-port address)
    (when (and port (= offset +inputs+))
      (gather-inputs feather port))))

(defun mix-outputs (old value)
  "The high half of a value clears outputs, and the low half sets them."
  (logior (logandc2 old (ash value -16))
          (ldb (byte 16 0) value)))

(defun store-in-port (feather address offset value)
  (let ((devices (machine-devices (feather-machine feather)))
        (outputs (+ (- address offset) +outputs+)))
    (if (= offset +set-and-clear+)
        (setf (gethash outputs devices) (mix-outputs (gethash outputs devices 0) value))
        (setf (gethash address devices) value))))

(defun write-port (feather address value)
  "Tells whether the address belongs to a port."
  (multiple-value-bind (port offset) (find-port address)
    (when port
      (store-in-port feather address offset value)

      (loop for place from 0 below +pins-of-a-port+
            do (change-pin feather (+ (* port +pins-of-a-port+) place)))

      t)))

;;; Time

(defun find-cycle (seconds)
  "The first cycle at which a time has passed."
  (1+ (truncate (* seconds +hertz+))))

(defun pass-time (feather)
  "Does all that is due, and gives the cycle of the next event."
  (let ((now (read-seconds feather))
        (end (feather-end feather)))
    (when (>= now end)
      (stop-run "the time is over"))

    (let ((due (pass-time-of-partners (feather-partners feather) (feather-wires feather) now)))
      (find-cycle (if due (min due end) end)))))

;;; The board

(defun note (feather text)
  (vector-push-extend text (feather-notes feather)))

(defun lay-wires (feather)
  (make-wires :pull (lambda (pin is-low) (pull-pin feather pin is-low))
              :note (lambda (text) (note feather text))
              :read-time (lambda () (read-seconds feather))
              :ask-for-call (lambda (seconds)
                              (ask-for-event (find-core feather) (find-cycle seconds)))))

(defun make-feather (path end partners)
  "A board with a program, which ends at a time. The partners are on its pins."
  (let* ((machine (make-bare-machine path nil))
         (feather (make-board :machine machine :end end :partners partners)))
    (setf (feather-wires feather) (lay-wires feather))
    (setf (machine-read-port machine) (lambda (address) (read-port feather address)))
    (setf (machine-write-port machine) (lambda (address size value)
                                         (declare (ignore size))
                                         (write-port feather address value)))
    (setf (machine-pass-time machine) (lambda () (pass-time feather)))
    (setf (machine-note-text machine) (lambda (text) (note feather text)))
    feather))
