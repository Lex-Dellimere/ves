;;;; What answers at the other end of the buses: the motion sensor LIS3DH on SPI, and on I2C the
;;;; pressure sensor BMP280 and a memory of 256 bytes.

(defpackage :sensors
  (:use :cl :octets)
  (:export #:motion-sensor #:make-motion-sensor #:select-sensor #:trade-octet
           #:target #:make-target #:make-memory-target #:make-pressure-target
           #:target-registers #:target-place #:read-target #:write-target))

(in-package :sensors)

;;; LIS3DH. It takes the first byte after its select pin fell as a register, and moves on to the
;;; next one only when bit 6 of that byte is set.

(defparameter *measured-motion* #(#x00 #x40 #x00 #xC0 #x10 #x00))

(defun make-motion-registers ()
  (let ((registers (make-octets 128)))
    (setf (aref registers #x0F) #x33)
    (setf (aref registers #x20) #x07)
    registers))

(defstruct motion-sensor
  "Place is the register that the next byte belongs to, or NIL right after the select."
  (registers (make-motion-registers) :type octets)
  (place nil :type (or null (mod 64)))
  (is-read nil :type boolean)
  (goes-on nil :type boolean))

(defun select-sensor (sensor)
  (setf (motion-sensor-place sensor) nil))

(defun choose-register (sensor octet)
  (setf (motion-sensor-place sensor) (ldb (byte 6 0) octet))
  (setf (motion-sensor-is-read sensor) (logbitp 7 octet))
  (setf (motion-sensor-goes-on sensor) (logbitp 6 octet)))

(defun write-motion-register (registers place octet)
  (setf (aref registers place) octet)

  (when (plusp (ash (aref registers #x20) -4))
    (replace registers *measured-motion* :start1 #x28)))

(defun use-register (sensor octet)
  (let ((registers (motion-sensor-registers sensor))
        (place (motion-sensor-place sensor)))
    (when (motion-sensor-goes-on sensor)
      (setf (motion-sensor-place sensor) (mod (1+ place) 64)))

    (cond ((motion-sensor-is-read sensor) (aref registers place))
          (t (write-motion-register registers place octet) #xFF))))

(defun trade-octet (sensor octet)
  "Takes a byte and gives the one that comes back in the same time."
  (cond ((motion-sensor-place sensor) (use-register sensor octet))
        (t (choose-register sensor octet) #xFF)))

;;; Devices with 256 registers on I2C

(defstruct target
  "Place is the register that comes next. After-read and after-write act on the registers once one
was used: they take the registers, its place, and the byte."
  (registers (make-octets 256) :type octets)
  (place 0 :type (mod 256))
  (after-read (constantly nil) :type function)
  (after-write (constantly nil) :type function))

(defun read-target (target)
  (let* ((registers (target-registers target))
         (place (target-place target))
         (octet (aref registers place)))
    (funcall (target-after-read target) registers place octet)
    (setf (target-place target) (mod (1+ place) 256))
    octet))

(defun write-target (target octet)
  (let ((registers (target-registers target))
        (place (target-place target)))
    (setf (aref registers place) octet)
    (funcall (target-after-write target) registers place octet)
    (setf (target-place target) (mod (1+ place) 256))))

(defun make-memory-target ()
  (make-target))

;;; BMP280. It holds the calibration and the example reading of its datasheet. It gives 0x80000 as
;;; each value until it is told to measure, and says once that it still loads its calibration.

(defparameter *calibration*
  #(#x70 #x6B #x43 #x67 #x18 #xFC #x7D #x8E #x43 #xD6 #xD0 #x0B
    #x27 #x0B #x8C #x00 #xF9 #xFF #x8C #x3C #xF8 #xC6 #x70 #x17))

(defparameter *unmeasured* #(#x80 0 0 #x80 0 0))
(defparameter *measured* #(#x65 #x5A #xC0 #x7E #xED 0))

(defun make-pressure-registers ()
  (let ((registers (make-octets 256)))
    (replace registers *calibration* :start1 #x88)
    (setf (aref registers #xD0) #x58)
    (setf (aref registers #xF3) 1)
    (replace registers *unmeasured* :start1 #xF7)
    registers))

(defun end-loading (registers place octet)
  (declare (ignore octet))
  (when (= place #xF3)
    (setf (aref registers #xF3) 0)))

(defun measure-pressure (registers place octet)
  (when (and (= place #xF4) (= (ldb (byte 2 0) octet) 3))
    (replace registers *measured* :start1 #xF7)))

(defun make-pressure-target ()
  (make-target :registers (make-pressure-registers)
               :after-read #'end-loading
               :after-write #'measure-pressure))
