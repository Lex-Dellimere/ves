;;;; The line chip of a network card on the two wires of MDIO (IEEE 802.3, clause 22). It takes 32
;;;; ones, 01, 10 for a read, five bits of its address and five of the register at rising edges of
;;;; the clock. It then pulls the line low for the second bit of the turn and sends 16 bits.

(defpackage :line-chip
  (:use :cl :partners)
  (:export #:connect-line-chip))

(in-package :line-chip)

(defconstant +address+ 1)
(defparameter *registers* '(2 #x0022 3 #x1622))
(defconstant +frame-size+ 46)
(defconstant +call+ #xFFFFFFFF6 "The first 36 bits of a frame: 32 ones, 01 and 10.")

(defstruct (line-chip (:conc-name chip-))
  "Heard holds the last bits of the line, the newest lowest. Answer is what is still to send, or
:none while the chip listens."
  (data 0 :type fixnum)
  (clock 0 :type fixnum)
  (data-level 1 :type bit)
  (heard 0 :type (unsigned-byte 46))
  (answer :none :type (or list (eql :none))))

(defun find-answer (heard)
  "The bits that answer a frame, or :none when the frame is no read of this chip."
  (if (and (= (ldb (byte 36 10) heard) +call+)
           (= (ldb (byte 5 5) heard) +address+))
      (let ((value (getf *registers* (ldb (byte 5 0) heard) #xFFFF)))
        (cons 0 (loop for place from 15 downto 0
                      collect (ldb (byte 1 place) value))))
      :none))

(defun hear-bit (chip)
  (setf (chip-heard chip)
        (ldb (byte +frame-size+ 0)
             (logior (ash (chip-heard chip) 1) (chip-data-level chip))))
  (setf (chip-answer chip) (find-answer (chip-heard chip))))

(defun send-bit (chip wires)
  "Lets the line go behind the last bit, and listens again."
  (let ((bit (first (chip-answer chip))))
    (setf (chip-answer chip) (if bit (rest (chip-answer chip)) :none))
    (pull-line wires (chip-data chip) (eql bit 0))

    (unless bit
      (setf (chip-heard chip) 0))))

(defun notice (chip wires pin level)
  (cond ((= pin (chip-data chip)) (setf (chip-data-level chip) level))
        ((/= pin (chip-clock chip)) nil)
        ((= level 0) nil)
        ((eq (chip-answer chip) :none) (hear-bit chip))
        (t (send-bit chip wires))))

(defun connect-line-chip (data clock)
  (let ((chip (make-line-chip :data data :clock clock)))
    (make-partner :notice (lambda (wires pin level) (notice chip wires pin level)))))
