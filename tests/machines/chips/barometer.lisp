;;;; A BMP388 on SPI that measures every 20 milliseconds once it is told to. It sends one byte
;;;; before the first register.

(defpackage :machine-barometer
  (:use :cl)
  (:export #:barometer #:start-barometer #:barometer-is-cut #:begin-air-order #:trade-air-octet
           #:show-pressure))

(in-package :machine-barometer)

(defconstant +identity+ #x00)
(defconstant +own-identity+ #x50)
(defconstant +state+ #x03)
(defconstant +both-ready+ #x60)
(defconstant +power+ #x1B)
(defconstant +all-on+ #x33)
(defconstant +factory-numbers+ #x31)
(defconstant +command+ #x7E)
(defconstant +restart+ #xB6)
(defconstant +pause+ 0.02d0 "Seconds from one value to the next.")

(defparameter *numbers*
  '(#x20 #x4E #x00 #x40 #x00 #xFF #x7F #x00 #x40 0 0 0 0 0 0 0 0 0 0 0 0)
  "20000 and 16384 for the warmth, and 32767 and 16384 for the pressure. With these the sums of
Bosch are straight lines.")

(defconstant +warmth+ 5447680 "20 degrees with these numbers.")
(defconstant +steps-for-pascal+ (/ (* 100 (ash 1 18)) (* 25 16383)))

(defstruct barometer
  "tell-seconds gives the time. order counts the bytes of an order, place is its register, and
next-at is when the next value is ready, or nil while the chip sleeps."
  tell-seconds
  (registers (make-array 128 :initial-element 0))
  (order 0)
  (place 0)
  (is-reading nil)
  (next-at nil)
  (pressure 100000)
  (is-cut nil))

(defun restart-barometer (barometer)
  (let ((registers (barometer-registers barometer)))
    (fill registers 0)
    (setf (aref registers +identity+) +own-identity+)
    (replace registers *numbers* :start1 +factory-numbers+)
    (setf (barometer-next-at barometer) nil)))

(defun start-barometer (tell-seconds)
  (let ((barometer (make-barometer :tell-seconds tell-seconds)))
    (restart-barometer barometer)
    barometer))

(defun read-time (barometer)
  (funcall (barometer-tell-seconds barometer)))

(defun keep-value (registers place value)
  "Three bytes, the lowest first."
  (loop for index below 3
        do (setf (aref registers (+ place index)) (ldb (byte 8 (* 8 index)) value))))

(defun show-pressure (barometer pascals)
  "Measures when it is time to."
  (let ((next-at (barometer-next-at barometer))
        (registers (barometer-registers barometer)))
    (when (and next-at (>= (read-time barometer) next-at))
      (incf (barometer-next-at barometer) +pause+)
      (setf (aref registers +state+) +both-ready+)
      (keep-value registers (+ +state+ 1) (round (* pascals +steps-for-pascal+)))
      (keep-value registers (+ +state+ 4) +warmth+))))

(defun write-register (barometer place octet)
  (cond
    ((and (= place +command+) (= octet +restart+))
     (restart-barometer barometer))
    (t
     (setf (aref (barometer-registers barometer) place) octet)

     (when (= place +power+)
       (setf (barometer-next-at barometer)
             (and (= octet +all-on+) (+ (read-time barometer) +pause+)))))))

(defun begin-air-order (barometer)
  (setf (barometer-order barometer) 0))

(defun read-next (barometer)
  "The state forgets that a value is ready once somebody has read it."
  (let* ((registers (barometer-registers barometer))
         (place (barometer-place barometer))
         (octet (aref registers place)))
    (when (= place +state+)
      (setf (aref registers place) 0))

    (setf (barometer-place barometer) (logand (1+ place) #x7F))

    octet))

(defun trade-air-octet (barometer octet)
  "Gives what the sensor sends back while it hears a byte."
  (let ((order (barometer-order barometer)))
    (incf (barometer-order barometer))

    (cond
      ((barometer-is-cut barometer) #xFF)
      ((zerop order)
       (setf (barometer-place barometer) (logand octet #x7F)
             (barometer-is-reading barometer) (logbitp 7 octet))
       #xFF)
      ((not (barometer-is-reading barometer))
       (write-register barometer (barometer-place barometer) octet)
       #xFF)
      ((= order 1) #xFF)
      (t (read-next barometer)))))
