;;;; Bytes as a radio receiver and a lidar send them.

(defpackage :machine-octets
  (:use :cl)
  (:export #:find-check #:split-word #:make-stick-frame))

(in-package :machine-octets)

(defun find-check (octets polynomial)
  "A CRC of 8 bits, the highest bit first."
  (let ((code 0))
    (loop for octet across octets
          do (setf code (logxor code octet))
             (loop repeat 8
                   for next = (ash code 1)
                   for reduced = (if (logbitp 7 code) (logxor next polynomial) next)
                   do (setf code (logand #xFF reduced))))
    code))

(defun split-word (word count)
  "The bytes of a word, the lowest one first."
  (loop for place below count
        collect (ldb (byte 8 (* 8 place)) word)))

(defun find-channels (roll pitch throttle yaw is-on)
  "Sticks from -1000 to 1000 and a throttle from 0 to 1000 as 16 channels."
  (append (list (+ 992 (floor (* roll 819) 1000))
                (+ 992 (floor (* pitch 819) 1000))
                (+ 172 (floor (* throttle 1639) 1000))
                (+ 992 (floor (* yaw 819) 1000))
                (if is-on 1811 172))
          (make-list 11 :initial-element 992)))

(defun make-stick-frame (sticks)
  "A frame of CRSF. sticks is a list of roll, pitch, throttle, yaw and the switch."
  (let* ((packed (loop for channel in (apply #'find-channels sticks)
                       for place from 0 by 11
                       sum (ash channel place)))
         (body (coerce (cons #x16 (split-word packed 22)) 'vector)))
    (concatenate 'vector
                 (list #xC8 (1+ (length body)))
                 body
                 (list (find-check body #xD5)))))
