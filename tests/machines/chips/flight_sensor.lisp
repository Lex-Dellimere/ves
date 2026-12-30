;;;; An ICM-42688-P that lies flat in its machine, with its X to the front, its Y to the left and
;;;; its Z up. The first byte of an order is a register, and the next ones go on from there.

(defpackage :machine-flight-sensor
  (:use :cl)
  (:export #:flight-sensor #:start-sensor #:flight-sensor-is-cut #:flight-sensor-is-held
           #:begin-order #:trade-octet
           #:show-motion))

(in-package :machine-flight-sensor)

(defconstant +restart+ #x11)
(defconstant +first-measurement+ #x1D "The warmth, the pushes and the turns.")
(defconstant +power+ #x4E)
(defconstant +all-on+ #x0F)
(defconstant +identity+ #x75)
(defconstant +own-identity+ #x47)
(defconstant +waking-seconds+ 0.045d0)
(defconstant +not-ready+ #x-8000 "What each axis says before the first measurement.")
(defconstant +warmth+ 1000 "32.5 degrees, with 132.48 steps for each and 0 at 25.")
(defconstant +push-steps+ 2048 "For each g, in a range of 16 g.")
(defconstant +turn-steps+ 16.4d0 "For each degree a second, in a range of 2000.")

(defun lie-flat (vector)
  "The X of a chip that lies on its back points forward."
  (destructuring-bind (forward right down) vector
    (list forward (- right) (- down))))

(defstruct flight-sensor
  "tell-seconds gives the time. place is nil before the first byte of an order. A sensor whose wires
are cut answers with ones, and one whose select line is held at ground hears no end of an order.
turn gives X, Y and Z of the chip for forward, right and down of its machine."
  tell-seconds
  (turn #'lie-flat)
  (registers (make-array 128 :initial-element 0))
  (place nil)
  (is-reading nil)
  (ready-at nil)
  (is-cut nil)
  (is-held nil))

(defun keep-words (sensor words)
  (loop for word in words
        for place from +first-measurement+ by 2
        for bits = (ldb (byte 16 0) word)
        do (setf (aref (flight-sensor-registers sensor) place) (ash bits -8)
                 (aref (flight-sensor-registers sensor) (1+ place)) (logand bits #xFF))))

(defun forget-motion (sensor)
  (keep-words sensor (make-list 7 :initial-element +not-ready+)))

(defun restart-sensor (sensor)
  (fill (flight-sensor-registers sensor) 0)
  (setf (aref (flight-sensor-registers sensor) +identity+) +own-identity+)
  (setf (flight-sensor-ready-at sensor) nil)
  (forget-motion sensor))

(defun start-sensor (tell-seconds &key (turn #'lie-flat))
  (let ((sensor (make-flight-sensor :tell-seconds tell-seconds :turn turn)))
    (restart-sensor sensor)
    sensor))

(defun read-time (sensor)
  (funcall (flight-sensor-tell-seconds sensor)))

(defun write-register (sensor place octet)
  (cond
    ((and (= place +restart+) (oddp octet))
     (restart-sensor sensor))
    (t
     (setf (aref (flight-sensor-registers sensor) place) octet)

     (when (= place +power+)
       (setf (flight-sensor-ready-at sensor)
             (and (= octet +all-on+) (+ (read-time sensor) +waking-seconds+)))))))

(defun begin-order (sensor)
  (unless (flight-sensor-is-held sensor)
    (setf (flight-sensor-place sensor) nil)))

(defun read-first-octet (sensor octet)
  (setf (flight-sensor-place sensor) (logand octet #x7F)
        (flight-sensor-is-reading sensor) (logbitp 7 octet))
  #xFF)

(defun trade-octet (sensor octet)
  "Gives what the sensor sends back while it hears a byte."
  (let ((place (flight-sensor-place sensor)))
    (cond
      ((flight-sensor-is-cut sensor) #xFF)
      ((null place) (read-first-octet sensor octet))
      (t
       (let ((answer (aref (flight-sensor-registers sensor) place)))
         (unless (flight-sensor-is-reading sensor)
           (write-register sensor place octet))

         (setf (flight-sensor-place sensor) (logand (1+ place) #x7F))

         answer)))))

(defun make-word (value steps)
  (max -32768 (min 32767 (round (* value steps)))))

(defun show-motion (sensor push turning)
  "push is in g and turning in degrees a second. A sensor that is not awake yet measures nothing."
  (let ((ready-at (flight-sensor-ready-at sensor)))
    (if (and ready-at (>= (read-time sensor) ready-at))
        (keep-words sensor
                    (append (list +warmth+)
                            (loop for value in (funcall (flight-sensor-turn sensor) push)
                                  collect (make-word value +push-steps+))
                            (loop for value in (funcall (flight-sensor-turn sensor) turning)
                                  collect (make-word value +turn-steps+))))
        (forget-motion sensor))))
