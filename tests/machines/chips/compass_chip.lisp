;;;; A QMC5883L or a QMC5883P that measures once a program has set it up, as a device on I2C.

(defpackage :machine-compass-chip
  (:use :cl :machine-board)
  (:export #:make-compass-chip #:compass-chip #:compass-chip-target #:compass-chip-address
           #:measure-field))

(in-package :machine-compass-chip)

(defconstant +restart+ #x80)
(defconstant +is-new+ 1)
(defconstant +pause+ 10 "The milliseconds between two measurements.")

(defstruct (facts (:copier nil))
  "mode holds the way to measure at 100 hertz, and range the one up to 800 microtesla."
  address
  identity
  restart
  mode
  range
  state
  measurement
  steps)

(defparameter *facts*
  (list :l (make-facts :address #x0D :identity '(#x0D #xFF) :restart #x0A
                       :mode '(#x09 #b1111 #b1001) :range '(#x09 #b110000 #b010000)
                       :state #x06 :measurement #x00 :steps 30)
        :p (make-facts :address #x2C :identity '(#x00 #x80) :restart #x0B
                       :mode '(#x0A #b1111 #b1001) :range '(#x0B #b1100 #b1000)
                       :state #x09 :measurement #x01 :steps 37.5d0)))

(defstruct (compass-chip (:constructor join-compass-chip))
  facts
  target
  (measured-at 0))

(defun compass-chip-address (chip)
  (facts-address (compass-chip-facts chip)))

(defun forget-all (registers facts)
  (fill registers 0)
  (destructuring-bind (place name) (facts-identity facts)
    (setf (aref registers place) name)))

(defun is-reading-end (facts place)
  "The first chip forgets that a measurement is new when it is read, and the second one when
somebody asks for the state."
  (= place (if (= (facts-measurement facts) 0) 5 (facts-state facts))))

(defun make-compass-chip (kind)
  "kind is :l or :p."
  (let* ((facts (getf *facts* kind))
         (target (make-target
                  :after-write (lambda (registers place octet)
                                 (when (and (= place (facts-restart facts)) (= octet +restart+))
                                   (forget-all registers facts)))
                  :after-read (lambda (registers place octet)
                                (declare (ignore octet))
                                (when (is-reading-end facts place)
                                  (setf (aref registers (facts-state facts)) 0))))))
    (forget-all (target-registers target) facts)
    (join-compass-chip :facts facts :target target)))

(defun is-set (registers setting)
  (destructuring-bind (place mask bits) setting
    (= (logand (aref registers place) mask) bits)))

(defun keep-word (registers place value)
  (let ((bits (ldb (byte 16 0) (max -32768 (min 32767 (round value))))))
    (setf (aref registers place) (logand bits #xFF)
          (aref registers (1+ place)) (ash bits -8))))

(defun measure-field (chip now field)
  "field is what lies along X, Y and Z of the chip, in microtesla. Call it once a millisecond."
  (let ((registers (target-registers (compass-chip-target chip)))
        (facts (compass-chip-facts chip)))
    (when (and (is-set registers (facts-mode facts))
               (is-set registers (facts-range facts))
               (>= (- now (compass-chip-measured-at chip)) +pause+))
      (setf (compass-chip-measured-at chip) now
            (aref registers (facts-state facts)) +is-new+)

      (loop for part in field
            for place from (facts-measurement facts) by 2
            do (keep-word registers place (* part (facts-steps facts)))))))
