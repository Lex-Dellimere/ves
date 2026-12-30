;;;; The pins: what the program and the world drive them to, and the interrupts of their edges.

(defpackage :chip-pins
  (:use :cl :words :core-state :chip-state :chip-parts)
  (:import-from :partners #:make-wires #:tell-partners)
  (:export #:read-function #:find-pins #:read-pad #:find-driven-level #:find-level
           #:change-pins #:drive-pin #:attach-pins))

(in-package :chip-pins)

(defconstant +edge-bits+ #xCCCCCCCC)
(defconstant +first-edges+ #x230)
(defconstant +first-enabled+ #x248)
(defconstant +first-raised+ #x278)
(defconstant +edge-line+ 21)
(defconstant +output+ #x10)
(defconstant +output-enabled+ #x30)

(defun read-function (chip pin)
  "The number of the device that a pin serves."
  (ldb (byte 5 0) (held chip :io-bank0 (+ 4 (* pin 8)))))

(defun find-pins (chip is-wanted)
  "The pins that is-wanted holds for, given a pin and its function."
  (loop for pin from 0 below +pin-count+
        when (funcall is-wanted pin (read-function chip pin))
          collect pin))

(defun read-pad (chip pin)
  (held chip :pads-bank0 (+ 4 (* pin 4))))

(defun is-isolated (pad)
  "An isolated pad keeps the level it has."
  (logbitp 8 pad))

;;; Levels

(defun read-output (chip pin offset)
  "The bit of a pin in a register of the outputs, which only a pin with the function 5 follows."
  (if (= (read-function chip pin) 5)
      (ldb (byte 1 pin) (held chip :sio offset))
      0))

(defun override-bit (bit way)
  "What the control register of a pin makes of a bit: the same, the other one, 0 or 1."
  (ecase way
    (0 bit)
    (1 (- 1 bit))
    (2 0)
    (3 1)))

(defun find-driven-level (chip pin)
  "The level that the program drives a pin to, or NIL."
  (let ((control (held chip :io-bank0 (+ 4 (* pin 8)))))
    (when (= 1 (override-bit (read-output chip pin +output-enabled+) (ldb (byte 2 14) control)))
      (override-bit (read-output chip pin +output+) (ldb (byte 2 12) control)))))

(defun find-pulled-level (pad)
  (if (and (logbitp 3 pad) (not (logbitp 2 pad)))
      1
      0))

(defun check-pull (pin driven)
  (when (eql driven 1)
    (stop-run "the chip drives pin ~D high while a device pulls it low" pin)))

(defun find-level (chip pin)
  (let* ((world (chip-world chip))
         (pad (read-pad chip pin))
         (driven (and (not (logtest pad #x180))
                      (find-driven-level chip pin))))
    (cond ((= 1 (sbit (world-pulled world) pin))
           (check-pull pin driven)
           0)
          (driven)
          ((svref (world-levels world) pin))
          (t (find-pulled-level pad)))))

(defun find-seen-level (chip pin)
  "What the input of a pin gives the chip."
  (let ((pad (read-pad chip pin)))
    (if (and (logbitp 6 pad) (not (is-isolated pad)))
        (find-level chip pin)
        0)))

;;; Changes

(defun hear-pin (chip pin level)
  (let ((listener (listeners-pin (chip-listeners chip))))
    (when listener
      (funcall listener pin level))))

(defun note-level (chip pin level)
  (let ((pins (chip-pins chip)))
    (unless (= level (sbit (pins-levels pins) pin))
      (setf (sbit (pins-levels pins) pin) level)
      (incf (svref (pins-changes pins) pin))
      (vector-push-extend (list (read-seconds chip) pin level)
                          (history-pin-changes (chip-history chip)))
      (hear-pin chip pin level)
      (tell-partners (world-partners (chip-world chip)) (chip-wires chip) pin level))))

(defun note-edge (chip pin seen)
  "Keeps an edge that the input of a pin has seen until the program clears it."
  (let ((seen-levels (pins-seen (chip-pins chip))))
    (unless (= seen (sbit seen-levels pin))
      (setf (sbit seen-levels pin) seen)

      (multiple-value-bind (group place) (floor pin 8)
        (let ((offset (+ +first-edges+ (* group 4)))
              (edge (ash (if (= seen 1) 8 4) (* place 4))))
          (setf (held chip :io-bank0 offset)
                (logior (held chip :io-bank0 offset) edge)))))))

(defun change-pin (chip pin)
  (let ((is-kept (is-isolated (read-pad chip pin)))
        (seen (find-seen-level chip pin)))
    (unless is-kept
      (note-level chip pin (find-level chip pin)))

    (note-edge chip pin seen)))

(defun change-pins (chip is-changed)
  "Looks again at each pin that is-changed holds for."
  (dotimes (pin +pin-count+)
    (when (funcall is-changed pin)
      (change-pin chip pin))))

(defun drive-pin (chip pin level)
  "Sets a pin from outside: to 0 or 1, or to a voltage when the level is a float."
  (let ((world (chip-world chip)))
    (cond ((floatp level) (setf (nth (- pin 26) (world-volts world)) level))
          (t
           (setf (svref (world-levels world) pin) level)
           (change-pin chip pin)
           (refresh-lines chip)))))

(defun pull-pin (chip pin is-low)
  "A device outside pulls a pin low, or lets it go."
  (setf (sbit (world-pulled (chip-world chip)) pin) (if is-low 1 0))
  (change-pin chip pin))

(defun pass-wishes (chip now)
  "Drives the pins whose time has come, and gives the time of the next one or NIL."
  (let ((world (chip-world chip)))
    (loop for wish = (first (world-wishes world))
          while (and wish (>= now (first wish)))
          do (pop (world-wishes world))
             (drive-pin chip (second wish) (third wish))
          finally (return (first wish)))))

;;; The registers of the pins

(defun read-edges (chip group)
  "The levels and the edges of the eight pins of a group, four bits for each."
  (let ((edges (logand (held chip :io-bank0 (+ +first-edges+ (* group 4))) +edge-bits+))
        (seen (pins-seen (chip-pins chip)))
        (first (* group 8)))
    (loop for pin from first below (min (+ first 8) +pin-count+)
          for place from 0 by 4
          do (setf edges (logior edges (ash (if (= 1 (sbit seen pin)) 2 1) place))))

    edges))

(defun read-raised (chip group)
  (logand (read-edges chip group)
          (held chip :io-bank0 (+ +first-enabled+ (* group 4)))))

(defun read-bank (chip offset)
  (cond ((<= +first-edges+ offset (1- +first-enabled+))
         (read-edges chip (ash (- offset +first-edges+) -2)))
        ((<= +first-raised+ offset (+ +first-raised+ #x17))
         (read-raised chip (ash (- offset +first-raised+) -2)))))

(defun follow-bank (chip offset old value)
  (cond ((< offset #x180)
         (let ((changed (ash offset -3)))
           (when (< changed +pin-count+)
             (change-pin chip changed))))
        ((<= +first-edges+ offset (1- +first-enabled+))
         (setf (held chip :io-bank0 offset)
               (logandc2 old (logand value +edge-bits+))))))

(defun follow-pads (chip offset)
  (when (<= 4 offset #x7B)
    (change-pin chip (ash (- offset 4) -2))))

(defun read-bank-lines (chip)
  (if (loop for group from 0 below 6
              thereis (plusp (read-raised chip group)))
      (ash 1 +edge-line+)
      0))

;;; The registers that both cores share

(defun gather-levels (chip)
  (loop for pin from 0 below +pin-count+
        sum (ash (find-seen-level chip pin) pin)))

(defun read-shared (chip offset)
  (case offset
    (0 0)
    (4 (gather-levels chip))
    ((#x18 #x20 #x28 #x38 #x40 #x48)
     (stop-run "a read of ~A, which only takes writes" (name-register chip :sio offset)))))

(defun change-bits (chip offset way value)
  "Sets, clears or flips the bits of a register that are 1 in a value."
  (let ((old (held chip :sio offset)))
    (setf (held chip :sio offset)
          (ecase way
            (0 value)
            (1 (logior old value))
            (2 (logandc2 old value))
            (3 (logxor old value))))))

(defun follow-shared (chip offset value)
  "Registers that set, clear and flip lie 8, 16 and 24 bytes behind the one they change."
  (case offset
    ((#x10 #x18 #x20 #x28) (change-bits chip +output+ (ash (- offset #x10) -3) value))
    ((#x30 #x38 #x40 #x48) (change-bits chip +output-enabled+ (ash (- offset #x30) -3) value))
    ((#x14 #x34) nil)
    (t (stop-run "a write to ~A, which the simulator does not hold"
                 (name-register chip :sio offset))))

  (let ((is-whole (member offset '(#x10 #x30))))
    (change-pins chip (lambda (pin)
                        (or is-whole (logbitp pin value))))))

(defun lay-wires (chip)
  "What the devices outside get from the chip."
  (make-wires :pull (lambda (pin is-low) (pull-pin chip pin is-low))
              :note (lambda (text) (note-event chip "~A" text))
              :read-time (lambda () (read-seconds chip))
              :ask-for-call (lambda (seconds) (ask-for-time chip seconds))))

(defun attach-pins (chip)
  (setf (chip-wires chip) (lay-wires chip))
  (add-part chip
            (make-part :key :io-bank0
                       :read (lambda (offset) (read-bank chip offset))
                       :follow-write (lambda (offset old new value)
                                       (declare (ignore new))
                                       (follow-bank chip offset old value))
                       :pass-time (lambda (now) (pass-wishes chip now))
                       :read-lines (lambda () (read-bank-lines chip))))
  (add-part chip
            (make-part :key :pads-bank0
                       :follow-write (lambda (offset old new value)
                                       (declare (ignore old new value))
                                       (follow-pads chip offset))))
  (add-part chip
            (make-part :key :sio
                       :read (lambda (offset) (read-shared chip offset))
                       :follow-write (lambda (offset old new value)
                                       (declare (ignore old new))
                                       (follow-shared chip offset value)))))
