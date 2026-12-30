;;;; The two SPI ports. A wire leads from the output of each to its input. While pin 17 is low, a
;;;; motion sensor answers on SPI0, or an SD card where the board has one.

(defpackage :spi-port
  (:use :cl :words :core-state :chip-state :chip-parts :chip-clocks :chip-pins :sensors
        :sd-card)
  (:export #:attach-spi-ports))

(in-package :spi-port)

(defconstant +depth+ 8)
(defconstant +select-pin+ 17)
(defconstant +input-role+ 0)
(defconstant +clock-role+ 2)
(defconstant +output-role+ 3)

(defstruct spi
  "Active is the byte on the wire, hertz its speed, and due when it ends. Selections counts the
changes of the select pin that the sensor has seen."
  (key :none :type keyword)
  (number 0 :type bit)
  (sending '() :type list)
  (received '() :type list)
  (active nil :type (or null (unsigned-byte 8)))
  (hertz 0 :type (real 0))
  (due nil :type moment)
  (sensor (make-motion-sensor) :type motion-sensor)
  (selections 0 :type fixnum))

(defun read-word (chip spi offset)
  (held chip (spi-key spi) offset))

(defun name-spi (chip spi)
  (name-device chip (spi-key spi)))

(defun find-bus-speed (chip spi)
  (let ((clock (read-clock chip :peripheral))
        (divider (read-word chip spi #x10))
        (control (read-word chip spi 0))
        (name (name-spi chip spi)))
    (when (zerop clock)
      (stop-run "~A has no clock" name))

    (when (or (< divider 2) (oddp divider))
      (stop-run "~A has the divider ~D, which must be even and not 0" name divider))

    (unless (= (logand control #x3F) 7)
      (stop-run "~A does not send frames of 8 bits" name))

    (/ clock (* divider (1+ (ash control -8))))))

(defun is-joined (chip spi role)
  "Whether a pin that is not isolated serves the port in a role."
  (some (lambda (pin) (not (logbitp 8 (read-pad chip pin))))
        (find-pins chip (lambda (pin function)
                          (and (= function 1)
                               (= (mod (floor pin 8) 2) (spi-number spi))
                               (= (mod pin 4) role))))))

(defun answer-sensor (chip spi)
  (let ((changes (svref (pins-changes (chip-pins chip)) +select-pin+)))
    (unless (= changes (spi-selections spi))
      (select-sensor (spi-sensor spi))
      (setf (spi-selections spi) changes))

    (trade-octet (spi-sensor spi) (spi-active spi))))

(defun find-answer (chip spi)
  "What the other end sent back for the byte that has just gone out."
  (let ((card (world-card (chip-world chip)))
        (device (world-spi-device (chip-world chip)))
        (is-first (eq (spi-key spi) :spi0))
        (is-selected (eql (find-driven-level chip +select-pin+) 0)))
    (cond ((not (is-joined chip spi +input-role+)) 0)
          ((and is-first card) (trade-with-card card is-selected (spi-active spi) (spi-hertz spi)))
          ((and is-first device) (funcall device chip (spi-active spi)))
          ((and is-first is-selected) (answer-sensor chip spi))
          (t (spi-active spi)))))

(defun begin-frame (chip spi now)
  (when (and (null (spi-active spi)) (spi-sending spi))
    (setf (spi-active spi) (pop (spi-sending spi)))
    (setf (spi-hertz spi) (find-bus-speed chip spi))
    (setf (spi-due spi) (+ now (/ 8 (spi-hertz spi))))
    (ask-for-time chip (spi-due spi))))

(defun pass-spi (chip spi now)
  (loop while (and (spi-active spi) (>= now (- (spi-due spi) 1d-12)))
        do (when (>= (length (spi-received spi)) +depth+)
             (stop-run "~A lost a frame that came back" (name-spi chip spi)))

           (add-item (spi-received spi) (find-answer chip spi))
           (setf (spi-active spi) nil)
           (begin-frame chip spi (spi-due spi)))

  (and (spi-active spi)
       (spi-due spi)))

;;; Registers

(defun read-frame (chip spi)
  (unless (spi-received spi)
    (stop-run "~A is read while no frame waits" (name-spi chip spi)))

  (pop (spi-received spi)))

(defun read-buffers (spi)
  "The register that tells how full the two buffers are."
  (let ((sending (length (spi-sending spi)))
        (received (length (spi-received spi))))
    (logior (if (zerop sending) 1 0)
            (if (< sending +depth+) 2 0)
            (if (plusp received) 4 0)
            (if (>= received +depth+) 8 0)
            (if (or (spi-active spi) (plusp sending)) 16 0))))

(defun read-spi (chip spi offset)
  (case offset
    (#x8 (read-frame chip spi))
    (#xC (read-buffers spi))))

(defun check-sender (chip spi)
  (let ((name (name-spi chip spi)))
    (unless (logbitp 1 (read-word chip spi 4))
      (stop-run "a frame is stored in ~A while it is off" name))

    (unless (and (is-joined chip spi +output-role+)
                 (is-joined chip spi +clock-role+))
      (stop-run "~A sends and no pins carry its data and its clock" name))

    (when (>= (length (spi-sending spi)) +depth+)
      (stop-run "~A lost a frame: its buffer was full" name))))

(defun write-spi (chip spi store)
  (when (= (stored-offset store) 8)
    (check-sender chip spi)
    (add-item (spi-sending spi) (ldb (byte 8 0) (stored-value store)))
    (begin-frame chip spi (read-seconds chip))
    t))

(defun read-requests (chip spi)
  "The sender asks for DMA while it has room, and the receiver while frames wait."
  (let ((wanted (read-word chip spi #x24))
        (first-request (+ 24 (* 2 (spi-number spi)))))
    (logior (if (and (logbitp 1 wanted) (< (length (spi-sending spi)) +depth+))
                (ash 1 first-request)
                0)
            (if (and (logbitp 0 wanted) (spi-received spi))
                (ash 2 first-request)
                0))))

(defun attach-spi (chip key number)
  (let ((spi (make-spi :key key :number number)))
    (add-part chip
              (make-part :key key
                         :reset (lambda () (setf spi (make-spi :key key :number number)))
                         :read (lambda (offset) (read-spi chip spi offset))
                         :write (lambda (store) (write-spi chip spi store))
                         :pass-time (lambda (now) (pass-spi chip spi now))
                         :read-requests (lambda () (read-requests chip spi))))))

(defun attach-spi-ports (chip)
  (attach-spi chip :spi0 0)
  (attach-spi chip :spi1 1))
