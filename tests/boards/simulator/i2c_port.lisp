;;;; The two I2C ports, each with a memory at the address 0x50, a pressure sensor at 0x76 and what
;;;; the caller puts there.

(defpackage :i2c-port
  (:use :cl :words :core-state :chip-state :chip-parts :chip-pins :sensors)
  (:export #:attach-i2c-ports))

(in-package :i2c-port)

(defconstant +depth+ 16)
(defconstant +sent+ #x10)
(defconstant +refused+ #x40)
(defconstant +stopped+ #x200)
(defconstant +reads+ #x100)
(defconstant +ends+ #x200)
(defconstant +begins-again+ #x400)

(defstruct i2c
  "Due is when the first command ends. Count is the number of bytes since the start of a transfer.
Targets finds a device by its address."
  (key :none :type keyword)
  (number 0 :type bit)
  (commands '() :type list)
  (received '() :type list)
  (due nil :type moment)
  (state +sent+ :type word)
  (is-active nil :type boolean)
  (count 0 :type fixnum)
  (targets (list #x50 (make-memory-target) #x76 (make-pressure-target)) :type list))

(defun read-word (chip i2c offset)
  (held chip (i2c-key i2c) offset))

(defun name-i2c (chip i2c)
  (name-device chip (i2c-key i2c)))

(defun raise-state (i2c bits)
  (setf (i2c-state i2c) (logior (i2c-state i2c) bits)))

(defun clear-state (i2c bits)
  (setf (i2c-state i2c) (logandc2 (i2c-state i2c) bits)))

;;; The line

(defun find-bit-time (chip i2c)
  (let* ((clock (clock-system-hertz (chip-clock chip)))
         (low (read-word chip i2c #x20))
         (high (+ (read-word chip i2c #x1C) (ldb (byte 8 0) (read-word chip i2c #xA0)) 7)))
    (when (or (< (/ low clock) 4.7d-6) (< (/ high clock) 4.0d-6))
      (stop-run "~A is too fast for 100 kilobits: low ~A us"
                (name-i2c chip i2c) (write-fixed (* (/ low clock) 1d6) 2)))

    (unless (= (logand (read-word chip i2c 0) #x67) #x65)
      (stop-run "~A is not set up as the one that asks" (name-i2c chip i2c)))

    (/ (+ low 1 high) clock)))

(defun check-pin (chip i2c role)
  (let ((pins (find-pins chip (lambda (pin function)
                                (and (= function 3)
                                     (= (mod (floor pin 2) 2) (i2c-number i2c))
                                     (= (mod pin 2) role))))))
    (unless (some (lambda (pin) (= (logand (read-pad chip pin) #x148) #x48)) pins)
      (stop-run "~A has no ~A pin with its pull up and input on"
                (name-i2c chip i2c) (if (= role 1) "clock" "data")))))

(defun is-held (chip i2c)
  "A bus with a low line is busy, so no transfer begins on it."
  (some (lambda (pin)
          (= 0 (find-level chip pin)))
        (find-pins chip (lambda (pin function)
                          (and (= function 3)
                               (= (mod (floor pin 2) 2) (i2c-number i2c)))))))

(defun begins-transfer (i2c command)
  (or (not (i2c-is-active i2c))
      (logtest command +begins-again+)))

(defun begin-command (chip i2c now)
  (let ((bits (if (begins-transfer i2c (first (i2c-commands i2c))) 19 9)))
    (setf (i2c-due i2c) (+ now (* bits (find-bit-time chip i2c))))
    (ask-for-time chip (i2c-due i2c))))

(defun find-target (chip i2c)
  (let ((address (ldb (byte 7 0) (read-word chip i2c 4))))
    (or (getf (world-i2c-targets (chip-world chip)) address)
        (getf (i2c-targets i2c) address))))

(defun refuse-transfer (i2c)
  (setf (i2c-commands i2c) '())
  (raise-state i2c (logior +refused+ +stopped+ +sent+))
  (setf (i2c-is-active i2c) nil)
  (setf (i2c-due i2c) nil))

(defun use-target (i2c target command)
  "The first byte written in a transfer names the register that the next ones belong to."
  (let ((octet (ldb (byte 8 0) command)))
    (cond ((logtest command +reads+) (add-item (i2c-received i2c) (read-target target)))
          ((zerop (i2c-count i2c)) (setf (target-place target) octet))
          (t (write-target target octet)))))

(defun go-on (chip i2c)
  (cond ((i2c-commands i2c) (begin-command chip i2c (i2c-due i2c)))
        (t
         (raise-state i2c +sent+)
         (setf (i2c-due i2c) nil))))

(defun end-command (chip i2c)
  (let ((command (pop (i2c-commands i2c)))
        (target (find-target chip i2c)))
    (when (begins-transfer i2c command)
      (setf (i2c-count i2c) 0))

    (cond ((null target) (refuse-transfer i2c))
          (t
           (setf (i2c-is-active i2c) t)
           (use-target i2c target command)
           (incf (i2c-count i2c))

           (when (logtest command +ends+)
             (setf (i2c-is-active i2c) nil)
             (raise-state i2c +stopped+))

           (go-on chip i2c)))))

(defun pass-i2c (chip i2c now)
  (loop while (and (i2c-due i2c) (>= now (- (i2c-due i2c) 1d-12)))
        do (end-command chip i2c))

  (i2c-due i2c))

;;; Registers

(defun is-on (chip i2c)
  (logbitp 0 (read-word chip i2c #x6C)))

(defun read-octet (chip i2c)
  (unless (i2c-received i2c)
    (stop-run "~A is read while no byte waits" (name-i2c chip i2c)))

  (pop (i2c-received i2c)))

(defun read-i2c (chip i2c offset)
  (case offset
    (#x10 (read-octet chip i2c))
    (#x34 (i2c-state i2c))
    (#x54 (clear-state i2c +refused+) 1)
    (#x60 (clear-state i2c +stopped+) 1)
    (#x74 (length (i2c-commands i2c)))
    (#x78 (length (i2c-received i2c)))
    (#x9C (if (is-on chip i2c) 1 0))))

(defun check-command (chip i2c)
  (let ((name (name-i2c chip i2c)))
    (unless (is-on chip i2c)
      (stop-run "~A gets a command while it is off" name))

    (when (logtest (i2c-state i2c) +refused+)
      (stop-run "~A gets a command behind a refusal that nobody cleared" name))

    (when (>= (length (i2c-commands i2c)) +depth+)
      (stop-run "~A lost a command: its buffer was full" name))

    (check-pin chip i2c 0)
    (check-pin chip i2c 1)))

(defun take-command (chip i2c command)
  (check-command chip i2c)
  (add-item (i2c-commands i2c) command)
  (clear-state i2c +sent+)

  (unless (or (i2c-due i2c) (is-held chip i2c))
    (begin-command chip i2c (read-seconds chip))))

(defun clear-buffers (i2c)
  "A port that is turned off forgets what it was to send and what came."
  (setf (i2c-commands i2c) '())
  (setf (i2c-received i2c) '())
  (setf (i2c-due i2c) nil)
  (setf (i2c-state i2c) +sent+)
  (setf (i2c-is-active i2c) nil))

(defun write-i2c (chip i2c store)
  (case (stored-offset store)
    (#x4
     (when (is-on chip i2c)
       (stop-run "~A gets another device while it is on" (name-i2c chip i2c)))

     nil)
    (#x10
     (take-command chip i2c (stored-value store))
     t)
    (#x6C
     (unless (logbitp 0 (stored-value store))
       (clear-buffers i2c))

     nil)))

(defun attach-i2c (chip key number)
  (let ((i2c (make-i2c :key key :number number)))
    (add-part chip
              (make-part :key key
                         :reset (lambda () (setf i2c (make-i2c :key key :number number)))
                         :read (lambda (offset) (read-i2c chip i2c offset))
                         :write (lambda (store) (write-i2c chip i2c store))
                         :pass-time (lambda (now) (pass-i2c chip i2c now))))))

(defun attach-i2c-ports (chip)
  (attach-i2c chip :i2c0 0)
  (attach-i2c chip :i2c1 1))
