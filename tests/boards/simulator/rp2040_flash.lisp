;;;; The flash W25Q16JV of a Raspberry Pi Pico and the port through which the RP2040 reaches it. The
;;;; core reads the flash only after a program has set the port up for that. The facts come from the
;;;; data sheets, sections 4.10 of the chip and 8.2 of the flash.

(defpackage :rp2040-flash
  (:use :cl :words :core-state)
  (:export #:port #:make-port #:port-is-readable #:port-has-quad #:is-port-address
           #:read-port #:write-port))

(in-package :rp2040-flash)

(defconstant +port+ #x18000000)
(defconstant +control+ #x00)
(defconstant +frames+ #x04)
(defconstant +enable+ #x08)
(defconstant +select+ #x10)
(defconstant +divider+ #x14)
(defconstant +state+ #x28)
(defconstant +data+ #x60)
(defconstant +delay+ #xF0)
(defconstant +stream-control+ #xF4)

(defconstant +bytes+ #x00070000 "Frames of 8 bits that go both ways on single lines.")
(defconstant +words-on-four-lines+ #x005F0300 "Frames of 32 bits that the flash sends on 4 lines.")
(defconstant +first-read+ #x2221
  "A command of 8 bits on one line, then an address and a mode of 32 bits on 4, and 4 cycles.")
(defconstant +later-reads+ #xA0002022 "The same without a command, and the mode 0xA0.")

(defstruct port
  "Sent holds the bytes or words of the running transfer, the last one first, and answers what came
back. Busy counts the looks at the flash until a write of its status is done. Goes-on says that the
flash expects an address without a command."
  (registers (make-hash-table) :type hash-table)
  (sent '() :type list)
  (answers '() :type list)
  (has-quad t :type boolean)
  (may-write nil :type boolean)
  (busy 0 :type (integer 0))
  (goes-on nil :type boolean)
  (is-readable nil :type boolean))

(defun is-port-address (address)
  (<= +port+ address (+ +port+ #xFF)))

(defun held (port offset)
  (gethash offset (port-registers port) 0))

(defun is-enabled (port)
  (logbitp 0 (held port +enable+)))

;;; The status registers of the flash

(defun answer-status (port command)
  (ecase command
    (#x05 (if (plusp (port-busy port))
              (progn (decf (port-busy port)) 1)
              0))
    (#x35 (if (port-has-quad port) 2 0))))

(defun answer-byte (port)
  "What the flash sends while it gets the byte that was sent last."
  (let ((bytes (reverse (port-sent port))))
    (if (and (= (length bytes) 2) (member (first bytes) '(#x05 #x35)))
        (answer-status port (first bytes))
        #xFF)))

(defun write-status (port bytes)
  (unless (port-may-write port)
    (stop-run "the status of the flash is written without leave"))

  (setf (port-may-write port) nil)
  (setf (port-has-quad port) (logbitp 1 (third bytes)))
  (setf (port-busy port) 3))

(defun end-bytes (port)
  "The flash acts when the port has sent all bytes and lets go of it."
  (let ((bytes (reverse (port-sent port))))
    (case (first bytes)
      (#x06 (setf (port-may-write port) t))
      (#x01 (unless (= (length bytes) 3)
              (stop-run "the status of the flash is written with ~D bytes" (length bytes)))
       (write-status port bytes))
      ((#x05 #x35) nil)
      (t (stop-run "the flash gets the bytes ~{~A~^ ~}" (mapcar #'write-hex bytes))))))

;;; The first read on 4 lines

(defun end-words (port)
  (destructuring-bind (command address) (reverse (port-sent port))
    (unless (and (= command #xEB) (= (held port +stream-control+) +first-read+))
      (stop-run "the flash gets the command ~A in a wrong form" (write-hex command)))

    (unless (port-has-quad port)
      (stop-run "the flash is read on 4 lines while its status forbids it"))

    (when (plusp (port-busy port))
      (stop-run "the flash is read while it writes its status"))

    (setf (port-goes-on port) (= (ldb (byte 2 4) address) 2))))

(defun end-transfer (port)
  (when (port-sent port)
    (if (= (held port +control+) +bytes+)
        (end-bytes port)
        (end-words port))

    (setf (port-sent port) '())))

;;; Registers

(defun send-item (port value)
  (unless (is-enabled port)
    (stop-run "the port of the flash gets data while it is off"))

  (push value (port-sent port))

  (cond ((= (held port +control+) +bytes+)
         (setf (port-answers port) (append (port-answers port) (list (answer-byte port)))))
        ((/= (held port +control+) +words-on-four-lines+)
         (stop-run "the port of the flash has the form ~A" (write-hex (held port +control+))))))

(defun look-for-reads (port)
  "Whether reads of the core go through once the port is on. Single bytes ignore the form of reads."
  (when (and (= (held port +control+) +words-on-four-lines+)
             (= (held port +stream-control+) +later-reads+))
    (unless (and (port-goes-on port) (zerop (held port +frames+)))
      (stop-run "the port of the flash is set up for reads that the flash does not expect"))

    (unless (and (>= (held port +divider+) 2) (evenp (held port +divider+)))
      (stop-run "the clock of the flash has the divider ~D" (held port +divider+)))

    (setf (port-is-readable port) t)))

(defun turn-port (port value)
  (setf (gethash +enable+ (port-registers port)) (ldb (byte 1 0) value))
  (setf (port-is-readable port) nil)
  (setf (port-answers port) '())

  (when (logbitp 0 value)
    (look-for-reads port)))

(defun write-port (port address value)
  (let ((offset (- address +port+)))
    (end-transfer-before port offset)

    (cond ((= offset +data+) (send-item port value))
          ((= offset +enable+) (turn-port port value))
          ((member offset (list +control+ +frames+ +select+ +divider+ +delay+ +stream-control+))
           (when (is-enabled port)
             (stop-run "the register ~A of the port of the flash changes while the port is on"
                       (write-hex offset)))

           (setf (gethash offset (port-registers port)) value))
          (t (stop-run "a write to ~A of the port of the flash" (write-hex offset))))))

(defun end-transfer-before (port offset)
  "Everything but more data comes after the end of a transfer."
  (when (and (/= offset +data+) (is-enabled port))
    (end-transfer port)))

(defun take-answer (port)
  (unless (port-answers port)
    (stop-run "the port of the flash is read and holds nothing"))

  (pop (port-answers port)))

(defun read-port (port address)
  "The state says that everything was sent and nothing runs, and whether an answer waits."
  (let ((offset (- address +port+)))
    (cond ((= offset +data+) (take-answer port))
          ((= offset +state+)
           (end-transfer port)
           (if (port-answers port) #b1110 #b0110))
          (t (held port offset)))))
