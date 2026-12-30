;;;; The USB controller of the RP2350 as a device, with the memory that holds its packets.

(defpackage :usb-controller
  (:use :cl :words :octets :core-state :chip-state :chip-parts :chip-clocks)
  (:export #:usb #:usb-host #:attach-usb #:attach-host
           #:cable #:make-cable #:is-connected #:read-usb #:read-packet-word #:is-offered
           #:begin-request #:reset-bus #:take-packet #:give-packet
           #:make-bus-link #:usb-link #:raise-reset #:is-for-data))

(in-package :usb-controller)

(defconstant +filled+ #x8000)
(defconstant +odd+ #x2000)
(defconstant +refuses+ #x0800)
(defconstant +available+ #x0400)
(defconstant +size-bits+ #x03FF)

(defconstant +packet-done+ #x10)
(defconstant +bus-reset+ #x1000)
(defconstant +request+ #x10000)

(defconstant +reset-state+ #x80000)
(defconstant +request-state+ #x20000)
(defconstant +connected-state+ #x10000)

(defconstant +line+ 14)
(defconstant +memory-size+ 4096)
(defconstant +first-control+ #x80 "The control words of the buffers lie from here to 0x100.")
(defconstant +end-of-control+ #x100)

(defstruct cable
  "What the computer at the other end does: when time passes, and when the controller is reset."
  (pass-time (constantly nil) :type function)
  (unplug (constantly nil) :type function))

(defstruct bus-link
  "What another chip than the RP2350 does on the bus in its own way. Hears says whether the host
reaches the board, and raised gives events that this chip has beside the others. Note-reset runs
when the host resets the bus, and note-offer when the program hands over a packet of an endpoint."
  (hears (constantly t) :type function)
  (raised (constantly 0) :type function)
  (note-reset (constantly nil) :type function)
  (note-offer (constantly nil) :type function))

(defstruct usb
  "Done has a bit for each direction of each endpoint whose packet has ended. Written holds for each
control word what the program stored there last, and the cycle, as (word . cycle)."
  (memory (make-octets +memory-size+) :type octets)
  (written (make-hash-table) :type hash-table)
  (done 0 :type word)
  (state 0 :type word)
  (cable (make-cable) :type cable)
  (link (make-bus-link) :type bus-link)
  (host nil))

(defun attach-host (chip host cable)
  "Puts a computer at the other end of the cable."
  (let ((usb (chip-usb chip)))
    (setf (usb-host usb) host)
    (setf (usb-cable usb) cable)))

(defun read-usb (chip offset)
  (held chip :usb offset))

(defun read-packet-word (chip place)
  (read-little (usb-memory (chip-usb chip)) place 4))

(defun is-offered (chip place)
  "Whether the program has handed the buffer of a control word to the controller."
  (logtest (read-packet-word chip place) +available+))

;;; What the host sees

(defun check-connection (chip)
  (let ((speed (read-clock chip :usb)))
    (when (> (abs (- speed 48d6)) 12d3)
      (stop-run "the USB controller connects with a clock of ~A MHz"
                (write-fixed (/ speed 1d6) 3)))

    (unless (= (ldb (byte 3 0) (read-usb chip #x40)) 1)
      (stop-run "the USB controller connects while it is off, isolated or a host"))

    (unless (and (= (logand (read-usb chip #x74) 9) 9)
                 (= (logand (read-usb chip #x78) 12) 12))
      (stop-run "the USB controller connects without its way to the cable"))

    (when (logtest (read-usb chip #x4C) #x8000)
      (stop-run "the USB controller connects with its pull down on"))))

(defun is-connected (chip)
  "The host sees the board when the pull up is on and the way to the cable is open."
  (when (logtest (read-usb chip #x4C) #x10000)
    (check-connection chip)
    t))

;;; Packets

(defun find-control-place (endpoint is-to-host)
  (+ +first-control+ (* endpoint 8) (if is-to-host 0 4)))

(defun find-buffer (chip endpoint is-to-host)
  "The place of an endpoint's buffer in the memory of the controller."
  (if (zerop endpoint)
      #x100
      (let ((settings (read-packet-word chip (+ (* endpoint 8) (if is-to-host 0 4)))))
        (unless (logbitp 31 settings)
          (stop-run "the host uses endpoint ~D, which is off" endpoint))

        (unless (logbitp 29 settings)
          (stop-run "endpoint ~D tells nobody when a packet is done" endpoint))

        (logand settings #xFFC0))))

(defun is-for-data (chip endpoint)
  "Whether the packets of an endpoint to the host are those of bulk data."
  (and (plusp endpoint)
       (= (ldb (byte 2 26) (read-packet-word chip (* endpoint 8))) 2)))

(defun end-packet (usb endpoint is-to-host)
  (setf (ldb (byte 1 (+ (* endpoint 2) (if is-to-host 0 1))) (usb-done usb)) 1))

(defun is-heard (chip)
  (funcall (bus-link-hears (usb-link (chip-usb chip)))))

(defun begin-request (chip data)
  "The host sends the eight bytes of a request, which a board that does not hear it never sees."
  (let ((usb (chip-usb chip)))
    (when (is-heard chip)
      (replace (usb-memory usb) data)
      (setf (usb-state usb) (logior (usb-state usb) +request-state+))
      (setf (held chip :usb #x68) 0))))

(defun raise-reset (chip)
  (let ((usb (chip-usb chip)))
    (setf (usb-state usb) (logior (usb-state usb) +reset-state+))))

(defun reset-bus (chip)
  (raise-reset chip)
  (funcall (bus-link-note-reset (usb-link (chip-usb chip)))))

(defun is-refused (chip endpoint control armed-bit)
  "Endpoint 0 refuses only when a register arms it for that."
  (and (logtest control +refuses+)
       (or (plusp endpoint)
           (logtest (read-usb chip #x68) armed-bit))))

(defun is-wrong-kind (control is-odd)
  (not (eq (logtest control +odd+) (and is-odd t))))

(defun check-filled (endpoint control is-odd)
  (unless (logtest control +filled+)
    (stop-run "endpoint ~D offers a buffer that is not filled" endpoint))

  (when (is-wrong-kind control is-odd)
    (stop-run "endpoint ~D sends a packet of the wrong kind, so the host drops it" endpoint)))

(defun take-packet (chip endpoint is-odd)
  "The host asks for a packet. Gives its bytes, :REFUSED, or NIL when there is none yet."
  (let* ((usb (chip-usb chip))
         (place (find-control-place endpoint t))
         (control (read-packet-word chip place)))
    (cond
      ((not (is-heard chip)) nil)
      ((is-refused chip endpoint control 1) :refused)
      (t
       (let ((buffer (find-buffer chip endpoint t)))
         (when (logtest control +available+)
           (check-filled endpoint control is-odd)
           (write-little (usb-memory usb) place 4
                         (logandc2 control (logior +available+ +filled+)))
           (end-packet usb endpoint t)
           (subseq (usb-memory usb) buffer (+ buffer (logand control +size-bits+)))))))))

(defun check-empty (endpoint control is-odd data)
  (let ((room (logand control +size-bits+)))
    (when (logtest control +filled+)
      (stop-run "endpoint ~D offers a full buffer to the host" endpoint))

    (when (is-wrong-kind control is-odd)
      (stop-run "endpoint ~D waits for a packet of the wrong kind" endpoint))

    (when (> (length data) room)
      (stop-run "the host sends ~D bytes and the buffer takes ~D" (length data) room))))

(defun give-packet (chip endpoint is-odd data)
  "The host sends a packet. Gives :TAKEN, :REFUSED, or NIL when no buffer waits yet."
  (let* ((usb (chip-usb chip))
         (place (find-control-place endpoint nil))
         (control (read-packet-word chip place)))
    (cond
      ((not (is-heard chip)) nil)
      ((is-refused chip endpoint control 2) :refused)
      (t
       (let ((buffer (find-buffer chip endpoint nil)))
         (when (logtest control +available+)
           (check-empty endpoint control is-odd data)
           (replace (usb-memory usb) data :start1 buffer)
           (write-little (usb-memory usb) place 4
                         (logior (logandc2 control (logior +available+ +size-bits+))
                                 +filled+
                                 (length data)))
           (end-packet usb endpoint nil)
           :taken))))))

;;; Registers

(defun gather-raised (usb)
  (logior (if (zerop (usb-done usb)) 0 +packet-done+)
          (if (logtest (usb-state usb) +reset-state+) +bus-reset+ 0)
          (if (logtest (usb-state usb) +request-state+) +request+ 0)
          (funcall (bus-link-raised (usb-link usb)))))

(defun read-controller (chip usb offset)
  (case offset
    (#x50 (logior (usb-state usb) +connected-state+))
    (#x58 (usb-done usb))
    (#x8C (gather-raised usb))
    (#x98 (logand (gather-raised usb) (read-usb chip #x90)))))

(defun write-controller (chip usb store)
  (let ((offset (stored-offset store))
        (value (stored-value store)))
    (ask-for-event (chip-core chip) 0)

    (when (and (member offset '(#x50 #x58)) (plusp (stored-kind store)))
      (stop-run "a flag of the USB controller is cleared through an address that changes bits"))

    (case offset
      (#x50 (setf (usb-state usb) (logandc2 (usb-state usb) value)) t)
      (#x58 (setf (usb-done usb) (logandc2 (usb-done usb) value)) t))))

(defun reset-controller (usb)
  (setf (usb-done usb) 0)
  (setf (usb-state usb) 0)
  (fill (usb-memory usb) 0)
  (funcall (cable-unplug (usb-cable usb))))

;;; The memory of the controller. The word of a buffer must stand there before the controller may
;;; use it.

(defun check-handover (value before since cycles)
  (unless (= before (logandc2 value +available+))
    (stop-run "a buffer is handed over in the same store as its size or its kind"))

  (when (< (- cycles since) 12)
    (stop-run "a buffer is handed over ~D cycles after its word was written" (- cycles since))))

(defun check-control-word (chip usb offset size value)
  (let ((cycles (core-cycles (chip-core chip))))
    (unless (= size 4)
      (stop-run "a part of a buffer's control word is written"))

    (destructuring-bind (before . since) (gethash offset (usb-written usb) '(0 . 0))
      (cond ((logtest value +available+)
             (check-handover value before since cycles)

             (when (zerop (mod offset 8))
               (funcall (bus-link-note-offer (usb-link usb)) (floor (- offset +first-control+) 8))))
            ((and (is-offered chip offset) (logtest value +filled+))
             (stop-run "a buffer that the controller may use is changed"))))

    (setf (gethash offset (usb-written usb))
          (cons (logandc2 value +available+) cycles))))

(defun write-packet-memory (chip usb store)
  (let ((offset (stored-offset store))
        (size (stored-size store))
        (value (stored-value store)))
    (when (<= +first-control+ offset (1- +end-of-control+))
      (check-control-word chip usb offset size value))

    (write-little (usb-memory usb) (+ offset (ldb (byte 2 0) (stored-address store))) size value)
    t))

(defun attach-usb (chip)
  (let ((usb (make-usb)))
    (setf (chip-usb chip) usb)
    (add-part chip
              (make-part :key :usb
                         :reset (lambda () (reset-controller usb))
                         :read (lambda (offset) (read-controller chip usb offset))
                         :write (lambda (store) (write-controller chip usb store))
                         :pass-time (lambda (now)
                                      (funcall (cable-pass-time (usb-cable usb)) now))
                         :read-lines (lambda ()
                                       (if (logtest (gather-raised usb) (read-usb chip #x90))
                                           (ash 1 +line+)
                                           0))))
    (add-part chip
              (make-part :key :usb-device-dpram
                         :read (lambda (offset) (read-packet-word chip offset))
                         :write (lambda (store) (write-packet-memory chip usb store))))))
