;;;; How a program reaches the registers of the devices, and what it must not do with them.

(defpackage :chip-registers
  (:use :cl :words :core-state :register-table :chip-state :chip-parts :dma-channels)
  (:export #:place-devices #:reset-devices #:is-device-address #:find-register
           #:read-device #:write-device #:read-silently #:write-silently #:hear-read #:hear-write
           #:hear-end-of-write #:name-register #:attach-resets))

(in-package :chip-registers)

(defconstant +place-bits+ 15 "Each device has 32 KiB of addresses of its own.")

(defun place-devices (chip)
  (dolist (device (make-devices))
    (setf (gethash (device-key device) (chip-devices chip)) device)
    (setf (gethash (ash (device-start device) (- +place-bits+)) (chip-places chip)) device)))

(defun is-device-address (address)
  (declare (type word address))
  (or (<= #x40000000 address #x5FFFFFFF)
      (= (ash address -16) (ash +shared+ -16))))

(defun miss-device (address)
  "Ends the run, or raises the fault of an address where the chip has nothing either."
  (when (or (<= #x40170000 address #x4FFFFFFF)
            (<= #x50710000 address #x5FFFFFFF))
    (raise-fault +precise-bus+ address "nothing answers at ~A" (write-hex address)))

  (stop-run "an access to ~A, where the simulator has no device" (write-hex address)))

(defun find-device-at (chip address)
  (declare (type word address))
  (or (gethash (ash address (- +place-bits+)) (chip-places chip))
      (and (= (ash address -16) (ash +shared+ -16))
           (find-device chip :sio))
      (miss-device address)))

(defun find-register (chip address)
  "The device at an address, the offset of the word there, and what the address does with a value."
  (let* ((device (find-device-at chip address))
         (step (- address (device-start device)))
         (has-kinds (and (device-has-aliases device)
                         (not (eq (device-key device) :usb-device-dpram)))))
    (when (is-in-reset chip (device-key device))
      (stop-run "~A is used while it is held in reset" (device-name device)))

    (if has-kinds
        (values device (logand step #xFFC) (ldb (byte 2 12) step))
        (values device (logandc2 step 3) 0))))

(defun name-register (device offset)
  (let ((layout (find-layout device offset)))
    (format nil "~A.~A" (device-name device)
            (if layout (layout-name layout) (write-hex offset)))))

(defun check-register (device offset what)
  (or (find-layout device offset)
      (stop-run "a ~A ~A + ~A, where the chip has no register"
                what (device-name device) (write-hex offset))))

;;; Reads

(defun read-word (chip device offset)
  (let* ((key (device-key device))
         (part (find-part chip key)))
    (or (and part (funcall (part-read part) offset))
        (and (check-register device offset "read of")
             (held-word device offset)))))

(defun hear-read (chip address value)
  (let ((listener (listeners-read (chip-listeners chip))))
    (when listener
      (funcall listener address value))))

(defun read-silently (chip address size)
  "No listener hears of it."
  (multiple-value-bind (device offset) (find-register chip address)
    (ldb (byte (* 8 size) (* 8 (logand address 3)))
         (read-word chip device offset))))

(defun read-device (chip address size)
  (let ((value (read-silently chip address size)))
    (hear-read chip address value)
    value))

;;; Writes

(defun find-written-word (old value kind)
  "The word that a store asks for, by what its address does with the value."
  (ecase kind
    (0 value)
    (1 (logxor old value))
    (2 (logior old value))
    (3 (logandc2 old value))))

(defun change-word (layout old value)
  "The word that a register holds after a write."
  (let ((new (logior (logandc2 old (layout-plain layout))
                     (logand value (layout-plain layout)))))
    (logior (logandc2 new (logand value (layout-clears layout)))
            (logand value (layout-written layout)))))

(defun write-plain-register (chip device part store)
  (let* ((offset (stored-offset store))
         (layout (check-register device offset "write to"))
         (old (held-word device offset))
         (value (find-written-word old (stored-value store) (stored-kind store)))
         (new (change-word layout old value)))
    (setf (held-word device offset) new)

    (when part
      (funcall (part-follow-write part) offset old new value))

    (move-items chip)
    (refresh-lines chip)))

(defun check-width (device store)
  (when (and (< (stored-size store) 4)
             (not (eq (device-key device) :usb-device-dpram)))
    (stop-run "a store of ~D bytes to ~A + ~A: the chip repeats it over the whole word"
              (stored-size store) (device-name device) (write-hex (stored-offset store)))))

(defun note-write (chip address value)
  (vector-push-extend (cons address value) (history-writes (chip-history chip)))
  (setf (chip-turns chip) 0))

(defun hear-write (chip address value)
  (let ((listener (listeners-write (chip-listeners chip))))
    (when listener
      (funcall listener address value))))

(defun hear-end-of-write (chip address)
  (let ((listener (listeners-after-write (chip-listeners chip))))
    (when listener
      (funcall listener address))))

(defun write-silently (chip address size value)
  "No listener hears of it."
  (multiple-value-bind (device offset kind) (find-register chip address)
    (let ((part (find-part chip (device-key device)))
          (store (make-store :address address :offset offset :size size :value value :kind kind)))
      (check-width device store)
      (note-write chip address value)

      (if (and part (funcall (part-write part) store))
          (refresh-lines chip)
          (write-plain-register chip device part store)))))

(defun write-device (chip address size value)
  (hear-write chip address value)
  (write-silently chip address size value)
  (hear-end-of-write chip address))

;;; Resets

(defun reset-devices (chip)
  "Gives every register what it holds once the boot ROM has started the program."
  (loop for device being the hash-values of (chip-devices chip)
        do (reset-registers device))

  (let ((released (loop for place in '(6 7 9 10 17 21 23 25 28)
                        sum (ash 1 place))))
    (setf (held chip :resets 0) (logandc2 #x1FFFFFFF released)))

  (setf (held chip :clocks #x3C) 0)

  (unless (string= (chip-stepping chip) "A2")
    (setf (held chip :clocks #x34) (ash 4 16))))

(defun reset-part (chip key)
  (let ((part (find-part chip key)))
    (reset-registers (find-device chip key))

    (when part
      (funcall (part-reset part)))))

(defun follow-resets (chip offset old new)
  (when (zerop offset)
    (when (or (logbitp 7 new) (logbitp 10 new))
      (stop-run "the program resets the pins of the flash it runs from"))

    (loop with held-down = (logandc2 new old)
          for (key place) on *reset-bits* by #'cddr
          when (logbitp place held-down)
            do (reset-part chip key))))

(defun attach-resets (chip)
  (add-part chip
            (make-part :key :resets
                       :read (lambda (offset)
                               (when (= offset 8)
                                 (logandc2 #x1FFFFFFF (held chip :resets 0))))
                       :follow-write (lambda (offset old new value)
                                       (declare (ignore value))
                                       (follow-resets chip offset old new)))))
