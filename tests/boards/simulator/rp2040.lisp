;;;; A Raspberry Pi Pico as a program sees it. The devices are those of the simulated RP2350, which
;;;; the RP2040 has at other addresses. The core, the start, the divider and the flash are its own.

(defpackage :rp2040
  (:use :cl :words :octets :core-state :chip-state :chip-parts :register-table :boot-rom
        :pico2
        :rp2040-places :rp2040-core :rp2040-flash :rp2040-divider :rp2040-bus)
  (:import-from :chip-registers #:read-silently #:write-silently #:hear-read #:hear-write
                #:hear-end-of-write #:name-register)
  (:import-from :uf2-image #:read-uf2-family)
  (:export #:make-pico #:make-chip-for #:find-bus-side))

(in-package :rp2040)

(defconstant +small-ram+ (ash 264 10))
(defconstant +small-flash+ (ash 2 20))
(defconstant +usual-ring+ 6.5d6)
(defconstant +most-hertz+ 133.001d6)
(defconstant +stage-size+ 256)
(defconstant +chip-version+ #x40000000)
(defconstant +stage-place+ #x20041F00 "Where the boot ROM puts the first 256 bytes of the flash.")

(defstruct own
  "What this chip has beside the devices of the RP2350."
  (port (make-port) :type port)
  (divider (make-divider) :type divider)
  (bus-side (make-bus-side) :type bus-side))

(defun own (chip)
  (model-own (chip-model chip)))

(defun find-bus-side (chip)
  (own-bus-side (own chip)))

;;; The boot ROM. A table names its functions, and here it begins at an address that no whole word
;;; has, as a chip may have it.

(defconstant +rom-size+ #x4000)
(defconstant +table+ #x7A)
(defconstant +loader+ #x380)

(defparameter *functions*
  `(("IF" . #x201) ("EX" . #x241) ("RE" . #x281) ("RP" . #x2C1) ("FC" . #x301) ("CX" . #x341)
    ("UB" . ,(1+ +loader+))))

(defun make-rom-octets ()
  (let ((rom (make-octets +rom-size+)))
    (write-little rom #x14 2 +table+)

    (loop for (letters . address) in *functions*
          for place from +table+ by 4
          do (setf (aref rom place) (char-code (char letters 0)))
             (setf (aref rom (1+ place)) (char-code (char letters 1)))
             (write-little rom (+ place 2) 2 address))

    rom))

(defparameter *rom* (make-rom-octets))

;;; Memory

(declaim (inline is-inside))

(defun is-inside (address size start length)
  (declare (type word address start length)
           (type (member 1 2 4) size))
  (<= start address (- (+ start length) size)))

(defun check-flash (chip address)
  (unless (port-is-readable (own-port (own chip)))
    (stop-run "a read of flash at ~A before its port is set up" (write-hex address)))

  (when (is-flash-away chip)
    (stop-run "a read of flash at ~A while the ROM works on it" (write-hex address))))

(defun fetch-half (chip address)
  (let ((memory (chip-memory chip)))
    (cond ((is-inside address 2 +flash+ +small-flash+)
           (check-flash chip address)
           (read-little (memory-flash memory) (- address +flash+) 2))
          ((is-inside address 2 +ram+ +small-ram+)
           (read-little (memory-ram memory) (- address +ram+) 2))
          (t (raise-fault +precise-bus+ address "code at ~A" (write-hex address))))))

(defun is-core-address (address)
  (<= #xE0000000 address #xE00FFFFF))

(defun check-word (address size what)
  (unless (= size 4)
    (stop-run "a ~A ~D bytes at ~A: only words are safe there" what size (write-hex address))))

;;; Devices

(defun find-device-of (chip name)
  (find-device chip (intern (substitute #\- #\_ name) :keyword)))

(defun find-device-start (chip name)
  (device-start (find-device-of chip name)))

(defun find-target (chip entry)
  "The device of the RP2350 that does the work."
  (find-device-of chip (entry-target entry)))

(defun find-target-address (chip entry register kind)
  "The address in the RP2350 that does the same."
  (+ (device-start (find-target chip entry)) (register-offset register) (ash kind 12)))

(defun is-tick (entry offset)
  "The watchdog of this chip holds the register that makes microseconds of the crystal."
  (and (string= (entry-name entry) "WATCHDOG") (= offset #x2C)))

(defun is-divider (entry offset)
  (and (string= (entry-name entry) "SIO") (is-divider-offset offset)))

(defun is-buffer (entry)
  (string= (entry-name entry) "USBCTRL_DPRAM"))

(defun read-tick (chip)
  (logior (ash (held chip :ticks #x18) 9) (held chip :ticks #x1C)))

(defun write-tick (chip value)
  "The timer gets a step in so many cycles, and the watchdog counts two for each (erratum E1)."
  (let ((cycles (ldb (byte 9 0) value))
        (is-on (ldb (byte 1 9) value))
        (start (find-device-start chip "TICKS")))
    (loop for (offset count) in (list (list #x18 cycles) (list #x30 (/ cycles 2)))
          do (write-silently chip (+ start offset) 4 0)
             (write-silently chip (+ start offset 4) 4 (floor count))
             (write-silently chip (+ start offset) 4 is-on))))

(defun read-own-device (chip address size)
  (let ((value (read-entry chip address size)))
    (hear-read chip address value)
    value))

(defun read-entry (chip address size)
  (multiple-value-bind (entry offset) (find-entry address)
    (cond ((null entry)
           (stop-run "an access to ~A, where the simulator has no device" (write-hex address)))
          ((is-buffer entry) (read-silently chip address size))
          ((is-tick entry offset) (read-tick chip))
          ((is-divider entry offset)
           (check-word address size "read of")
           (read-divider (own-divider (own chip)) (chip-core chip) offset))
          ((string= (entry-name entry) "USBCTRL_REGS")
           (read-bus-register chip (find-bus-side chip) offset
                              (read-target chip entry offset address size)))
          (t (read-target chip entry offset address size)))))

(defun read-target (chip entry offset address size)
  "Reads the whole word, and gives the bytes that the program asks for."
  (let* ((place (logandc2 offset 3))
         (register (find-register entry place))
         (word (read-silently chip (find-target-address chip entry register 0) 4))
         (value (move-from-target entry register place word)))
    (ldb (byte (* 8 size) (* 8 (logand address 3))) value)))

(defun check-speed (chip)
  (let ((hertz (clock-system-hertz (chip-clock chip))))
    (when (> hertz +most-hertz+)
      (stop-run "clk_sys would run at ~A MHz, and 133 MHz is the most"
                (write-fixed (/ hertz 1d6) 3)))))

(defun join-pads (chip)
  "No bit of a pad cuts its pin off on this chip, as one does on the RP2350 after a reset."
  (loop for offset from 4 below (+ 4 (* 4 +pin-count+)) by 4
        do (setf (held chip :pads-bank0 offset)
                 (logandc2 (held chip :pads-bank0 offset) #x100))))

(defun write-target (chip entry offset kind value)
  (let* ((register (find-register entry offset))
         (moved (move-to-target entry register offset value))
         (target (find-target-address chip entry register kind)))
    (write-silently chip target 4 moved)
    (hear-end-of-write chip target)

    (cond ((string= (entry-name entry) "CLOCKS") (check-speed chip))
          ((string= (entry-name entry) "RESETS") (join-pads chip)))))

(defun write-own-device (chip address size value)
  (hear-write chip address value)

  (multiple-value-bind (entry offset kind) (find-entry address)
    (cond ((null entry)
           (stop-run "an access to ~A, where the simulator has no device" (write-hex address)))
          ((is-buffer entry) (write-silently chip address size value))
          (t
           (check-word address size "store of")

           (cond ((is-tick entry offset) (write-tick chip value))
                 ((is-divider entry offset)
                  (write-divider (own-divider (own chip)) (chip-core chip) offset value))
                 (t
                  (write-target chip entry offset kind value)
                  (follow-bus chip entry offset value)))))))

(defun follow-bus (chip entry offset value)
  (cond ((string= (entry-name entry) "USBCTRL_REGS")
         (follow-bus-store chip (find-bus-side chip) offset value))
        ((string= (entry-name entry) "IO_BANK0")
         (follow-bus-store chip (find-bus-side chip) nil value))))

(defun find-shared-name (chip entry offset)
  "The name that a register of a device has on both chips."
  (let ((name (name-register (find-target chip entry) offset)))
    (subseq name (1+ (position #\. name)))))

(defun name-place (chip address)
  "What a trace calls the register at an address of this chip."
  (multiple-value-bind (entry offset kind) (find-entry address)
    (unless entry
      (stop-run "an access to ~A, where the simulator has no device" (write-hex address)))

    (let* ((place (logandc2 offset 3))
           (listed (gethash place (entry-registers entry))))
      (values (if (is-divider entry place)
                  :divider
                  (device-key (find-target chip entry)))
              (format nil "~A.~A"
                      (entry-name entry)
                      (cond (listed (register-name listed))
                            ((is-tick entry place) "TICK")
                            (t (find-shared-name chip entry place))))
              kind))))

(defun is-device-area (address)
  (or (<= #x40000000 address #x5FFFFFFF)
      (<= +shared+ address (+ +shared+ #xFFFF))))

;;; The pads of the flash have no effect here but that a word is kept.

(defun is-flash-pad (address)
  (<= #x40020000 address #x4002001B))

(defun read-bytes (chip address size)
  (declare (type word address)
           (type (member 1 2 4) size))

  (check-alignment address size)

  (let ((memory (chip-memory chip)))
    (cond ((is-inside address size +ram+ +small-ram+)
           (read-little (memory-ram memory) (- address +ram+) size))
          ((is-inside address size +flash+ +small-flash+)
           (check-flash chip address)
           (read-little (memory-flash memory) (- address +flash+) size))
          ((is-inside address size 0 +rom-size+) (read-little *rom* address size))
          ((is-core-address address)
           (check-word address size "read of")
           (read-small-register (chip-core chip) address))
          ((is-port-address address)
           (check-word address size "read of")
           (read-port (own-port (own chip)) address))
          ((is-flash-pad address) #x56)
          ((= address +chip-version+)
           (check-word address size "read of")
           (read-chip-version (find-bus-side chip)))
          ((is-device-area address) (read-own-device chip address size))
          (t (raise-fault +precise-bus+ address "a read of ~A" (write-hex address))))))

(defun write-bytes (chip address size value)
  (declare (type word address value)
           (type (member 1 2 4) size))

  (check-alignment address size)

  (cond ((is-inside address size +ram+ +small-ram+)
         (write-little (memory-ram (chip-memory chip)) (- address +ram+) size value))
        ((is-inside address size +flash+ +small-flash+)
         (raise-fault +precise-bus+ address "a write to ~A" (write-hex address)))
        ((is-core-address address)
         (check-word address size "store of")
         (write-small-register (chip-core chip) address value))
        ((is-port-address address)
         (check-word address size "store of")
         (write-port-and-follow chip address value))
        ((is-flash-pad address) (check-word address size "store of"))
        ((is-device-area address) (write-own-device chip address size value))
        (t (miss-write chip address))))

(defun write-port-and-follow (chip address value)
  "Once the port reads the flash again, the ROM has nothing more to do with it."
  (let ((port (own-port (own chip))))
    (write-port port address value)

    (when (and (port-is-readable port) (is-flash-away chip))
      (end-flash-work chip))))

;;; The start. The boot ROM leaves every device but the pins of the flash in its reset.

(defun hold-devices (chip)
  (setf (held chip :resets 0) (logandc2 #x1FFFFFFF (logior (ash 1 7) (ash 1 10))))
  (setf (held chip :clocks #x3C) 0)
  (setf (held chip :clocks #x34) (ash 1 16))
  (join-pads chip))

(defun add-octet (sum octet)
  "CRC-32 with the highest bit first."
  (let ((rest-of-it (logxor sum (ash octet 24))))
    (dotimes (index 8 rest-of-it)
      (setf rest-of-it
            (ldb (byte 32 0)
                 (if (logbitp 31 rest-of-it)
                     (logxor (ash rest-of-it 1) #x04C11DB7)
                     (ash rest-of-it 1)))))))

(defun check-stage (stage)
  (let ((sum (reduce #'add-octet stage :end (- +stage-size+ 4) :initial-value #xFFFFFFFF)))
    (unless (= sum (read-little stage (- +stage-size+ 4) 4))
      (stop-run "the checksum of the first 256 bytes is ~A, so the boot ROM starts its USB loader"
                (write-hex sum)))))

(defun start-stage (chip)
  "The boot ROM copies the stage into RAM and runs it with 0 in lr."
  (let* ((core (chip-core chip))
         (memory (chip-memory chip))
         (stage (subseq (memory-flash memory) 0 +stage-size+)))
    (check-stage stage)
    (attach-bus-side chip (find-bus-side chip))
    (replace (memory-ram memory) stage :start1 (- +stage-place+ +ram+))
    (hold-devices chip)
    (fill (core-registers core) #x5A5A5A5A)
    (setf (register core 13) +stage-place+)
    (setf (register core 14) 0)
    (setf (register core 15) +stage-place+)
    (setf (float-unit-access (core-float-unit core)) #xC000)))

;;; The way into the USB loader

(defconstant +restart-mark+ #xB007C0D3)

(defun wants-loader (chip words)
  "The boot ROM starts the code whose address the program left, and that code calls the loader."
  (destructuring-bind (mark mixed stack code) (nthcdr 4 words)
    (declare (ignore stack))

    (and (= mark +restart-mark+)
         (= mixed (logxor code (ldb (byte 32 0) (- +restart-mark+))))
         (logbitp 0 code)
         (is-inside (1- code) 4 +ram+ (- +small-ram+ 16))
         (let ((ram (memory-ram (chip-memory chip)))
               (place (- code 1 +ram+)))
           (and (= (read-little ram place 4) #x21002000)
                (= (read-little ram (+ place 4) 4) #x47104A00)
                (= (read-little ram (+ place 8) 4) (1+ +loader+)))))))

;;; The chip

(defun make-small-bus (chip)
  (make-bus :fetch-half (lambda (address) (fetch-half chip address))
            :read-bytes (lambda (address size) (read-bytes chip address size))
            :write-bytes (lambda (address size value) (write-bytes chip address size value))
            :note-text (lambda (text) (note-event chip "~A" text))
            :finish-exception (lambda (number) (finish-exception chip number))
            :refresh-lines (lambda () (refresh-lines chip))
            :pass-time (lambda () (pass-time chip))))

(defun renew-own (own)
  "The flash keeps its status through a reset."
  (make-own :port (make-port :has-quad (port-has-quad (own-port own)))
            :bus-side (renew-bus-side (own-bus-side own))))

(defconstant +pico-family+ #xE48BFF56 "The family of a UF2 file for the RP2040.")

(defun make-small-model (own)
  (make-model :uf2-family +pico-family+
              :check-image #'check-first-octets
              :make-bus #'make-small-bus
              :check-code #'check-code
              :start #'start-stage
              :arrange-lines #'arrange-lines
              :wants-loader #'wants-loader
              :name-place #'name-place
              :renew #'renew-own
              :keeps-ram t
              :own own))

(defun check-first-octets (chip)
  "The boot ROM looks at nothing but the checksum of the first 256 bytes."
  (check-stage (subseq (memory-flash (chip-memory chip)) 0 +stage-size+)))

(defun make-pico (&key ring-hertz has-no-quad (bus-side (make-bus-side)))
  "A chip whose flash may still have the bit off that lets it send on four lines."
  (make-chip-of (make-small-model (make-own :port (make-port :has-quad (not has-no-quad))
                                            :bus-side bus-side))
                :ring-hertz (or ring-hertz +usual-ring+)))

(defun make-chip-for (path)
  "The chip that takes the UF2 file: that of a Pico or that of a Pico 2."
  (if (= (read-uf2-family path) +pico-family+)
      (make-pico)
      (make-pico2)))
