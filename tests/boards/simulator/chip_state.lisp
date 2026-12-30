;;;; What an RP2350 holds, and what lies around it.

(defpackage :chip-state
  (:use :cl :words :octets :core-state :register-table :sd-card)
  (:import-from :partners #:wires)
  (:export #:+flash+ #:+flash-size+ #:+ram+ #:+ram-size+ #:+shared+ #:+crystal+ #:+pin-count+
           #:moment

           #:memory #:make-memory #:memory-flash #:memory-image-end #:memory-ram
           #:tick-count #:make-tick-count #:tick-count-steps #:tick-count-since
           #:clock #:make-clock #:clock-ring #:clock-time-base #:clock-cycle-base
           #:clock-system-hertz #:clock-reference-hertz #:clock-crystal-ready
           #:clock-system-lock #:clock-usb-lock #:clock-ticks
           #:pins #:make-pins #:pins-levels #:pins-seen #:pins-changes
           #:+usual-form+ #:other-end #:make-other-end #:other-end-seconds
           #:other-end-speed #:other-end-form
           #:world #:make-world #:world-end #:world-run-times #:world-wishes #:world-levels
           #:world-volts #:world-other-ends #:world-cuts #:world-late-faults #:world-most-held
           #:world-card #:world-spi-device #:world-i2c-targets
           #:world-pulled #:world-partners
           #:history #:make-history #:history-writes #:history-notes #:history-pin-changes
           #:history-sent
           #:listeners #:make-listeners #:listeners-read #:listeners-write
           #:listeners-after-write #:listeners-pin
           #:listeners-data #:listeners-page

           #:model #:make-model #:model-uf2-family #:model-check-image #:model-make-bus
           #:model-check-code #:model-start #:model-arrange-lines #:model-wants-loader
           #:model-renew #:model-name-place #:model-own #:model-keeps-ram #:copy-model

           #:chip #:make-chip #:chip-model #:chip-stepping #:chip-core #:chip-devices #:chip-places
           #:chip-memory #:chip-clock #:chip-pins #:chip-parts #:chip-part-table #:chip-lines
           #:chip-turns #:chip-world #:chip-history #:chip-listeners #:chip-serials
           #:chip-channels #:chip-feed #:chip-wires #:chip-rom #:chip-usb

           #:find-device #:held #:name-device #:name-register #:*reset-bits* #:is-in-reset
           #:read-seconds #:find-cycle #:ask-for-time #:note-event #:add-item))

(in-package :chip-state)

(defconstant +flash+ #x10000000)
(defconstant +flash-size+ (ash 4 20))
(defconstant +ram+ #x20000000)
(defconstant +ram-size+ (ash 520 10))
(defconstant +shared+ #xD0000000 "The registers SIO, which both cores share.")
(defconstant +crystal+ 12d6)
(defconstant +pin-count+ 30)

(deftype moment () "Seconds since the start, or NIL for never." '(or null double-float))

(defstruct memory
  "Image-end is the place in flash behind the program."
  (flash (make-octets +flash-size+ #xFF) :type octets)
  (image-end 0 :type word)
  (ram (make-octets +ram-size+) :type octets))

(defstruct tick-count
  "A timer had made so many steps at a time."
  (steps 0d0 :type double-float)
  (since 0d0 :type double-float))

(defstruct clock
  "The core stood at the cycle base at the time base. The locks tell when a PLL runs steadily."
  (ring 0d0 :type double-float)
  (time-base 0d0 :type double-float)
  (cycle-base 0 :type cycle-count)
  (system-hertz 0d0 :type double-float)
  (reference-hertz 0d0 :type double-float)
  (crystal-ready nil :type moment)
  (system-lock nil :type moment)
  (usb-lock nil :type moment)
  (ticks '() :type list))

(defstruct pins
  "The level of each pin, what its input gives the chip, and how often the level has changed."
  (levels (make-array +pin-count+ :element-type 'bit :initial-element 0)
   :type (simple-bit-vector 30))
  (seen (make-array +pin-count+ :element-type 'bit :initial-element 0)
   :type (simple-bit-vector 30))
  (changes (make-array +pin-count+ :initial-element 0) :type (simple-vector 30)))

(defconstant +usual-form+ #x70 "The bits of UARTLCR_H for 8N1.")

(defstruct other-end
  "What the other end of a serial port sends and waits for from a time on."
  (seconds 0d0 :type double-float)
  (speed 115200 :type (integer 1))
  (form +usual-form+ :type (unsigned-byte 8)))

(defstruct world
  "What lies around the chip and stays when it starts again. Levels holds what each pin gets from
outside, or NIL. A wish is a time, a pin and its level. Other-ends holds a list for each port, the
earliest first. Cuts are the numbers of the flash steps in which the power fails. A card keeps its
power through each reset. An SPI device of the caller is a function of the chip and a byte that the
program sent on SPI0, and gives the byte that comes back. It takes the place of the sensor. I2C
targets are addresses, each with its target, and come before the targets that a port has itself.
Partners are the devices that follow the pins, and pulled has a 1 for each pin that one holds low.
Most-held is NIL, or a time and how many instructions may run with interrupts held from then on."
  (end nil :type moment)
  (run-times '() :type list)
  (wishes '() :type list)
  (levels (make-array +pin-count+ :initial-element nil) :type (simple-vector 30))
  (volts (list 0.5d0 1.65d0 3.3d0 0d0 0.706d0) :type list)
  (other-ends (list :uart0 (list (make-other-end)) :uart1 (list (make-other-end))) :type list)
  (cuts '() :type list)
  (card nil :type (or null card))
  (spi-device nil :type (or null function))
  (i2c-targets '() :type list)
  (partners '() :type list)
  (pulled (make-array +pin-count+ :element-type 'bit :initial-element 0)
   :type (simple-bit-vector 30))
  (late-faults 0 :type (unsigned-byte 32))
  (most-held nil :type list))

(defun make-list-of-items ()
  (make-array 64 :adjustable t :fill-pointer 0))

(defstruct history
  "What happened, in its order: writes to devices as (address . value), notes as (time . text),
changes of pins as (time pin level), and the bytes that each port sent."
  (writes (make-list-of-items) :type vector)
  (notes (make-list-of-items) :type vector)
  (pin-changes (make-list-of-items) :type vector)
  (sent (list :uart0 (make-output) :uart1 (make-output)) :type list))

(defstruct listeners
  "Functions that hear of a read (address value), of a write before it acts (address value) and
after it (address), of a new level of a pin (pin level), of bytes that a port sent (port data) and
of pages that the ROM has written to the flash (the address and the count of their data)."
  (read nil :type (or null function))
  (write nil :type (or null function))
  (after-write nil :type (or null function))
  (pin nil :type (or null function))
  (data nil :type (or null function))
  (page nil :type (or null function)))

(defstruct model
  "What another chip than the RP2350 does in its own way. The functions get the chip, and NIL stands
for what the RP2350 does. Check-image looks at the program in the flash, start does what the boot
ROM does then, and wants-loader reads the eight words left for the ROM. Check-code gets the address
and the halves of an instruction. Arrange-lines puts the bits of the interrupt lines in the order of
the chip. Name-place gets an address, and gives the key of its device, the name of its register and
what the address does with a value. Own is what the chip has beside its devices, and renew gives it
anew after a reset. Keeps-ram says that the RUN pin leaves the power of the memories on."
  (uf2-family #xE48BFF59 :type word)
  (check-image nil :type (or null function))
  (make-bus nil :type (or null function))
  (check-code nil :type (or null function))
  (start nil :type (or null function))
  (arrange-lines #'identity :type function)
  (wants-loader nil :type (or null function))
  (name-place nil :type (or null function))
  (renew #'identity :type function)
  (keeps-ram nil :type boolean)
  (own nil))

(defstruct chip
  "Places finds a device by its address without the lowest 15 bits. Lines has a bit for each
interrupt line that is high. Turns counts the reads of a timer since the last write."
  (model (make-model) :type model)
  (stepping "A2" :type string)
  (core nil :type (or null core))
  (devices (make-hash-table :test #'eq) :type hash-table)
  (places (make-hash-table) :type hash-table)
  (memory (make-memory) :type memory)
  (clock (make-clock) :type clock)
  (pins (make-pins) :type pins)
  (parts '() :type list)
  (part-table (make-hash-table :test #'eq) :type hash-table)
  (lines 0 :type (unsigned-byte 64))
  (turns 0 :type (unsigned-byte 32))
  (world (make-world) :type world)
  (history (make-history) :type history)
  (listeners (make-listeners) :type listeners)
  (serials '() :type list)
  (channels nil)
  (feed nil)
  (wires nil :type (or null wires))
  (rom nil)
  (usb nil))

(define-modify-macro add-item (item)
  (lambda (items item)
    (append items (list item)))
  "Puts an item at the end of a list in a place.")

;;; Registers

(declaim (inline find-device held (setf held)))

(defun find-device (chip key)
  (the device (gethash key (chip-devices chip))))

(defun held (chip key offset)
  "The word that a register of a device holds."
  (held-word (find-device chip key) offset))

(defun (setf held) (value chip key offset)
  (setf (held-word (find-device chip key) offset) value))

(defun name-device (chip key)
  (device-name (find-device chip key)))

(defun name-register (chip key offset)
  (let ((device (find-device chip key)))
    (format nil "~A.~A" (device-name device) (layout-name (find-layout device offset)))))

(defparameter *reset-bits*
  '(:adc 0 :busctrl 1 :dma 2 :i2c0 4 :i2c1 5 :io-bank0 6 :pads-bank0 9 :pio0 11 :pio1 12 :pio2 13
    :pll-sys 14 :pll-usb 15 :pwm 16 :sha256 17 :spi0 18 :spi1 19 :syscfg 20 :sysinfo 21 :timer0 23
    :timer1 24 :trng 25 :uart0 26 :uart1 27 :usb 28 :usb-device-dpram 28))

(defun is-in-reset (chip key)
  (let ((place (getf *reset-bits* key)))
    (and place
         (logbitp place (held chip :resets 0)))))

;;; Time

(defun read-seconds (chip)
  (let* ((clock (chip-clock chip))
         (cycles (- (core-cycles (chip-core chip)) (clock-cycle-base clock))))
    (+ (clock-time-base clock)
       (/ (coerce cycles 'double-float) (clock-system-hertz clock)))))

(defun find-cycle (chip seconds)
  "The first cycle at which a time has passed."
  (let ((clock (chip-clock chip)))
    (+ (clock-cycle-base clock)
       (truncate (* (- seconds (clock-time-base clock)) (clock-system-hertz clock)))
       1)))

(defun ask-for-time (chip seconds)
  "Makes the core ask the chip again at a time."
  (let ((core (chip-core chip)))
    (ask-for-event core (max (find-cycle chip seconds) (1+ (core-cycles core))))))

(defun note-event (chip control &rest arguments)
  (vector-push-extend (cons (read-seconds chip) (apply #'format nil control arguments))
                      (history-notes (chip-history chip))))
