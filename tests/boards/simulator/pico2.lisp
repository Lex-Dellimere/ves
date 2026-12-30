;;;; A Pico 2 as a program sees it: the chip in stepping A2 or A4, its crystal of 12 MHz and its
;;;; flash. It stops a run at the first access that would fail or do nothing on the chip. The facts
;;;; come from the datasheet, release 9.

(defpackage :pico2
  (:use :cl :words :octets :noise :core-state :core-registers :core-run :chip-state :chip-parts
        :chip-registers :chip-clocks :chip-timers :watchdog :chip-pins :serial-port :spi-port
        :i2c-port :double-unit :dma-channels :converter :pulse-feed :boot-rom :usb-controller
        :usb-host :uf2-image)
  (:import-from :partners #:pass-time-of-partners)
  (:export #:make-pico2 #:make-chip-of #:pass-time #:miss-write #:start-program #:run-to
           #:start-again #:is-reset #:find-host))

(in-package :pico2)

(defconstant +slow-ring+ 11d6)
(defconstant +fast-ring+ 48d6)

(defun find-host (chip)
  (usb-host (chip-usb chip)))

;;; Memory

(defun check-flash (chip address)
  "Between the calls of the ROM that work on the flash nothing reads it."
  (when (is-flash-away chip)
    (stop-run "a read of flash at ~A while the ROM works on it" (write-hex address))))

(declaim (inline is-inside))

(defun is-inside (address size start length)
  (declare (type word address start length)
           (type (member 1 2 4) size))
  (<= start address (- (+ start length) size)))

(defun fetch-half (chip address)
  (declare (type word address))

  (let ((memory (chip-memory chip)))
    (cond ((is-inside address 2 +flash+ +flash-size+)
           (check-flash chip address)
           (read-little (memory-flash memory) (- address +flash+) 2))
          ((is-inside address 2 +ram+ +ram-size+)
           (read-little (memory-ram memory) (- address +ram+) 2))
          (t (raise-fault +precise-bus+ address "code at ~A" (write-hex address))))))

(defun is-core-address (address)
  (<= #xE0000000 address #xE00FFFFF))

(defun read-bytes (chip address size)
  (declare (type word address)
           (type (member 1 2 4) size))

  (let ((memory (chip-memory chip)))
    (cond ((is-inside address size +ram+ +ram-size+)
           (read-little (memory-ram memory) (- address +ram+) size))
          ((is-inside address size +flash+ +flash-size+)
           (check-flash chip address)
           (read-little (memory-flash memory) (- address +flash+) size))
          ((< address #x8000) (read-rom address size))
          ((is-inside address size +boot-memory+ +boot-memory-size+)
           (read-boot-memory address size))
          ((is-core-address address) (read-core-register (chip-core chip) address))
          ((is-device-address address) (read-device chip address size))
          (t (raise-fault +precise-bus+ address "a read of ~A" (write-hex address))))))

(defun write-core-word (chip address size value)
  (unless (= size 4)
    (stop-run "a store of ~D bytes to ~A: only words are safe there" size (write-hex address)))

  (write-core-register (chip-core chip) address value))

(defun miss-write (chip address)
  "The fault of a store comes at once, or some instructions later when the world asks for that."
  (let ((late-faults (world-late-faults (chip-world chip))))
    (if (zerop late-faults)
        (raise-fault +precise-bus+ address "a write to ~A" (write-hex address))
        (fail-later (chip-core chip)
                    late-faults
                    (format nil "a late fault of a write to ~A" (write-hex address))))))

(defun write-bytes (chip address size value)
  (declare (type word address value)
           (type (member 1 2 4) size))

  (cond ((is-inside address size +ram+ +ram-size+)
         (write-little (memory-ram (chip-memory chip)) (- address +ram+) size value))
        ((is-core-address address) (write-core-word chip address size value))
        ((is-device-address address) (write-device chip address size value))
        (t (miss-write chip address))))

;;; Time

(defun check-run-times (world now)
  (let ((due (first (world-run-times world))))
    (when (and due (>= now due))
      (pop (world-run-times world))
      (stop-run +run-reset+))))

(defun limit-held-interrupts (chip now)
  "From the time that the world names on, no stretch with interrupts held may be longer."
  (destructuring-bind (&optional start most) (world-most-held (chip-world chip))
    (when (and start (>= now start))
      (setf (masks-most-held (core-masks (chip-core chip))) most))))

(defun pass-time-after-moves (chip now)
  "What DMA moves can start more."
  (move-items chip)
  (pass-time-of-parts chip now))

(defun forget-turns-of-sleeper (chip)
  "A program that sleeps between two looks at the timer does not wait by looking."
  (when (progress-is-waiting (core-progress (chip-core chip)))
    (setf (chip-turns chip) 0)))

(defun pass-time (chip)
  "Does all that is due, and gives the cycle of the next event."
  (forget-turns-of-sleeper chip)

  (let ((now (read-seconds chip))
        (world (chip-world chip)))
    (when (and (world-end world) (>= now (world-end world)))
      (stop-run "the time is over"))

    (check-run-times world now)
    (limit-held-interrupts chip now)

    (let ((soonest (find-earliest
                    (list (pass-time-of-parts chip now)
                          (pass-time-of-partners (world-partners world) (chip-wires chip) now)
                          (pass-time-after-moves chip now)
                          (world-end world)
                          (first (world-run-times world))))))
      (refresh-lines chip)

      (if soonest
          (max (find-cycle chip soonest) (1+ (core-cycles (chip-core chip))))
          +never+))))

;;; The chip and its parts

(defun make-chip-bus (chip)
  (make-bus :fetch-half (lambda (address) (fetch-half chip address))
            :read-bytes (lambda (address size) (read-bytes chip address size))
            :write-bytes (lambda (address size value) (write-bytes chip address size value))
            :note-text (lambda (text) (note-event chip "~A" text))
            :finish-exception (lambda (number) (finish-exception chip number))
            :refresh-lines (lambda () (refresh-lines chip))
            :pass-time (lambda () (pass-time chip))))

(defun attach-core (chip)
  (let* ((model (chip-model chip))
         (make-own-bus (or (model-make-bus model) #'make-chip-bus))
         (core (make-core :bus (funcall make-own-bus chip)
                          :check-code (model-check-code model)
                          :double-unit (make-double-unit))))
    (attach-code core)
    (setf (chip-core chip) core)))

(defun attach-parts (chip)
  "Time passes for the parts in this order."
  (attach-resets chip)
  (attach-watchdog chip)
  (attach-pins chip)
  (attach-clocks chip)
  (attach-timers chip)
  (attach-serials chip)
  (attach-usb chip)
  (connect-host chip (make-host :chip chip))
  (attach-spi-ports chip)
  (attach-i2c-ports chip)
  (attach-converter chip)
  (attach-pulses chip)
  (attach-channels chip)
  (attach-rom chip))

(defun prepare-chip (chip)
  (place-devices chip)
  (attach-core chip)
  (reset-devices chip)
  (attach-parts chip)
  (change-clocks chip)
  chip)

(defun find-ring-hertz (stepping)
  (if (string= stepping "A2")
      +slow-ring+
      +fast-ring+))

(defun make-pico2 (&key (stepping "A2") ring-hertz)
  "A chip whose ring oscillator runs at the usual speed of its stepping when none is given."
  (let ((ring (or ring-hertz (find-ring-hertz stepping))))
    (prepare-chip (make-chip :stepping stepping
                             :clock (make-clock :ring (coerce ring 'double-float))))))

;;; The start, as the boot ROM does it

(defun check-start (stack entry)
  (unless (and (logbitp 0 entry) (<= +flash+ entry (+ +flash+ +flash-size+ -1)))
    (stop-run "the entry ~A is no Thumb code in flash" (write-hex entry)))

  (unless (and (< +ram+ stack (+ +ram+ +ram-size+ 1)) (zerop (mod stack 8)))
    (stop-run "the stack starts at ~A" (write-hex stack))))

(defun make-chip-of (model &key ring-hertz)
  "A chip that another model describes, with the speed of its ring oscillator."
  (prepare-chip (make-chip :model model
                           :clock (make-clock :ring (coerce ring-hertz 'double-float)))))

(defun start-program (chip)
  (funcall (or (model-start (chip-model chip)) #'start-from-vectors) chip))

(defun start-from-vectors (chip)
  (let ((core (chip-core chip))
        (stack (read-flash-word chip 0))
        (entry (read-flash-word chip 4)))
    (check-start stack entry)
    (fill (core-registers core) #x5A5A5A5A)
    (setf (controls-vectors (core-controls core)) +flash+)
    (setf (register core 13) stack)
    (setf (register core 14) #xFFFFFFFF)
    (setf (register core 15) (logandc2 entry 1))
    (setf (float-unit-access (core-float-unit core)) #xC000)))

;;; Runs in pieces

(defun run-to (chip seconds)
  "Runs the chip on to a time on its own clock. Gives why it stopped before that, or NIL. A later
call goes on from there."
  (setf (world-end (chip-world chip)) seconds)
  (ask-for-event (chip-core chip) 0)

  (handler-case (run-core (chip-core chip) +never+)
    (run-stopped (stop)
      (unless (string= (stop-reason stop) "the time is over")
        (stop-reason stop)))))

;;; A chip that starts again

(defun is-reset (reason)
  "Whether a run ended because the chip starts again."
  (member reason (list +loader-reset+ +watchdog-reset+ +run-reset+ +power-cut+) :test #'string=))

(defun keep-scratch (chip earlier)
  "The scratch registers of the watchdog stay when it resets the chip."
  (loop for offset from #x08 below #x2C by 4
        do (setf (held chip :watchdog offset) (held earlier :watchdog offset))))

(defun make-lost-ram (seconds)
  "What the memories hold after their power was off means nothing."
  (make-noisy-octets (start-noise (truncate (* seconds 1d9))) +ram-size+))

(defun find-ram-after (earlier reason)
  "The RAM after a reset. A watchdog leaves the power of the memories on, and on some chips the RUN
pin does too. The boot ROM of the RP2350 fills them with zeros on the way into its USB loader. What
that of the RP2040 leaves there is taken as lost."
  (let ((keeps-ram (model-keeps-ram (chip-model earlier))))
    (cond ((or (string= reason +watchdog-reset+)
               (and keeps-ram (string= reason +run-reset+)))
           (memory-ram (chip-memory earlier)))
          ((and (string= reason +loader-reset+) (not keeps-ram)) (make-octets +ram-size+))
          (t (make-lost-ram (read-seconds earlier))))))

(defun note-fallen-pins (chip earlier)
  "Each pin that was high falls when the chip starts again."
  (loop for level across (pins-levels (chip-pins earlier))
        for pin from 0
        when (= level 1)
          do (vector-push-extend (list (read-seconds chip) pin 0)
                                 (history-pin-changes (chip-history chip)))))

(defun renew-model (model)
  (let ((renewed (copy-model model)))
    (setf (model-own renewed) (funcall (model-renew model) (model-own model)))
    renewed))

(defun start-again (earlier reason)
  "The chip once it has started again, in the same world and with the same flash."
  (let* ((old-memory (chip-memory earlier))
         (chip (prepare-chip
                (make-chip :model (renew-model (chip-model earlier))
                           :stepping (chip-stepping earlier)
                           :clock (make-clock :ring (clock-ring (chip-clock earlier)))
                           :world (chip-world earlier)
                           :history (chip-history earlier)
                           :memory (make-memory :flash (memory-flash old-memory)
                                                :image-end (memory-image-end old-memory)
                                                :ram (find-ram-after earlier reason))))))
    (setf (clock-time-base (chip-clock chip)) (read-seconds earlier))

    (when (string= reason +watchdog-reset+)
      (keep-scratch chip earlier))

    (note-fallen-pins chip earlier)
    (follow-host (find-host chip) (find-host earlier))
    (start-program chip)
    chip))
