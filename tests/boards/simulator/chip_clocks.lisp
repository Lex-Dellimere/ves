;;;; The crystal, the two PLLs and the clocks that the chip makes from them.

(defpackage :chip-clocks
  (:use :cl :words :core-state :chip-state :chip-parts)
  (:export #:change-clocks #:read-clock #:count-steps #:rebase-ticks #:forget-lock
           #:attach-clocks))

(in-package :chip-clocks)

;;; The PLLs

(defun find-lock (clock key)
  "When a PLL runs steadily, or NIL while it is off."
  (ecase key
    (:pll-sys (clock-system-lock clock))
    (:pll-usb (clock-usb-lock clock))))

(defun set-lock (clock key moment)
  (ecase key
    (:pll-sys (setf (clock-system-lock clock) moment))
    (:pll-usb (setf (clock-usb-lock clock) moment))))

(defun find-oscillator-hertz (chip key)
  "The speed inside a PLL, before its two dividers."
  (* (/ +crystal+ (max (ldb (byte 6 0) (held chip key 0)) 1))
     (ldb (byte 12 0) (held chip key 8))))

(defun find-pll-hertz (chip key)
  (let* ((dividers (held chip key #xC))
         (divider (* (ldb (byte 3 16) dividers) (ldb (byte 3 12) dividers)))
         (is-off (logtest (held chip key 4) #x29)))
    (if (or is-off
            (is-in-reset chip key)
            (null (find-lock (chip-clock chip) key))
            (zerop divider))
        0d0
        (/ (find-oscillator-hertz chip key) divider))))

;;; The clocks of the core

(defun check-crystal-choice (clock)
  (when (and (null (clock-crystal-ready clock)) (plusp (clock-system-hertz clock)))
    (stop-run "clk_ref was switched to a crystal that is not stable")))

(defun find-reference-hertz (chip)
  (let* ((clock (chip-clock chip))
         (source (ecase (ldb (byte 2 0) (held chip :clocks #x30))
                   (0 (clock-ring clock))
                   (1 (stop-run "clk_ref runs from its second source, which the simulator ~
                                 does not hold"))
                   (2 (check-crystal-choice clock) +crystal+)
                   (3 32768d0))))
    (/ source (max (ldb (byte 8 16) (held chip :clocks #x34)) 1))))

(defun find-second-source (chip)
  "The speed of the source that clk_sys takes in place of clk_ref."
  (case (ldb (byte 3 5) (held chip :clocks #x3C))
    (0 (find-pll-hertz chip :pll-sys))
    (1 (find-pll-hertz chip :pll-usb))
    (2 (clock-ring (chip-clock chip)))
    (3 +crystal+)
    (t 0d0)))

(defun find-system-hertz (chip reference-hertz)
  (let ((source (if (logbitp 0 (held chip :clocks #x3C))
                    (find-second-source chip)
                    reference-hertz)))
    (when (zerop source)
      (stop-run "clk_sys has no running source, so the core stands still"))

    (let ((hertz (/ source (max (ash (held chip :clocks #x40) -16) 1))))
      (when (> hertz 150.001d6)
        (stop-run "clk_sys would run at ~A MHz, and 150 MHz is the most"
                  (write-fixed (/ hertz 1d6) 3)))

      hertz)))

(defun change-clocks (chip)
  "Takes the speeds that the registers ask for from the present cycle on."
  (let* ((clock (chip-clock chip))
         (core (chip-core chip))
         (now (if (plusp (clock-system-hertz clock)) (read-seconds chip) 0d0))
         (reference (find-reference-hertz chip))
         (system (find-system-hertz chip reference)))
    (setf (clock-time-base clock) now)
    (setf (clock-cycle-base clock) (core-cycles core))
    (rebase-ticks chip now)
    (setf (clock-system-hertz clock) system)
    (setf (clock-reference-hertz clock) reference)
    (ask-for-event core (1+ (core-cycles core)))))

;;; The clocks of the devices

(defun find-peripheral-source (chip choice)
  (case choice
    (0 (clock-system-hertz (chip-clock chip)))
    (1 (find-pll-hertz chip :pll-sys))
    (2 (find-pll-hertz chip :pll-usb))
    (3 (clock-ring (chip-clock chip)))
    (4 +crystal+)
    (t 0d0)))

(defun find-usb-source (chip choice)
  "The source of clk_usb and clk_adc."
  (case choice
    (0 (find-pll-hertz chip :pll-usb))
    (1 (find-pll-hertz chip :pll-sys))
    (2 (clock-ring (chip-clock chip)))
    (3 +crystal+)
    (t 0d0)))

(defun read-clock (chip key)
  "The speed of clk_peri, clk_usb or clk_adc, or 0 while it is off."
  (multiple-value-bind (offset find-source divider-size)
      (ecase key
        (:peripheral (values #x48 #'find-peripheral-source 2))
        (:usb (values #x60 #'find-usb-source 4))
        (:converter (values #x6C #'find-usb-source 4)))
    (let ((control (held chip :clocks offset))
          (divider (ldb (byte divider-size 16) (held chip :clocks (+ offset 4)))))
      (if (logbitp 11 control)
          (/ (funcall find-source chip (ldb (byte 3 5) control)) (max divider 1))
          0d0))))

;;; Tick generators. Each gives a timer one step in a number of cycles of clk_ref.

(defun is-paused (chip key)
  (logbitp 0 (held chip key #x30)))

(defun read-tick-rate (chip key)
  (let ((offset (ecase key
                  (:timer0 #x18)
                  (:timer1 #x24))))
    (if (and (logbitp 0 (held chip :ticks offset))
             (not (is-paused chip key)))
        (/ (clock-reference-hertz (chip-clock chip))
           (max (ldb (byte 9 0) (held chip :ticks (+ offset 4))) 1))
        0d0)))

(defun count-steps (chip key now)
  "The steps that a timer has made, and their number in a second."
  (let ((ticks (cdr (assoc key (clock-ticks (chip-clock chip)))))
        (rate (read-tick-rate chip key)))
    (values (if ticks
                (+ (tick-count-steps ticks) (* (- now (tick-count-since ticks)) rate))
                0d0)
            rate)))

(defun rebase-ticks (chip now)
  "Counts on from the present time, before the speed of clk_ref changes."
  (dolist (entry (clock-ticks (chip-clock chip)))
    (setf (cdr entry)
          (make-tick-count :steps (count-steps chip (car entry) now) :since now))))

;;; What the registers do

(defun check-crystal-range (new)
  (when (and (/= (ldb (byte 12 0) new) #xAA0) (plusp (ldb (byte 12 12) new)))
    (stop-run "the crystal's range ~A does not suit 12 MHz" (write-hex (ldb (byte 12 0) new)))))

(defun start-crystal (chip)
  (let ((cycles (* (ldb (byte 14 0) (held chip :xosc #xC)) 256))
        (clock (chip-clock chip)))
    (when (< cycles 12000)
      (stop-run "the crystal gets less than 1 ms to settle"))

    (setf (clock-crystal-ready clock) (+ (read-seconds chip) (/ cycles +crystal+)))
    (ask-for-time chip (clock-crystal-ready clock))))

(defun change-crystal (chip offset old new)
  "Any word but 0xFAB and 0xD1E in the field ENABLE keeps the crystal as it is."
  (let ((is-on (clock-crystal-ready (chip-clock chip))))
    (case offset
      (0
       (check-crystal-range new)

       (case (ash new -12)
         (#xFAB (unless is-on
                  (start-crystal chip)))
         (#xD1E (when is-on
                  (stop-run "the program stops the crystal")))))
      (#xC
       (when (and is-on (/= old new))
         (stop-run "the crystal's delay changes while it runs"))))))

(defun read-crystal (chip offset)
  (when (= offset 4)
    (let ((ready (clock-crystal-ready (chip-clock chip))))
      (if (and ready (>= (read-seconds chip) ready))
          #x80001000
          0))))

(defun start-pll (chip key)
  (let* ((clock (chip-clock chip))
         (now (read-seconds chip))
         (ready (clock-crystal-ready clock))
         (speed (find-oscillator-hertz chip key))
         (name (name-device chip key)))
    (when (or (null ready) (< now ready))
      (stop-run "~A starts before the crystal is stable" name))

    (unless (<= 750d6 speed 1600d6)
      (stop-run "~A would run at ~A MHz inside, outside 750 to 1600"
                name (write-fixed (/ speed 1d6) 0)))

    (set-lock clock key (+ now 50d-6))
    (ask-for-time chip (find-lock clock key))))

(defun change-pll (chip key offset old new)
  (let ((runs (not (logtest (held chip key 4) #x21))))
    (when (and (= offset 8) runs (/= old new))
      (stop-run "the multiplier of ~A changes while it runs" (name-device chip key)))

    (when (and (= offset 4) runs (logtest old #x21))
      (start-pll chip key))

    (unless runs
      (set-lock (chip-clock chip) key nil))

    (change-clocks chip)))

(defun read-pll (chip key offset)
  (when (zerop offset)
    (let ((due (find-lock (chip-clock chip) key)))
      (logior (held chip key 0)
              (if (and due (>= (read-seconds chip) due)) #x80000000 0)))))

(defun forget-lock (chip key)
  "A PLL that is reset stands still."
  (set-lock (chip-clock chip) key nil)
  (change-clocks chip))

(defun change-sources (chip offset old new)
  (let ((is-other-source (logtest (logxor old new) #xE0)))
    (case offset
      ((#x30 #x34 #x3C #x40)
       (when (and (= offset #x3C) (logbitp 0 old) (logbitp 0 new) is-other-source)
         (stop-run "the second source of clk_sys changes while clk_sys runs from it"))

       (change-clocks chip))
      ((#x48 #x60 #x6C)
       (when (and (logbitp 11 old) (logbitp 11 new) is-other-source)
         (stop-run "the source of ~A changes while the clock is on"
                   (name-register chip :clocks offset)))))))

(defun read-sources (chip offset)
  (case offset
    (#x38 (ash 1 (ldb (byte 2 0) (held chip :clocks #x30))))
    (#x44 (ash 1 (ldb (byte 1 0) (held chip :clocks #x3C))))
    ((#x48 #x54 #x60 #x6C)
     (let ((control (held chip :clocks offset)))
       (dpb (ldb (byte 1 11) control) (byte 1 28) control)))))

(defun find-next-ready (chip now)
  "The next time at which the crystal or a PLL runs steadily, or NIL."
  (let* ((clock (chip-clock chip))
         (times (list (clock-crystal-ready clock)
                      (clock-system-lock clock)
                      (clock-usb-lock clock))))
    (loop for time in times
          when (and time (> time now))
            minimize time into soonest
            and collect time into waits
          finally (return (and waits soonest)))))

(defun attach-pll (chip key)
  (add-part chip
            (make-part :key key
                       :reset (lambda () (forget-lock chip key))
                       :read (lambda (offset) (read-pll chip key offset))
                       :follow-write (lambda (offset old new value)
                                       (declare (ignore value))
                                       (change-pll chip key offset old new)))))

(defun attach-clocks (chip)
  (add-part chip
            (make-part :key :xosc
                       :read (lambda (offset) (read-crystal chip offset))
                       :follow-write (lambda (offset old new value)
                                       (declare (ignore value))
                                       (change-crystal chip offset old new))
                       :pass-time (lambda (now) (find-next-ready chip now))))
  (add-part chip
            (make-part :key :clocks
                       :read (lambda (offset) (read-sources chip offset))
                       :follow-write (lambda (offset old new value)
                                       (declare (ignore value))
                                       (change-sources chip offset old new))))
  (attach-pll chip :pll-sys)
  (attach-pll chip :pll-usb))
