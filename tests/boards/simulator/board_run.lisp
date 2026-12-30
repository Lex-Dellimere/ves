;;;; Runs a program on the simulated Pico 2 and prints what a person would see.

(defpackage :board-run
  (:use :cl :words :octets :core-state :core-run :elf-image :chip-state :serial-port :pulses
        :pulse-feed :usb-host :uf2-image :pico2 :rp2040 :options :partner-options :sd-card
        :turning-sensor)
  (:import-from :dht22 #:connect-dht22)
  (:import-from :rp2040-bus #:make-bus-side)
  (:export #:run-board #:run-pico #:run-through #:load-program #:compare-writes))

(in-package :board-run)

(defparameter *usage*
  "run_pico2.lisp PROGRAM [--milliseconds N] [--stepping A2|A4] [--writes FILE] [--input FILE]
                    [--pins]

PROGRAM is build/program of a project, and PROGRAM.uf2 lies beside it. Files in options lie in the
folder of the project. The run ends at the time given, 2000 ms when none is given, or when the
program stops. The first line that is no output of the program says why.

  --ring HERTZ          the speed of the ring oscillator
  --no-quad             the flash of a Pico 1 has the bit off that lets it send on 4 lines
  --revision N          the version that a Pico 1 tells: 1 for B0 and B1, and 2 for B2
  --busy-bus            another device at the hub of a Pico 1 leaves no rest on the bus
  --old-hub             the hub of a Pico 1 hangs its controller at the end of a frame
  --late-faults N       the fault of a store comes N instructions later
  --most-held N@MS      the program may hold interrupts for so many instructions, from this time on
  --after-watchdog      starts as after a reset by the watchdog
  --resets N            goes on after so many resets, and ends at the next one
  --run-pin MS          pulls the RUN pin low for a moment at this time
  --cut N               the power fails in the write or erase with this number
  --motion-sensor       an MPU-6050 is on both I2C buses
  --card IMAGE          an SD card with the blocks of this file is on SPI0, selected by pin 17
  --card-cut N          the power fails before the SD card keeps the write with this number
  --drive PIN=LEVEL@MS  sets a pin from outside at a time
  --train PIN,HERTZ,COUNT@MS
                        so many pulses come to a pin at this rate, from this time on
  --cut-device DATA,CLOCK,BITS@MS
                        a device on two pins was cut off with these bits still to send
  --dht22 PIN           a DHT22 for moisture and warmth is on this pin
  --line-chip DATA,CLOCK
                        the line chip of a network answers over MDIO on two pins
  --pulses              prints the lengths of pulses, and those that DMA sent, in ns
  --baud N              the speed of the other end of UART0
  --form 8N1            how the other end of UART0 sends and reads a byte
  --break MS            the line to UART0 is cut for a moment at this time
  --wrong-parity MS     a byte with the wrong parity comes to UART0 at this time
  --may-lose            goes on when a byte comes to a full buffer of UART0
  --open MS             when a program on the host opens the port
  --close MS            when it closes the port
  --close-speed N       the speed that it sets before it closes the port
  --type FILE           bytes that the host sends over USB
  --type-at MS          when it sends them
  --host                prints what the host did
  --list-writes         prints every write to a device")

(defun read-milliseconds (text)
  "Seconds, from a number of milliseconds."
  (/ (read-number text) 1000))

(defun read-form (name)
  (or (find-form name)
      (stop-run "there is no form ~A" name)))

(defun read-wish (text)
  "A time, a pin and its level, from PIN=LEVEL@MS."
  (let ((middle (position #\= text))
        (end (position #\@ text)))
    (unless (and middle end (< middle end))
      (stop-run "~A is no PIN=LEVEL@MS" text))

    (list (read-milliseconds (subseq text (1+ end)))
          (read-integer (subseq text 0 middle))
          (read-integer (subseq text (1+ middle) end)))))

(defun read-most-held (text)
  "A time and a number of instructions, from N@MS."
  (let ((end (or (position #\@ text) (stop-run "~A is no N@MS" text))))
    (list (read-milliseconds (subseq text (1+ end)))
          (read-integer (subseq text 0 end)))))

(defun read-train (text)
  "The changes of a pin for PIN,HERTZ,COUNT@MS. The pin goes low in front of the first pulse, and
each one is high for half of its time."
  (let* ((end (or (position #\@ text) (stop-run "~A is no PIN,HERTZ,COUNT@MS" text)))
         (numbers (mapcar #'read-integer (uiop:split-string (subseq text 0 end) :separator ",")))
         (start (read-milliseconds (subseq text (1+ end)))))
    (unless (= (length numbers) 3)
      (stop-run "~A is no PIN,HERTZ,COUNT@MS" text))

    (destructuring-bind (pin hertz count) numbers
      (loop for index from -1 below (* 2 count)
            collect (list (+ start (/ index 2d0 hertz)) pin (if (evenp index) 1 0))))))

(defun read-cut-device-on-pins (text)
  (read-cut-device text #'read-integer))

(defun read-dht22 (text)
  (connect-dht22 (read-integer text)))

(defun read-line-chip-on-pins (text)
  (read-line-chip text #'read-integer))

(defparameter *options*
  `(("--milliseconds" . read-milliseconds)
    ("--stepping" . identity)
    ("--ring" . read-number)
    ("--pico" . nil)
    ("--no-quad" . nil)
    ("--revision" . read-integer)
    ("--busy-bus" . nil)
    ("--old-hub" . nil)
    ("--motion-sensor" . nil)
    ("--writes" . identity)
    ("--input" . identity)
    ("--break" . read-milliseconds)
    ("--baud" . read-integer)
    ("--form" . read-form)
    ("--wrong-parity" . read-milliseconds)
    ("--may-lose" . nil)
    ("--open" . read-milliseconds)
    ("--close" . read-milliseconds)
    ("--close-speed" . read-integer)
    ("--type" . identity)
    ("--type-at" . read-milliseconds)
    ("--drive" . read-wish)
    ("--train" . read-train)
    ("--cut-device" . read-cut-device-on-pins)
    ("--dht22" . read-dht22)
    ("--line-chip" . read-line-chip-on-pins)
    ("--pulses" . nil)
    ("--host" . nil)
    ("--pins" . nil)
    ("--list-writes" . nil)
    ("--late-faults" . read-integer)
    ("--most-held" . read-most-held)
    ("--after-watchdog" . nil)
    ("--resets" . read-integer)
    ("--run-pin" . read-milliseconds)
    ("--cut" . read-integer)
    ("--card" . uiop:parse-native-namestring)
    ("--card-cut" . read-integer)))

;;; The program

(defun compare-files (chip image)
  "The UF2 file and the ELF file must hold the same bytes for flash."
  (dolist (segment (image-segments image))
    (let ((data (segment-data segment))
          (place (- (segment-load segment) +flash+)))
      (when (and (plusp (length data))
                 (mismatch data (memory-flash (chip-memory chip))
                           :start2 place
                           :end2 (+ place (length data))))
        (stop-run "the UF2 file differs from the ELF file at ~A"
                  (write-hex (segment-load segment)))))))

(defun load-program (chip program image)
  (load-uf2 chip (concatenate 'string program ".uf2"))
  (compare-files chip image)
  (start-program chip))

(defun run-through (chip resets)
  "Runs until something stops the chip, and goes on after so many resets. Gives the chip at the end,
and why it stopped."
  (loop
    (let ((reason (handler-case (run-core (chip-core chip) +never+)
                    (run-stopped (stop)
                      (stop-reason stop)))))
      (when (or (zerop resets) (not (is-reset reason)))
        (return (values chip reason)))

      (decf resets)
      (note-event chip "~A ms: ~A" (write-fixed (* (read-seconds chip) 1000) 0) reason)
      (setf chip (start-again chip reason)))))

;;; What the options ask for

(defun find-project-file (program name)
  "A file named in an option lies in the folder of the project, two above the program."
  (merge-pathnames name (uiop:pathname-parent-directory-pathname
                         (uiop:pathname-directory-pathname (truename program)))))

(defun prepare-world (world options)
  (when (find-option options "--motion-sensor")
    (setf (world-i2c-targets world) (list +address+ (make-turning-target))))

  (setf (world-end world) (find-option options "--milliseconds" 2d0))
  (setf (world-late-faults world) (find-option options "--late-faults" 0))
  (setf (world-most-held world) (find-option options "--most-held"))
  (setf (world-cuts world) (find-options options "--cut"))
  (setf (world-run-times world) (sort (find-options options "--run-pin") #'<))
  (setf (world-wishes world)
        (stable-sort (append (find-options options "--drive")
                             (reduce #'append (find-options options "--train")))
                     #'< :key #'first))
  (setf (world-partners world)
        (loop for name in '("--cut-device" "--dht22" "--line-chip")
              append (find-options options name)))
  (setf (getf (world-other-ends world) :uart0)
        (list (make-other-end :speed (find-option options "--baud" 115200)
                              :form (find-option options "--form" +usual-form+)))))

(defun give-inputs (chip program options)
  (let ((serial (find-serial chip :uart0))
        (input (find-option options "--input")))
    (setf (serial-may-lose serial) (find-option options "--may-lose"))

    (dolist (seconds (find-options options "--wrong-parity"))
      (give-octets chip :uart0 (vector (char-code #\A)) seconds +parity+))

    (when input
      (give-octets chip :uart0 (read-octets (find-project-file program input)) 0.02d0))

    (dolist (seconds (find-options options "--break"))
      (give-octets chip :uart0 (vector 0) seconds (logior +framing+ +break+)))))

(defun plan-host (chip program options)
  (let ((plan (host-plan (find-host chip)))
        (typed (find-option options "--type")))
    (setf (plan-open-at plan) (find-option options "--open" 0d0))
    (setf (plan-close-at plan) (find-option options "--close"))
    (setf (plan-close-speed plan) (find-option options "--close-speed" 115200))
    (setf (plan-send-at plan) (find-option options "--type-at" 0d0))

    (when typed
      (setf (plan-to-send plan) (read-octets (find-project-file program typed))))))

(defun prepare-run (chip program image options)
  (prepare-world (chip-world chip) options)
  (load-program chip program image)

  (when (find-option options "--after-watchdog")
    (setf (held chip :watchdog 8) 1))

  (give-inputs chip program options)
  (plan-host chip program options))

(defun run-with-options (chip program image options)
  "Gives the chip at the end, and why it stopped."
  (handler-case (progn
                  (prepare-run chip program image options)
                  (run-through chip (find-option options "--resets" 0)))
    (run-stopped (stop)
      (values chip (stop-reason stop)))))

(defun run-with-card (chip program image options)
  (let* ((path (find-option options "--card"))
         (card (and path (open-card path (find-option options "--card-cut")))))
    (setf (world-card (chip-world chip)) card)

    (unwind-protect (run-with-options chip program image options)
      (when card
        (close-card card)))))

;;; What a person sees

(defun is-plain-end (reason)
  (or (string= reason "the time is over")
      (is-reset reason)))

(defun describe-end (chip image reason)
  (if (is-plain-end reason)
      reason
      (format nil "~A, at ~A" reason (name-address image (register (chip-core chip) 15)))))

(defun print-pin-changes (chip stream)
  (loop for (seconds pin level) across (history-pin-changes (chip-history chip))
        do (format stream "pin ~D ~:[low~;high~] at ~A ms~%"
                   pin (= level 1) (write-fixed (* seconds 1000) 0))))

(defun print-host-log (chip stream)
  (loop for (seconds . text) across (host-log (find-host chip))
        do (format stream "~A ms: ~A~%" (write-fixed (* seconds 1000) 0) text)))

(defun write-word (number)
  (format nil "0x~(~8,'0x~)" number))

(defun print-writes (chip stream)
  (loop for (address . value) across (history-writes (chip-history chip))
        do (format stream "write ~A ~A~%" (write-word address) (write-word value))))

(defun list-pulse-lines (chip options)
  (if (find-option options "--pulses")
      (append (mapcar #'describe-length (find-pulses chip)) (describe-sent-lengths chip))
      (mapcar #'describe-pulse (find-pulses chip))))

(defun print-output (chip options stream)
  (write-string (decode-text (host-received (find-host chip))) stream)
  (write-string (decode-text (getf (history-sent (chip-history chip)) :uart0)) stream)

  (when (find-option options "--host")
    (print-host-log chip stream))

  (dolist (line (list-pulse-lines chip options))
    (write-line line stream))

  (when (find-option options "--pins")
    (print-pin-changes chip stream))

  (loop for (nil . text) across (history-notes (chip-history chip))
        do (write-line text stream)))

;;; The writes to devices, against a list

(defun read-wanted-writes (path)
  "A line is: write ADDRESS VALUE, and any words. Gives (address value meaning) for each."
  (loop for line in (uiop:read-file-lines path)
        for (kind address value . words) = (remove "" (uiop:split-string line) :test #'string=)
        when (equal kind "write")
          collect (list (parse-integer (string-left-trim "0x" address) :radix 16)
                        (parse-integer value :start 2 :radix 16)
                        (format nil "~{~A~^ ~}" words))))

(defun compare-writes (chip path)
  (let ((writes (history-writes (chip-history chip)))
        (wanted (read-wanted-writes path)))
    (loop for (address value meaning) in wanted
          for index from 0
          for number from 1
          for listed = (format nil "~A ~A ~A" (write-word address) (write-word value) meaning)
          do (when (>= index (length writes))
               (return (format nil "the write ~D is missing: ~A" number listed)))

             (let ((found (aref writes index)))
               (unless (equal found (cons address value))
                 (return (format nil "write ~D is ~A ~A in place of ~A"
                                 number (write-word (car found)) (write-word (cdr found)) listed))))
          finally (return (format nil "~D writes to devices are as listed" (length wanted))))))

(defun print-comparison (chip options stream)
  (when (find-option options "--list-writes")
    (print-writes chip stream))

  (let ((list (find-option options "--writes")))
    (when list
      (write-line (compare-writes chip (uiop:parse-native-namestring list)) stream))))

(defun make-board (options)
  (let ((ring-hertz (find-option options "--ring")))
    (if (find-option options "--pico")
        (make-pico :ring-hertz ring-hertz
                   :has-no-quad (find-option options "--no-quad")
                   :bus-side (make-bus-side
                              :revision (find-option options "--revision" 2)
                              :is-busy (find-option options "--busy-bus")
                              :has-old-hub (find-option options "--old-hub")))
        (make-pico2 :stepping (find-option options "--stepping" "A2") :ring-hertz ring-hertz))))

(defun run-pico (words stream)
  "The same for a Raspberry Pi Pico of the first kind."
  (run-board (cons "--pico" words) stream))

(defun run-board (words stream)
  "Does what the words behind the command ask for, and gives the exit code."
  (multiple-value-bind (options others) (read-options words *options*)
    (unless (= (length others) 1)
      (error 'usage-error :text *usage*))

    (let* ((program (first others))
           (image (load-image program))
           (chip (make-board options)))
      (multiple-value-bind (chip reason) (run-with-card chip program image options)
        (print-output chip options stream)
        (write-line (describe-end chip image reason) stream)
        (print-comparison chip options stream)))

    0))
