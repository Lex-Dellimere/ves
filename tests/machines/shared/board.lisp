;;;; An example on a simulated Pico 2, which runs a short step at a time while a model of its
;;;; machine moves.

(defpackage :machine-board
  (:use :cl :ves-base)
  (:shadowing-import-from :pico2 #:start-program)
  (:import-from :pico2 #:make-pico2 #:run-to #:start-again #:find-host)
  (:import-from :watchdog #:+watchdog-reset+)
  (:import-from :uf2-image #:load-uf2)
  (:import-from :pulses #:find-pulses #:pulse-pin #:pulse-hertz #:pulse-share)
  (:import-from :chip-state #:chip-core #:chip-pins #:chip-world #:chip-memory #:chip-usb
                #:chip-history #:history-pin-changes #:memory-flash #:pins-changes #:read-seconds
                #:world-spi-device #:world-i2c-targets #:world-volts #:world-other-ends
                #:make-other-end)
  (:import-from :chip-pins #:find-driven-level #:drive-pin)
  (:import-from :core-state #:core-progress #:progress-executed)
  (:import-from :serial-port #:give-octets)
  (:import-from :usb-host #:host-received #:type-later)
  (:import-from :sensors #:make-target #:target-registers)
  (:export #:build-example #:make-board #:join-spi-device #:join-i2c-device #:cut-i2c-device
           #:make-target #:target-registers #:join-serial #:send-octets
           #:type-on-cable #:read-cable #:read-pin-changes #:read-flash #:start-board
           #:restart-board #:run-step #:set-level #:set-volts #:run-steps #:run-machine
           #:find-high-share #:find-high-time #:is-high #:read-seconds))

(in-package :machine-board)

(defconstant +patience+ 900 "The seconds that a build may take on a busy computer.")
(defconstant +select-pin+ 17 "Low while the program speaks to the device on SPI0.")

(defun build-example (name folder)
  "Builds an example such as flight/drone in the folder, and gives its program."
  (copy-folder (project-path "examples" name) folder :except '("build"))

  (let ((outcome (run-program (list (find-compiler) "build" folder) :seconds +patience+)))
    (unless (has-succeeded outcome)
      (error "~A does not build: ~A" name (outcome-errors outcome)))

    (join-path folder "build/program")))

(defun make-board (program)
  "A chip with the program in its flash, which has not started yet."
  (let ((chip (make-pico2)))
    (load-uf2 chip (format nil "~A.uf2" program))
    chip))

;;; What hangs on the pins

(defun join-spi-device (chip begin trade &key (select +select-pin+))
  "Each fall of the select pin calls begin. Each byte calls trade, which gives the answer. Several
devices may share the bus, each with a select pin of its own."
  (let ((seen 0)
        (others (world-spi-device (chip-world chip))))
    (setf (world-spi-device (chip-world chip))
          (lambda (chip octet)
            (let ((changes (svref (pins-changes (chip-pins chip)) select)))
              (cond
                ((not (eql (find-driven-level chip select) 0))
                 (if others (funcall others chip octet) #xFF))
                (t
                 (unless (= changes seen)
                   (setf seen changes)
                   (funcall begin))

                 (funcall trade octet))))))))

(defun join-i2c-device (chip address target)
  "target has 256 registers, such as one of make-target."
  (setf (getf (world-i2c-targets (chip-world chip)) address) target))

(defun cut-i2c-device (chip address)
  (remf (world-i2c-targets (chip-world chip)) address))

(defun join-serial (chip port speed)
  "port is such as :uart1, and speed is in bits a second."
  (setf (getf (world-other-ends (chip-world chip)) port)
        (list (make-other-end :speed speed))))

(defun send-octets (chip port octets)
  (give-octets chip port octets (read-seconds chip)))

(defun set-level (chip pin level)
  "level is 0 or 1, or nil for a pin that nothing drives."
  (drive-pin chip pin level))

(defun set-volts (chip volts)
  "The voltages at the channels of the converter, the first one at pin 26."
  (setf (world-volts (chip-world chip)) volts))

(defun find-pulse (chip pin)
  (find pin (find-pulses chip) :key #'pulse-pin))

(defun find-high-share (chip pin)
  "The part of the time in which a pin with pulses is high, from 0 to 1."
  (let ((pulse (find-pulse chip pin)))
    (if pulse (pulse-share pulse) 0d0)))

(defun find-high-time (chip pin)
  "How long each pulse lasts, in seconds."
  (let ((pulse (find-pulse chip pin)))
    (if pulse (/ (pulse-share pulse) (pulse-hertz pulse)) 0d0)))

(defun is-high (chip pin)
  (eql (find-driven-level chip pin) 1))

;;; What a person reads

(defun type-on-cable (chip seconds text)
  "Makes the computer on the USB cable send a text at a time."
  (type-later (find-host chip) seconds (map 'octets:octets #'char-code text)))

(defun read-cable (chip)
  "All that the computer has read."
  (map 'string #'code-char (host-received (find-host chip))))

(defun read-pin-changes (chip from)
  "Lists of a time in seconds, a pin and its new level, without the first ones, so many as from."
  (let ((changes (history-pin-changes (chip-history chip))))
    (loop for index from from below (length changes)
          collect (aref changes index))))

(defun read-flash (chip offset count)
  "Bytes of the flash, from a place behind its start."
  (subseq (memory-flash (chip-memory chip)) offset (+ offset count)))

;;; Time

(defun count-instructions (chip)
  (progress-executed (core-progress (chip-core chip))))

(defun start-board (chip)
  (start-program chip))

(defun restart-board (chip)
  "Gives the chip as it goes on after its watchdog has reset it."
  (start-again chip +watchdog-reset+))

(defun run-step (chip end)
  "Runs the chip on to a time in seconds, and gives how many instructions that took."
  (let* ((count (count-instructions chip))
         (reason (run-to chip end)))
    (when reason
      (error "the board stopped before ~,3F s: ~A" end reason))

    (- (count-instructions chip) count)))

(defun run-steps (chip steps seconds before after)
  "Calls before with the number of each step, runs the chip through its seconds, and calls after
with the number and how many instructions it took."
  (start-board chip)

  (dotimes (now steps)
    (funcall before now)
    (funcall after now (run-step chip (* (1+ now) seconds)))))

(defun run-machine (chip milliseconds before after)
  (run-steps chip milliseconds 1d-3 before after))
