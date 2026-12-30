;;;; The boot ROM of the RP2350 as far as programs call it: the function that finds the others, and
;;;; the ones that work on the flash. From the first of them until the read mode is set up again, a
;;;; read of flash by the core stops the run, as it would be a bus fault. The facts come from the
;;;; source of the ROM, release A2, and the times from the data sheet of the W25Q32RV, revision E.

(defpackage :boot-rom
  (:use :cl :words :octets :core-state :core-exceptions :core-run :chip-state :noise :watchdog)
  (:export #:+boot-memory+ #:+boot-memory-size+ #:read-rom #:read-boot-memory #:is-flash-away
           #:end-flash-work #:attach-rom))

(in-package :boot-rom)

(defconstant +boot-memory+ #x400E0000)
(defconstant +boot-memory-size+ 256)
(defconstant +finder+ #x100)
(defconstant +read-mode+ #x180)
(defconstant +arm-secure+ 4)
(defconstant +junk+ #x7E57ED00)
(defconstant +stack-use+ 192)

(defconstant +page-size+ 256)
(defconstant +sector-size+ 4096)
(defconstant +block-size+ #x10000)
(defconstant +page-seconds+ 0.002d0)
(defconstant +sector-seconds+ 0.240d0)
(defconstant +block-seconds+ 1.2d0)
(defconstant +leave-seconds+ 0.0002d0)

(defstruct rom
  "State says how far the way to the flash is taken down: :reading, :connected, :serial or :flushed.
Changed lists the ranges of flash that were written since, and code keeps what the core knew."
  (state :reading :type keyword)
  (steps 0 :type fixnum)
  (changed '() :type list)
  (code nil))

(defun is-flash-away (chip)
  (not (eq (rom-state (chip-rom chip)) :reading)))

(defun advance-state (rom wanted next what)
  (unless (eq (rom-state rom) wanted)
    (stop-run "~A while the flash is ~(~A~)" what (rom-state rom)))

  (setf (rom-state rom) next))

(defun pass-seconds (chip seconds)
  (pass-cycles (chip-core chip)
               (truncate (* seconds (clock-system-hertz (chip-clock chip))))))

;;; The way to the flash

(defun connect-flash (chip rom)
  (let ((core (chip-core chip)))
    (advance-state rom :reading :connected "the flash is connected")
    (setf (rom-code rom) (core-code core))
    (setf (core-code core) (copy-instructions-below (core-code core) +flash+))
    nil))

(defun leave-reading (chip rom)
  (advance-state rom :connected :serial "the read mode ends")
  (pass-seconds chip +leave-seconds+)
  nil)

(defun flush-cache (chip rom)
  (declare (ignore chip))
  (advance-state rom :serial :flushed "the cache is flushed")
  nil)

(defun set-read-mode (chip rom)
  "The core knows its code again, but for the ranges that were written."
  (advance-state rom :flushed :reading "the read mode is set up")

  (let ((code (rom-code rom)))
    (loop for (start . end) in (rom-changed rom)
          do (forget-code code (+ +flash+ start) (+ +flash+ end)))

    (setf (core-code (chip-core chip)) code))

  (setf (rom-changed rom) '())
  nil)

(defun end-flash-work (chip)
  "The program itself has set up the read mode."
  (set-read-mode chip (chip-rom chip)))

;;; Writes and erases

(defun mix-octets (noise old new)
  "Any mix of the old and the new bits, as a write leaves it that the power has cut."
  (let ((way (next-below noise 4))
        (mixed (make-octets (length new))))
    (dotimes (index (length new) mixed)
      (let* ((number (next-number noise))
             (one (ldb (byte 8 0) number))
             (two (ldb (byte 8 8) number))
             (mask (ecase way
                     (0 0)
                     (1 #xFF)
                     (2 one)
                     (3 (logand one two)))))
        (setf (aref mixed index)
              (logior (logandc2 (aref old index) mask)
                      (logand (aref new index) mask)))))))

(defun cut-power (chip rom place new)
  (let* ((flash (memory-flash (chip-memory chip)))
         (world (chip-world chip))
         (step (rom-steps rom))
         (old (subseq flash place (+ place (length new)))))
    (replace flash (mix-octets (start-noise step) old new) :start1 place)
    (note-event chip "the power fails in step ~D" step)
    (setf (world-cuts world)
          (loop for cut in (world-cuts world)
                when (> cut step)
                  collect (- cut step)))
    (stop-run +power-cut+)))

(defun write-step (chip rom place new seconds)
  "One write or erase of the flash, in which the power may fail."
  (incf (rom-steps rom))

  (when (member (rom-steps rom) (world-cuts (chip-world chip)))
    (cut-power chip rom place new))

  (replace (memory-flash (chip-memory chip)) new :start1 place)
  (pass-seconds chip seconds))

(defun check-serial (rom what)
  (advance-state rom :serial :serial what))

(defun is-range (place count size)
  "Whether a range of flash holds whole units of a size and lies inside."
  (and (zerop (mod place size))
       (zerop (mod count size))
       (plusp count)
       (<= (+ place count) +flash-size+)))

(defun join-page (flash place ram start)
  "A write can only make bits 0."
  (let ((page (make-octets +page-size+)))
    (dotimes (index +page-size+ page)
      (setf (aref page index)
            (logand (aref flash (+ place index)) (aref ram (+ start index)))))))

(defun write-pages (chip rom place data count)
  (check-serial rom "a page is written")

  (unless (is-range place count +page-size+)
    (stop-run "the ROM is asked to write ~D bytes at ~A" count (write-hex place)))

  (unless (<= +ram+ data (- (+ +ram+ +ram-size+) count))
    (stop-run "the page comes from ~A, which is not in RAM" (write-hex data)))

  (push (cons place (+ place count)) (rom-changed rom))

  (let ((memory (chip-memory chip)))
    (loop for step from 0 below count by +page-size+
          for at = (+ place step)
          do (write-step chip rom at
                         (join-page (memory-flash memory) at
                                    (memory-ram memory) (+ (- data +ram+) step))
                         +page-seconds+)))

  (let ((listener (listeners-page (chip-listeners chip))))
    (when listener
      (funcall listener data count)))

  nil)

(defun check-erase (chip place count block command)
  (unless (is-range place count +sector-size+)
    (stop-run "the ROM is asked to erase ~D bytes at ~A" count (write-hex place)))

  (unless (member (list block command) '((#x10000 #xD8) (4096 #x20)) :test #'equal)
    (stop-run "the ROM is asked for the erase command ~A and ~D bytes" (write-hex command) block))

  (when (< place (memory-image-end (chip-memory chip)))
    (stop-run "the program erases its own code at ~A" (write-hex place))))

(defun erase-range (chip rom place count block command)
  "Erases whole blocks where the range holds them, and sectors elsewhere."
  (check-serial rom "a sector is erased")
  (check-erase chip place count block command)

  (loop with end = (+ place count)
          initially (push (cons place end) (rom-changed rom))
        for at = place then (+ at size)
        while (< at end)
        for size = (if (and (zerop (mod at block)) (>= (- end at) block)) block +sector-size+)
        do (write-step chip rom at
                       (make-octets size #xFF)
                       (if (> size +sector-size+) +block-seconds+ +sector-seconds+)))

  nil)

;;; Calls

(defparameter *functions* '(("IF" . #x200) ("EX" . #x240) ("RE" . #x280) ("RP" . #x2C0)
                            ("FC" . #x300) ("CX" . #x340)))

(defun find-function (code flags)
  "The address of the function that two letters name, or 0."
  (let* ((letters (coerce (list (code-char (ldb (byte 8 0) code))
                                (code-char (ldb (byte 8 8) code)))
                          'string))
         (address (cdr (assoc letters *functions* :test #'string=))))
    (unless (= flags +arm-secure+)
      (stop-run "the ROM is asked for ~A with the flags ~A" letters (write-hex flags)))

    (if address
        (logior address 1)
        0)))

(defun check-call (core)
  (let ((stack (register core 13)))
    (unless (= (ldb (byte 2 14) (float-unit-access (core-float-unit core))) 3)
      (stop-run "the ROM needs coprocessor 7, and the program has switched it off"))

    (when (or (logtest stack 3)
              (not (<= (+ +ram+ 512) stack (+ +ram+ +ram-size+))))
      (stop-run "the ROM is called with the stack at ~A" (write-hex stack)))))

(defun spoil-registers (core)
  "Leaves nothing in the registers and the flags that a function may change."
  (loop for number in '(1 2 3 12 14)
        for step from 1
        do (setf (register core number) (+ +junk+ step)))

  (update-sums core #x80000000 1 1)
  (setf (flags-zero (core-flags core)) 1))

(defun call-function (chip act)
  "Runs a function of the ROM. It uses the stack, and returns to the program."
  (let* ((core (chip-core chip))
         (stack (- (register core 13) +ram+))
         (return-address (register core 14)))
    (check-call core)
    (fill (memory-ram (chip-memory chip)) #xA5 :start (- stack +stack-use+) :end stack)

    (let ((result (funcall act core)))
      (spoil-registers core)
      (setf (register core 0) (or result +junk+))
      (branch-to core return-address))))

(defun put-function (chip address act)
  "The core finds the function in place of code when it comes to its address."
  (keep-instruction (core-code (chip-core chip))
                    address
                    (lambda (core)
                      (declare (ignore core))
                      (call-function chip act))
                    0))

(defun put-functions (chip rom)
  (flet ((put-plain (address act)
           (put-function chip address (lambda (core)
                                        (declare (ignore core))
                                        (funcall act chip rom)))))
    (put-plain +read-mode+ #'set-read-mode)
    (put-plain #x200 #'connect-flash)
    (put-plain #x240 #'leave-reading)
    (put-plain #x300 #'flush-cache)
    (put-plain #x340 #'set-read-mode))

  (put-function chip +finder+ (lambda (core)
                                (find-function (register core 0) (register core 1))))
  (put-function chip #x280 (lambda (core)
                             (erase-range chip rom (register core 0) (register core 1)
                                          (register core 2) (register core 3))))
  (put-function chip #x2C0 (lambda (core)
                             (write-pages chip rom (register core 0) (register core 1)
                                          (register core 2)))))

;;; Memory

(defun read-rom (address size)
  (cond ((and (= address #x14) (= size 4)) (ash (logior +finder+ 1) 16))
        ((and (= address #x16) (= size 2)) (logior +finder+ 1))
        (t (stop-run "a read of the ROM at ~A" (write-hex address)))))

(defun make-boot-memory ()
  "The function that sets up the read mode, as the ROM leaves it in its own memory. Here it jumps
back into the ROM: ldr r3, =READ_MODE and bx r3."
  (let ((data (make-octets +boot-memory-size+)))
    (write-little data 0 4 #x47184B00)
    (write-little data 4 4 (logior +read-mode+ 1))
    data))

(defparameter *boot-memory* (make-boot-memory))

(defun read-boot-memory (address size)
  (read-little *boot-memory* (- address +boot-memory+) size))

(defun attach-rom (chip)
  (let ((rom (make-rom)))
    (setf (chip-rom chip) rom)
    (put-functions chip rom)))
