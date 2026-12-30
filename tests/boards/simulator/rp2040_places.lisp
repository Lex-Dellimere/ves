;;;; Where the RP2040 has the devices that it shares with the RP2350, and how it orders their bits.
;;;; The list is rp2040_registers.txt.

(defpackage :rp2040-places
  (:use :cl :words :core-state)
  (:export #:entry #:entry-name #:entry-start #:entry-target #:entry-registers
           #:find-entry #:find-register #:register-name #:register-offset #:register-mask
           #:move-to-target #:move-from-target #:find-line #:arrange-lines))

(in-package :rp2040-places)

(defstruct register
  "Offset is the place in the RP2350, and mask the bits that the RP2040 has. Moves are lists of the
lowest bit, how many follow and the lowest bit in the RP2350, or NIL when all bits stay."
  (name "" :type string)
  (offset 0 :type word)
  (mask #xFFFFFFFF :type word)
  (moves '() :type list))

(defstruct entry
  "A device of the RP2040 with the name of the one that does its work in the simulator."
  (name "" :type string)
  (start 0 :type word)
  (size 0 :type word)
  (has-aliases nil :type boolean)
  (target "" :type string)
  (keeps-rest nil :type boolean)
  (registers (make-hash-table) :type hash-table))

;;; How bits move

(defparameter *moves*
  '(("DIVIDER" (8 16 16) (0 8 8))
    ("WHOLE_DIVIDER" (8 2 16))
    ("STAGES" (0 2 2) (2 15 4) (16 1 0) (16 1 1) (16 1 19) (16 1 20) (16 1 21) (16 1 22) (16 1 23)
     (16 1 24))
    ("RESETS" (0 3 0) (3 2 4) (5 3 6) (8 2 9) (10 2 11) (12 2 14) (14 1 16) (16 2 18) (18 2 20)
     (21 1 23) (22 2 26) (24 1 28))
    ("PIN_CONTROL" (0 5 0) (8 2 12) (12 2 14) (16 2 16) (28 2 28))
    ("DMA_CONTROL" (0 5 0) (5 1 6) (6 5 8) (11 4 13) (15 6 17) (21 3 23) (24 1 26) (29 3 29)))
  "The resets of the RTC and of TBMAN are bits that nothing else has. The first core stands for the
stages that only the RP2350 has.")

(defun find-moves (name)
  (and (string/= name "-")
       (or (cdr (assoc name *moves* :test #'string=))
           (error "there is no move ~A" name))))

(defun move-bits (value moves)
  (if (null moves)
      value
      (loop with moved = 0
            for (low count place) in moves
            do (setf moved (logior moved (ash (ldb (byte count low) value) place)))
            finally (return moved))))

(defun move-bits-back (value moves)
  (if (null moves)
      value
      (loop with moved = 0
            for (low count place) in moves
            do (setf moved (logior moved (ash (ldb (byte count place) value) low)))
            finally (return moved))))

;;; The numbers of the devices that ask for DMA

(defparameter *requests*
  '((0 16 0) (16 4 24) (20 4 28) (24 8 32) (32 4 44) (36 1 48) (63 1 63))
  "The first number, how many follow, and the first number in the RP2350.")

(defun change-request (number from to)
  (loop for row in *requests*
        for (first count) = (list (nth from row) (second row))
        when (<= first number (+ first count -1))
          return (+ (nth to row) (- number first))
        finally (stop-run "DMA waits for the request ~D, which the simulator does not hold"
                          number)))

(defun is-control (entry offset)
  "Whether a register controls a channel of DMA."
  (and (string= (entry-name entry) "DMA")
       (< offset #x300)
       (member (logand offset #x3F) '(#x0C #x10 #x20 #x30))))

;;; Registers that come once for each pin or channel

(defun find-repeated (entry offset)
  (cond ((is-control entry offset)
         (make-register :name "CTRL" :offset offset :moves (find-moves "DMA_CONTROL")))
        ((and (string= (entry-name entry) "IO_BANK0") (< offset #xF0))
         (if (logbitp 2 offset)
             (make-register :name "GPIO_CTRL"
                            :offset offset
                            :mask #x3003331F
                            :moves (find-moves "PIN_CONTROL"))
             (make-register :name "GPIO_STATUS" :offset offset)))))

;;; The list

(defun split-words (line)
  (remove "" (uiop:split-string line) :test #'string=))

(defun read-hex (text)
  (parse-integer text :radix 16))

(defun begin-entry (name start size aliases target)
  (make-entry :name name
              :start (read-hex start)
              :size (read-hex size)
              :has-aliases (string= aliases "1")
              :target target))

(defun add-register (entry offset name mask target moves)
  (setf (gethash (read-hex offset) (entry-registers entry))
        (make-register :name name
                       :offset (read-hex target)
                       :mask (read-hex mask)
                       :moves (find-moves moves))))

(defun read-table (path)
  (let ((entries '()))
    (dolist (line (uiop:read-file-lines path) entries)
      (let ((words (split-words line)))
        (cond ((or (null words) (char= (char line 0) #\#)) nil)
              ((string= (first words) "P") (push (apply #'begin-entry (rest words)) entries))
              ((string= (first words) "=") (setf (entry-keeps-rest (first entries)) t))
              (t (apply #'add-register (first entries) words)))))))

(defparameter *list*
  (merge-pathnames "rp2040_registers.txt" #.(or *compile-file-truename* *load-truename*)))

(defvar *entries* nil)

(defun list-entries ()
  (or *entries*
      (setf *entries* (read-table *list*))))

;;; What an address means

(defconstant +alias-size+ #x4000)

(defun covers (entry address)
  (let ((size (if (entry-has-aliases entry) +alias-size+ (entry-size entry))))
    (<= (entry-start entry) address (+ (entry-start entry) size -1))))

(defun find-entry (address)
  "The device at an address, the offset in it, and what the address does with a value."
  (let ((entry (find-if (lambda (entry) (covers entry address)) (list-entries))))
    (when entry
      (let ((step (- address (entry-start entry))))
        (if (entry-has-aliases entry)
            (values entry (logand step #xFFF) (ldb (byte 2 12) step))
            (values entry step 0))))))

(defun find-register (entry offset)
  "The register at an offset, which has to be one that the RP2040 has."
  (or (gethash offset (entry-registers entry))
      (find-repeated entry offset)
      (and (entry-keeps-rest entry)
           (< offset (entry-size entry))
           (make-register :name (write-hex offset) :offset offset))
      (stop-run "an access to ~A + ~A, where the RP2040 has no register the simulator knows"
                (entry-name entry) (write-hex offset))))

(defun move-to-target (entry register offset value)
  "The value that the RP2350 takes for one of the RP2040."
  (when (logtest value (logxor (register-mask register) #xFFFFFFFF))
    (stop-run "~A is written to ~A of ~A, which has only the bits ~A"
              (write-hex value) (register-name register) (entry-name entry)
              (write-hex (register-mask register))))

  (let ((moved (move-bits value (register-moves register))))
    (if (is-control entry offset)
        (dpb (change-request (ldb (byte 6 15) value) 0 2) (byte 6 17) moved)
        moved)))

(defun move-from-target (entry register offset value)
  (let ((moved (move-bits-back value (register-moves register))))
    (logand (register-mask register)
            (if (is-control entry offset)
                (dpb (change-request (ldb (byte 6 17) value) 2 0) (byte 6 15) moved)
                moved))))

;;; Interrupt lines

(defparameter *lines*
  '((0 0) (1 1) (2 2) (3 3) (8 4) (14 5) (15 7) (16 8) (17 9) (18 10) (10 11) (11 12) (21 13)
    (23 14) (25 15) (30 17) (31 18) (32 19) (33 20) (34 21) (35 22) (36 23) (37 24))
  "The line of the RP2350 and the one of the RP2040.")

(defun arrange-lines (lines)
  "Bits for the lines of the RP2040 from those of the RP2350."
  (loop for (one other) in *lines*
        when (logbitp one lines)
          sum (ash 1 other)))
