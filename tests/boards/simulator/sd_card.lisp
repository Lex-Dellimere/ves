;;;; An SD card on SPI in a file, which stops the run when a program breaks a rule of cards.

(defpackage :sd-card
  (:use :cl :words :octets :core-state)
  (:export #:card #:open-card #:close-card #:trade-with-card))

(in-package :sd-card)

(defconstant +block-size+ 512)
(defconstant +tries-to-open+ 5)
(defconstant +busy-octets+ 40)
(defconstant +clocks-to-wake+ 74)
(defconstant +block-mark+ #xFE)

(defconstant +idle+ #x01)
(defconstant +unknown+ #x04)
(defconstant +wrong-sum+ #x08)
(defconstant +wrong-address+ #x40)

(defstruct store
  "The blocks of the card. The power fails before the write with the number in cut-at."
  (stream nil :type stream)
  (block-count 0 :type word)
  (write-count 0 :type fixnum)
  (cut-at nil :type (or null fixnum)))

(defstruct mode
  "What the commands have set. Tries counts the requests to open the card."
  (is-awake nil :type boolean)
  (is-idle t :type boolean)
  (is-announced nil :type boolean)
  (checks-sums nil :type boolean)
  (tries 0 :type fixnum))

(defstruct card
  "A card that counts blocks. Answers wait to go out, and heard are the bytes of a command so far.
Taken are those of a block that comes in for the block with the number in target."
  (store nil :type store)
  (mode (make-mode) :type mode)
  (clocks 0 :type fixnum)
  (answers '() :type list)
  (busy 0 :type fixnum)
  (heard (make-output) :type output)
  (taken nil :type (or null output))
  (target 0 :type word))

(defun open-card (path cut-at)
  (let ((stream (open path
                      :direction :io
                      :if-exists :overwrite
                      :if-does-not-exist :error
                      :element-type '(unsigned-byte 8))))
    (make-card :store (make-store :stream stream
                                  :block-count (floor (file-length stream) +block-size+)
                                  :cut-at cut-at))))

(defun close-card (card)
  (close (store-stream (card-store card))))

;;; Blocks

(defun read-block (store number)
  (let ((content (make-octets +block-size+)))
    (file-position (store-stream store) (* number +block-size+))
    (read-sequence content (store-stream store))

    content))

(defun write-block (store number content)
  (incf (store-write-count store))

  (when (eql (store-write-count store) (store-cut-at store))
    (stop-run "the power fails at write ~D of the SD card" (store-write-count store)))

  (file-position (store-stream store) (* number +block-size+))
  (write-sequence content (store-stream store) :end +block-size+)
  (finish-output (store-stream store)))

;;; Sums

(defun divide-octets (content width polynomial)
  "The sum with 7 or 16 bits that stands behind a command or a block."
  (let ((rest 0))
    (loop for octet across content
          do (loop for place from 7 downto 0
                   for is-over = (not (eq (logbitp (1- width) rest) (logbitp place octet)))
                   do (setf rest (ldb (byte width 0)
                                      (logxor (ash rest 1) (if is-over polynomial 0))))))

    rest))

(defun sum-command (command)
  (logior (ash (divide-octets (subseq command 0 5) 7 #x09) 1) 1))

(defun sum-block (content)
  (divide-octets content 16 #x1021))

(defun frame-block (content)
  "A block with its mark and its sum, as a card sends it after a while."
  (let ((sum (sum-block content)))
    (append (list #xFF #xFF +block-mark+)
            (coerce content 'list)
            (list (ldb (byte 8 8) sum) (ldb (byte 8 0) sum)))))

;;; Commands

(defun find-idle-bit (mode)
  (if (mode-is-idle mode) +idle+ 0))

(defun fall-asleep (mode)
  "Command 0 puts the card into its first state."
  (setf (mode-is-awake mode) t)
  (setf (mode-is-idle mode) t)
  (setf (mode-checks-sums mode) nil)
  (setf (mode-tries mode) 0)

  (list +idle+))

(defun try-to-open (mode argument)
  "The card opens after some tries, and only for a host that knows cards of more than 2 GB."
  (incf (mode-tries mode))
  (setf (mode-is-idle mode)
        (or (< (mode-tries mode) +tries-to-open+)
            (not (logbitp 30 argument))))

  (list (find-idle-bit mode)))

(defun describe-size (store)
  "The register CSD, which tells the size in steps of 512 KiB."
  (let ((content (make-octets 16))
        (size (1- (floor (store-block-count store) 1024))))
    (setf (aref content 0) #x40)

    (loop for index from 7 to 9
          for place in '(16 8 0)
          do (setf (aref content index) (ldb (byte 8 place) size)))

    content))

(defun await-block (card number)
  (setf (card-target card) number)
  (setf (card-taken card) (make-output))

  (list 0))

(defun reply-with-block (card order number)
  (let ((store (card-store card)))
    (cond ((>= number (store-block-count store)) (list +wrong-address+))
          ((= order 17) (cons 0 (frame-block (read-block store number))))
          (t (await-block card number)))))

(defun reply-open (card order argument)
  "Replies to the commands that a card knows once it has started."
  (case order
    (9 (cons 0 (frame-block (describe-size (card-store card)))))
    (13 (list 0 0))
    ((17 24) (reply-with-block card order argument))
    (t (list +unknown+))))

(defun reply (card order argument was-announced)
  (let* ((mode (card-mode card))
         (idle (find-idle-bit mode)))
    (case order
      (0 (fall-asleep mode))
      (8 (list idle 0 0 (ldb (byte 4 8) argument) (ldb (byte 8 0) argument)))
      (55 (list idle))
      (58 (list idle #xC0 #xFF #x80 #x00))
      (59
       (setf (mode-checks-sums mode) (logbitp 0 argument))
       (list idle))
      (t
       (cond ((and (= order 41) was-announced) (try-to-open mode argument))
             ((mode-is-idle mode) (list (logior +unknown+ +idle+)))
             (t (reply-open card order argument)))))))

(defun check-first-command (card order)
  (unless (or (mode-is-awake (card-mode card))
              (and (= order 0) (>= (card-clocks card) +clocks-to-wake+)))
    (stop-run "the SD card hears command ~D after ~D clocks" order (card-clocks card))))

(defun read-argument (command)
  (loop with argument = 0
        for index from 1 to 4
        do (setf argument (logior (ash argument 8) (aref command index)))
        finally (return argument)))

(defun is-refused (mode order command)
  "Whether the sum is wrong and counts. Commands 0 and 8 always need a right one."
  (and (or (mode-checks-sums mode) (member order '(0 8)))
       (/= (sum-command command) (aref command 5))))

(defun obey-command (card command)
  (let ((mode (card-mode card))
        (order (ldb (byte 6 0) (aref command 0))))
    (check-first-command card order)

    (if (is-refused mode order command)
        (setf (card-answers card) (list #xFF (logior +wrong-sum+ (find-idle-bit mode))))
        (let ((was-announced (mode-is-announced mode)))
          (setf (mode-is-announced mode) (= order 55))
          (setf (card-answers card)
                (cons #xFF (reply card order (read-argument command) was-announced)))))))

;;; Bytes on the wire

(defun hear-command (card octet)
  (let ((heard (card-heard card)))
    (when (or (plusp (length heard))
              (= (ldb (byte 2 6) octet) 1))
      (append-octet heard octet))

    (when (= (length heard) 6)
      (setf (card-heard card) (make-output))
      (obey-command card heard))))

(defun end-block (card taken)
  "Keeps the block behind its mark when the sum at its end is right."
  (let ((content (subseq taken 1)))
    (setf (card-taken card) nil)

    (cond ((plusp (sum-block content)) (setf (card-answers card) (list #xEB)))
          (t
           (setf (card-answers card) (list #xE5))
           (setf (card-busy card) +busy-octets+)
           (write-block (card-store card) (card-target card) content)))))

(defun hear-block (card octet)
  (let ((taken (card-taken card)))
    (when (or (plusp (length taken)) (= octet +block-mark+))
      (append-octet taken octet))

    (when (= (length taken) (+ +block-size+ 3))
      (end-block card taken))))

(defun check-speed (card hertz)
  (let ((limit (if (mode-is-idle (card-mode card)) 400d3 25d6)))
    (when (> hertz limit)
      (stop-run "the SD card is spoken to at ~A kHz, and it takes ~A"
                (write-fixed (/ hertz 1000) 0) (write-fixed (/ limit 1000) 0)))))

(defun pass-by (card)
  "Eight clocks go by while the card is not selected."
  (incf (card-clocks card) 8)
  (setf (card-heard card) (make-output))

  #xFF)

(defun hear-octet (card octet)
  (if (card-taken card)
      (hear-block card octet)
      (hear-command card octet))

  #xFF)

(defun trade-with-card (card is-selected octet hertz)
  "Moves one byte each way at a speed of the bus, and gives the one that the card sends."
  (check-speed card hertz)

  (cond ((not is-selected) (pass-by card))
        ((card-answers card) (pop (card-answers card)))
        ((plusp (card-busy card))
         (decf (card-busy card))
         0)
        (t (hear-octet card octet))))
