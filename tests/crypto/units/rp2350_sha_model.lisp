;;;; The hash unit of the RP2350 at #x400F8000, after section 12.13 of the data sheet.

(require :pico2-chip (merge-pathnames "pico2_chip.lisp" *load-truename*))
(require :octets (merge-pathnames "../models/octets.lisp" *load-truename*))
(require :sha-2 (merge-pathnames "../models/sha_2.lisp" *load-truename*))

(defpackage :rp2350-sha-model
  (:use :cl :octets :sha-2 :pico2-chip)
  (:export #:attach-sha #:is-sha-clear))

(in-package :rp2350-sha-model)

(defconstant +control+ 0)
(defconstant +input+ 4)
(defconstant +digest+ 8)

(defconstant +start-bit+ 0)
(defconstant +ready-bit+ 1)
(defconstant +valid-bit+ 2)
(defconstant +lost-bit+ 4)
(defconstant +size-place+ 8)
(defconstant +swap-bit+ 12)
(defconstant +writable+ #x1311)

(defconstant +block-size+ 64)
(defconstant +block-cycles+ 57)
(defconstant +pause+ 15000
  "The cycles of a block that takes longer than the driver waits.")

(defstruct (faults (:constructor make-faults (stalls-at pauses-at loses-at)))
  "The numbers of the blocks at which the unit stops for good, pauses or loses a word."
  stalls-at pauses-at loses-at)

(defstruct sha
  "held keeps the bytes of a block that is not whole. The unit is busy until the cycle ready-at."
  board faults (swaps t) (size 2) is-lost (state (shape-first-state *sha-256*)) (held (octets))
  (ready-at 0) (blocks 0))

(defun start-hash (sha)
  (setf (sha-state sha) (shape-first-state *sha-256*))
  (setf (sha-held sha) (octets))
  (setf (sha-ready-at sha) 0))

(defun reset-sha (sha)
  (setf (sha-swaps sha) t)
  (setf (sha-size sha) 2)
  (setf (sha-is-lost sha) nil)
  (start-hash sha))

(defun is-ready (sha)
  (>= (read-cycles (sha-board sha)) (sha-ready-at sha)))

(defun has-digest (sha)
  (and (is-ready sha)
       (zerop (length (sha-held sha)))))

(defun place-bit (is-set bit)
  (if is-set (ash 1 bit) 0))

(defun read-control (sha)
  (logior (place-bit (sha-swaps sha) +swap-bit+)
          (ash (sha-size sha) +size-place+)
          (place-bit (sha-is-lost sha) +lost-bit+)
          (place-bit (has-digest sha) +valid-bit+)
          (place-bit (is-ready sha) +ready-bit+)))

(defun read-digest (sha offset)
  (unless (has-digest sha)
    (stop-run "a read of the digest, which is undefined until SUM_VLD is high"))

  (elt (sha-state sha) (floor (- offset +digest+) 4)))

(defun read-sha (sha offset)
  (cond ((= offset +control+) (read-control sha))
        ((< (1- +digest+) offset (+ +digest+ 32)) (read-digest sha offset))
        (t (stop-run "a read of SHA256 + #x~(~X~), which gives nothing" offset))))

(defun write-control (sha value)
  (unless (zerop (logandc2 value +writable+))
    (stop-run "the program writes #x~(~X~) to SHA256.CSR, with bits it does not have" value))

  (setf (sha-swaps sha) (logbitp +swap-bit+ value))
  (setf (sha-size sha) (ldb (byte 2 +size-place+) value))

  (when (logbitp +lost-bit+ value)
    (setf (sha-is-lost sha) nil))

  (when (logbitp +start-bit+ value)
    (start-hash sha)))

(defun find-block-time (sha)
  "The cycles that the block with the present number takes, or nil if it never ends."
  (let ((faults (sha-faults sha))
        (number (sha-blocks sha)))
    (cond ((and (faults-stalls-at faults) (>= number (faults-stalls-at faults))) nil)
          ((eql number (faults-pauses-at faults)) +pause+)
          (t +block-cycles+))))

(defun hash-block (sha)
  (setf (sha-state sha) (mix-block *sha-256* (sha-state sha) (sha-held sha)))
  (setf (sha-held sha) (octets))
  (incf (sha-blocks sha))

  (when (eql (sha-blocks sha) (faults-loses-at (sha-faults sha)))
    (setf (sha-is-lost sha) t))

  (let ((cycles (find-block-time sha)))
    (setf (sha-ready-at sha)
          (if cycles
              (+ (read-cycles (sha-board sha)) cycles)
              most-positive-fixnum))))

(defun take-word (sha word)
  "A word that comes while a block runs is lost."
  (if (is-ready sha)
      (let ((bytes (if (sha-swaps sha) (write-little word 4) (write-big word 4))))
        (setf (sha-held sha) (join-octets (sha-held sha) bytes))

        (when (= (length (sha-held sha)) +block-size+)
          (hash-block sha)))
      (setf (sha-is-lost sha) t)))

(defun write-sha (sha offset kind value)
  (cond ((and (= offset +control+) (zerop kind)) (write-control sha value))
        ((and (= offset +input+) (zerop kind)) (take-word sha value))
        (t (stop-run "a write to SHA256 + #x~(~X~) of kind ~D" offset kind))))

(defun leave-begun (sha)
  "What a program leaves that was cut short in the middle of a hash."
  (setf (sha-is-lost sha) t)
  (setf (sha-held sha) (make-range 12))
  (setf (sha-state sha) (loop repeat 8 collect 7)))

(defun attach-sha (board &key stalls-at pauses-at loses-at is-begun)
  "Puts the model into the chip of a board and gives it."
  (let ((sha (make-sha :board board :faults (make-faults stalls-at pauses-at loses-at))))
    (when is-begun
      (leave-begun sha))

    (attach-model board
                  :sha256
                  (lambda (offset)
                    (read-sha sha offset))
                  (lambda (offset size value kind)
                    (declare (ignore size))

                    (write-sha sha offset kind value))
                  (lambda ()
                    (reset-sha sha)))

    sha))

(defun is-sha-clear (sha)
  (and (equal (sha-state sha) (shape-first-state *sha-256*))
       (zerop (length (sha-held sha)))))

(provide :rp2350-sha-model)
