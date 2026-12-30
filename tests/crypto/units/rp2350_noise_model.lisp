;;;; The noise source of the RP2350 at #x400F0000, after section 12.12 of the data sheet.

(require :pico2-chip (merge-pathnames "pico2_chip.lisp" *load-truename*))
(require :octets (merge-pathnames "../models/octets.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))

(defpackage :rp2350-noise-model
  (:use :cl :octets :pico2-chip :seeded-random)
  (:import-from :ves-base #:draw-fraction)
  (:export #:attach-noise #:is-noise-clear #:list-groups #:make-setting #:group-setting
           #:group-words))

(in-package :rp2350-noise-model)

(defconstant +is-told+ #x104)
(defconstant +forget-told+ #x108)
(defconstant +chain+ #x10C)
(defconstant +first-word+ #x114)
(defconstant +last-word+ #x128)
(defconstant +is-on+ #x12C)
(defconstant +distance+ #x130)
(defconstant +checks-off+ #x138)
(defconstant +restart+ #x140)

(defconstant +word-count+ 6)
(defconstant +group-bits+ 192)
(defconstant +all-checks-off+ #xE)
(defconstant +least-distance+ 17)
(defconstant +interrupt-cycles+ 10000)

(defparameter *reset-cycles* '((:keeps . 1000) (:clears . 20000) (:clears-late . 1000))
  "How long each kind of reset takes. One keeps the registers and one empties them, and both lose
writes in that time. The last one takes the writes and forgets them at the end.")

(defstruct (group (:constructor make-group (setting words)))
  "Words that the program has read, and the registers at that time."
  setting words)

(defstruct (faults (:constructor make-faults (stops-after forgets-after repeats-after)))
  "The number of groups after which the unit stops, forgets its registers or gives the same again."
  stops-after forgets-after repeats-after)

(defstruct noise
  "coming fills words at the cycle full-at. The unit works again after a reset at the cycle
awake-at. bias is the chance of a one, and nil makes both alike."
  board chance faults resets bias is-interrupted
  chain is-on distance checks-off
  (words (make-list +word-count+ :initial-element 0)) coming full-at is-told awake-at
  (made 0) (given '()))

(defun make-setting (chain distance)
  "The registers while the unit collects noise."
  (list chain 1 distance +all-checks-off+))

(defun read-setting (noise)
  (list (noise-chain noise) (noise-is-on noise) (noise-distance noise) (noise-checks-off noise)))

(defun write-setting (noise setting)
  (destructuring-bind (chain is-on distance checks-off) setting
    (setf (noise-chain noise) chain)
    (setf (noise-is-on noise) is-on)
    (setf (noise-distance noise) distance)
    (setf (noise-checks-off noise) checks-off)))

(defun forget-setting (noise)
  "What the registers hold after a reset."
  (write-setting noise (list 0 0 #xFFFF 0)))

(defun is-turning (noise)
  (logbitp 0 (noise-is-on noise)))

(defun has-words (noise)
  (notevery #'zerop (noise-words noise)))

(defun read-now (noise)
  (read-cycles (noise-board noise)))

(defun drop-words (noise)
  (setf (noise-words noise) (make-list +word-count+ :initial-element 0))
  (setf (noise-full-at noise) nil)
  (setf (noise-is-told noise) nil))

(defun draw-word (noise)
  (let ((chance (noise-chance noise))
        (bias (noise-bias noise)))
    (if bias
        (loop for place below 32
              sum (if (< (draw-fraction chance) bias)
                      (ash 1 place)
                      0))
        (draw-bits chance 32))))

(defun is-below (number limit)
  "A limit of nil never comes."
  (or (null limit) (< number limit)))

(defun find-group-time (noise)
  "Each bit takes four times as long while the unit checks itself."
  (* +group-bits+
     (noise-distance noise)
     (if (= (logand (noise-checks-off noise) +all-checks-off+) +all-checks-off+) 1 4)))

(defun collect-group (noise)
  (setf (noise-full-at noise) (+ (read-now noise) (find-group-time noise)))

  (when (is-below (noise-made noise) (faults-repeats-after (noise-faults noise)))
    (setf (noise-coming noise)
          (loop repeat +word-count+
                collect (draw-word noise)))))

(defun begin-group (noise)
  "Starts to collect, unless the unit has stopped or forgotten its registers."
  (let ((faults (noise-faults noise)))
    (drop-words noise)

    (cond ((eql (noise-made noise) (faults-forgets-after faults)) (forget-setting noise))
          ((is-below (noise-made noise) (faults-stops-after faults)) (collect-group noise)))

    (incf (noise-made noise))))

(defun end-reset (noise)
  (let ((awake-at (noise-awake-at noise)))
    (when (and awake-at (>= (read-now noise) awake-at))
      (setf (noise-awake-at noise) nil)

      (when (eq (noise-resets noise) :clears-late)
        (forget-setting noise)
        (setf (noise-full-at noise) nil)))))

(defun fill-words (noise)
  "Shows a group once its time has come."
  (let ((full-at (noise-full-at noise)))
    (when (and full-at (>= (read-now noise) full-at))
      (setf (noise-words noise) (noise-coming noise))
      (setf (noise-full-at noise) nil)
      (setf (noise-is-told noise) t))))

(defun catch-up (noise)
  "Does what is due at the present cycle."
  (end-reset noise)
  (fill-words noise))

(defun give-group (noise)
  "The last word of a group makes the unit collect the next one."
  (push (make-group (read-setting noise) (noise-words noise)) (noise-given noise))
  (begin-group noise)

  (when (noise-is-interrupted noise)
    (pass-time (noise-board noise) +interrupt-cycles+)))

(defun read-word (noise offset)
  (unless (has-words noise)
    (stop-run "a read of the noise before it is there"))

  (let ((word (elt (noise-words noise) (floor (- offset +first-word+) 4))))
    (when (= offset +last-word+)
      (give-group noise))

    word))

(defun read-noise (noise offset)
  (catch-up noise)

  (cond ((= offset +is-told+) (if (noise-is-told noise) 1 0))
        ((<= +first-word+ offset +last-word+) (read-word noise offset))
        ((= offset +chain+) (noise-chain noise))
        ((= offset +is-on+) (noise-is-on noise))
        ((= offset +distance+) (noise-distance noise))
        ((= offset +checks-off+) (noise-checks-off noise))
        (t (stop-run "a read of TRNG + #x~(~X~), which the model does not know" offset))))

(defun restart-noise (noise)
  (drop-words noise)
  (setf (noise-awake-at noise)
        (+ (read-now noise) (cdr (assoc (noise-resets noise) *reset-cycles*))))

  (when (eq (noise-resets noise) :clears)
    (forget-setting noise)))

(defun write-register (noise offset value)
  (cond ((= offset +chain+) (setf (noise-chain noise) value))
        ((= offset +is-on+) (setf (noise-is-on noise) value))
        ((= offset +distance+) (setf (noise-distance noise) value))
        ((= offset +checks-off+) (setf (noise-checks-off noise) value))
        (t (stop-run "a write to TRNG + #x~(~X~), which the model does not know" offset))))

(defun follow-write (noise offset was-on)
  "A start and a new distance begin a group, and turning the oscillator off drops one."
  (when (and (is-turning noise)
             (= (logand (noise-checks-off noise) +all-checks-off+) +all-checks-off+)
             (< (noise-distance noise) +least-distance+))
    (stop-run "a distance below ~D without the balancing stage" +least-distance+))

  (cond ((not (is-turning noise)) (setf (noise-full-at noise) nil))
        ((and (not (has-words noise))
              (or (not was-on) (= offset +distance+)))
         (begin-group noise))))

(defun loses-writes (noise)
  (and (noise-awake-at noise)
       (not (eq (noise-resets noise) :clears-late))))

(defun write-noise (noise offset size value kind)
  (catch-up noise)

  (unless (and (= size 4) (zerop kind))
    (stop-run "a write of ~D bytes and kind ~D to TRNG + #x~(~X~)" size kind offset))

  (cond ((loses-writes noise) nil)
        ((= offset +restart+) (restart-noise noise))
        ((= offset +forget-told+)
         (when (logbitp 0 value)
           (setf (noise-is-told noise) nil)))
        (t (let ((was-on (plusp (noise-is-on noise))))
             (write-register noise offset value)
             (follow-write noise offset was-on)))))

(defun attach-noise (board &key (resets :keeps) (seed 5) stops-after forgets-after repeats-after
                             bias is-left-on is-interrupted)
  "Puts the model into the chip of a board and gives it. is-left-on is a unit that another program
has started."
  (let ((noise (make-noise :board board
                           :chance (make-chance seed)
                           :faults (make-faults stops-after forgets-after repeats-after)
                           :resets resets
                           :bias bias
                           :is-interrupted is-interrupted)))
    (forget-setting noise)

    (when is-left-on
      (write-setting noise (make-setting 3 +least-distance+))
      (begin-group noise))

    (attach-model board
                  :trng
                  (lambda (offset)
                    (read-noise noise offset))
                  (lambda (offset size value kind)
                    (write-noise noise offset size value kind)))

    noise))

(defun is-noise-clear (noise)
  (not (or (is-turning noise) (has-words noise) (noise-is-told noise))))

(defun list-groups (noise)
  "All groups that the program has read, the first one first."
  (reverse (noise-given noise)))

(provide :rp2350-noise-model)
