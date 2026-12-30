;;;; The numbers that the tests take: hard floats, hard whole numbers and random ones.
(defpackage :float-cases
  (:use :cl :ves-base :formats)
  (:export #:draw-near-pairs #:draw-near-square #:draw-pairs #:draw-short-fraction #:draw-word
           #:hard-values #:hard-wholes #:list-pairs #:pair-alone))

(in-package :float-cases)

(defun list-low-ends (bits)
  "Zero, the smallest floats and those where the subnormal ones end."
  (let ((unit (ash 1 bits)))
    (list 0 1 2 3 (- unit 1) (- unit 2) (ash unit -1) unit (+ unit 1) (* 2 unit))))

(defun list-near-one (one bits)
  (let ((unit (ash 1 bits)))
    (list (- one 1) one (+ one 1) (+ one 2) (- one 2)
          (- one unit) (- one unit 1) (+ one unit) (+ one unit 1)
          (logior one (ash unit -1))
          (logior (+ one unit) (ash unit -2))
          (logior (+ one unit) (ash unit -1)))))

(defun list-high-ends (form)
  (let ((infinity (format-infinity form)))
    (list (- infinity 1) (- infinity 2) (- infinity (ash 1 (format-fraction-bits form)))
          infinity (not-a-number form) (+ infinity 1))))

(defun list-near-powers (one bits)
  "Powers of two where the bits of a fraction or of a whole number end, and their neighbours."
  (loop for power in (list (- bits 1) bits (+ bits 1) (+ bits 2) 31 32 62 63 64)
        append (loop for step in '(0 1 -1)
                     collect (+ one (ash power bits) step)
                     collect (+ (- one (ash power bits)) step))))

(defun list-fractions (form)
  (loop for fraction in '(1/3 1/10 2/3 10 7/2 9/2 180)
        collect (round-to-bits fraction form :nearest)))

(defun sort-once (numbers)
  (sort (remove-duplicates numbers) #'<))

(defun hard-values (form)
  "The bits of floats where an operation may go wrong, with both signs."
  (let* ((bits (format-fraction-bits form))
         (one (ash (ash (format-largest-field form) -1) bits))
         (sizes (sort-once (append (list-low-ends bits)
                                   (list-near-one one bits)
                                   (list-high-ends form)
                                   (list-near-powers one bits)
                                   (list-fractions form)))))
    (append sizes
            (mapcar (lambda (size) (logior size (format-sign form))) sizes))))

(defparameter *powers* '(0 1 23 24 25 31 32 52 53 54 62 63 64))

(defun list-wholes-near (power)
  (loop for near from -3 to 3
        append (loop for value in (list (ash 1 power) (- (ash 1 power)) (ash 3 (1- power)))
                     collect (ldb (byte 64 0) (+ value near)))))

(defun hard-wholes ()
  "Words of 64 bits near powers of two, above and below zero."
  (sort-once (append (list 5 10 9007199254740993)
                     (mapcan #'list-wholes-near *powers*))))

(defun list-pairs (values)
  "Each value with each other."
  (loop for one in values
        append (loop for two in values
                     collect (cons one two))))

(defun pair-alone (values)
  "Pairs for an operation that takes one value only."
  (mapcar (lambda (value) (cons value 0)) values))

(defun draw-word (chance)
  "A whole number of any length up to 64 bits."
  (let ((word (draw-bits chance 64)))
    (ash word (- (draw-below chance 64)))))

(defun draw-near (one form chance)
  "A float whose power is at most four away from that of another one."
  (let* ((fraction-bits (format-fraction-bits form))
         (largest (format-largest-field form))
         (field (logand (ash one (- fraction-bits)) largest))
         (moved (max 0 (min (1- largest) (+ field (draw-inclusive chance -4 4)))))
         (sign (* (draw-bits chance 1) (format-sign form))))
    (logior sign
            (ash moved fraction-bits)
            (draw-bits chance fraction-bits))))

(defun draw-pair (form chance)
  (let* ((bits (* 8 (format-size form)))
         (one (draw-bits chance bits)))
    (cons one
          (if (< (draw-fraction chance) 0.5d0)
              (draw-bits chance bits)
              (draw-near one form chance)))))

(defun draw-pairs (form count chance)
  (loop repeat count
        collect (draw-pair form chance)))

(defun draw-near-square (form chance)
  "The float nearest the square of a number halfway between two floats. Its root is hard to round."
  (let* ((bits (format-fraction-bits form))
         (root (+ 1/2 (draw-range chance (ash 1 bits) (ash 2 bits))))
         (scale (expt 4 (draw-range chance (- bits) 8))))
    (round-to-bits (* root root scale) form :nearest)))

(defun draw-short-fraction (form chance bits most-shift)
  "The float nearest a whole number of so many bits, shifted down by less than MOST-SHIFT."
  (let ((whole (draw-range chance (- (ash 1 bits)) (ash 1 bits))))
    (round-to-bits (/ whole (ash 1 (draw-range chance 1 most-shift))) form :nearest)))
