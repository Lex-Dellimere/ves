;;;; Writes lists of inputs near the edges: make_lists.lisp FOLDER. The oracle judges them.
(require "asdf")

(defpackage :make-lists
  (:use :common-lisp))

(in-package :make-lists)

(defparameter *chance* (sb-ext:seed-random-state 20261222))

(defun random-bits (count)
  (random (ash 1 count) *chance*))

(defun random-size (most)
  "A number of 1 to MOST bits, with every length equally likely."
  (random-bits (1+ (random most *chance*))))

(defun is-above-zero (number)
  (if (zerop number) nil number))

(defun wrap (number bits)
  (ldb (byte bits 0) number))

(defun fits (number bits)
  (<= 0 number (1- (ash 1 bits))))

(defun write-rows (folder name rows)
  (with-open-file (output (uiop:subpathname folder (format nil "~a.txt" name))
                          :direction :output
                          :if-exists :supersede)
    (dolist (row rows)
      (format output "~(~{~x~^ ~}~)~%" row))))

(defun list-edges (bits)
  "Every number within three of a power of two, of one and a half of it, or of its negative."
  (let ((numbers (list 0 1 2 3 -1 -2 -3)))
    (dotimes (power bits)
      (loop for near from -3 to 3
            do (push (+ (ash 1 power) near) numbers)
               (push (+ (- (ash 1 power)) near) numbers)
               (push (+ (floor (ash 3 power) 2) near) numbers)))

    (sort (remove-duplicates (mapcar (lambda (number) (wrap number bits)) numbers)) #'<)))

(defun list-few-edges (bits)
  (let ((top (ash 1 bits)))
    (remove-if-not (lambda (number)
                     (or (< number 6)
                         (> number (- top 6))
                         (< (random 100 *chance*) 5)))
                   (list-edges bits))))

(defun list-pairs (numbers)
  (loop for one in numbers
        append (loop for two in numbers
                     collect (list one two))))

(defun list-triples (numbers)
  (loop for one in numbers
        append (loop for two in numbers
                     append (loop for three in numbers
                                  collect (list one two three)))))

(defun keep-fitting (numbers bits)
  (loop for number in numbers
        when (fits number bits)
          collect (list number)))

(defun choose-root (turn bits)
  "The first 2000 roots lie around the powers of two, the others anywhere."
  (let ((half (floor bits 2)))
    (if (< turn 2000)
        (min (+ (ash 1 (mod turn (1+ half))) (- (floor turn 50) 20))
             (- (ash 1 half) 1 (mod turn 7)))
        (random-size half))))

(defun list-squares (bits)
  "Numbers beside a square and halfway to the next one."
  (loop for turn below 50000
        for root = (choose-root turn bits)
        for square = (* root root)
        append (keep-fitting (list (1- square) square (1+ square) (+ square root)
                                   (+ square root 1) (+ square root root))
                             bits)))

(defun list-cubes (bits)
  (loop repeat 50000
        for cube = (expt (random-size (1+ (floor bits 3))) 3)
        append (keep-fitting (list (1- cube) cube (1+ cube)) bits)))

(defun list-quotients (bits)
  "Numbers beside a multiple of a divisor and halfway to the next one."
  (loop repeat 60000
        for divisor = (or (is-above-zero (random-size bits)) 2)
        for multiple = (* divisor (random-size bits))
        for middle = (+ multiple (floor divisor 2))
        append (loop for (number) in (keep-fitting (list (1- multiple) multiple middle (1+ middle))
                                                   bits)
                     collect (list number divisor))))

(defun list-products (bits)
  "Two factors and a divisor whose result lies at the top of the type or anywhere in it."
  (loop with highest = (1- (ash 1 bits))
        repeat 50000
        for divisor = (or (is-above-zero (random-size bits)) 1)
        for factor = (or (is-above-zero (random-size bits)) 1)
        for at-top = (floor (* divisor (- highest (random 3 *chance*))) factor)
        for anywhere = (+ (floor (* divisor (random-bits bits)) factor) (random 2 *chance*))
        collect (list factor (min at-top highest) divisor)
        collect (list factor (min anywhere highest) divisor)))

(defun give-sign (number is-negative)
  (if is-negative
      (- number)
      number))

(defun choose-odd-multiple (power)
  "An odd number of at most 31 bits times two to the POWER."
  (ash (logior (random-size (- 31 power)) 1) power))

(defun list-sums (half)
  "A total and two factors whose product ends in a tie at the bit HALF, or one beside a tie."
  (loop for turn below 100000
        for power = (random (1+ half) *chance*)
        for one = (give-sign (choose-odd-multiple power) (logbitp 0 turn))
        for two = (give-sign (choose-odd-multiple (- half power)) (logbitp 1 turn))
        for total = (random-bits (if (logbitp 2 turn) 32 12))
        for near = (if (zerop (mod turn 5)) 1 0)
        collect (list (wrap total 32) (wrap (+ one near) 32) (wrap two 32))))

(defun choose-tie ()
  "A dividend and a divisor whose fixed32 quotient is a tie, both below 2^31."
  (let* ((factor (logior (random-size 14) 1))
         (quotient (random-size (- 31 (integer-length factor))))
         (dividend (* factor (1+ (* 2 quotient))))
         (divisor (ash factor 17)))
    (if (> (max (integer-length dividend) (integer-length divisor)) 31)
        (values (wrap (1+ (* 2 quotient)) 30) (ash 1 17))
        (values dividend divisor))))

(defun list-fixed-quotients ()
  (loop for turn below 100000
        collect (multiple-value-bind (dividend divisor) (choose-tie)
                  (list (wrap (+ (give-sign dividend (logbitp 0 turn))
                                 (if (zerop (mod turn 7)) 1 0))
                              32)
                        (wrap (give-sign divisor (logbitp 1 turn)) 32)))))

(defun list-rotations (bits)
  "Every value with every count below the width."
  (loop for value below (ash 1 bits)
        append (loop for count below bits
                     collect (list value count))))

(defun write-lists-of-size (folder bits)
  (flet ((write-list (name rows)
           (write-rows folder (format nil "~a_~d" name bits) rows)))
    (write-list "one" (mapcar #'list (list-edges bits)))
    (write-list "two" (list-pairs (list-edges bits)))
    (write-list "three" (list-triples (list-few-edges bits)))
    (write-list "squares" (list-squares bits))
    (write-list "cubes" (list-cubes bits))
    (write-list "quotients" (list-quotients bits))
    (write-list "products" (list-products bits))))

(defun main ()
  (let ((folder (uiop:ensure-directory-pathname (first (uiop:command-line-arguments)))))
    (ensure-directories-exist folder)
    (write-lists-of-size folder 32)
    (write-lists-of-size folder 64)
    (write-rows folder "sums_fraction" (list-sums 30))
    (write-rows folder "sums_fixed" (list-sums 15))
    (write-rows folder "fixed_quotients" (list-fixed-quotients))
    (write-rows folder "pairs" (list-pairs (list-edges 32)))
    (write-rows folder "rotations_8" (list-rotations 8))
    (write-rows folder "rotations_16" (list-rotations 16))))

(main)
