;;;; Points of edwards25519: their encodings, and sums that no signature can reach.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :modular (merge-pathnames "../../models/modular.lisp" *load-truename*))
(require :edwards-25519 (merge-pathnames "../../models/edwards_25519.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :curve-works (merge-pathnames "works.lisp" *load-truename*))
(require :curve-exchange (merge-pathnames "exchange.lisp" *load-truename*))

(defpackage :curve-points
  (:use :cl :octets :questions :modular :edwards-25519 :seeded-random :curve-works)
  (:import-from :curve-exchange #:list-low-points)
  (:export #:list-point-encodings #:list-combined-scalars #:list-table-points))

(in-package :curve-points)

(defun list-heights (source)
  "Numbers to decode as y, both below the prime and above it."
  (append (loop for number below 40
                collect number)
          (loop for number from (- *prime* 20) below (expt 2 255)
                collect number)
          (loop repeat 40
                collect (draw-bits source 255))
          (mapcar #'point-y-coordinate *small-points*)))

(defun ask-to-decode (y-coordinate sign)
  (let ((octets (write-little (logior y-coordinate (ash sign 255)) 32)))
    (make-question (format nil "decode ~A" (print-hex octets))
                   +decode+
                   (list octets)
                   (make-octets 3 (if (decode-point octets) #xFF 0)))))

(defun check-kinds (heights)
  "There must be y of a point, y of none, and y above the prime."
  (assert (some #'decode-point (mapcar (lambda (height) (write-little height 32)) heights)))
  (assert (some (lambda (height) (>= height *prime*)) heights))
  (assert (some (lambda (height)
                  (and (< height *prime*) (null (decode-point (write-little height 32)))))
                heights)))

(defun list-point-encodings (source)
  "Nobody can sign for most of the wrong encodings, so these cases ask decode itself."
  (let ((heights (list-heights source)))
    (check-kinds heights)

    (loop for height in heights
          collect (ask-to-decode height 0)
          collect (ask-to-decode height 1))))

(defun combine (name one two point)
  "One times the base point minus two times a point."
  (make-question (format nil "combine ~A" name)
                 +combine+
                 (list (write-little one 32) (write-little two 32) (encode-point point))
                 (encode-point (add-points (multiply-point one *base*)
                                           (multiply-point two (negate-point point))))))

(defun combine-ends (point)
  (let ((ends (list 0 1 (1- (expt 2 252)) (expt 2 252) (- *order* 2) (- *order* 1))))
    (loop for one in ends
          append (loop for two in ends
                       collect (combine (format nil "~(~X ~X~)" one two) one two point)))))

(defun combine-equal-digits (point)
  "Scalars whose 84 digits of three bits are the same."
  (loop for digit from 1 below 8
        for two = (* digit (floor (1- (expt 8 84)) 7))
        collect (combine (format nil "with 84 digits ~D" digit) (- *order* 1 two) two point)))

(defun combine-to-low-point (source index point)
  "Picks a key so that the sum is a point with a y near 0."
  (let* ((one (draw-below source *order*))
         (two (draw-range source 1 *order*))
         (rest (add-points (multiply-point one *base*) (negate-point point)))
         (key (multiply-point (invert-modulo two *order*) rest))
         (question (combine (format nil "to a low y ~D" index) one two key)))
    (assert (equalp (question-wanted question) (encode-point point)))

    question))

(defun combine-to-small-order (source index point)
  (let* ((scalar (draw-below source *order*))
         (two (1+ (* 8 (draw-below source (floor *order* 8)))))
         (key (add-points (multiply-point scalar *base*) (negate-point point))))
    (combine (format nil "to small order ~D" index) (mod (* two scalar) *order*) two key)))

(defun list-low-heights ()
  (loop for number from 2 below 200
        collect number))

(defun list-combined-scalars (source)
  "Sums with bit 252 of a scalar or with a y near 0, which no signature can reach."
  (let ((mixed (add-points (multiply-point (draw-below source *order*) *base*)
                           (second *small-points*))))
    (append (combine-ends mixed)
            (combine-equal-digits mixed)
            (loop for point in (list-low-points (list-low-heights))
                  for index below 8
                  collect (combine-to-low-point source index point))
            (loop for point in *small-points*
                  for index from 0
                  collect (combine-to-small-order source index point)))))

(defun list-table-points ()
  "The 15 points that Crypto::Edwards25519Base keeps, each at the lowest and a high step."
  (loop for place in '(0 60)
        append (loop for index from 1 below 16
                     for scalar = (loop for tooth below 4
                                        when (logbitp tooth index)
                                          sum (ash 1 (+ (* 64 tooth) place)))
                     when (< scalar *order*)
                       collect (combine (format nil "table ~D at ~D" index place)
                                        scalar 0 *base*))))

(provide :curve-points)
