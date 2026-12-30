;;;; Multiples and sums of points of P-256 at scalars and points that need care, against a model.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :p-256 (merge-pathnames "../models/p_256.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))

(defpackage :p-256-points-group
  (:use :cl :octets :questions :groups :p-256 :seeded-random))

(in-package :p-256-points-group)

(defconstant +of-base+ 1)
(defconstant +of-point+ 2)
(defconstant +sum+ 3)

(defconstant +last+ (1- (expt 2 256)))

(defun pack-point (point)
  (pack-numbers (point-x-coordinate point) (point-y-coordinate point)))

(defun show-point (point)
  "Both coordinates and a yes, or zeros for the point at infinity."
  (if point
      (join-octets (pack-point point) #(1))
      (make-octets 65)))

(defun list-teeth ()
  "Scalars with one bit under some of the four teeth of the comb, which stand 64 bits apart."
  (loop for index from 1 below 16
        for teeth = (loop for tooth below 4
                          when (logbitp tooth index)
                            sum (ash 1 (* 64 tooth)))
        append (loop for place in '(0 31 32 63)
                     collect (ash teeth place))))

(defun list-scalars (source)
  (append (list 0 1 2 3 (- *order* 2) (- *order* 1) *order* (+ *order* 1) (expt 2 255) +last+)
          (loop for power in '(64 128 192)
                collect (1- (expt 2 power))
                collect (expt 2 power))
          (list-teeth)
          (loop repeat 10
                collect (draw-below source *order*))))

(defun list-multiples-of-base (source)
  (loop for scalar in (list-scalars source)
        collect (make-question (format nil "base point times ~(~X~)" scalar)
                               +of-base+
                               (list (pack-numbers scalar))
                               (show-point (multiply-point scalar *base*)))))

(defun draw-point (source)
  (multiply-point (draw-range source 1 *order*) *base*))

(defun list-named-points (source)
  (list (list "the base point" *base*)
        (list "its negative" (negate-point *base*))
        (list "2^128 times it" (multiply-point (expt 2 128) *base*))
        (list "another point" (draw-point source))))

(defun ask-for-multiple (name scalar point)
  (make-question name
                 +of-point+
                 (list (pack-numbers 0) (pack-numbers scalar) (pack-point point))
                 (show-point (multiply-point scalar point))))

(defun ask-for-sum (name of-base scalar point)
  "The sum of two multiples, one of the base point and one of a point."
  (make-question name
                 +sum+
                 (list (pack-numbers of-base) (pack-numbers scalar) (pack-point point))
                 (show-point (add-points (multiply-point of-base *base*)
                                         (multiply-point scalar point)))))

(defparameter *scalars-of-points*
  (list 0 1 2 (- *order* 1) *order* (expt 2 127) (1- (expt 2 128)) (expt 2 128) (expt 2 255)
        +last+))

(defun list-multiples-of-points (source)
  (loop for (name point) in (list-named-points source)
        append (loop for scalar in (append *scalars-of-points* (list (draw-below source *order*)))
                     collect (ask-for-multiple (format nil "~A times ~(~X~)" name scalar)
                                               scalar point))))

(defparameter *pairs*
  (list (list 0 0) (list 0 1) (list 1 0) (list 1 1)
        (list 1 (- *order* 1)) (list (- *order* 1) 1) (list 2 (- *order* 2))
        (list (expt 2 64) (expt 2 64)) (list (expt 2 128) (- *order* (expt 2 128)))
        (list *order* *order*) (list +last+ +last+)))

(defun list-sums-of-multiples (source)
  "With the base point or its negative as the key, many of these sums are at infinity."
  (let ((pairs (append *pairs*
                       (loop repeat 4
                             for one = (draw-below source *order*)
                             collect (list one (draw-below source *order*))))))
    (loop for (name point) in (list-named-points source)
          append (loop for (one two) in pairs
                       for title = (format nil "base times ~(~X~) and ~A times ~(~X~)" one name two)
                       collect (ask-for-sum title one two point)))))

(defun list-multiples-with-one-digit (source)
  (loop with point = (draw-point source)
        for digit from 1 below 16
        for scalar = (floor (* digit +last+) 15)
        for rest = (- 15 digit)
        collect (ask-for-multiple (format nil "64 digits ~(~X~)" digit) scalar point)
        collect (ask-for-sum (format nil "64 digits ~(~X and ~X~)" digit rest)
                             (- +last+ scalar) scalar point)))

(defun list-questions ()
  (let ((source (make-chance "P-256 points")))
    (append (list-multiples-of-base source)
            (list-multiples-of-points source)
            (list-sums-of-multiples source)
            (list-multiples-with-one-digit source))))

(defun list-secrets ()
  "With the scalar 1 the sum stays at infinity until the last digit."
  (let ((scalars (list 1 (- *order* 1) (floor (* 8 +last+) 15))))
    (list (make-secret "P256Points::multiply"
                       (lambda (filling)
                         (make-probe +of-point+
                                     (pack-numbers 0)
                                     (pack-numbers (elt scalars filling))
                                     (pack-point *base*)))
                       :fillings (length scalars)))))

(add-group (make-group "p_256_points"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets))
