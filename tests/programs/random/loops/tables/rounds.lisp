;;;; What one round of a loop in tables.lisp makes of the bits of rest.

(defpackage :table-rounds
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :loop-steps)
  (:export #:make-round))

(in-package :table-rounds)

;; The work of every expression here takes the value of rest.

(defun read-rest ()
  (make-expression :text "rest" :work #'identity))

(defun make-fixed (number)
  (make-expression :text (princ-to-string number) :work (constantly number)))

(defun read-bit (source type)
  (let ((place (draw-below source (find-width type))))
    (make-expression :text (if (zerop place)
                               "(rest & 1)"
                               (format nil "((rest >> ~d) & 1)" place))
                     :work (lambda (rest) (ldb (byte 1 place) rest)))))

(defun shift-expression (expression is-up distance type)
  (cond ((zerop distance)
         expression)
        (is-up
         (make-expression :text (format nil "(~a << ~d)" (expression-text expression) distance)
                          :work (lambda (rest)
                                  (cut-number (ash (work-out expression rest) distance) type))))
        (t
         (make-expression :text (format nil "(~a >> ~d)" (expression-text expression) distance)
                          :work (lambda (rest)
                                  (ash (work-out expression rest) (- distance)))))))

(defun combine (sign one two type)
  (make-expression :text (format nil "(~a ~a ~a)" (expression-text one) sign (expression-text two))
                   :work (lambda (rest)
                           (cut-number (apply-operator sign
                                                       (work-out one rest)
                                                       (work-out two rest))
                                       type))))

(defun spread-bit (source type bit)
  "A fixed number when the bit is set, written in one of three ways."
  (let* ((fixed (choose-nonzero source type))
         (text (choose-one-of
                source
                (format nil "(~a *% ~d)" (expression-text bit) fixed)
                (format nil "((0 -% ~a) & ~d)" (expression-text bit) fixed)
                (format nil "when ~a {~%    0 -> 0~%    _ -> ~d~%}" (expression-text bit) fixed))))
    (make-expression :text text
                     :work (lambda (rest) (if (zerop (work-out bit rest)) 0 fixed)))))

(defun choose-end-bits (source type is-up)
  (let ((leaving (if is-up (ash 1 (1- (find-width type))) 1)))
    (if (is-chosen source 0.1d0)
        (logior leaving (ash 1 (draw-below source (find-width type))))
        leaving)))

(defun make-check-round (source type)
  "One step up or down, and a number mixed in for the bit that leaves, as in a check."
  (let* ((is-up (is-chosen source 0.5d0))
         (moved (shift-expression (read-rest) is-up 1 type))
         (fixed (choose-nonzero source type))
         (end-bits (choose-end-bits source type is-up)))
    (make-expression
     :text (format nil "when rest & ~d {~%    0 -> ~a~%    _ -> ~a ^ ~d~%}"
                   end-bits (expression-text moved) (expression-text moved) fixed)
     :work (lambda (rest)
             (logxor (work-out moved rest)
                     (if (logtest rest end-bits) fixed 0))))))

(defun make-single-shift (source type)
  (let* ((distance (draw-below source (find-width type)))
         (is-up (is-chosen source 0.5d0)))
    (shift-expression (read-rest) is-up distance type)))

(defun make-double-shift (source type)
  (let* ((up (draw-range source 1 (find-width type)))
         (down (draw-range source 1 (find-width type))))
    (shift-expression (shift-expression (read-rest) t up type) nil down type)))

(defun make-low-product (source type)
  (let ((fixed (choose-nonzero source type)))
    (make-expression :text (format nil "((rest & 3) *% ~d)" fixed)
                     :work (lambda (rest) (cut-number (* (logand rest 3) fixed) type)))))

(defun make-masked (source type)
  (combine "&" (read-rest) (make-fixed (choose-nonzero source type)) type))

(defun make-spread-part (source type)
  (let ((spread (spread-bit source type (read-bit source type))))
    (if (search "when" (expression-text spread))
        (read-rest)
        spread)))

(defun make-part (source type)
  (let ((way (draw-fraction source)))
    (cond ((< way 0.35d0) (make-single-shift source type))
          ((< way 0.47d0) (make-double-shift source type))
          ((< way 0.5d0) (make-low-product source type))
          ((< way 0.75d0) (make-masked source type))
          (t (make-spread-part source type)))))

(defun break-some-mixes (source mixed type)
  "One mix of eight ends in a step that breaks the rule of a check."
  (let* ((way (draw-fraction source))
         (other (make-part source type))
         (fixed (make-fixed (choose-nonzero source type))))
    (cond ((< way 0.05d0) (combine "^" mixed fixed type))
          ((< way 0.09d0) (combine "+%" mixed other type))
          ((< way 0.13d0) (combine "&" mixed other type))
          (t mixed))))

(defun make-any-mix (source type)
  "Two to four parts of the value."
  (let ((mixed (make-part source type)))
    (loop repeat (choose-one-of source 1 2 3)
          do (setf mixed (combine "^" mixed (make-part source type) type)))

    (break-some-mixes source mixed type)))

(defun make-round (source type)
  "An expression for the value of rest behind one round. Its work takes the value before."
  (if (or (> (find-width type) 8)
          (is-chosen source 0.4d0))
      (make-check-round source type)
      (make-any-mix source type)))
