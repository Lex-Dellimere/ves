;;;; Written out chains of shifts and ors over items of a list, as parsers have them.

(defpackage :gathered-bytes-chains
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :gathered-bytes-items)
  (:export #:draw-chain))

(in-package :gathered-bytes-chains)

(defun draw-near-place (source)
  "A fixed distance from the first place."
  (let ((distance (draw-below source 12)))
    (make-place :text (format nil "first + ~d" distance)
                :work (lambda (state) (+ (read-name state "first") distance)))))

(defun draw-leaf (source type)
  (draw-item source (draw-source-list source) (draw-near-place source) type))

(defun shift-up (expression distance type)
  (make-expression :text (format nil "(~a << ~d)" (expression-text expression) distance)
                   :work (lambda (state)
                           (cut-number (ash (work-out expression state) distance) type))))

(defun join-two (sign one two type)
  (make-expression :text (format nil "(~a ~a ~a)" (expression-text one) sign (expression-text two))
                   :work (lambda (state)
                           (cut-number (apply-operator sign
                                                       (work-out one state)
                                                       (work-out two state))
                                       type))))

(defun draw-distance (source type)
  "Mostly whole bytes. A chain may push its first items out at the top."
  (let ((width (find-width type)))
    (if (is-chosen source 0.75d0)
        (* 8 (draw-inclusive source 1 (1- (/ width 8))))
        (draw-inclusive source 1 (1- width)))))

(defun draw-sign (source)
  (choose-one-of source "|" "|" "|" "|" "^" "+%"))

(defun draw-long-chain (source type count)
  "((a << 8 | b) << 8 | c) and so on, from the left."
  (let ((step (choose-one-of source 8 8 8 7 16 1))
        (chain (draw-leaf source type)))
    (loop repeat (1- count)
          do (setf chain (join-two (draw-sign source)
                                   (shift-up chain (min step (1- (find-width type))) type)
                                   (draw-leaf source type)
                                   type)))

    chain))

(defun draw-tree (source type count)
  "Parts joined in any order, each of which may move as a whole."
  (if (= count 1)
      (let ((leaf (draw-leaf source type)))
        (if (is-chosen source 0.6d0)
            (shift-up leaf (draw-distance source type) type)
            leaf))
      (let* ((left-count (draw-inclusive source 1 (1- count)))
             (left (draw-tree source type left-count))
             (right (draw-tree source type (- count left-count)))
             (joined (join-two (draw-sign source) left right type)))
        (if (is-chosen source 0.3d0)
            (shift-up joined (draw-distance source type) type)
            joined))))

(defun draw-chain (source type)
  "An expression of two to nine items."
  (let ((count (draw-inclusive source 2 9)))
    (if (is-chosen source 0.5d0)
        (draw-long-chain source type count)
        (draw-tree source type count))))
