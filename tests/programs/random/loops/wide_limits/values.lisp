;;;; Numbers that rise or fall with the rounds of a loop, up to the ends of their type, and the
;;;; limits around them.

(defpackage :wide-limits-values
  (:use :cl :ves-base/seeded-random :more-random :word-model)
  (:import-from :routines #:make-expression #:expression-text #:work-out #:read-name)
  (:export #:*most-rounds* #:*least-rounds* #:*list-length* #:least-base #:most-base
           #:draw-moving #:draw-index #:draw-held #:hold-between))

(in-package :wide-limits-values)

(defparameter *most-rounds* 60)

(defparameter *least-rounds* 20
  "A counter with a sign starts so far below 0 at most.")

(defparameter *list-length* 40)

(defparameter *margin* 70
  "A base stays so far from both ends of its type that a round, a turn and a small number fit.")

(defun least-base (type)
  (+ (find-least type) *margin*))

(defun most-base (type)
  (- (find-most type) *margin*))

(defun print-round (type origin)
  "The number of the round, which is small also where the counter ends at the top of its type."
  (if (zerop origin)
      (format nil "(at as ~a)" type)
      (format nil "((at - ~d) as ~a)" origin type)))

(defun make-moving (text origin work)
  "The work gets the base, the number of the round and the turn."
  (make-expression :text text
                   :work (lambda (state)
                           (funcall work
                                    (read-name state "base")
                                    (- (read-name state "at") origin)
                                    (read-name state "turn")))))

(defun draw-fixed (source type)
  (draw-range source
              (if (is-signed type) (+ (find-least type) *least-rounds*) 0)
              (- (find-most type) *most-rounds*)))

(defun draw-rising (source type origin)
  (let ((round (print-round type origin))
        (small (draw-inclusive source 0 5))
        (fixed (draw-fixed source type)))
    (flet ((moving (text work)
             (make-moving text origin work)))
      (ecase (draw-below source 6)
        (0 (moving (format nil "base + ~a" round)
                   (lambda (base at turn) (declare (ignore turn)) (+ base at))))
        (1 (moving (format nil "~a + base" round)
                   (lambda (base at turn) (declare (ignore turn)) (+ base at))))
        (2 (moving (format nil "(base + ~a) + (turn as ~a)" round type)
                   (lambda (base at turn) (+ base at turn))))
        (3 (moving (format nil "(base + ~a) - ~d" round small)
                   (lambda (base at turn) (declare (ignore turn)) (- (+ base at) small))))
        (4 (moving (format nil "(base - ~d) + ~a" small round)
                   (lambda (base at turn) (declare (ignore turn)) (- (+ base at) small))))
        (5 (moving (format nil "~a + ~d" round fixed)
                   (lambda (base at turn) (declare (ignore base turn)) (+ at fixed))))))))

(defun draw-turned (source type origin)
  "It falls, or it rises from a base that is taken away."
  (let ((round (print-round type origin)))
    (if (and (is-signed type) (is-chosen source 0.5d0))
        (make-moving (format nil "~a - base" round)
                     origin
                     (lambda (base at turn) (declare (ignore turn)) (- at base)))
        (ecase (draw-below source 2)
          (0 (make-moving (format nil "base - ~a" round)
                          origin
                          (lambda (base at turn) (declare (ignore turn)) (- base at))))
          (1 (make-moving (format nil "(base - ~a) - (turn as ~a)" round type)
                          origin
                          (lambda (base at turn) (- base at turn))))))))

(defun draw-moving (source type origin)
  (if (is-chosen source 0.75d0)
      (draw-rising source type origin)
      (draw-turned source type origin)))

(defun draw-index (type origin)
  "It starts at 0 when the base is the least one, or 0 in a type with a sign."
  (let ((round (print-round type origin)))
    (if (is-signed type)
        (make-moving (format nil "base + ~a" round)
                     origin
                     (lambda (base at turn) (declare (ignore turn)) (+ base at)))
        (make-moving (format nil "(base - ~d) + ~a" *margin* round)
                     origin
                     (lambda (base at turn) (declare (ignore turn)) (+ (- base *margin*) at))))))

(defun hold-between (number least most)
  (min most (max least number)))

(defun draw-choice (source value)
  "A when that picks between the number and one of the two limits."
  (let ((sign (choose-one-of source "<" "<=" ">" ">="))
        (other (choose-one-of source "limit" "limit" "floor"))
        (is-first (is-chosen source 0.5d0))
        (text (expression-text value)))
    (make-expression
     :text (format nil "when ~a ~a limit {~%    true -> ~a~%    false -> ~a~%}"
                   text sign (if is-first text other) (if is-first other text))
     :work (lambda (state)
             (let ((number (work-out value state)))
               (if (eq (compare-numbers sign number (read-name state "limit")) is-first)
                   number
                   (read-name state other)))))))

(defun draw-held (source value held-least held-most)
  "The number behind one limit or two. The last two arguments are the ends of the type Held."
  (flet ((held (form work)
           (make-expression
            :text (format nil form (expression-text value))
            :work (lambda (state)
                    (funcall work
                             (work-out value state)
                             (read-name state "limit")
                             (read-name state "floor"))))))
    (ecase (draw-below source 8)
      (0 (held "min([~a, limit])"
               (lambda (number limit floor) (declare (ignore floor)) (min number limit))))
      (1 (held "max([~a, limit])"
               (lambda (number limit floor) (declare (ignore floor)) (max number limit))))
      (2 (held "min([max([~a, floor]), limit])"
               (lambda (number limit floor) (min (max number floor) limit))))
      (3 (held "max([min([~a, limit]), floor])"
               (lambda (number limit floor) (max (min number limit) floor))))
      (4 (held "clamp(~a, HELD)"
               (lambda (number limit floor)
                 (declare (ignore limit floor))
                 (hold-between number held-least held-most))))
      (5 (held "clamp(min([~a, limit]), HELD)"
               (lambda (number limit floor)
                 (declare (ignore floor))
                 (hold-between (min number limit) held-least held-most))))
      ((6 7) (draw-choice source value)))))
