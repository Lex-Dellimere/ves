;;;; Places in a list that a limit holds, and the ends of the loops around them.

(defpackage :held-limits-places
  (:use :cl :ves-base/seeded-random :more-random)
  (:import-from :routines #:read-name)
  (:export #:*list-length* #:*most-count* #:place #:make-place #:place-text #:place-work
           #:work-out-place #:hold-in-list #:draw-place #:draw-start #:draw-end))

(in-package :held-limits-places)

(defparameter *list-length* 40)

(defparameter *most-count* 50)

(defstruct place
  "The text of a number, and a function that works it out from the state."
  text
  work)

(defun work-out-place (place state)
  (funcall (place-work place) state))

(defun hold (number least most)
  (min most (max least number)))

(defun hold-in-list (number)
  (hold number 0 (1- *list-length*)))

(defun draw-rising (source)
  "A sum that grows with each round."
  (let ((more (draw-inclusive source 0 45)))
    (ecase (draw-below source 5)
      (0 (make-place :text "base + at"
                     :work (lambda (state) (+ (read-name state "base") (read-name state "at")))))
      (1 (make-place :text (format nil "at + ~d" more)
                     :work (lambda (state) (+ (read-name state "at") more))))
      (2 (make-place :text (format nil "at - ~d" more)
                     :work (lambda (state) (- (read-name state "at") more))))
      (3 (make-place :text (format nil "base + (at - ~d)" more)
                     :work (lambda (state)
                             (+ (read-name state "base") (- (read-name state "at") more)))))
      (4 (make-place :text (format nil "(at + base) - (turn + ~d)" more)
                     :work (lambda (state)
                             (- (+ (read-name state "at") (read-name state "base"))
                                (+ (read-name state "turn") more))))))))

(defun draw-falling (source)
  "A difference that shrinks with each round."
  (let ((more (draw-inclusive source 0 90)))
    (if (is-chosen source 0.5d0)
        (make-place :text (format nil "~d - at" more)
                    :work (lambda (state) (- more (read-name state "at"))))
        (make-place :text "(base + 20) - at"
                    :work (lambda (state)
                            (- (+ (read-name state "base") 20) (read-name state "at")))))))

(defun clamp-place (inner)
  (make-place :text (format nil "clamp(~a, Place)" (place-text inner))
              :work (lambda (state) (hold-in-list (work-out-place inner state)))))

(defun limit-place (inner)
  "The limit is a number that the function gets."
  (make-place :text (format nil "min([clamp(~a, u32), limit])" (place-text inner))
              :work (lambda (state)
                      (min (max 0 (work-out-place inner state)) (read-name state "limit")))))

(defun raise-place (inner)
  "Two limits stand around one sum."
  (make-place :text (format nil "clamp(max([~a, limit]), Place)" (place-text inner))
              :work (lambda (state)
                      (hold-in-list (max (work-out-place inner state)
                                         (read-name state "limit"))))))

(defun draw-place (source)
  (let ((inner (if (is-chosen source 0.85d0)
                   (draw-rising source)
                   (draw-falling source))))
    (ecase (draw-below source 5)
      ((0 1 2) (clamp-place inner))
      (3 (limit-place inner))
      (4 (raise-place inner)))))

;;; The ends of a loop

(defun draw-start (source)
  (let ((first (draw-inclusive source 0 3)))
    (if (is-chosen source 0.75d0)
        (make-place :text (format nil "~d" first)
                    :work (constantly first))
        (make-place :text "base"
                    :work (lambda (state) (read-name state "base"))))))

(defun draw-end (source)
  (let ((last (draw-inclusive source 0 60))
        (less (draw-inclusive source 1 3)))
    (ecase (draw-below source 5)
      ((0 1) (make-place :text "count" :work (lambda (state) (read-name state "count"))))
      (2 (make-place :text (format nil "(count -| ~d)" less)
                     :work (lambda (state) (max 0 (- (read-name state "count") less)))))
      (3 (make-place :text "(base + count)"
                     :work (lambda (state) (+ (read-name state "base") (read-name state "count")))))
      (4 (make-place :text (format nil "~d" last) :work (constantly last))))))
