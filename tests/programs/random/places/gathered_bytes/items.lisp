;;;; The lists that loops gather words from, and an item of them as an expression.

(defpackage :gathered-bytes-items
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines)
  (:export #:*list-length* #:source-list #:source-list-name #:source-list-type
           #:source-list-width #:*source-lists* #:find-item #:print-list-value
           #:place #:make-place #:place-text #:place-work
           #:draw-source-list #:draw-item #:cast-item))

(in-package :gathered-bytes-items)

(defparameter *list-length* 96)

(defstruct source-list
  name
  type
  factor)

(defparameter *source-lists*
  (list (make-source-list :name "bytes" :type "u8" :factor 40503)
        (make-source-list :name "signs" :type "i8" :factor 25173)
        (make-source-list :name "halves" :type "u16" :factor 2654435)))

(defstruct place
  "An index into a list. The work gets the state."
  text
  work)

(defun source-list-width (list)
  (find-width (source-list-type list)))

(defun find-item (list index)
  "The item that the program works out for the list. Its z is 0."
  (cut-number (ash (cut-number (* (+ index 3) (source-list-factor list)) "u32") -5)
              (source-list-type list)))

(defun print-list-value (list)
  (format nil "map(0..~d, (at) -> wrap(((wrap(at, u32) +% z +% 3) *% ~d) >> 5, ~a))"
          (1- *list-length*) (source-list-factor list) (source-list-type list)))

(defun draw-source-list (source)
  (destructuring-bind (bytes signs halves) *source-lists*
    (choose-one-of source bytes bytes bytes bytes signs halves)))

(defun cast-item (list place type)
  "The item in the type of the word that it goes into."
  (make-expression :text (format nil "wrap(~a[~a], ~a)"
                                 (source-list-name list) (place-text place) type)
                   :work (lambda (state)
                           (cut-number (find-item list (funcall (place-work place) state))
                                       type))))

(defun mask-item (item mask)
  (make-expression :text (format nil "(~a & ~d)" (expression-text item) mask)
                   :work (lambda (state) (logand (work-out item state) mask))))

(defun draw-item (source list place type)
  "The item, or some of its low bits."
  (let ((item (cast-item list place type)))
    (if (is-chosen source 0.25d0)
        (mask-item item (choose-one-of source 1 15 127 63))
        item)))
