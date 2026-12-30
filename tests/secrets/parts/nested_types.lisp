;;;; Random nested types with a value of each, and a path to one secret number inside.

(defpackage :nested-types
  (:use :cl :ves-base :ves-base/seeded-random :more-random)
  (:export #:type-writer #:make-type-writer #:type-writer-source #:print-declarations
           #:nested #:make-nested #:nested-kind #:nested-value #:nested-path #:nested-answer
           #:hide-type #:draw-nested #:draw-record))

(in-package :nested-types)

(defparameter *deepest* 3)

(defstruct nested
  "A type and a value of it as texts. On the way to the chosen number, the path leads there from
here, and the answer is that number."
  kind
  value
  (path "")
  answer)

(defstruct type-writer
  "The function draw-number gets the writer and whether the number is the chosen one."
  source
  draw-number
  (declarations '()))

(defun print-declarations (writer)
  (join-texts (reverse (type-writer-declarations writer))))

(defun name-type (writer text)
  (let ((name (format nil "Type~d" (length (type-writer-declarations writer)))))
    (push (format nil "type ~a: ~a~%" name text) (type-writer-declarations writer))

    name))

(defun hide-type (writer kind)
  "The secret form of a type, under up to two names."
  (let ((hidden-kind (format nil "secret ~a" kind)))
    (loop repeat (draw-below (type-writer-source writer) 3)
          do (setf hidden-kind (name-type writer hidden-kind)))

    hidden-kind))

(defun lengthen-path (step inner is-chosen-way)
  (if is-chosen-way
      (concatenate 'string step (nested-path inner))
      ""))

(defun draw-list (writer is-chosen-way depth)
  (let* ((source (type-writer-source writer))
         (count (draw-range source 1 4))
         (place (draw-below source count))
         (item (draw-nested writer is-chosen-way (1+ depth)))
         (kind (format nil "[~a; ~d]" (nested-kind item) count)))
    (make-nested :kind (if (is-chosen source 0.4d0) (name-type writer kind) kind)
                 :value (format nil "[~{~a~^, ~}]"
                                (make-list count :initial-element (nested-value item)))
                 :path (lengthen-path (format nil "[~d]" place) item is-chosen-way)
                 :answer (nested-answer item))))

(defun draw-record (writer is-chosen-way depth)
  (let* ((source (type-writer-source writer))
         (count (draw-range source 1 4))
         (place (if is-chosen-way (draw-below source count) -1))
         (fields (loop for index below count
                       collect (draw-nested writer (= index place) (1+ depth))))
         (name (name-type writer
                          (format nil "record {~%~{    part~d: ~a~%~}}"
                                  (loop for field in fields
                                        for index from 0
                                        append (list index (nested-kind field)))))))
    (make-nested :kind name
                 :value (format nil "~a { ~{part~d = ~a~^, ~} }"
                                name
                                (loop for field in fields
                                      for index from 0
                                      append (list index (nested-value field))))
                 :path (if is-chosen-way
                           (lengthen-path (format nil ".part~d" place) (nth place fields) t)
                           "")
                 :answer (when is-chosen-way
                           (nested-answer (nth place fields))))))

(defun draw-nested (writer is-chosen-way depth)
  "A number, a list or a record. On the chosen way the number at its end is secret."
  (let ((form (draw-fraction (type-writer-source writer))))
    (cond
      ((or (>= depth *deepest*) (< form 0.25d0))
       (funcall (type-writer-draw-number writer) writer is-chosen-way))
      ((< form 0.65d0) (draw-list writer is-chosen-way depth))
      (t (draw-record writer is-chosen-way depth)))))
