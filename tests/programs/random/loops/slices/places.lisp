;;;; Places in lists of different lengths that a counter is sure to stay inside of, and reads there.

(defpackage :slices-places
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines)
  (:export #:*least-length* #:*most-length* #:*list-types*
           #:given-list #:make-given-list #:given-list-name #:given-list-type
           #:span #:make-span #:span-name #:span-least #:span-most #:span-inside #:span-slack
           #:read-named #:read-item #:widen #:draw-place #:draw-joined-bytes))

(in-package :slices-places)

(defparameter *least-length* 12)

(defparameter *most-length* 40)

(defparameter *list-types* '("u8" "u8" "u16" "u32" "u64" "i16" "i8"))

(defstruct given-list
  "A list that a function gets as a view. It has the least length or more."
  name
  type)

(defstruct span
  "What is known of a counter: its least and its most number, and the lists of which it stays so far
from the last item."
  name
  (least 0)
  most
  (inside '())
  (slack 0))

(defun read-named (name)
  (make-expression :text name
                   :work (lambda (state) (read-name state name))))

(defun find-last-place (list-name)
  "The last place that a list has for sure. The list out has the most length."
  (1- (if (string= list-name "out") *most-length* *least-length*)))

(defun is-inside (span list-name more)
  "Whether the counter and so much more stays in the list."
  (or (<= (+ (span-most span) more) (find-last-place list-name))
      (and (member list-name (span-inside span) :test #'string=)
           (<= more (span-slack span)))))

(defun make-moved-place (name sign amount)
  (let ((step (if (string= sign "+") amount (- amount))))
    (make-expression :text (format nil "~a ~a ~d" name sign amount)
                     :work (lambda (state) (+ (read-name state name) step)))))

(defun make-scaled-place (name factor more)
  (make-expression :text (format nil "~a * ~d~:[ + ~d~;~]" name factor (zerop more) more)
                   :work (lambda (state) (+ (* (read-name state name) factor) more))))

(defun make-mirrored-place (name last-place)
  (make-expression :text (format nil "~d - ~a" last-place name)
                   :work (lambda (state) (- last-place (read-name state name)))))

(defun make-place-from-end (name list-name)
  (make-expression :text (format nil "(length(~a) - 1) - ~a" list-name name)
                   :work (lambda (state)
                           (- (1- (length (read-name state list-name))) (read-name state name)))))

(defun list-near-places (source span list-name)
  (let ((name (span-name span))
        (up (choose-one-of source 1 1 2 3))
        (down (choose-one-of source 1 1 2 3)))
    (when (is-inside span list-name 0)
      (append (list (read-named name) (read-named name))
              (when (is-inside span list-name up)
                (list (make-moved-place name "+" up)))
              (when (>= (span-least span) down)
                (list (make-moved-place name "-" down)))))))

(defun list-far-places (source span list-name)
  (let* ((name (span-name span))
         (last-place (find-last-place list-name))
         (factor (choose-one-of source 2 2 3 4))
         (room (- last-place (* factor (span-most span)))))
    (append (when (>= room 0)
              (list (make-scaled-place name factor (draw-below source (1+ (min room factor))))))
            (when (<= (span-most span) last-place)
              (list (make-mirrored-place name last-place)))
            (when (member list-name (span-inside span) :test #'string=)
              (list (make-place-from-end name list-name))))))

(defun draw-place (source span list-name)
  "NIL when the counter may leave the list."
  (let ((places (append (list-near-places source span list-name)
                        (list-far-places source span list-name))))
    (when places
      (choose source places))))

(defun read-item (list-name place)
  (make-expression :text (format nil "~a[~a]" list-name (expression-text place))
                   :work (lambda (state)
                           (aref (read-name state list-name) (work-out place state)))))

(defun widen (expression type)
  "The same number in 64 bits. A negative one keeps its bits."
  (make-expression :text (format nil
                                 (if (is-signed type) "wrap(~a, u64)" "(~a as u64)")
                                 (expression-text expression))
                   :work (lambda (state) (cut-number (work-out expression state) "u64"))))

(defun draw-first-byte (source span list-name count)
  "The factor of the counter and what is added to it, for so many bytes in a row, or NIL."
  (let* ((name-most (span-most span))
         (more (draw-below source 4))
         (ways (append (when (is-inside span list-name (+ more count -1))
                         (list (cons 1 more)))
                       (when (<= (+ (* name-most count) count -1) (find-last-place list-name))
                         (list (cons count 0))))))
    (when ways
      (choose source ways))))

(defun make-raised-place (name more)
  (if (zerop more)
      (read-named name)
      (make-moved-place name "+" more)))

(defun make-byte-places (name factor more count)
  (loop for index below count
        collect (if (= factor 1)
                    (make-raised-place name (+ more index))
                    (make-scaled-place name factor (+ more index)))))

(defun disturb-places (source places spans list-name more)
  "Lets one place hang on another counter, where it stays in the list. All else stays in its row."
  (let ((index (draw-below source (length places)))
        (span (choose source spans)))
    (if (is-inside span list-name (+ more index))
        (loop for place in places
              for number from 0
              collect (if (= number index)
                          (make-raised-place (span-name span) (+ more index))
                          place))
        places)))

(defun print-joined-bytes (list-name places type)
  "The first place holds the lowest byte."
  (format nil "(~{~a~^ | ~})"
          (loop for place in places
                for shift from 0 by 8
                for byte = (format nil "(~a[~a] as ~a)" list-name (expression-text place) type)
                collect (if (zerop shift) byte (format nil "(~a << ~d)" byte shift)))))

(defun draw-joined-bytes (source spans list-name)
  "Some bytes in a row as one number, the lowest or the highest first, or NIL. In some of them a
byte comes from elsewhere."
  (let* ((span (choose source spans))
         (count (choose-one-of source 2 4 4 8))
         (type (if (= count 8) "u64" "u32"))
         (first-byte (draw-first-byte source span list-name count)))
    (when first-byte
      (destructuring-bind (factor . more) first-byte
        (let* ((row (make-byte-places (span-name span) factor more count))
               (upwards (if (is-chosen source 0.3d0)
                            (disturb-places source row spans list-name more)
                            row))
               (places (if (is-chosen source 0.5d0) upwards (reverse upwards))))
          (widen (make-expression
                  :text (print-joined-bytes list-name places type)
                  :work (lambda (state)
                          (loop for place in places
                                for shift from 0 by 8
                                sum (ash (aref (read-name state list-name) (work-out place state))
                                         shift))))
                 type))))))
