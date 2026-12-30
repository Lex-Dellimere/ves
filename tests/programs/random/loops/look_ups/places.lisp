;;;; Places in a list that follow from the number of the round, and items that they lead to.

(defpackage :look-up-places
  (:use :cl :ves-base/seeded-random :more-random :word-model)
  (:import-from :routines #:make-expression #:expression-text #:work-out #:read-name)
  (:export #:*list-length* #:*last-round* #:table #:make-table #:table-name #:table-type
           #:table-items #:draw-table #:print-table #:draw-place #:draw-item #:draw-look-up))

(in-package :look-up-places)

(defparameter *list-length* 24)

(defparameter *last-round* 20)

(defstruct table
  name
  type
  items)

;;; The tables

(defun draw-table (source name)
  (let ((type (choose-one-of source "u8" "u8" "u16" "u32"))
        (size (choose-one-of source 8 16 16 37 64)))
    (make-table :name name
                :type type
                :items (coerce (loop repeat size
                                     collect (draw-inclusive source 0 (find-most type)))
                               'vector))))

(defun print-table (table)
  (format nil "~a: [~a; ~d] = [~%~{    ~a,~%~}]~%~%"
          (table-name table)
          (table-type table)
          (length (table-items table))
          (coerce (table-items table) 'list)))

;;; The places

(defun draw-settled-place (source)
  "A place that is a number as soon as the round is known."
  (let ((factor (draw-inclusive source 2 11))
        (more (draw-inclusive source 0 40)))
    (ecase (draw-below source 6)
      (0 (make-expression :text (format nil "(at * ~d) % ~d" factor *list-length*)
                          :work (lambda (state)
                                  (mod (* (read-name state "at") factor) *list-length*))))
      (1 (make-expression :text (format nil "((at * ~d) + ~d) % ~d" factor more *list-length*)
                          :work (lambda (state)
                                  (mod (+ (* (read-name state "at") factor) more)
                                       *list-length*))))
      (2 (make-expression :text (format nil "(at ^ ~d) % ~d" more *list-length*)
                          :work (lambda (state)
                                  (mod (logxor (read-name state "at") more) *list-length*))))
      (3 (make-expression :text (format nil "((at << 2) | ~d) % ~d" more *list-length*)
                          :work (lambda (state)
                                  (mod (logior (ash (read-name state "at") 2) more)
                                       *list-length*))))
      (4 (make-expression :text (format nil "~d - at" (1- *list-length*))
                          :work (lambda (state)
                                  (- (1- *list-length*) (read-name state "at")))))
      (5 (make-expression :text "at"
                          :work (lambda (state) (read-name state "at")))))))

(defun draw-moving-place (source)
  "A place that an outer loop moves too."
  (let ((factor (draw-inclusive source 1 9)))
    (make-expression :text (format nil "(at + (turn * ~d)) % ~d" factor *list-length*)
                     :work (lambda (state)
                             (mod (+ (read-name state "at") (* (read-name state "turn") factor))
                                  *list-length*)))))

(defun draw-place (source)
  (if (is-chosen source 0.85d0)
      (draw-settled-place source)
      (draw-moving-place source)))

;;; The items

(defun draw-item (source)
  "An item of the list that the function gets, or of the one that it writes."
  (let ((name (choose-one-of source "source" "source" "kept"))
        (place (draw-place source)))
    (make-expression :text (format nil "~a[~a]" name (expression-text place))
                     :work (lambda (state)
                             (aref (read-name state name) (work-out place state))))))

(defun draw-key (source)
  "What chooses the item of a table: an item of a list, or the sum so far."
  (if (is-chosen source 0.75d0)
      (draw-item source)
      (make-expression :text "sum"
                       :work (lambda (state) (read-name state "sum")))))

(defun draw-look-up (source tables)
  "An item of a table, whose place depends on what the loop has read."
  (let* ((table (choose source tables))
         (items (table-items table))
         (key (draw-key source))
         (mask (draw-inclusive source 0 63)))
    (make-expression :text (format nil "~a[(wrap(~a, u32) ^ ~d) % ~d]"
                                   (table-name table) (expression-text key) mask (length items))
                     :work (lambda (state)
                             (aref items
                                   (mod (logxor (ldb (byte 32 0) (work-out key state)) mask)
                                        (length items)))))))
