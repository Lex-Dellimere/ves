;;;; Records and lists in one function, their parts and their numbers, in Ves and as vectors.

(defpackage :local-copies-places
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines)
  (:export #:layout #:draw-layout #:layout-size #:layout-item-type #:print-types #:find-type-text
           #:list-field-names #:collect-fields #:find-field-start #:find-field-kind
           #:thing #:make-thing #:thing-name #:thing-kind #:thing-changes #:thing-is-own
           #:part #:part-text #:part-kind #:make-whole-part #:draw-parts #:read-part #:write-part
           #:cell #:cell-type #:cell-text #:draw-cell #:read-cell #:write-cell))

(in-package :local-copies-places)

(defparameter *pair-count* 4)

(defstruct layout
  "How many items the list of a record has and of which type, and the order of the fields."
  size
  item-type
  fields)

(defstruct thing
  "A name of the program. Its kind is pack for a whole record, pair, row for a list of numbers or
pairs for a list of records. A thing of the function's own is no parameter."
  name
  kind
  changes
  is-own)

(defstruct part
  "Some numbers of a thing that follow each other in its vector. The start is a function of the
state, since a record in a list may stand at a moving place."
  text
  kind
  name
  start
  count)

(defstruct cell
  "One number of a thing. The place gives its index in the vector."
  text
  type
  name
  place)

(defparameter *field-kinds*
  '(("mark" . :mark) ("list" . :row) ("pair" . :pair) ("pairs" . :pairs)))

(defun draw-layout (source)
  (make-layout :size (choose-one-of source 4 8 8 16)
               :item-type (choose-one-of source "u32" "u32" "u16" "u8" "u64")
               :fields (shuffle source (mapcar #'car *field-kinds*))))

(defun list-field-names (layout)
  "The fields of a pack in their order."
  (layout-fields layout))

(defun find-field-kind (field)
  (cdr (assoc field *field-kinds* :test #'string=)))

(defun find-type-text (layout kind)
  (ecase kind
    (:pack "Pack")
    (:mark "u8")
    (:pair "Pair")
    (:pairs (format nil "[Pair; ~d]" *pair-count*))
    (:row (format nil "[~a; ~d]" (layout-item-type layout) (layout-size layout)))))

(defun print-types (layout)
  (format nil "type Pair: record {
    left: u32
    right: u16
}

type Pack: record {
~{~a~%~}}

"
          (loop for field in (layout-fields layout)
                collect (format nil "    ~a: ~a"
                                field (find-type-text layout (find-field-kind field))))))

(defun count-numbers (layout kind)
  (ecase kind
    (:mark 1)
    (:pair 2)
    (:pairs (* 2 *pair-count*))
    (:row (layout-size layout))
    (:pack (loop for field in (layout-fields layout)
                 sum (count-numbers layout (find-field-kind field))))))

(defun find-field-start (layout field)
  (loop for other in (layout-fields layout)
        until (string= other field)
        sum (count-numbers layout (find-field-kind other))))

(defun collect-fields (layout find-numbers)
  "The vector of a pack. The function gives the numbers of each field by its name."
  (coerce (loop for field in (layout-fields layout)
                append (coerce (funcall find-numbers field) 'list))
          'vector))

(defun make-whole-part (layout thing)
  (make-part :text (thing-name thing)
             :kind (thing-kind thing)
             :name (thing-name thing)
             :start (constantly 0)
             :count (count-numbers layout (thing-kind thing))))

(defun make-field-part (layout thing field)
  (let ((kind (find-field-kind field)))
    (make-part :text (format nil "~a.~a" (thing-name thing) field)
               :kind kind
               :name (thing-name thing)
               :start (constantly (find-field-start layout field))
               :count (count-numbers layout kind))))

(defun draw-place (source size counters)
  "A place in a list, fixed or moving with a counter or with the parameter turn."
  (let ((offset (draw-below source size))
        (factor (choose-one-of source 1 1 3 5))
        (names (cons "turn" counters)))
    (if (is-chosen source 0.35d0)
        (make-expression :text (format nil "~d" offset) :work (constantly offset))
        (let ((name (choose source names)))
          (make-expression :text (format nil "(((~a as usize) *% ~d +% ~d) & ~d)"
                                         name factor offset (1- size))
                           :work (lambda (state)
                                   (mod (+ (* factor (read-name state name)) offset) size)))))))

(defun find-start (part state)
  (funcall (part-start part) state))

(defun draw-listed-pair (source counters pairs)
  "One record of a list of records."
  (let ((place (draw-place source *pair-count* counters)))
    (make-part :text (format nil "~a[~a]" (part-text pairs) (expression-text place))
               :kind :pair
               :name (part-name pairs)
               :start (lambda (state) (+ (find-start pairs state) (* 2 (work-out place state))))
               :count 2)))

(defun list-whole-parts (layout thing)
  "The thing itself and, for a pack, its fields."
  (cons (make-whole-part layout thing)
        (when (eq (thing-kind thing) :pack)
          (loop for field in (layout-fields layout)
                collect (make-field-part layout thing field)))))

(defun draw-parts (source layout counters thing)
  "All parts of a thing, with one drawn record out of each list of records."
  (loop for part in (list-whole-parts layout thing)
        collect part
        when (eq (part-kind part) :pairs)
          collect (draw-listed-pair source counters part)))

(defun read-part (state part)
  (let ((start (find-start part state)))
    (subseq (read-name state (part-name part)) start (+ start (part-count part)))))

(defun write-part (state part numbers)
  (replace (read-name state (part-name part)) numbers :start1 (find-start part state)))

(defun draw-item-cell (source layout counters part)
  (let ((place (draw-place source (layout-size layout) counters)))
    (make-cell :text (format nil "~a[~a]" (part-text part) (expression-text place))
               :type (layout-item-type layout)
               :name (part-name part)
               :place (lambda (state) (+ (find-start part state) (work-out place state))))))

(defparameter *pair-fields* '(("left" "u32" 0) ("right" "u16" 1)))

(defun draw-pair-cell (source part)
  (destructuring-bind (field type offset) (choose source *pair-fields*)
    (make-cell :text (format nil "~a.~a" (part-text part) field)
               :type type
               :name (part-name part)
               :place (lambda (state) (+ (find-start part state) offset)))))

(defun make-mark-cell (part)
  (make-cell :text (part-text part)
             :type "u8"
             :name (part-name part)
             :place (part-start part)))

(defun draw-cell (source layout counters thing)
  (let ((part (choose source (remove-if (lambda (kind) (member kind '(:pack :pairs)))
                                        (draw-parts source layout counters thing)
                                        :key #'part-kind))))
    (ecase (part-kind part)
      (:mark (make-mark-cell part))
      (:pair (draw-pair-cell source part))
      (:row (draw-item-cell source layout counters part)))))

(defun read-cell (state cell)
  (aref (read-name state (cell-name cell)) (funcall (cell-place cell) state)))

(defun write-cell (state cell number)
  (setf (aref (read-name state (cell-name cell)) (funcall (cell-place cell) state))
        (cut-number number (cell-type cell))))
