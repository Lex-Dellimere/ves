;;;; The types of random expressions, each a form, a name and what the form holds.

(defpackage :expressions-types
  (:use :cl)
  (:export #:kind #:kind-form #:kind-name #:kind-bits #:kind-is-signed #:kind-low #:kind-high
           #:kind-base #:find-base #:kind-item #:kind-count #:kind-plain #:kind-fields
           #:kind-rule #:kind-items #:kind-cases
           #:is-number-kind #:is-list-kind #:is-same-kind #:may-compare
           #:*address-bits* #:*plain-kinds* #:*bool-kind* #:find-plain-kind
           #:make-number-kind #:array-of #:view-of #:bounded-of #:tuple-of #:maybe-of
           #:make-named-array #:make-record-kind #:make-choice-kind
           #:round-to-kind #:bits-above))

(in-package :expressions-types)

(defparameter *address-bits* numbers-model:*address-bits*
  "The width of usize, which the target of a run sets.")

(defstruct (kind (:constructor make-kind (form name &optional detail)))
  form
  name
  detail)

(defstruct number-range
  bits
  is-signed
  low
  high
  ;; NIL unless a rule cuts this kind out of another.
  base)

(defstruct list-shape
  item
  count
  ;; The array that a named array stands for, or NIL.
  plain)

(defstruct record-shape
  fields
  rule)

(defun kind-bits (kind)
  (number-range-bits (kind-detail kind)))

(defun kind-is-signed (kind)
  (number-range-is-signed (kind-detail kind)))

(defun kind-low (kind)
  (number-range-low (kind-detail kind)))

(defun kind-high (kind)
  (number-range-high (kind-detail kind)))

(defun kind-base (kind)
  (number-range-base (kind-detail kind)))

(defun find-base (kind)
  (or (kind-base kind) kind))

(defun kind-item (kind)
  (list-shape-item (kind-detail kind)))

(defun kind-count (kind)
  (list-shape-count (kind-detail kind)))

(defun kind-plain (kind)
  (list-shape-plain (kind-detail kind)))

(defun kind-fields (kind)
  "Each a name and a kind."
  (record-shape-fields (kind-detail kind)))

(defun kind-rule (kind)
  "The places of two fields of which the first may not be larger, or NIL."
  (record-shape-rule (kind-detail kind)))

(defun kind-items (kind)
  (kind-detail kind))

(defun kind-cases (kind)
  "Each a name and the kind it holds, or NIL."
  (kind-detail kind))

(defun is-number-kind (kind)
  (eq (kind-form kind) :number))

(defun is-list-kind (kind)
  (and (member (kind-form kind) '(:array :bounded :view)) t))

(defun make-number-kind (name bits is-signed &key low high base)
  (let ((least (if is-signed (- (ash 1 (1- bits))) 0))
        (most (1- (ash 1 (if is-signed (1- bits) bits)))))
    (make-kind :number
               name
               (make-number-range :bits bits
                                  :is-signed is-signed
                                  :low (or low least)
                                  :high (or high most)
                                  :base base))))

(defun array-of (item count)
  (make-kind :array
             (format nil "[~a; ~d]" (kind-name item) count)
             (make-list-shape :item item :count count)))

(defun make-named-array (name plain)
  (make-kind :array
             name
             (make-list-shape :item (kind-item plain) :count (kind-count plain) :plain plain)))

(defun view-of (item count)
  (make-kind :view
             (format nil "[~a; ..~d]" (kind-name item) count)
             (make-list-shape :item item :count count)))

(defun bounded-of (item count)
  (make-kind :bounded
             (format nil "Bounded<~a, ~d>" (kind-name item) count)
             (make-list-shape :item item :count count)))

(defun tuple-of (items)
  (make-kind :tuple (format nil "(~{~a~^, ~})" (mapcar #'kind-name items)) items))

(defun maybe-of (item)
  (make-kind :choice
             (format nil "Maybe<~a>" (kind-name item))
             (list (cons "Some" item) (cons "Nothing" nil))))

(defun make-record-kind (name fields rule)
  (make-kind :record name (make-record-shape :fields fields :rule rule)))

(defun make-choice-kind (name cases)
  (make-kind :choice name cases))

(defun list-plain-kinds ()
  (loop for (letter is-signed) in '(("u" nil) ("i" t))
        append (loop for bits in '(8 16 32 64)
                     collect (make-number-kind (format nil "~a~d" letter bits) bits is-signed))))

(defparameter *plain-kinds* (coerce (list-plain-kinds) 'vector))

(defparameter *bool-kind* (make-kind :bool "bool"))

(defun find-plain-kind (name)
  (find name *plain-kinds* :key #'kind-name :test #'string=))

(defun is-same-kind (kind wanted)
  "Records, choices and numbers are the same only as one thing, others by their names."
  (or (eq kind wanted)
      (and (not (member (kind-form kind) '(:record :choice :number)))
           (string= (kind-name kind) (kind-name wanted)))))

(defun may-compare (kind &optional is-inside)
  "Whether two values of the kind take == and != as a whole."
  (case (kind-form kind)
    ((:number :bool) is-inside)
    ((:array :bounded :view) (may-compare (kind-item kind) t))
    (:choice (and is-inside (every (lambda (entry) (null (cdr entry))) (kind-cases kind))))
    (t (every (lambda (item) (may-compare item t))
              (if (eq (kind-form kind) :tuple)
                  (kind-items kind)
                  (mapcar #'cdr (kind-fields kind)))))))

(defun round-to-kind (value kind)
  "The value as it wraps around the range of the kind."
  (let ((low (kind-low kind))
        (high (kind-high kind)))
    (if (<= low value high)
        value
        (+ low (mod (- value low) (1+ (- high low)))))))

(defun bits-above (value)
  (1- (ash 1 (integer-length value))))
