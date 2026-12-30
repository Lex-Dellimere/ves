;;;; CBOR of RFC 8949 for whole numbers, bytes, texts, lists and maps.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))

(defpackage :cbor
  (:use :cl :octets)
  (:export #:encode-value #:encode-head))

(in-package :cbor)

(defun encode-head (kind number)
  "The start of an item of a major type."
  (if (< number 24)
      (vector (+ (* 32 kind) number))
      (loop for size in '(1 2 4 8)
            for code from 24
            when (< number (expt 256 size))
              return (join-octets (vector (+ (* 32 kind) code)) (write-big number size))
            finally (error "~D is too large" number))))

(defun encode-pair (pair)
  (join-octets (encode-value (car pair)) (encode-value (cdr pair))))

(defun encode-value (value)
  "A list is (:list value ...), a map is (:map (key . value) ...) and :null stands for nothing."
  (etypecase value
    ((eql :null) (vector #xF6))
    ((integer 0) (encode-head 0 value))
    (integer (encode-head 1 (- -1 value)))
    (octets (join-octets (encode-head 2 (length value)) value))
    (string (let ((text (encode-text value)))
              (join-octets (encode-head 3 (length text)) text)))
    ((cons (eql :list)) (join-octets (encode-head 4 (length (rest value)))
                                     (join-list (mapcar #'encode-value (rest value)))))
    ((cons (eql :map)) (join-octets (encode-head 5 (length (rest value)))
                                    (join-list (mapcar #'encode-pair (rest value)))))))

(provide :cbor)
