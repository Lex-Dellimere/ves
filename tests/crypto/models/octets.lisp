;;;; Lists of bytes, and the numbers and texts that they stand for.

(defpackage :octets
  (:use :cl)
  (:export #:octets #:make-octets #:join-octets #:join-list #:split-octets #:xor-octets
           #:read-little #:read-big #:write-little #:write-big #:write-wide
           #:parse-hex #:print-hex #:encode-text #:make-range #:flip-bit))

(in-package :octets)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun make-octets (size &optional (filling 0))
  (make-array size :element-type '(unsigned-byte 8) :initial-element filling))

(defun octets (&rest numbers)
  (coerce numbers 'octets))

(defun make-range (size &optional (first 0))
  "The bytes that count up from first."
  (let ((octets (make-octets size)))
    (dotimes (index size octets)
      (setf (aref octets index) (+ first index)))))

(defun join-list (parts)
  (let ((joined (make-octets (reduce #'+ parts :key #'length)))
        (place 0))
    (dolist (part parts joined)
      (replace joined part :start1 place)
      (incf place (length part)))))

(defun join-octets (&rest parts)
  (join-list parts))

(defun split-octets (octets size)
  "Pieces of the given size in a list. The last one may be shorter."
  (loop for start from 0 below (length octets) by size
        collect (subseq octets start (min (+ start size) (length octets)))))

(defun xor-octets (one two)
  "As many bytes as the shorter list has."
  (map 'octets #'logxor one two))

(defun flip-bit (octets bit)
  "A copy with one bit changed. Bit 0 is the lowest one of the first byte."
  (let ((changed (copy-seq octets)))
    (multiple-value-bind (place shift) (floor bit 8)
      (setf (aref changed place) (logxor (aref changed place) (ash 1 shift))))

    changed))

(defun read-little (octets)
  (loop for octet across octets
        for shift from 0 by 8
        sum (ash octet shift)))

(defun read-big (octets)
  (reduce (lambda (number octet) (logior (ash number 8) octet)) octets :initial-value 0))

(defun write-little (number size)
  (assert (<= (integer-length number) (* 8 size)))

  (let ((octets (make-octets size)))
    (dotimes (index size octets)
      (setf (aref octets index) (ldb (byte 8 (* 8 index)) number)))))

(defun write-big (number size)
  (nreverse (write-little number size)))

(defun write-wide (&rest numbers)
  "8 bytes for each number, the highest one first."
  (join-list (loop for number in numbers
                   collect (write-big number 8))))

(defun parse-hex (text)
  (let ((octets (make-octets (floor (length text) 2))))
    (dotimes (index (length octets) octets)
      (let ((start (* 2 index)))
        (setf (aref octets index)
              (parse-integer text :start start :end (+ start 2) :radix 16))))))

(defun print-hex (octets)
  (format nil "~(~{~2,'0x~}~)" (coerce octets 'list)))

(defun encode-text (text)
  (coerce (sb-ext:string-to-octets text :external-format :utf-8) 'octets))

(provide :octets)
