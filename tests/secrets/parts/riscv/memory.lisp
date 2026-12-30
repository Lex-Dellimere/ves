;;;; Memory in which each byte may have a mark that it was made from the input.

(defpackage :marked-memory
  (:use :cl)
  (:export #:memory #:make-memory #:read-byte-at #:write-byte-at #:load-number #:store-number))

(in-package :marked-memory)

(defparameter *page-size* 4096)

(defstruct page
  (bytes (make-array *page-size* :element-type '(unsigned-byte 8) :initial-element 0))
  (marks (make-array *page-size* :element-type 'bit :initial-element 0)))

(defstruct memory
  (pages (make-hash-table)))

(defun find-page (memory page-number)
  "Memory that nobody wrote to is 0 and has no marks."
  (or (gethash page-number (memory-pages memory))
      (setf (gethash page-number (memory-pages memory)) (make-page))))

(defun read-byte-at (memory place)
  "The byte, and as the second value whether it has a mark."
  (multiple-value-bind (page-number offset) (floor place *page-size*)
    (let ((page (find-page memory page-number)))
      (values (aref (page-bytes page) offset)
              (= 1 (aref (page-marks page) offset))))))

(defun write-byte-at (memory place byte is-marked)
  (multiple-value-bind (page-number offset) (floor place *page-size*)
    (let ((page (find-page memory page-number)))
      (setf (aref (page-bytes page) offset) byte)
      (setf (aref (page-marks page) offset) (if is-marked 1 0)))))

(defun load-number (memory place size)
  "The number in so many bytes, the lowest first, and whether one of them has a mark."
  (let ((number 0)
        (has-mark nil))
    (dotimes (index size (values number has-mark))
      (multiple-value-bind (byte is-marked) (read-byte-at memory (+ place index))
        (setf number (logior number (ash byte (* 8 index))))
        (setf has-mark (or has-mark is-marked))))))

(defun store-number (memory place size number is-marked)
  (dotimes (index size)
    (write-byte-at memory (+ place index) (ldb (byte 8 (* 8 index)) number) is-marked)))
