;;;; Reads the numbers and names in what the parser and the reader print, a line for each node.

(defpackage :ves-editors/listings
  (:use :cl :ves-base)
  (:export #:octets #:make-names #:read-number #:read-name #:find-line-end #:join-octets
           #:is-ascii))

(in-package :ves-editors/listings)

(deftype octets ()
  '(simple-array (unsigned-byte 8) (*)))

(defconstant +space+ 32)
(defconstant +newline+ 10)
(defconstant +zero+ 48)

(defun make-names ()
  "Keeps one text for each name, since a listing repeats a few names a million times."
  (make-hash-table :test 'equal))

(defun find-line-end (listing start)
  "The place of the newline that ends the line, or the end of the listing."
  (declare (type octets listing) (type fixnum start) (optimize speed))

  (or (position +newline+ listing :start start) (length listing)))

(defun read-number (listing start)
  "The number that starts here, and the place behind the space or newline that ends it."
  (declare (type octets listing) (type fixnum start) (optimize speed))

  (loop with number of-type (unsigned-byte 64) = 0
        for place of-type fixnum from start below (length listing)
        for digit of-type fixnum = (- (aref listing place) +zero+)
        while (<= 0 digit 9)
        do (setf number (+ (* number 10) digit))
        finally (return (values number (1+ place)))))

(defun read-name (names listing start end)
  "The text between two places."
  (declare (type octets listing) (type fixnum start end))

  (let ((name (decode-text (subseq listing start end))))
    (or (gethash name names)
        (setf (gethash name names) name))))

(defun join-octets (pieces)
  (let ((joined (make-array (reduce #'+ pieces :key #'length) :element-type '(unsigned-byte 8)))
        (place 0))
    (dolist (piece pieces joined)
      (replace joined piece :start1 place)
      (incf place (length piece)))))

(defun is-ascii (bytes)
  (declare (type octets bytes) (optimize speed))

  (every (lambda (byte) (< byte 128)) bytes))
