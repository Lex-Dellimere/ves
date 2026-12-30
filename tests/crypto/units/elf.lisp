;;;; The parts of an ELF file for a processor of 32 bits that is little-endian.

(require :octets (merge-pathnames "../models/octets.lisp" *load-truename*))

(defpackage :elf
  (:use :cl :octets)
  (:export #:read-number #:find-entry #:segment #:segment-address #:segment-octets
           #:segment-size #:list-segments #:find-code-range))

(in-package :elf)

(defconstant +loaded+ 1)
(defconstant +code-flag+ 2)

(defstruct segment
  "size counts the bytes in memory. Those behind the bytes of the file are zeros."
  address octets size)

(defun read-number (image place size)
  (read-little (subseq image place (+ place size))))

(defun find-entry (image)
  (read-number image 24 4))

(defun list-rows (image table-place size-place count-place)
  "Where each row of a table starts."
  (loop with table = (read-number image table-place 4)
        with size = (read-number image size-place 2)
        for index below (read-number image count-place 2)
        collect (+ table (* index size))))

(defun list-segments (image)
  "The parts that are loaded."
  (loop for row in (list-rows image 28 42 44)
        for start = (read-number image (+ row 4) 4)
        for held = (read-number image (+ row 16) 4)
        when (= (read-number image row 4) +loaded+)
          collect (make-segment :address (read-number image (+ row 8) 4)
                                :octets (subseq image start (+ start held))
                                :size (read-number image (+ row 20) 4))))

(defun find-code-range (image)
  "The first address of the machine code, and the one behind the last."
  (loop for row in (list-rows image 32 46 48)
        for address = (read-number image (+ row 12) 4)
        when (and (= (read-number image (+ row 4) 4) +loaded+)
                  (logbitp +code-flag+ (read-number image (+ row 8) 4)))
          return (values address (+ address (read-number image (+ row 20) 4)))
        finally (error "the program has no code")))

(provide :elf)
