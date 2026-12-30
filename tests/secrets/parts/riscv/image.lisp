;;;; Reads the ELF file of a RISC-V program for Linux.

(defpackage :riscv-image
  (:use :cl :marked-memory)
  (:export #:image #:image-is-wide #:image-entry #:read-image #:load-image))

(in-package :riscv-image)

(defparameter *loaded-kind* 1)

(defstruct segment
  "So many bytes of the file from its start on go to the place in memory."
  start
  place
  size)

(defstruct image
  bytes
  is-wide
  entry
  segments)

(defun read-number (bytes start size)
  (loop for index below size
        sum (ash (aref bytes (+ start index)) (* 8 index))))

(defun read-segment (bytes start is-wide)
  "NIL for a part that is not loaded."
  (when (= (read-number bytes start 4) *loaded-kind*)
    (if is-wide
        (make-segment :start (read-number bytes (+ start 8) 8)
                      :place (read-number bytes (+ start 16) 8)
                      :size (read-number bytes (+ start 32) 8))
        (make-segment :start (read-number bytes (+ start 4) 4)
                      :place (read-number bytes (+ start 8) 4)
                      :size (read-number bytes (+ start 16) 4)))))

(defun read-segments (bytes table step count is-wide)
  (loop repeat count
        for start from table by step
        for segment = (read-segment bytes start is-wide)
        when segment
          collect segment))

(defun read-image (bytes)
  (if (= (aref bytes 4) 2)
      (make-image :bytes bytes
                  :is-wide t
                  :entry (read-number bytes 24 8)
                  :segments (read-segments bytes
                                           (read-number bytes 32 8)
                                           (read-number bytes 54 2)
                                           (read-number bytes 56 2)
                                           t))
      (make-image :bytes bytes
                  :entry (read-number bytes 24 4)
                  :segments (read-segments bytes
                                           (read-number bytes 28 4)
                                           (read-number bytes 42 2)
                                           (read-number bytes 44 2)
                                           nil))))

(defun load-image (image memory)
  "Puts the loaded parts of the file where they belong."
  (dolist (segment (image-segments image))
    (dotimes (index (segment-size segment))
      (write-byte-at memory
                     (+ (segment-place segment) index)
                     (aref (image-bytes image) (+ (segment-start segment) index))
                     nil))))
