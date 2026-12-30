;;;; A model of the bytes that hold a layout.

(defpackage :layouts-memory
  (:use :cl :octets :word-model :layouts-types)
  (:export #:read-field #:write-field #:write-word-alone))

(in-package :layouts-memory)

(defun find-first-bit (field start)
  "The bit of memory where a field begins, for a layout that starts at the byte."
  (+ (* 8 start) (field-bit field)))

(defun read-field-bits (memory field start)
  (let ((bit (find-first-bit field start))
        (width (field-width field)))
    (if (field-is-big field)
        (read-big (subseq memory (floor bit 8) (floor (+ bit width) 8)))
        (ldb (byte width bit) (read-little memory)))))

(defun read-field (memory field start)
  "The number in a field. A bool is 0 or 1."
  (let ((number (read-field-bits memory field start))
        (width (field-width field)))
    (if (and (is-signed (field-type field)) (logbitp (1- width) number))
        (- number (ash 1 width))
        number)))

(defun write-field (memory field start number)
  (let ((bit (find-first-bit field start))
        (width (field-width field)))
    (if (field-is-big field)
        (replace memory
                 (write-big (ldb (byte width 0) number) (floor width 8))
                 :start1 (floor bit 8))
        (let ((changed (dpb number (byte width bit) (read-little memory))))
          (replace memory (write-little changed (length memory)))))))

(defun write-word-alone (memory field start)
  "Writing 1 to a flag without ordinary fields beside it stores a word that is 0 elsewhere."
  (let ((bit (find-first-bit field start)))
    (replace memory
             (write-little (ash 1 (mod bit 32)) 4)
             :start1 (* 4 (floor bit 32)))))
