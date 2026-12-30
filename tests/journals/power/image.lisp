;;;; The entry of an ELF file, and where its memory stands and what it holds at a start.

(in-package :journal-power)

(defconstant +loaded-segment+ 1)
(defconstant +writable-segment+ 2)

(defun read-little (data at size)
  (loop for i below size
        sum (ash (aref data (+ at i)) (* 8 i))))

(defstruct image
  entry
  start
  memory)

(defstruct segment
  kind
  flags
  offset
  start
  held
  whole)

(defun read-segment (data at is-wide)
  (flet ((word (place) (read-little data (+ at place) 4))
         (long (place) (read-little data (+ at place) 8)))
    (if is-wide
        (make-segment :kind (word 0)
                      :flags (word 4)
                      :offset (long 8)
                      :start (long 16)
                      :held (long 32)
                      :whole (long 40))
        (make-segment :kind (word 0)
                      :offset (word 4)
                      :start (word 8)
                      :held (word 16)
                      :whole (word 20)
                      :flags (word 24)))))

(defun list-segments (data is-wide)
  (let ((table (if is-wide (read-little data 32 8) (read-little data 28 4)))
        (size (read-little data (if is-wide 54 42) 2))
        (count (read-little data (if is-wide 56 44) 2)))
    (loop for i below count
          collect (read-segment data (+ table (* i size)) is-wide))))

(defun is-writable-load (segment)
  (and (= (segment-kind segment) +loaded-segment+)
       (logtest (segment-flags segment) +writable-segment+)))

(defun read-image (path)
  (let* ((data (read-bytes path))
         (is-wide (= (aref data 4) 2))
         (entry (read-little data 24 (if is-wide 8 4)))
         (segment (find-if #'is-writable-load (list-segments data is-wide))))
    (if segment
        (let* ((offset (segment-offset segment))
               (held (segment-held segment))
               (memory (make-filled (segment-whole segment) 0)))
          (replace memory data :start2 offset :end2 (+ offset held))

          (make-image :entry entry :start (segment-start segment) :memory memory))
        (make-image :entry entry :start 0 :memory (make-filled 0 0)))))
