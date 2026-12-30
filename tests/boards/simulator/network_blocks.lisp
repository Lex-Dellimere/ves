;;;; Blocks of the USB class CDC-NCM 1.0, laid out as the driver cdc_ncm of Linux does.

(defpackage :network-blocks
  (:use :cl :octets :core-state)
  (:export #:+largest-block+ #:+packet-size+ #:+longest-frame+ #:+most-padding+ #:+front-size+
           #:+entries+ #:pack-frames #:unpack-frames))

(in-package :network-blocks)

(defconstant +block-mark+ #x484D434E "The letters NCMH.")
(defconstant +table-mark+ #x304D434E "The letters NCM0.")
(defconstant +largest-block+ 2048)
(defconstant +packet-size+ 64)
(defconstant +block-front+ 12)
(defconstant +table-front+ 8)
(defconstant +entry-size+ 4)
(defconstant +entries+ 41)
(defconstant +table-size+ (+ +table-front+ (* +entries+ +entry-size+)))
(defconstant +front-size+ (+ +block-front+ +table-size+))
(defconstant +most-padding+ 3)
(defconstant +longest-frame+ 1514)

;;; Blocks for the board

(defun append-zeros (output count)
  (append-octets output (make-octets count)))

(defun end-block (output)
  "Linux never ends a block with a full packet, except at the largest size."
  (let ((size (length output)))
    (cond ((> size (- +largest-block+ (* 3 +packet-size+)))
           (append-zeros output (- +largest-block+ size)))
          ((zerop (mod size +packet-size+)) (append-zeros output 1)))))

(defun append-frame (output frame)
  "Gives where the frame stands, so that its packet begins at a word."
  (append-zeros output (mod (- 2 (length output)) 4))

  (let ((place (length output)))
    (append-octets output frame)
    place))

(defun write-front (data number)
  (write-little data 0 4 +block-mark+)
  (write-little data 4 2 +block-front+)
  (write-little data 6 2 (ldb (byte 16 0) number))
  (write-little data 8 2 (length data))
  (write-little data 10 2 +block-front+))

(defun write-table (data frames places)
  (write-little data +block-front+ 4 +table-mark+)
  (write-little data (+ +block-front+ 4) 2 +table-size+)

  (loop for frame in frames
        for place in places
        for entry from (+ +block-front+ +table-front+) by +entry-size+
        do (write-little data entry 2 place)
           (write-little data (+ entry 2) 2 (length frame))))

(defun pack-frames (frames number)
  "The block with this number, which holds the frames."
  (let ((output (make-output)))
    (append-zeros output +front-size+)

    (let ((places (loop for frame in frames
                        collect (append-frame output frame))))
      (end-block output)

      (let ((data (coerce output 'octets)))
        (write-front data number)
        (write-table data frames places)
        data))))

;;; Blocks from the board, which stop the run at a field that breaks the standard

(defun find-frame (data first count)
  (unless (and (<= (+ first count) (length data))
               (zerop (mod (+ first 14) 4))
               (< 14 count (1+ +longest-frame+)))
    (stop-run "a frame of ~D bytes stands at ~D of ~D" count first (length data)))

  (subseq data first (+ first count)))

(defun check-table (data table)
  (unless (and (zerop (mod table 4))
               (<= (+ table +table-front+ (* 2 +entry-size+)) (length data)))
    (stop-run "the table at ~D of a block of ~D bytes is in a wrong place" table (length data)))

  (let ((size (read-little data (+ table 4) 2)))
    (unless (and (= (read-little data table 4) +table-mark+)
                 (>= size 16)
                 (zerop (mod size 4))
                 (<= (+ table size) (length data)))
      (stop-run "the board sends a damaged table"))))

(defun read-table (data table)
  "The frames of one table and the place of the next table."
  (check-table data table)

  (loop with end = (+ table (read-little data (+ table 4) 2))
        for entry from (+ table +table-front+) below end by +entry-size+
        for first = (read-little data entry 2)
        for count = (read-little data (+ entry 2) 2)
        when (or (zerop first) (zerop count))
          return (values frames (read-little data (+ table 6) 2))
        collect (find-frame data first count) into frames
        finally (stop-run "a table has no end")))

(defun write-digits (data)
  (format nil "~(~{~2,'0x~}~)" (coerce data 'list)))

(defun check-front (data)
  (when (< (length data) +block-front+)
    (stop-run "the board sends a block of ~D bytes" (length data)))

  (unless (and (= (read-little data 0 4) +block-mark+)
               (= (read-little data 4 2) +block-front+)
               (= (read-little data 8 2) (length data)))
    (stop-run "the board sends a damaged block: ~A"
              (write-digits (subseq data 0 (min 32 (length data)))))))

(defun unpack-frames (data)
  (check-front data)

  (loop with table = (read-little data 10 2)
        until (zerop table)
        append (multiple-value-bind (frames next) (read-table data table)
                 (setf table next)
                 frames)))
