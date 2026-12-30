;;;; A bucket of bytes that fills from a descriptor and gives its content back whole or in lines.

(defpackage :ves-base/buckets
  (:use :cl)
  (:export #:bytes #:make-bytes #:bucket #:make-bucket #:make-bucket-for #:bucket-size
           #:fill-bucket #:drop-content #:take-content #:take-line #:write-part #:decode-part))

(in-package :ves-base/buckets)

(deftype bytes () '(simple-array (unsigned-byte 8) (*)))

(deftype index () '(integer 0 #.(floor most-positive-fixnum 4)))

(defconstant first-size 65536)
(defconstant most-room (* 1024 1024))
(defconstant newline-byte 10)

(defun make-bytes (size)
  (make-array size :element-type '(unsigned-byte 8) :initial-element 0))

(defstruct bucket
  (bytes (make-bytes first-size) :type bytes)
  (start 0 :type index)
  (searched 0 :type index)
  (end 0 :type index))

(defun make-bucket-for (size)
  "A bucket that takes so many bytes without growing."
  (make-bucket :bytes (make-bytes (+ size (min (max size 4096) most-room)))))

(defun bucket-size (bucket)
  (- (bucket-end bucket) (bucket-start bucket)))

(defun move-content (bucket target)
  (let ((start (bucket-start bucket)))
    (replace target (bucket-bytes bucket) :start2 start :end2 (bucket-end bucket))
    (setf (bucket-bytes bucket) target)
    (decf (bucket-end bucket) start)
    (decf (bucket-searched bucket) start)
    (setf (bucket-start bucket) 0)))

(defun make-room (bucket)
  "Leaves half of the bucket free, or at least 1 MB, so that a large one does not double early."
  (let* ((bytes (bucket-bytes bucket))
         (size (length bytes))
         (room (min (floor size 2) most-room)))
    (cond ((<= (bucket-end bucket) (- size room)))
          ((<= (bucket-size bucket) (- size room)) (move-content bucket bytes))
          (t (move-content bucket (make-bytes (* 2 size)))))))

(defun read-into (descriptor bytes start)
  (sb-sys:with-pinned-objects (bytes)
    (sb-posix:read descriptor
                   (sb-sys:sap+ (sb-sys:vector-sap bytes) start)
                   (- (length bytes) start))))

(defun fill-bucket (bucket descriptor)
  "Reads once. Returns how many bytes came, and 0 is the end."
  (make-room bucket)

  (let ((count (read-into descriptor (bucket-bytes bucket) (bucket-end bucket))))
    (incf (bucket-end bucket) count)

    count))

(defun write-part (descriptor bytes start end)
  "Writes once. Returns how many bytes went."
  (sb-sys:with-pinned-objects (bytes)
    (sb-posix:write descriptor (sb-sys:sap+ (sb-sys:vector-sap bytes) start) (- end start))))

(defun drop-content (bucket)
  (setf (bucket-start bucket) 0)
  (setf (bucket-searched bucket) 0)
  (setf (bucket-end bucket) 0))

(defun take-content (bucket)
  (prog1 (subseq (bucket-bytes bucket) (bucket-start bucket) (bucket-end bucket))
    (drop-content bucket)))

(defun decode-any (bytes start end)
  (coerce (sb-ext:octets-to-string bytes
                                   :external-format '(:utf-8 :replacement #\ufffd)
                                   :start start
                                   :end end)
          '(simple-array character (*))))

(defun decode-part (bytes start end)
  "Bytes that are no UTF-8 become the character U+FFFD."
  (declare (type bytes bytes)
           (type index start end)
           (optimize speed))

  (let ((text (make-string (- end start))))
    (loop for from of-type index from start below end
          for to of-type index from 0
          for byte = (aref bytes from)
          do (when (> byte 127)
               (return-from decode-part (decode-any bytes start end)))

             (setf (schar text to) (code-char byte)))

    text))

(defun find-newline (bytes start end)
  (declare (type bytes bytes)
           (type index start end)
           (optimize speed))

  (loop for place of-type index from start below end
        when (= (aref bytes place) newline-byte)
          return place))

(defun take-line (bucket &key is-last)
  "The next line without its end, or NIL if no whole line is there. The last one may lack its end."
  (let* ((bytes (bucket-bytes bucket))
         (start (bucket-start bucket))
         (end (bucket-end bucket))
         (place (find-newline bytes (bucket-searched bucket) end)))
    (cond (place
           (setf (bucket-start bucket) (1+ place))
           (setf (bucket-searched bucket) (1+ place))
           (decode-part bytes start place))
          ((and is-last (< start end))
           (drop-content bucket)
           (decode-part bytes start end))
          (t
           (setf (bucket-searched bucket) end)
           nil))))
