;;;; Bytes: the memory of a machine, files, and what a program prints.

(defpackage :octets
  (:use :cl :words)
  (:export #:octets #:make-octets #:read-octets #:read-little #:write-little
           #:output #:make-output #:append-octet #:append-octets #:decode-text))

(in-package :octets)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))
(deftype output () '(and (vector (unsigned-byte 8)) (not simple-array)))

(defun make-octets (size &optional (filler 0))
  (make-array size :element-type '(unsigned-byte 8) :initial-element filler))

(defun read-octets (path)
  "The bytes of a file."
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((data (make-octets (file-length stream))))
      (read-sequence data stream)
      data)))

(declaim (inline check-place read-little write-little))

(defun check-place (data place size)
  (declare (type octets data)
           (type word place))
  (unless (<= (+ place size) (length data))
    (error "~D bytes at ~D do not lie in ~D bytes" size place (length data))))

(defun read-little (data place size)
  "The number in 1, 2 or 4 bytes, the lowest first."
  (declare (type octets data)
           (type word place)
           (type (member 1 2 4) size))

  (check-place data place size)

  (sb-sys:with-pinned-objects (data)
    (let ((start (sb-sys:vector-sap data)))
      (ecase size
        (1 (sb-sys:sap-ref-8 start place))
        (2 (sb-sys:sap-ref-16 start place))
        (4 (sb-sys:sap-ref-32 start place))))))

(defun write-little (data place size value)
  (declare (type octets data)
           (type word place value)
           (type (member 1 2 4) size))

  (check-place data place size)

  (sb-sys:with-pinned-objects (data)
    (let ((start (sb-sys:vector-sap data)))
      (ecase size
        (1 (setf (sb-sys:sap-ref-8 start place) (ldb (byte 8 0) value)))
        (2 (setf (sb-sys:sap-ref-16 start place) (ldb (byte 16 0) value)))
        (4 (setf (sb-sys:sap-ref-32 start place) value))))))

;;; Bytes that come one after another

(defun make-output ()
  (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defun append-octet (output octet)
  (vector-push-extend octet output))

(defun append-octets (output data)
  (loop for octet across data
        do (vector-push-extend octet output)))

(defun decode-text (data)
  "The text in bytes of UTF-8. A byte that fits no letter gives the sign for that."
  (sb-ext:octets-to-string (coerce data 'octets)
                           :external-format '(:utf-8 :replacement #\ufffd)))
