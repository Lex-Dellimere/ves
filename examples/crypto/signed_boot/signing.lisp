;;;; Makes what a slot in flash holds: a manifest, its signature from OpenSSL, and the image.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(defpackage :signing
  (:use :cl :ves-base)
  (:export #:bytes #:join-bytes #:write-number #:find-image #:sign-image))

(in-package :signing)

(deftype bytes () '(simple-array (unsigned-byte 8) (*)))

(defconstant +image-place+ 512)
(defconstant +loaded-part+ 1)

(defparameter *vendor* "A TEST OF SIGNED")
(defparameter *class* "FEATHER F405 ...")

(defparameter *key-start* '(#x30 #x2E 2 1 0 #x30 5 6 3 #x2B #x65 #x70 4 #x22 4 #x20)
  "What stands in front of the seed of an Ed25519 key in a file, RFC 8410 section 7.")

(defun join-bytes (&rest parts)
  (apply #'concatenate 'bytes parts))

(defun write-number (number size)
  "Lowest byte first."
  (coerce (loop for index below size
                collect (ldb (byte 8 (* 8 index)) number))
          'bytes))

(defun read-number (bytes place size)
  (loop for index below size
        sum (ash (aref bytes (+ place index)) (* 8 index))))

(defun ask-openssl (words &optional (input (join-bytes)))
  "The bytes that OpenSSL prints."
  (let ((outcome (run-program (cons "openssl" words) :input input :form :bytes)))
    (unless (has-succeeded outcome)
      (error "OpenSSL stops: ~A" (decode-text (outcome-errors outcome))))

    (outcome-output outcome)))

(defun compute-digest (bytes)
  (ask-openssl '("dgst" "-sha256" "-binary") bytes))

(defparameter *test-seed* (compute-digest (encode-text "a test key, never for a product")))

(defun sign-bytes (bytes seed)
  "The Ed25519 signature under the key of a seed."
  (with-work-folder (folder)
    (let ((key (join-path folder "key"))
          (message (join-path folder "message")))
      (write-bytes key (join-bytes *key-start* seed))
      (write-bytes message bytes)
      (ask-openssl (list "pkeyutl" "-sign" "-rawin" "-keyform" "DER" "-inkey" key
                         "-in" message)))))

(defun list-loaded-parts (program)
  "Pairs of an address and the bytes that a program for a 32 bit chip puts there."
  (loop with table = (read-number program 28 4)
        with size = (read-number program 42 2)
        for index below (read-number program 44 2)
        for row = (+ table (* index size))
        for start = (read-number program (+ row 4) 4)
        for length = (read-number program (+ row 16) 4)
        when (and (= (read-number program row 4) +loaded-part+) (plusp length))
          collect (cons (read-number program (+ row 12) 4)
                        (subseq program start (+ start length)))))

(defun find-image (program)
  "The bytes that a program puts into flash, from its first address on."
  (let* ((parts (list-loaded-parts program))
         (start (reduce #'min parts :key #'car))
         (end (loop for (place . bytes) in parts
                    maximize (+ place (length bytes))))
         (image (make-array (- end start) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for (place . bytes) in parts
          do (replace image bytes :start1 (- place start)))

    image))

(defun make-manifest (image slot release security-version)
  "The 128 bytes that BootManifest of the library reads."
  (join-bytes (encode-text "VESB")
              (write-number 1 2)
              (write-number 1 2)
              (encode-text *vendor*)
              (encode-text *class*)
              (write-number security-version 4)
              (write-number (length image) 4)
              (write-number (+ slot +image-place+) 8)
              (write-number 0 4)
              (write-number release 4)
              (compute-digest image)
              (write-number 0 32)))

(defun sign-image (image &key slot release (security-version 0) (seed *test-seed*))
  "The bytes of a slot. The two words for the marks behind the signature stay blank."
  (let* ((manifest (make-manifest image slot release security-version))
         (head (join-bytes manifest (sign-bytes manifest seed)))
         (blank (make-array (- +image-place+ (length head)) :initial-element #xFF)))
    (join-bytes head blank image)))

(provide :signing)
