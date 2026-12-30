;;;; XTS, key wrap and AES decryption against RFC 3394 and OpenSSL.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../models/openssl_digests.lisp" *load-truename*))

(defpackage :storage-group
  (:use :cl :octets :questions :groups :seeded-random :openssl-ciphers :openssl-digests))

(in-package :storage-group)

(defconstant +decrypt+ 1)
(defconstant +seal-sector+ 2)
(defconstant +open-sector+ 3)
(defconstant +wrap+ 4)
(defconstant +unwrap+ 5)
(defconstant +long-sector+ 6)

(defparameter *plain* (parse-hex "00112233445566778899aabbccddeeff"))

(defparameter *refused* (encode-text "refused"))

;;; FIPS 197, appendix C.
(defparameter *published-blocks*
  '((16 "69c4e0d86a7b0430d8cdb78070b4c55a")
    (32 "8ea2b7ca516745bfeafc49904b496089")))

;;; RFC 3394, sections 4.1, 4.3 and 4.6.
(defparameter *published-wraps*
  '((16 16 "1fa68b0a8112b447aef34bd8fb5a7b829d3e862371d2cfe5")
    (32 16 "64e8c3f9ce0f5ba263e9777905818a2a93c8191e7d6e8ae7")
    (32 32 "28c9f404c4b810f4cbccb35cfb87f8263f5786e2d80ed326cbc7f0e71a99f43bfb988b9b7a02dd21")))

(defparameter *sector-numbers*
  (list 0 1 255 256 (1- (expt 2 32)) (expt 2 32) (expt 2 63) (1- (expt 2 64))))

(defparameter *sector-sizes* '(16 32 48 64 80 128 512 528 4096 4160))

(defparameter *secret-sizes* '(16 32 40 64))

(defun seal-sector (keys number sector)
  (let ((name (format nil "AES-~D-XTS" (* 4 (length keys)))))
    (encrypt-octets name keys (write-little number 16) sector)))

(defun draw-key (source index)
  "A key of 16 bytes for an even index and of 32 for an odd one."
  (draw-bytes source (if (evenp index) 16 32)))

(defun list-blocks (source)
  (append
   (loop for (size sealed) in *published-blocks*
         for blocks = (join-octets (parse-hex sealed) (parse-hex sealed))
         collect (make-question (format nil "FIPS 197 C back, key ~D" size)
                                +decrypt+
                                (list (make-range size) blocks)
                                (join-octets *plain* *plain*)))
   (loop for index below 200
         for key = (draw-key source index)
         for blocks = (draw-bytes source 32)
         collect (make-question (format nil "AES back ~D" index)
                                +decrypt+
                                (list key (encrypt-blocks key blocks))
                                blocks))))

(defun choose-sector-number (source index)
  (if (< index 80)
      (elt *sector-numbers* (mod index 8))
      (draw-below source (expt 2 64))))

(defun list-drawn-sectors (source)
  (loop for index below 160
        for keys = (draw-bytes source (if (evenp index) 32 64))
        for number = (choose-sector-number source index)
        for sector = (draw-bytes source (elt *sector-sizes* (mod index 10)))
        for place = (write-big number 8)
        for sealed = (seal-sector keys number sector)
        collect (make-question (format nil "sector out ~D" index)
                               +seal-sector+ (list keys place sector) sealed)
        collect (make-question (format nil "sector in ~D" index)
                               +open-sector+ (list keys place sealed) sector)))

(defun list-equal-keys (source)
  "Two equal keys are refused, and two that differ in one bit are not."
  (loop with place = (make-octets 8)
        with sector = (make-octets 32)
        for size in '(16 32)
        for half = (draw-bytes source size)
        for same = (join-octets half half)
        for almost = (draw-damaged source same)
        collect (make-question (format nil "equal keys ~D" size)
                               +seal-sector+ (list same place sector) *refused*)
        collect (make-question (format nil "keys one bit apart ~D" size)
                               +seal-sector+ (list almost place sector)
                               (seal-sector almost 0 sector))))

(defun list-published-wraps ()
  (loop with whole = (join-octets *plain* (make-range 16))
        for (key-size size wanted) in *published-wraps*
        for key = (make-range key-size)
        for secret = (subseq whole 0 size)
        for wrapped = (parse-hex wanted)
        collect (make-question (format nil "RFC 3394 key ~D secret ~D" key-size size)
                               +wrap+ (list key secret) wrapped)
        collect (make-question (format nil "RFC 3394 back ~D ~D" key-size size)
                               +unwrap+ (list key wrapped) secret)))

(defun list-drawn-wraps (source)
  (loop for index below 160
        for key = (draw-key source index)
        for secret = (draw-bytes source (elt *secret-sizes* (mod (floor index 2) 4)))
        for wrapped = (wrap-key key secret)
        collect (make-question (format nil "wrap ~D" index) +wrap+ (list key secret) wrapped)
        collect (make-question (format nil "unwrap ~D" index) +unwrap+ (list key wrapped) secret)
        collect (make-question (format nil "unwrap changed ~D" index)
                               +unwrap+ (list key (draw-damaged source wrapped)) *refused*)
        collect (make-question (format nil "unwrap other ~D" index)
                               +unwrap+ (list (draw-damaged source key) wrapped) *refused*)))

(defun refuse-first-value (name start)
  (let ((key (make-range 32)))
    (make-question name +unwrap+ (list key (wrap-key key *plain* start)) *refused*)))

(defun list-first-values ()
  "Secrets wrapped after the right first value, and after wrong ones."
  (let* ((key (make-range 32))
         (right (make-octets 8 #xA6))
         (half (subseq right 0 4)))
    (append (list (make-question "the right first value"
                                 +unwrap+ (list key (wrap-key key *plain*)) *plain*))
            (loop for bit below 64
                  for start = (write-big (logxor (read-big right) (ash 1 bit)) 8)
                  collect (refuse-first-value (format nil "first value, bit ~D" bit) start))
            (loop for bit below 32
                  for wrong = (write-big (logxor (read-big half) (ash 1 bit)) 4)
                  for name = (format nil "first value, bit ~D of both halves" bit)
                  collect (refuse-first-value name (join-octets wrong wrong))))))

(defun list-largest-wraps (source)
  (loop for key-size in '(16 32)
        for key = (draw-bytes source key-size)
        for secret = (draw-bytes source 512)
        for wrapped = (wrap-key key secret)
        collect (make-question (format nil "wrap 512 bytes, key ~D" key-size)
                               +wrap+ (list key secret) wrapped)
        collect (make-question (format nil "unwrap 512 bytes, key ~D" key-size)
                               +unwrap+ (list key wrapped) secret)))

(defun make-long-sector ()
  "What the program fills its long sector with."
  (let ((sector (make-octets 65552)))
    (dotimes (index (length sector) sector)
      (setf (aref sector index) (ldb (byte 8 3) (* index 7))))))

(defun list-long-sectors (source)
  "Sectors that the program fills by a rule, and the hashes of both forms."
  (loop with sector = (make-long-sector)
        for size in '(16 32)
        for keys = (draw-bytes source (* 2 size))
        for sealed = (seal-sector keys 1 sector)
        collect (make-question (format nil "sector of 65,552 bytes, key ~D" size)
                               +long-sector+
                               (list keys)
                               (join-octets (compute-digest "SHA256" sealed)
                                            (compute-digest "SHA256" sector)))))

(defun list-questions ()
  (let ((source (make-chance "storage")))
    (append (list-blocks source)
            (list-drawn-sectors source)
            (list-equal-keys source)
            (list-published-wraps)
            (list-drawn-wraps source)
            (list-first-values)
            (list-largest-wraps source)
            (list-long-sectors source))))

(defun make-two-keys (size filling)
  "Two keys that differ for every filling."
  (let ((keys (make-filling (* 2 size) filling)))
    (setf (aref keys (1- (length keys))) #x55)
    keys))

(defun probe-sector (work size)
  (lambda (filling)
    (make-probe work (make-two-keys size filling) (make-octets 8) (make-filling 80 filling))))

(defun list-secrets-of (size)
  "The secrets under a key of one size."
  (list (make-secret (format nil "AES back, key ~D" size)
                     (lambda (filling)
                       (make-probe +decrypt+
                                   (make-filling size filling)
                                   (make-filling 32 filling))))
        (make-secret (format nil "XTS encrypt, key ~D" size) (probe-sector +seal-sector+ size))
        (make-secret (format nil "XTS decrypt, key ~D" size) (probe-sector +open-sector+ size))
        (make-secret (format nil "Key wrap, key ~D" size)
                     (lambda (filling)
                       (make-probe +wrap+ (make-filling size filling) (make-filling 64 filling))))
        (make-secret (format nil "Key unwrap, key ~D" size)
                     (lambda (filling)
                       (let ((key (make-filling size filling)))
                         (make-probe +unwrap+ key (wrap-key key (make-filling 64 filling))))))))

(defun list-secrets ()
  (append (list-secrets-of 16) (list-secrets-of 32)))

(defun list-leftovers (mark)
  (let* ((keys (funcall mark 64 1))
         (sector (funcall mark 96 2))
         (secret (funcall mark 64 3))
         (key (subseq keys 0 32))
         (place (make-octets 8))
         (sector-parts `(("keys" . ,keys) ("sector" . ,sector)))
         (wrap-parts `(("key" . ,key) ("secret" . ,secret))))
    (list (make-leftover "XTS encrypt" (make-probe +seal-sector+ keys place sector) sector-parts)
          (make-leftover "XTS decrypt"
                         (make-probe +open-sector+ keys place (seal-sector keys 0 sector))
                         sector-parts)
          (make-leftover "Key wrap" (make-probe +wrap+ key secret) wrap-parts)
          (make-leftover "Key unwrap" (make-probe +unwrap+ key (wrap-key key secret))
                         wrap-parts))))

(defun measure-sector (name work)
  (measure-per-octet name
                     (lambda (size)
                       (make-probe work (make-range 64) (make-octets 8) (make-octets size)))))

(defun list-speeds ()
  (list (measure-sector "XTS encrypt, key 32" +seal-sector+)
        (measure-sector "XTS decrypt, key 32" +open-sector+)))

(add-group (make-group "storage"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers
                       :list-speeds #'list-speeds))
