;;;; Messages and extra data past 65,536 bytes and blocks, against OpenSSL.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :keccak (merge-pathnames "../models/keccak.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../models/openssl_ciphers.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../models/openssl_codes.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../models/openssl_digests.lisp" *load-truename*))

(defpackage :long-messages-group
  (:use :cl :octets :questions :groups :seeded-random :openssl-ciphers :openssl-codes
        :openssl-digests))

(in-package :long-messages-group)

(defconstant +seal-gcm+ 1)
(defconstant +seal-ccm+ 2)
(defconstant +hashes+ 3)
(defconstant +open-ccm+ 4)
(defconstant +customize+ 5)

(defconstant +past-65536-blocks+ (+ (* 65538 16) 33))

(defconstant +tag-size+ 16)

(defun make-by-rule (size factor shift)
  "What the program fills its own messages with."
  (let ((octets (make-octets size)))
    (dotimes (index size octets)
      (setf (aref octets index) (ldb (byte 8 shift) (* index factor))))))

(defun make-message-of (size)
  (make-by-rule size 7 3))

(defun make-extra (size)
  (make-by-rule size 13 4))

(defun seal-parts (mode key nonce size extra-size)
  "The tag, the hash of the sealed message, the hash of the opened one, and a yes."
  (let* ((message (make-message-of size))
         (whole (seal-message (name-aes key mode) key nonce (make-extra extra-size) message)))
    (join-octets (subseq whole size)
                 (compute-digest "SHA256" (subseq whole 0 size))
                 (compute-digest "SHA256" message)
                 #(1))))

(defun list-gcm-seals (source)
  (loop for (size extra-size) in `((0 65536) (65535 0) (65537 70000) (,+past-65536-blocks+ 0))
        for key = (draw-bytes source 16)
        for nonce = (draw-bytes source 12)
        collect (make-question (format nil "GCM ~D bytes with ~D beside them" size extra-size)
                               +seal-gcm+
                               (list key nonce (write-wide size extra-size))
                               (seal-parts "GCM" key nonce size extra-size))))

(defun list-ccm-seals (source)
  (loop for (nonce-size size extra-size) in `((13 65535 65279) (13 0 131071)
                                              (12 65536 65280) (12 1 65536)
                                              (11 ,+past-65536-blocks+ 1))
        for key = (draw-bytes source 16)
        for nonce = (draw-bytes source nonce-size)
        collect (make-question (format nil "CCM nonce ~D, ~D bytes with ~D beside them"
                                       nonce-size size extra-size)
                               +seal-ccm+
                               (list key nonce (write-wide size extra-size))
                               (seal-parts "CCM" key nonce size extra-size))))

(defun make-stream (key nonce size)
  "The first block hides the tag, and the others hide a message of so many bytes."
  (encrypt-blocks key (join-list (loop for number to (floor size 16)
                                       collect (join-octets #(1) nonce (write-big number 2))))))

(defun make-tag-with-size-in-nonce (key nonce sealed)
  "The tag that CCM makes when a size of 65,536 runs over its two bytes into the nonce."
  (let* ((stream (make-stream key nonce (length sealed)))
         (first (join-octets #(#x39) (flip-bit nonce (* 8 12)) (make-octets 2)))
         (opened (xor-octets sealed (subseq stream 16)))
         (chain (encrypt-octets (name-aes key "CBC") key (make-octets 16)
                                (join-octets first opened))))
    (xor-octets (subseq chain (- (length chain) +tag-size+)) stream)))

(defun list-refused (source)
  "65,536 bytes don't fit beside a nonce of 13 bytes, SP 800-38C section A.1."
  (let* ((key (draw-bytes source 16))
         (nonce (draw-bytes source 13))
         (sealed (make-message-of 65536))
         (tag (make-tag-with-size-in-nonce key nonce sealed)))
    (list (make-question "CCM opens 65,536 bytes under a nonce of 13"
                         +open-ccm+
                         (list key nonce (write-wide (length sealed) 0) tag)
                         (join-octets (compute-digest "SHA256" sealed) #(0))))))

(defun list-hashes (source)
  (loop for size in '(65535 65536 65537 140000)
        for key = (draw-bytes source 16)
        for message = (make-message-of size)
        for digests = (loop for name in '("SHA256" "SHA384" "SHA512" "SHA3-256")
                            collect (compute-digest name message))
        collect (make-question (format nil "CMAC and hashes of ~D bytes" size)
                               +hashes+
                               (list key #() (write-wide size 0))
                               (join-octets (compute-cmac key message) (join-list digests)))))

(defun list-customized ()
  "The size of the customization takes 3 bytes, and then 4."
  (loop for size in (list (1- (expt 2 21)) (expt 2 21))
        for wanted = (keccak:compute-cshake-128 (encode-text "text") 32 #()
                                                (make-message-of size))
        collect (make-question (format nil "cSHAKE128 customized with ~D bytes" size)
                               +customize+
                               (list #() #() (write-wide size 0))
                               wanted)))

(defun list-questions ()
  (let ((source (make-chance "long messages")))
    (append (list-gcm-seals source)
            (list-ccm-seals source)
            (list-refused source)
            (list-hashes source)
            (list-customized))))

(add-group (make-group "long_messages" :list-questions #'list-questions))
