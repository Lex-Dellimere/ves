;;;; SHA-256, HMAC and HKDF against NIST CAVP, Wycheproof and OpenSSL.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :vectors (merge-pathnames "../vectors.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../json_vectors.lisp" *load-truename*))
(require :sha-2 (merge-pathnames "../models/sha_2.lisp" *load-truename*))
(require :kept-states (merge-pathnames "../models/kept_states.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../models/openssl_digests.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../models/openssl_codes.lisp" *load-truename*))

(defpackage :hashes-group
  (:use :cl :octets :questions :groups :vectors :json-vectors :seeded-random :openssl-digests
        :openssl-codes)
  (:import-from :kept-states #:keep-words))

(in-package :hashes-group)

(defconstant +hash+ 1)
(defconstant +hash-parts+ 2)
(defconstant +make-code+ 3)
(defconstant +derive+ 4)
(defconstant +expand+ 5)
(defconstant +drop-code+ 6)
(defconstant +make-key+ 7)
(defconstant +extract-and-expand+ 8)
(defconstant +refuse-code+ 9)
(defconstant +hash-again+ 10)
(defconstant +hash-after-block+ 11)
(defconstant +hash-with-copy+ 12)

(defparameter *label* (encode-text "label"))

(defun hash-message (message)
  (compute-digest "SHA256" message))

(defun list-published-hashes ()
  (loop for file in '("SHA256ShortMsg.rsp" "SHA256LongMsg.rsp")
        append (loop for block in (find-nist-blocks file)
                     for index from 0
                     for title = (format nil "~A ~D" file index)
                     when (find-field block "Msg")
                       append (let* ((size (floor (parse-integer (find-field block "Len")) 8))
                                     (fields (list (subseq (find-octets block "Msg") 0 size)))
                                     (wanted (find-octets block "MD")))
                                (list (make-question title +hash+ fields wanted)
                                      (make-question (format nil "~A in parts" title)
                                                     +hash-parts+ fields wanted))))))

(defun ask-used-again (size)
  "A hasher that took a message before, one with a copy, and one that starts after a block."
  (let* ((message (draw-bytes (make-chance size) size))
         (wanted (hash-message message))
         (title (format nil "SHA-256 of ~D bytes" size)))
    (append (list (make-question (format nil "~A, used again" title)
                                 +hash-again+ (list message) wanted)
                  (make-question (format nil "~A, with a copy" title)
                                 +hash-with-copy+ (list message) wanted))
            (when (>= size 64)
              (list (make-question (format nil "~A after a block" title)
                                   +hash-after-block+ (list message) wanted))))))

(defun list-used-again ()
  (mapcan #'ask-used-again '(0 1 55 56 63 64 65 119 120 127 128 129 183 184 300)))

(defun list-published-codes ()
  (loop for block in (find-nist-blocks "HMAC.rsp")
        for index from 0
        when (equal (find-field block "L") "32")
          collect (make-question (format nil "HMAC.rsp ~D" index)
                                 +make-code+
                                 (list (find-octets block "Key") (find-octets block "Msg"))
                                 (find-octets block "Mac")
                                 :is-start t)))

(defun is-valid (test)
  (string= (find-member test "result") "valid"))

(defun list-wycheproof-codes ()
  (loop for (nil test) in (list-wycheproof "hmac_sha256_test.json")
        when (is-valid test)
          collect (make-question (format nil "Wycheproof HMAC ~D" (find-member test "tcId"))
                                 +make-code+
                                 (list (find-hex test "key") (find-hex test "msg"))
                                 (find-hex test "tag")
                                 :is-start t)))

(defun list-derived-keys ()
  (loop for (nil test) in (list-wycheproof "hkdf_sha256_test.json")
        for wanted = (find-hex test "okm")
        when (and (is-valid test) (<= (length wanted) 256))
          collect (make-question (format nil "Wycheproof HKDF ~D" (find-member test "tcId"))
                                 +derive+
                                 (loop for name in '("ikm" "salt" "info")
                                       collect (find-hex test name))
                                 wanted
                                 :is-start t)))

(defun list-questions ()
  (append (list-published-hashes)
          (list-used-again)
          (list-published-codes)
          (list-wycheproof-codes)
          (list-derived-keys)))

(defun make-sized-secret (name work sizes &rest fields)
  "One secret field for each size, then the open ones."
  (make-secret name
               (lambda (filling)
                 (apply #'make-probe work
                        (append (loop for size in sizes
                                      collect (make-filling size filling))
                                fields)))))

(defun list-secrets ()
  (list (make-sized-secret "SHA-256" +hash+ '(100))
        (make-sized-secret "HMAC-SHA-256" +make-code+ '(32 80))
        (make-sized-secret "HMAC::make_key" +make-key+ '(32))
        (make-sized-secret "HMAC::make_key a long key" +make-key+ '(100))
        (make-sized-secret "HMAC::is_right" +refuse-code+ '(32 80))
        (make-sized-secret "HMAC dropped" +drop-code+ '(32 80))
        (make-sized-secret "HKDF-SHA-256" +expand+ '(32) *label*)))

(defun keep-state-after (block)
  (keep-words (sha-2:hash-first-block sha-2:*sha-256* block) 4))

(defun list-key-parts (key)
  "What HMAC makes from a key of at most 64 bytes."
  (let* ((filled (join-octets key (make-octets (- 64 (length key)))))
         (inner (xor-octets filled (make-octets 64 #x36)))
         (outer (xor-octets filled (make-octets 64 #x5C))))
    (list (cons "key" key)
          (cons "inner block" inner)
          (cons "outer block" outer)
          (cons "inner state" (keep-state-after inner))
          (cons "outer state" (keep-state-after outer)))))

(defun list-long-key-parts (key)
  "A longer key is hashed first."
  (cons (cons "long key" key)
        (loop for (name . value) in (list-key-parts (hash-message key))
              collect (cons (format nil "hashed ~A" name) value))))

(defparameter *code-functions* '("make_key" "forget_key" "make_code" "start" "forget" "finish"))

(defun list-hash-leftovers (message halves)
  "halves holds two blocks."
  (list (make-leftover "SHA-256"
                       (make-probe +hash+ message)
                       (list (cons "message" message))
                       "hash" "finish")
        (make-leftover "SHA-256 with a copy"
                       (make-probe +hash-with-copy+ halves)
                       (list (cons "message" halves)
                             (cons "state" (keep-state-after (subseq halves 0 64))))
                       "start_copy" "finish")))

(defun make-code-leftover (name question parts &rest functions)
  (apply #'make-leftover name question parts (append *code-functions* functions)))

(defun list-code-leftovers (key message long-key)
  (let ((parts (list-key-parts key))
        (code (compute-hmac "SHA256" key message)))
    (list (make-code-leftover "HMAC::make_key alone" (make-probe +make-key+ key) parts)
          (make-code-leftover "HMAC::make_key a long key"
                              (make-probe +make-key+ long-key) (list-long-key-parts long-key))
          (make-code-leftover "HMAC-SHA-256" (make-probe +make-code+ key message) parts)
          (make-code-leftover "HMAC-SHA-256 dropped" (make-probe +drop-code+ key message) parts)
          (make-code-leftover "HMAC::is_right refuses"
                              (make-probe +refuse-code+ key message)
                              (append parts (list (cons "right code" code)))
                              "is_right" "is_equal"))))

(defun list-derived-leftovers (message)
  (let* ((root (extract-root "SHA256" message #()))
         (blocks (expand-root "SHA256" root *label* 64)))
    (list (make-leftover "HKDF-SHA-256"
                         (make-probe +extract-and-expand+ message *label*)
                         (list (cons "message" message)
                               (cons "root" root)
                               (cons "first block" (subseq blocks 0 32))
                               (cons "last block" (subseq blocks 32)))
                         "extract" "make_next_block" "expand"))))

(defun list-leftovers (mark)
  (let ((message (funcall mark 80 2)))
    (append (list-hash-leftovers message (funcall mark 128 12))
            (list-code-leftovers (funcall mark 32 1) message (funcall mark 100 11))
            (list-derived-leftovers message))))

(defun list-speeds ()
  (list (measure-per-octet "SHA-256"
                           (lambda (size) (make-probe +hash+ (make-octets size))))
        (measure-per-octet "HMAC-SHA-256"
                           (lambda (size)
                             (make-probe +make-code+ (make-octets 32) (make-octets size))))))

(add-group (make-group "hashes"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers
                       :list-speeds #'list-speeds))
