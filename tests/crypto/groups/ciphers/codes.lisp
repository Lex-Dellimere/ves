;;;; Blocks of AES and codes of CMAC against FIPS 197, SP 800-38B, Wycheproof and OpenSSL.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../../json_vectors.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../../models/openssl_ciphers.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../../models/openssl_codes.lisp" *load-truename*))
(require :cipher-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :cipher-codes
  (:use :cl :octets :questions :json-vectors :seeded-random :openssl-ciphers :cipher-works)
  (:import-from :openssl-codes #:compute-cmac)
  (:export #:list-blocks #:list-codes))

(in-package :cipher-codes)

(defun list-published-blocks ()
  (loop with plain = (parse-hex "00112233445566778899aabbccddeeff")
        for (size digits) in '((16 "69c4e0d86a7b0430d8cdb78070b4c55a")
                               (32 "8ea2b7ca516745bfeafc49904b496089"))
        for sealed = (parse-hex digits)
        collect (make-question (format nil "FIPS 197 C, key ~D" size)
                               +encrypt-blocks+
                               (list (make-range size) (join-octets plain plain))
                               (join-octets sealed sealed))))

(defun list-blocks (source)
  (append (list-published-blocks)
          (loop for index below 200
                for key = (draw-bytes source (if (evenp index) 16 32))
                for blocks = (draw-bytes source 32)
                collect (make-question (format nil "AES ~D" index)
                                       +encrypt-blocks+
                                       (list key blocks)
                                       (encrypt-blocks key blocks)))))

(defparameter *example-keys*
  (list (parse-hex "2b7e151628aed2a6abf7158809cf4f3c")
        (parse-hex "603deb1015ca71be2b73aef0857d77811f352c073b6108d72d9810a30914dff4")))

(defparameter *example-message*
  (parse-hex (concatenate 'string
                          "6bc1bee22e409f96e93d7e117393172aae2d8a571e03ac9c9eb76fac45af8e51"
                          "30c81c46a35ce411e5fbc1191a0a52eff69f2445df4f9b17ad2b417be66c3710")))

(defparameter *example-codes*
  '((16 0 "bb1d6929e95937287fa37d129b756746")
    (16 16 "070a16b46b4d4144f79bdd9dd04a287c")
    (16 40 "dfa66747de9ae63030ca32611497c827")
    (16 64 "51f0bebf7e3b9d92fc49741779363cfe")
    (32 0 "028962f61b7bf89efc6b551f4667d983")
    (32 16 "28a7023f452e8f82bd4bf28d8c37c35c")
    (32 40 "aaf3d8f1de5640c232f5b169b9c911e6")
    (32 64 "e1992190549f6ed5696a2c056c315410"))
  "The examples of SP 800-38B: the size of the key, the size of the message and the code.")

(defun list-cut-codes (source name key message code)
  "Codes cut to each size from 3 to 16, right and wrong ones, and one under another size."
  (loop for size from 3 to 16
        for cut = (subseq code 0 size)
        for other-size = (if (< size 16) (1+ size) 3)
        collect (make-question (format nil "~A tag ~D" name size)
                               +check-code+ (list key message cut) *yes*)
        collect (make-question (format nil "~A wrong tag ~D" name size)
                               +check-code+ (list key message (draw-damaged source cut)) *no*)
        collect (make-question (format nil "~A cut to ~D" name size)
                               +check-code+ (list key message cut (vector other-size)) *no*)))

(defun list-example-codes (source)
  (loop for (key-size size digits) in *example-codes*
        for key = (find key-size *example-keys* :key #'length)
        for message = (subseq *example-message* 0 size)
        for code = (parse-hex digits)
        collect (make-question (format nil "SP 800-38B key ~D length ~D" key-size size)
                               +make-code+ (list key message) code)
        append (list-cut-codes source (format nil "SP 800-38B ~D ~D" key-size size)
                               key message code)))

(defun ask-about-test (test)
  "The library has no keys of other sizes and no shorter tags."
  (let ((name (format nil "Wycheproof CMAC ~D" (find-member test "tcId")))
        (key (find-hex test "key"))
        (message (find-hex test "msg"))
        (tag (find-hex test "tag"))
        (is-valid (string= (find-member test "result") "valid")))
    (when (and (member (length key) '(16 32)) (<= 4 (length tag) 16))
      (cons (make-question name
                           +check-code+ (list key message tag) (if is-valid *yes* *no*))
            (when is-valid
              (list (make-question (format nil "~A code" name)
                                   +make-code+ (list key message) tag)))))))

(defun list-wycheproof-codes ()
  (loop for (group test) in (list-wycheproof "aes_cmac_test.json")
        unless (= (find-member group "keySize") 192)
          append (ask-about-test test)))

(defun draw-pieces (source size)
  "The sizes of the pieces in which a message goes in."
  (coerce (loop while (plusp size)
                collect (let ((piece (min size (choose source '(0 1 3 15 16 17 32 40)))))
                          (decf size piece)
                          piece))
          'octets))

(defun list-drawn-codes (source)
  (loop for size below 200
        append (loop for key-size in '(16 32)
                     for name = (format nil "CMAC key ~D length ~D" key-size size)
                     for key = (draw-bytes source key-size)
                     for message = (draw-bytes source size)
                     for code = (compute-cmac key message)
                     collect (make-question name +make-code+ (list key message) code)
                     collect (make-question (format nil "~A parts" name)
                                            +make-code-of-parts+
                                            (list key message (draw-pieces source size))
                                            code))))

(defun list-codes (source)
  (append (list-example-codes source)
          (list-wycheproof-codes)
          (list-drawn-codes source)))

(provide :cipher-codes)
