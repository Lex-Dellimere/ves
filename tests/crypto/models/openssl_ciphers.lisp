;;;; Ciphers from OpenSSL. A name is that of OpenSSL, such as AES-128-GCM or ChaCha20.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :libcrypto (merge-pathnames "libcrypto.lisp" *load-truename*))

(defpackage :openssl-ciphers
  (:use :cl :sb-alien :octets :libcrypto)
  (:export #:name-aes #:encrypt-octets #:decrypt-octets #:encrypt-blocks #:seal-message
           #:wrap-key))

(in-package :openssl-ciphers)

(defconstant +set-nonce-size+ 9)
(defconstant +get-tag+ #x10)
(defconstant +set-tag+ #x11)
(defconstant +allow-wrap+ 1)
(defconstant +block-size+ 16)

(define-alien-routine ("EVP_CIPHER_fetch" fetch-cipher) system-area-pointer
  (library system-area-pointer)
  (name c-string)
  (properties system-area-pointer))

(define-alien-routine ("EVP_CIPHER_free" free-cipher) void
  (cipher system-area-pointer))

(define-alien-routine ("EVP_CIPHER_CTX_new" make-state) system-area-pointer)

(define-alien-routine ("EVP_CIPHER_CTX_free" free-state) void
  (state system-area-pointer))

(define-alien-routine ("EVP_CIPHER_CTX_set_flags" set-flags) void
  (state system-area-pointer)
  (flags int))

(define-alien-routine ("EVP_CIPHER_CTX_set_padding" set-padding) int
  (state system-area-pointer)
  (is-padded int))

(define-alien-routine ("EVP_CIPHER_CTX_ctrl" control-cipher) int
  (state system-area-pointer)
  (kind int)
  (number int)
  (pointer system-area-pointer))

(define-alien-routine ("EVP_CipherInit_ex" start-cipher) int
  (state system-area-pointer)
  (cipher system-area-pointer)
  (engine system-area-pointer)
  (key system-area-pointer)
  (nonce system-area-pointer)
  (encrypts int))

(define-alien-routine ("EVP_CipherUpdate" add-to-cipher) int
  (state system-area-pointer)
  (made system-area-pointer)
  (made-size (* int))
  (given system-area-pointer)
  (given-size int))

(define-alien-routine ("EVP_CipherFinal_ex" finish-cipher) int
  (state system-area-pointer)
  (made system-area-pointer)
  (made-size (* int)))

(defun add-octets (state made given size)
  "Gives the number of bytes that came out. A null pointer for made adds data that stays open."
  (with-alien ((made-size int))
    (check-answer (add-to-cipher state made (addr made-size) given size) "EVP_CipherUpdate")
    made-size))

(defun finish-octets (state made)
  (with-alien ((made-size int))
    (check-answer (finish-cipher state made (addr made-size)) "EVP_CipherFinal_ex")
    made-size))

(defun set-key (state key nonce encrypts)
  (with-pointers ((key-start key) (nonce-start nonce))
    (check-answer (start-cipher state (null-pointer) (null-pointer) key-start nonce-start encrypts)
                  "EVP_CipherInit_ex")))

(defun call-with-cipher (name encrypts function)
  "Calls the function with a state that has a cipher and no key yet."
  (with-released (cipher (fetch-cipher (null-pointer) name (null-pointer)) free-cipher)
    (with-released (state (make-state) free-state)
      (set-flags state +allow-wrap+)
      (check-answer (start-cipher state cipher (null-pointer)
                                  (null-pointer) (null-pointer) encrypts)
                    name)
      (funcall function state))))

(defun run-cipher (name encrypts key nonce data)
  (let ((made (make-octets (+ (length data) (* 2 +block-size+)))))
    (call-with-cipher
     name
     encrypts
     (lambda (state)
       (set-key state key nonce encrypts)
       (set-padding state 0)
       (with-pointers ((made-start made) (data-start data))
         (let* ((size (add-octets state made-start data-start (length data)))
                (rest (finish-octets state (sb-sys:sap+ made-start size))))
           (subseq made 0 (+ size rest))))))))

(defun encrypt-octets (name key nonce data)
  "Encrypts whole blocks, or any number of bytes with a stream cipher. No padding is added."
  (run-cipher name 1 key nonce data))

(defun decrypt-octets (name key nonce data)
  (run-cipher name 0 key nonce data))

(defun name-aes (key mode)
  (format nil "AES-~D-~A" (* 8 (length key)) mode))

(defun encrypt-blocks (key blocks)
  "Encrypts each block of 16 bytes on its own."
  (encrypt-octets (name-aes key "ECB") key #() blocks))

(defun wrap-key (key secret &optional (start (make-octets 8 #xA6)))
  "The key wrap of RFC 3394 after a first value of 8 bytes."
  (run-cipher (name-aes key "WRAP") 1 key start secret))

(defun set-sizes (state is-ccm nonce-size tag-size)
  (check-answer (control-cipher state +set-nonce-size+ nonce-size (null-pointer)) "the nonce size")

  (when is-ccm
    (check-answer (control-cipher state +set-tag+ tag-size (null-pointer)) "the tag size")))

(defun read-tag (state tag-size)
  (let ((tag (make-octets tag-size)))
    (with-pointers ((tag-start tag))
      (check-answer (control-cipher state +get-tag+ tag-size tag-start) "the tag"))

    tag))

(defun seal-message (name key nonce extra message &optional (tag-size 16))
  "The cipher text with the tag behind it."
  (let ((is-ccm (search "CCM" name))
        (made (make-octets (length message))))
    (call-with-cipher
     name
     1
     (lambda (state)
       (set-sizes state is-ccm (length nonce) tag-size)
       (set-key state key nonce 1)
       (with-pointers ((made-start made) (extra-start extra) (message-start message))
         (when is-ccm
           (add-octets state (null-pointer) (null-pointer) (length message)))

         (when (plusp (length extra))
           (add-octets state (null-pointer) extra-start (length extra)))

         (add-octets state made-start message-start (length message))
         (finish-octets state made-start))

       (join-octets made (read-tag state tag-size))))))

(provide :openssl-ciphers)
