;;;; The numbers of the works of the ciphers, and what tells GCM and CCM apart.

(require :octets (merge-pathnames "../../models/octets.lisp" *load-truename*))
(require :openssl-ciphers (merge-pathnames "../../models/openssl_ciphers.lisp" *load-truename*))

(defpackage :cipher-works
  (:use :cl :octets :openssl-ciphers)
  (:export #:+encrypt-blocks+ #:+make-code+ #:+make-code-of-parts+ #:+check-code+ #:+make-key+
           #:mode #:mode-title #:mode-seal #:mode-open #:mode-nonce #:mode-tag-size
           #:*gcm* #:*ccm* #:*extra* #:*yes* #:*no* #:seal-with-mode))

(in-package :cipher-works)

(defconstant +encrypt-blocks+ 1)
(defconstant +make-code+ 4)
(defconstant +make-code-of-parts+ 5)
(defconstant +check-code+ 6)
(defconstant +make-key+ 10)

(defstruct mode
  "seal and open are works. The nonce and the size of a tag serve where no vector gives them."
  title seal open nonce tag-size)

(defparameter *gcm*
  (make-mode :title "GCM" :seal 2 :open 3 :nonce (encode-text "nonce nonce ") :tag-size 16))

(defparameter *ccm*
  (make-mode :title "CCM" :seal 8 :open 9 :nonce (encode-text "nonce nonce n") :tag-size 8))

(defparameter *extra* (encode-text "extra"))

(defparameter *yes* (octets 1))
(defparameter *no* (octets 0))

(defun seal-with-mode (mode key message &key (nonce (mode-nonce mode)) (extra *extra*)
                                          (tag-size (mode-tag-size mode)))
  "The cipher text and the tag from OpenSSL."
  (let ((whole (seal-message (name-aes key (mode-title mode)) key nonce extra message tag-size)))
    (values (subseq whole 0 (length message))
            (subseq whole (length message)))))

(provide :cipher-works)
