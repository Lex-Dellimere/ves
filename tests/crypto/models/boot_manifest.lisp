;;;; Manifests as Crypto::BootManifest reads them, and the signer of the tests.

(require :octets (merge-pathnames "octets.lisp" *load-truename*))
(require :signer (merge-pathnames "signer.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "openssl_digests.lisp" *load-truename*))

(defpackage :boot-manifest
  (:use :cl :octets :signer :openssl-digests)
  (:export #:+least-version+ #:+load-address+ #:+release+ #:*vendor* #:*class* #:*signer*
           #:make-manifest))

(in-package :boot-manifest)

(defconstant +least-version+ 7)
(defconstant +load-address+ #x20000000)
(defconstant +release+ #x01020304)

(defparameter *vendor* (make-range 16))

(defparameter *class* (make-range 16 50))

(defparameter *signer* (make-signer (encode-text "a signer for tests")))

(defun make-manifest (image &key (version +least-version+) (entry 0) (release +release+))
  (join-octets (encode-text "VESB")
               (write-little 1 2)
               (write-little 2 2)
               *vendor*
               *class*
               (write-little version 4)
               (write-little (length image) 4)
               (write-little +load-address+ 8)
               (write-little entry 4)
               (write-little release 4)
               (compute-digest "SHA256" image)
               (make-octets 32)))

(provide :boot-manifest)
