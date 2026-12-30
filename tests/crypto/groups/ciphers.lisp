;;;; AES, CMAC, CCM and GCM.

(require :cipher-codes (merge-pathnames "ciphers/codes.lisp" *load-truename*))
(require :cipher-seals (merge-pathnames "ciphers/seals.lisp" *load-truename*))
(require :cipher-leftovers (merge-pathnames "ciphers/leftovers.lisp" *load-truename*))

(defpackage :ciphers-group
  (:use :cl :octets :questions :groups :cipher-works :cipher-codes :cipher-seals
        :cipher-leftovers)
  (:import-from :seeded-random #:make-chance))

(in-package :ciphers-group)

(defun list-questions ()
  (let ((source (make-chance "ciphers")))
    (append (list-blocks source)
            (list-codes source)
            (list-gcm source)
            (list-ccm source))))

(defun list-code-secrets (size)
  (list (make-secret (format nil "AES block pair, key ~D" size)
                     (lambda (filling)
                       (make-probe +encrypt-blocks+
                                   (make-filling size filling) (make-filling 32 filling))))
        (make-secret (format nil "CMAC, key ~D" size)
                     (lambda (filling)
                       (make-probe +make-code+
                                   (make-filling size filling) (make-filling 80 filling))))
        (make-secret (format nil "CMAC refuse, key ~D" size)
                     (lambda (filling)
                       (make-probe +check-code+
                                   (make-filling size filling) (make-filling 70 filling)
                                   (make-octets 4 (char-code #\t)))))))

(defun make-opening (mode size filling)
  "The question that opens a right seal under a secret key."
  (let ((key (make-filling size filling)))
    (multiple-value-bind (sealed tag) (seal-with-mode mode key (make-filling 100 filling))
      (make-probe (mode-open mode) key (mode-nonce mode) *extra* sealed tag))))

(defun list-seal-secrets (mode size)
  (flet ((name (work)
           (format nil "~A ~A, key ~D" (mode-title mode) work size)))
    (list (make-secret (name "seal")
                       (lambda (filling)
                         (make-probe (mode-seal mode)
                                     (make-filling size filling) (mode-nonce mode) *extra*
                                     (make-filling 100 filling) (vector (mode-tag-size mode)))))
          (make-secret (name "open")
                       (lambda (filling)
                         (make-opening mode size filling)))
          (make-secret (name "refuse")
                       (lambda (filling)
                         (make-probe (mode-open mode)
                                     (make-filling size filling) (mode-nonce mode) *extra*
                                     (make-octets 100 (char-code #\s))
                                     (make-octets (mode-tag-size mode) (char-code #\t))))))))

(defun list-secrets ()
  (loop for size in '(16 32)
        append (list-code-secrets size)
        append (list-seal-secrets *gcm* size)
        append (list-seal-secrets *ccm* size)))

(defun measure-seal (mode key-size)
  (measure-per-octet (format nil "~A seal, key ~D" (mode-title mode) key-size)
                     (lambda (size)
                       (make-probe (mode-seal mode)
                                   (make-octets key-size)
                                   (make-octets (length (mode-nonce mode)))
                                   #()
                                   (make-octets size)
                                   (vector (mode-tag-size mode))))))

(defun measure-code (key-size)
  (measure-per-octet (format nil "CMAC, key ~D" key-size)
                     (lambda (size)
                       (make-probe +make-code+ (make-octets key-size) (make-octets size)))))

(defun list-speeds ()
  (loop for key-size in '(16 32)
        collect (measure-seal *gcm* key-size)
        collect (measure-seal *ccm* key-size)
        collect (measure-code key-size)))

(add-group (make-group "ciphers"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-cipher-leftovers
                       :list-speeds #'list-speeds))
