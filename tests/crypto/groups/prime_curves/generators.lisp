;;;; HMAC_DRBG over SHA-256 against NIST's files.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :vectors (merge-pathnames "../../vectors.lisp" *load-truename*))
(require :hmac-drbg (merge-pathnames "../../models/hmac_drbg.lisp" *load-truename*))
(require :prime-curve-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :prime-curve-generators
  (:use :cl :octets :questions :groups :vectors :hmac-drbg :prime-curve-works)
  (:export #:list-generators #:list-generator-secrets #:list-generator-leftovers))

(in-package :prime-curve-generators)

(defparameter *label* (encode-text "label"))

(defun list-seed-fields (block)
  "The seed and the text that makes one generator differ from another."
  (list (join-octets (find-octets block "EntropyInput") (find-octets block "Nonce"))
        (find-octets block "PersonalizationString")))

(defun list-reseed-fields (block)
  (list (find-octets block "EntropyInputReseed")
        (find-octets block "AdditionalInputReseed")))

(defun list-extra-fields (block)
  (find-all-octets block "AdditionalInput"))

(defun list-paired-fields (block)
  "The extra bytes of each call, each with the entropy that comes in at that call."
  (loop for extra in (find-all-octets block "AdditionalInput")
        for entropy in (find-all-octets block "EntropyInputPR")
        collect extra
        collect entropy))

(defun ask-for-file (name title work &rest makers)
  "Each maker gives some of the fields for a block."
  (loop for block in (find-nist-blocks name)
        for index from 0
        collect (make-question (format nil "HMAC_DRBG ~A ~D" title index)
                               work
                               (loop for maker in makers
                                     append (funcall maker block))
                               (find-octets block "ReturnedBits"))))

(defun list-generators ()
  (append (ask-for-file "HMAC_DRBG_no_reseed.rsp" "no reseed" +generate+
                        #'list-seed-fields #'list-extra-fields)
          (ask-for-file "HMAC_DRBG_pr_false.rsp" "one reseed" +generate-with-reseed+
                        #'list-seed-fields #'list-reseed-fields #'list-extra-fields)
          (ask-for-file "HMAC_DRBG_pr_true.rsp" "two reseeds" +generate-with-reseeds+
                        #'list-seed-fields #'list-paired-fields)))

(defun list-generator-secrets ()
  (list (make-secret "HMAC_DRBG"
                     (lambda (filling)
                       (make-probe +generate-with-reseed+
                                   (make-filling 48 filling) *label* (make-filling 32 filling)
                                   #() (encode-text "extra"))))))

(defun list-state-parts (generator name)
  (list (cons (format nil "~A key" name) (generator-key generator))
        (cons (format nil "~A value" name) (generator-value generator))))

(defun list-generator-leftovers (seed entropy)
  (let* ((generator (make-generator (join-octets seed *label*)))
         (first-parts (list-state-parts generator "first")))
    (mix-seed generator entropy)

    (let ((second-parts (list-state-parts generator "second")))
      (loop repeat 2
            do (generate-octets generator 128))

      (list (make-leftover "HMAC_DRBG"
                           (make-probe +generate-with-reseed+ seed *label* entropy)
                           (append (list (cons "seed" seed) (cons "entropy" entropy))
                                   first-parts
                                   second-parts
                                   (list-state-parts generator "last")))))))

(provide :prime-curve-generators)
