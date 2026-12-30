;;;; The Open Profile for DICE against its published values and a model on other code.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :cbor (merge-pathnames "../models/cbor.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../models/seeded_random.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../models/openssl_digests.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../models/openssl_codes.lisp" *load-truename*))
(require :openssl-curve-25519
         (merge-pathnames "../models/openssl_curve_25519.lisp" *load-truename*))

(defpackage :identity-group
  (:use :cl :octets :questions :groups :cbor :seeded-random
        :openssl-digests :openssl-codes :openssl-curve-25519))

(in-package :identity-group)

(defconstant +start+ 1)
(defconstant +enter+ 2)
(defconstant +certify+ 3)
(defconstant +store+ 4)
(defconstant +answer+ 5)

(defparameter *key-salt*
  (parse-hex
   (concatenate 'string
                "63b6a04d2c077fc10f639f21da793844356cc2b0b441b3a77124035c03f8e1be"
                "6035d31f282821a7450a02222ab1b3cff1679b05ab1ca5d1affb789ccd2b0b3b")))

(defparameter *name-salt*
  (parse-hex
   (concatenate 'string
                "dbdbaebc8020da9ff0dd5a24c83aa5a54286dfc263031e329b4da148430659fe"
                "62cdb5b7e1e00fc680306711eb444af77209359496fcff1db9520ba51c7b29ea")))

;;; What open-dice publishes for inputs of zeros. vectors/SOURCES.md names the file.
(defparameter *zero-stage*
  (parse-hex
   (concatenate 'string
                "fbfc679771342eeacb908659ce49d6b63b4535da2c51433d7f04efa6319e0c19"
                "8ff8b22571325e7defefbfea8df1c9f34bf4d9ee03b75b788219c6b1ef49bdc5")))

(defparameter *zero-names*
  '("7a06eee41b789f4863d86b8778b1a201a6fedd56"
    "67c22a8859062b986818e8e72b0bcd9f59349c89"))

(defparameter *zero-key-with-signature*
  (parse-hex
   (concatenate 'string
                "0d14e5de292eb1c8b31beae43ab55d8e9dc014b73eaa83b925a0788cc62e5c8d"
                "3a0047445841205840"
                "f99bd6dbc1247153c10f881c0f5f33bf0223d22232712441b128d383de321b67"
                "c09a1f4591c420dcc9d62121eca3d3897a244dcbe11a0f9ab79f67093fee560f")))

(defun derive-bytes (size source salt label)
  (derive-key "SHA512" source salt (encode-text label) size))

(defun derive-seed (identity)
  "The seed of the Ed25519 key of an identity."
  (derive-bytes 32 identity *key-salt* "Key Pair"))

(defun derive-name (public-key)
  (let ((name (derive-bytes 20 public-key *name-salt* "ID")))
    (setf (aref name 0) (logand (aref name 0) #x7F))

    (print-hex name)))

(defun enter-stage (stage measured hidden)
  "The two secrets of the next stage, identity first."
  (let* ((state (join-octets (subseq measured 128) hidden))
         (whole (join-octets (subseq measured 0 128) state)))
    (join-octets
     (derive-bytes 32 (subseq stage 0 32) (compute-digest "SHA512" whole) "CDI_Attest")
     (derive-bytes 32 (subseq stage 32) (compute-digest "SHA512" state) "CDI_Seal"))))

(defun encode-key (public-key)
  "The key as a map of COSE, RFC 9053 section 7.2."
  (encode-value `(:map (1 . 1) (3 . -8) (4 . (:list 2)) (-1 . 6) (-2 . ,public-key))))

(defun encode-claims (signer-key subject-key measured)
  (encode-value `(:map (1 . ,(derive-name signer-key))
                       (2 . ,(derive-name subject-key))
                       (-4670545 . ,(subseq measured 0 64))
                       (-4670548 . ,(subseq measured 64 128))
                       (-4670549 . ,(subseq measured 128 192))
                       (-4670551 . ,(subseq measured 192))
                       (-4670552 . ,(encode-key subject-key))
                       (-4670553 . ,(make-octets 1 #x20)))))

(defun certify-stage (stage measured hidden)
  (let* ((signer (derive-seed (subseq stage 0 32)))
         (subject (derive-seed (subseq (enter-stage stage measured hidden) 0 32)))
         (claims (encode-claims (find-ed-25519-key signer) (find-ed-25519-key subject) measured))
         (algorithm (encode-value '(:map (1 . -8))))
         (signed (encode-value `(:list "Signature1" ,algorithm ,(make-octets 0) ,claims))))
    (encode-value `(:list ,algorithm (:map) ,claims ,(sign-ed-25519 signer signed)))))

(defun check-published (certificate)
  (let ((parts (cons *zero-key-with-signature* (mapcar #'encode-text *zero-names*))))
    (unless (and (= (length certificate) 441)
                 (every (lambda (part) (search part certificate)) parts))
      (error "the model of a certificate differs from the published one"))))

(defun list-published ()
  (let* ((zeros (make-octets 64))
         (measured (make-octets 193))
         (fields (list zeros measured zeros))
         (certificate (certify-stage zeros measured zeros)))
    (check-published certificate)

    (list (make-question "open-dice secrets" +enter+ fields *zero-stage*)
          (make-question "open-dice certificate" +certify+ fields
                         (join-octets *zero-stage* certificate)))))

(defun list-stage-questions (index fields)
  (let ((following (apply #'enter-stage fields)))
    (list (make-question (format nil "stage ~D" index) +enter+ fields following)
          (make-question (format nil "certificate ~D" index) +certify+ fields
                         (join-octets following (apply #'certify-stage fields))))))

(defun ask-for-storage-key (index stage)
  (let ((root (derive-bytes 32 (subseq stage 32) (make-octets 64) "Ves storage root")))
    (make-question (format nil "storage key ~D" index) +store+ (list stage)
                   (expand-root "SHA256" root (encode-text "settings") 32))))

(defun ask-for-answer (index stage message)
  (let* ((seed (derive-seed (subseq stage 0 32)))
         (public-key (find-ed-25519-key seed))
         (name (encode-text (derive-name public-key))))
    (make-question (format nil "answer to a server ~D" index) +answer+ (list stage message)
                   (join-octets public-key name (sign-ed-25519 seed message)))))

(defun ask-for-first-stage (index stage)
  (let ((secret (subseq stage 0 32)))
    (make-question (format nil "first stage ~D" index) +start+ (list secret)
                   (join-octets secret secret))))

(defun list-drawn (source)
  (loop for index below 48
        for stage = (draw-bytes source 64)
        for hidden = (draw-bytes source 64)
        for measured = (join-octets (draw-bytes source 192) (vector (mod index 4)))
        append (list-stage-questions index (list stage measured hidden))
        collect (ask-for-storage-key index stage)
        collect (ask-for-answer index stage (draw-bytes source index))
        collect (ask-for-first-stage index stage)))

(defun list-questions ()
  (append (list-published) (list-drawn (make-chance "identity"))))

(defparameter *measured* (join-octets (make-range 192) #(1))
  "What a stage measures when only its secrets change.")

(defun probe-stage (work)
  (lambda (filling)
    (make-probe work (make-filling 64 filling) *measured* (make-filling 64 filling))))

(defun list-secrets ()
  (list (make-secret "DICE enter" (probe-stage +enter+))
        (make-secret "DICE enter with certificate" (probe-stage +certify+))
        (make-secret "DICE storage root"
                     (lambda (filling) (make-probe +store+ (make-filling 64 filling))))
        (make-secret "DICE key"
                     (lambda (filling)
                       (make-probe +answer+ (make-filling 64 filling) (encode-text "question"))))))

(defun list-leftovers (mark)
  (let* ((stage (funcall mark 64 1))
         (hidden (funcall mark 64 2))
         (parts `(("identity" . ,(subseq stage 0 32)) ("storage" . ,(subseq stage 32))))
         (all-parts `(,@parts ("hidden" . ,hidden))))
    (list (make-leftover "DICE enter" (make-probe +enter+ stage *measured* hidden) all-parts)
          (make-leftover "DICE enter with certificate"
                         (make-probe +certify+ stage *measured* hidden)
                         all-parts)
          (make-leftover "DICE storage root" (make-probe +store+ stage) parts)
          (make-leftover "DICE key" (make-probe +answer+ stage (encode-text "question")) parts))))

(add-group (make-group "identity"
                       :list-questions #'list-questions
                       :list-secrets #'list-secrets
                       :list-leftovers #'list-leftovers))
