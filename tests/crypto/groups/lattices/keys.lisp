;;;; ML-KEM against NIST ACVP, Wycheproof, OpenSSL and a model.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../../json_vectors.lisp" *load-truename*))
(require :ml-kem (merge-pathnames "../../models/ml_kem.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../../models/openssl_digests.lisp" *load-truename*))
(require :openssl-post-quantum
         (merge-pathnames "../../models/openssl_post_quantum.lisp" *load-truename*))
(require :lattice-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :lattice-keys
  (:use :cl :octets :questions :groups :json-vectors :ml-kem :seeded-random :openssl-post-quantum
        :lattice-works)
  (:export #:list-kem-questions #:list-kem-secrets))

(in-package :lattice-keys)

(defun find-wanted (test)
  "The program gives no yes in front of a cipher text, and a refusal is one byte."
  (let ((wanted (find-hex test "wanted")))
    (if (and (string= (find-member test "work") "encapsulate") (> (length wanted) 1))
        (subseq wanted 1)
        wanted)))

(defun list-published-keys ()
  (loop for test across (read-document "post_quantum/ml_kem.json")
        for level = (find-member test "level")
        collect (make-question (format nil "ML-KEM-~D ~A" level (find-member test "name"))
                               (find-kem-work (find-member test "work") level)
                               (map 'list #'parse-hex (find-member test "fields"))
                               (find-wanted test))))

(defun ask-for-damaged (source name level seed sealed)
  "The same cipher text with one bit changed at its start, in its middle and at its end."
  (loop for place in (list 0 (floor (length sealed) 2) (1- (length sealed)))
        for bad = (flip-bit sealed (+ (* 8 place) (draw-below source 8)))
        for shared = (decapsulate-secret (format nil "ML-KEM-~D" level) seed bad)
        collect (make-question (format nil "~A byte ~D" name place)
                               (find-kem-work "open with seed" level)
                               (list seed bad)
                               (join-octets #(1) shared))))

(defun list-second-opinion ()
  "OpenSSL makes the cipher texts, and this library opens them."
  (loop with source = (make-chance "ML-KEM")
        for level in *kem-levels*
        append (loop for index below 4
                     for name = (format nil "OpenSSL ML-KEM-~D ~D" level index)
                     for seed = (draw-bytes source 64)
                     for randomness = (openssl-digests:compute-digest "SHA256" seed)
                     for (shared sealed) = (multiple-value-list
                                            (encapsulate-secret (format nil "ML-KEM-~D" level)
                                                                seed randomness))
                     collect (make-question name
                                            (find-kem-work "open with seed" level)
                                            (list seed sealed)
                                            (join-octets #(1) shared))
                     append (ask-for-damaged source name level seed sealed))))

(defun make-row (noise-seed public-seed)
  "One entry of the public vector for a matrix of one entry."
  (let ((plain (transform (make-noise noise-seed 0 2)))
        (errors (transform (make-noise noise-seed 1 3)))
        (entry (make-entry public-seed 0 0)))
    (pack-values (add-polynomials (list (make-product entry plain) errors)) 12)))

(defun list-key-rows ()
  "One row of key generation from the parts of the library, against the model."
  (loop for index below 3
        for noise-seed = (make-filling 32 (+ 4 index))
        for public-seed = (make-octets 32 index)
        collect (make-question (format nil "ML-KEM row ~D" index)
                               +make-row+
                               (list noise-seed public-seed)
                               (make-row noise-seed public-seed))))

(defun list-kem-questions ()
  (append (list-published-keys)
          (list-second-opinion)
          (list-key-rows)))

(defun make-few (name fillings maker)
  "An operation of millions of instructions runs with fewer fillings than the others."
  (make-secret name
               (lambda (index)
                 (funcall maker (elt fillings index)))
               :fillings (length fillings)))

(defun make-opening-secret (level fillings)
  "The public half of the key stays the same. The first run opens rightly, the others do not."
  (let* ((key (generate level (make-range 64)))
         (sealed (nth-value 1 (encapsulate level (key-public key) (make-range 32))))
         (size (- (length (key-public key)) 32))
         (secret (key-secret key))
         (public-part (subseq secret size (- (length secret) 32))))
    (make-secret (format nil "ML-KEM-~D decapsulate" level)
                 (lambda (index)
                   (let* ((filling (elt fillings index))
                          (hidden (if (zerop index)
                                      (subseq secret 0 size)
                                      (make-filling size filling))))
                     (make-probe (find-kem-work "decapsulate" level)
                                 (join-octets hidden public-part (make-filling 32 filling))
                                 sealed)))
                 :fillings (length fillings))))

(defun list-kem-secrets ()
  (let ((public (key-public (generate 768 (make-range 64)))))
    (list (make-few "ML-KEM-768 encapsulate" '(0 1 4)
                    (lambda (filling)
                      (make-probe (find-kem-work "encapsulate" 768)
                                  public (make-filling 32 filling))))
          (make-opening-secret 768 '(0 1 4))
          (make-opening-secret 512 '(0 4))
          (make-opening-secret 1024 '(0 4))
          (make-few "ML-KEM row of a key" '(0 1 4)
                    (lambda (filling)
                      (make-probe +make-row+ (make-filling 32 filling) (make-range 32)))))))

(provide :lattice-keys)
