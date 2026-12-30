;;;; SLH-DSA against NIST ACVP and signatures made by OpenSSL.

(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../json_vectors.lisp" *load-truename*))
(require :openssl-post-quantum
         (merge-pathnames "../models/openssl_post_quantum.lisp" *load-truename*))

(defpackage :slh-dsa-group
  (:use :cl :octets :questions :groups :json-vectors :openssl-post-quantum))

(in-package :slh-dsa-group)

(defconstant +verify+ 10
  "The work of the first set. Each other set has the next number.")

(defconstant +verify-parts+ 16)
(defconstant +finish-with-another+ 17)

(defparameter *sets* '("128s" "128f" "192s" "192f" "256s" "256f"))

(defparameter *yes* (octets 1))
(defparameter *no* (octets 0))

(defun find-verify-work (set)
  (+ +verify+ (position set *sets* :test #'string=)))

(defstruct signed
  "A right signature of a published test, from which the wrong ones are made."
  set key message signature context)

(defun read-signed (test)
  (make-signed :set (find-member test "set")
               :key (find-hex test "key")
               :message (find-hex test "message")
               :signature (find-hex test "signature")
               :context (find-hex test "context")))

(defun list-fields (signed &key (key (signed-key signed)) (signature (signed-signature signed))
                                (context (signed-context signed)))
  (list key (signed-message signed) signature context))

(defun refuse (signed name &rest changed)
  "One of the fields is another one."
  (make-question name
                 (find-verify-work (signed-set signed))
                 (apply #'list-fields signed changed)
                 *no*))

(defun list-changed-octets (signed)
  "One bit changed in the randomizer, a small tree, its path, a chain and a path of layers."
  (let* ((layer (* 16 (+ 35 9)))
         (layers (* 16 (1+ (* 14 13))))
         (signature (signed-signature signed))
         (places (list 0 16 32 (+ (* 16 13 13) 15) (1- layers) layers (+ layers (* 34 16))
                       (+ layers (* 35 16)) (+ layers (* 3 layer) 200) (+ layers (* 6 layer))
                       (1- (length signature)))))
    (flet ((damage (octets place)
             (flip-bit octets (+ (* 8 place) (mod place 8)))))
      (append (loop for place in places
                    collect (refuse signed (format nil "SLH-DSA signature byte ~D" place)
                                    :signature (damage signature place)))
              (loop for place in '(0 15 16 31)
                    collect (refuse signed (format nil "SLH-DSA key byte ~D" place)
                                    :key (damage (signed-key signed) place)))))))

(defun list-changed-sizes (signed)
  (let* ((signature (signed-signature signed))
         (size (length signature))
         (key (signed-key signed))
         (context (signed-context signed)))
    (append (loop for bad in (list (octets) (subseq signature 0 16) (subseq signature 0 (1- size))
                                   (subseq signature 0 (- size 16)) (join-octets signature #(0)))
                  collect (refuse signed (format nil "SLH-DSA signature of ~D" (length bad))
                                  :signature bad))
            (loop for bad in (list (octets) (subseq key 0 16) (subseq key 0 31)
                                   (join-octets key #(0)) (join-octets key key))
                  collect (refuse signed (format nil "SLH-DSA key of ~D" (length bad)) :key bad))
            (loop for bad in (list (octets) (subseq context 0 (1- (length context)))
                                   (join-octets context #(0)) (make-octets 256))
                  collect (refuse signed (format nil "SLH-DSA context of ~D" (length bad))
                                  :context bad)))))

(defun ask-about-test (test)
  "A right signature of the smallest set also goes in with its message in parts, and changed."
  (let* ((signed (read-signed test))
         (set (signed-set signed))
         (is-valid (find-member test "valid"))
         (name (format nil "SLH-DSA ~A ~A" set (find-member test "name"))))
    (cons (make-question name
                         (find-verify-work set)
                         (list-fields signed)
                         (if is-valid *yes* *no*))
          (when (and is-valid (string= set "128s"))
            (cons (make-question (format nil "~A in parts" name)
                                 +verify-parts+ (list-fields signed) *yes*)
                  (append (list-changed-octets signed)
                          (list-changed-sizes signed)))))))

(defun list-published-signatures (tests)
  (loop for test across tests
        append (ask-about-test test)))

(defun find-first-of-sets (tests)
  "The first right signature of each set, in the order of the file."
  (loop with seen = '()
        for test across tests
        for set = (find-member test "set")
        when (and (find-member test "valid") (not (member set seen :test #'string=)))
          collect (read-signed test)
          and do (push set seen)))

(defun list-other-sizes (signed)
  "A right signature and key that are a byte too short or too long."
  (let ((key (signed-key signed))
        (signature (signed-signature signed))
        (name (format nil "SLH-DSA ~A" (signed-set signed))))
    (flet ((shorten (octets)
             (subseq octets 0 (1- (length octets))))
           (extend (octets)
             (join-octets octets #(0))))
      (list (refuse signed (format nil "~A shorter signature" name) :signature (shorten signature))
            (refuse signed (format nil "~A longer signature" name) :signature (extend signature))
            (refuse signed (format nil "~A shorter key" name) :key (shorten key))
            (refuse signed (format nil "~A longer key" name) :key (extend key))))))

(defun list-other-ends (signed)
  "The signature comes twice, at the start and at the end, and once with another size."
  (let* ((signature (signed-signature signed))
         (shorter (subseq signature 0 (1- (length signature))))
         (longer (join-octets signature #(0))))
    (loop for (name first last wanted) in `(("finish" ,signature ,signature ,*yes*)
                                            ("finish short" ,signature ,shorter ,*no*)
                                            ("finish long" ,signature ,longer ,*no*)
                                            ("start long" ,longer ,signature ,*no*))
          collect (make-question (format nil "SLH-DSA ~A ~A" (signed-set signed) name)
                                 +finish-with-another+
                                 (append (list-fields signed :signature first) (list last))
                                 wanted))))

(defun list-sizes (tests)
  (loop for signed in (find-first-of-sets tests)
        append (list-other-sizes signed)
        when (string= (signed-set signed) "128s")
          append (list-other-ends signed)))

(defun ask-openssl (set size)
  "Signatures of OpenSSL over contexts of several sizes."
  (let* ((algorithm (format nil "SLH-DSA-SHA2-~A" set))
         (seed (make-range (* 3 size)))
         (message (encode-text "a message"))
         (context (encode-text "boot"))
         (longest (make-range 255))
         (too-long (make-octets 256))
         (key (find-public-key algorithm seed)))
    (flet ((sign (message context)
             (nth-value 1 (sign-message algorithm seed message context)))
           (ask (name signature context wanted)
             (make-question (format nil "OpenSSL ~A~A" set name)
                            (find-verify-work set)
                            (list key message signature context)
                            wanted)))
      (let ((signature (sign message context)))
        (list (ask "" signature context *yes*)
              (ask " context" signature (encode-text "Boot") *no*)
              (ask " context of 255" (sign message longest) longest *yes*)
              ;; 256 has the low byte 0, so this one is right when the length is cut to a byte.
              (ask " long context" (sign (join-octets too-long message) #()) too-long *no*))))))

(defun list-questions ()
  (let ((tests (read-document "post_quantum/slh_dsa.json")))
    (append (list-published-signatures tests)
            (list-sizes tests)
            (loop for (set size) in '(("128f" 16) ("192f" 24) ("256f" 32))
                  append (ask-openssl set size)))))

(add-group (make-group "slh_dsa" :list-questions #'list-questions))
