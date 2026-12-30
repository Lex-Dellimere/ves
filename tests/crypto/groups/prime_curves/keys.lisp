;;;; Keys of P-256 against NIST's files, OpenSSL and wrong encodings.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :vectors (merge-pathnames "../../vectors.lisp" *load-truename*))
(require :modular (merge-pathnames "../../models/modular.lisp" *load-truename*))
(require :p-256 (merge-pathnames "../../models/p_256.lisp" *load-truename*))
(require :openssl-p-256 (merge-pathnames "../../models/openssl_p_256.lisp" *load-truename*))
(require :prime-curve-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :prime-curve-keys
  (:use :cl :octets :questions :vectors :modular :p-256 :prime-curve-works)
  (:import-from :openssl-p-256 #:find-p-256-key)
  (:export #:*base-key* #:list-keys #:list-table-points))

(in-package :prime-curve-keys)

(defparameter *base-key*
  (pack-key (point-x-coordinate *base*) (point-y-coordinate *base*)))

(defparameter *y-of-0* (raise-modulo *curve-constant* (floor (1+ *prime*) 4) *prime*)
  "One of the two y that belong to an x of 0.")

(defconstant +x-of-1+ #x6916FAC45E568B6B9E2E2ECD611B282E5FCC40A3067D601057F879CE5A8A73CC
  "An x whose point has a y of 1.")

(defconstant +last+ (1- (expt 2 256)))

(defun write-both (key)
  "What the program answers to a key that it takes: the whole form and the short one."
  (join-octets key (shorten-key key)))

(defun list-published-keys ()
  (loop for block in (find-nist-blocks "ECDSA_KeyPair_P256.rsp")
        for index from 0
        for scalar = (find-field block "d")
        when scalar
          collect (make-question (format nil "NIST KeyPair ~D" index)
                                 +find-key+
                                 (list (parse-number scalar))
                                 (join-octets #(4)
                                              (parse-number (find-field block "Qx"))
                                              (parse-number (find-field block "Qy"))))))

(defun fill-digits (text size)
  "Hex digits with zeros in front."
  (format nil "~V,1,0,'0@A" size text))

(defun parse-published-key (block)
  "A whole key. Some coordinates have more than 64 digits, and then both get as many."
  (let* ((first (find-field block "Qx"))
         (second (find-field block "Qy"))
         (size (max 64 (length first) (length second))))
    (parse-hex (format nil "04~A~A" (fill-digits first size) (fill-digits second size)))))

(defun list-checked-keys ()
  (loop for block in (find-nist-blocks "ECDSA_PKV_P256.rsp")
        for index from 0
        for key = (parse-published-key block)
        for is-good = (char= (char (find-field block "Result") 0) #\P)
        collect (make-question (format nil "NIST PKV ~D" index)
                               +read-key+
                               (list key)
                               (if is-good (write-both key) *refused*))))

(defun change-first (first)
  "The base key with another first byte."
  (join-octets (vector first) (subseq *base-key* 1)))

(defun list-wrong-keys ()
  (let ((x-coordinate (subseq *base-key* 1 33)))
    `(("infinity" ,(octets 0))
      ("nothing" ,(octets))
      ("zeros" ,(pack-key 0 0))
      ("a byte too few" ,(subseq *base-key* 0 64))
      ("a byte too many" ,(join-octets *base-key* #(0)))
      ("a hybrid form" ,(change-first 6))
      ("another hybrid form" ,(change-first 7))
      ("a whole key marked short" ,(change-first 2))
      ("a short key marked whole" ,(join-octets #(4) x-coordinate))
      ("a short key marked 0" ,(join-octets #(0) x-coordinate))
      ("y one off" ,(flip-bit *base-key* (* 8 64)))
      ("x at the prime" ,(pack-key *prime* *y-of-0*))
      ("short x at the prime" ,(join-octets #(2) (pack-numbers *prime*)))
      ("short x above the prime" ,(join-octets #(2) (pack-numbers +last+)))
      ("y above the prime" ,(pack-key +x-of-1+ (1+ *prime*))))))

(defun list-refused-keys ()
  (loop for (name key) in (list-wrong-keys)
        collect (make-question (format nil "key with ~A" name) +read-key+ (list key) *refused*)))

(defun ask-for-forms (given whole)
  (let ((title (format nil "key ~A" (print-hex given)))
        (wanted (write-both whole)))
    (list (make-question title +read-key+ (list given) wanted)
          (make-question (format nil "~A again" title)
                         +read-key+ (list (shorten-key whole)) wanted))))

(defun list-taken-keys ()
  (let ((low-key (pack-key +x-of-1+ 1)))
    (append (list (make-question "key with y at 1"
                                 +read-key+ (list low-key) (write-both low-key))
                  (make-question "key with y at -1"
                                 +read-key+ (list (flip-key low-key))
                                 (write-both (flip-key low-key))))
            (loop for key in (list *base-key* (pack-key 0 *y-of-0*))
                  append (ask-for-forms key key)
                  append (ask-for-forms (shorten-key key) key)
                  append (ask-for-forms (flip-key key) (flip-key key))))))

(defun list-refused-scalars ()
  (append (loop for scalar in (list 0 *order* (1+ *order*) +last+)
                append (loop for work in (list +find-key+ +make-signing-key+
                                               +make-agreement-key+)
                             collect (make-question (format nil "scalar ~(~X~) in ~D" scalar work)
                                                    work (list (pack-numbers scalar)) *refused*)))
          (list (make-question "scalar 1" +find-key+ (list (pack-numbers 1)) *base-key*))))

(defun list-any-scalars ()
  "The work that takes a scalar modulo the order."
  (loop for (scalar wanted) in (list (list 0 *refused*)
                                     (list *order* *refused*)
                                     (list 1 *base-key*)
                                     (list (1+ *order*) *base-key*)
                                     (list (1- *order*) (flip-key *base-key*)))
        collect (make-question (format nil "public key of ~(~X~)" scalar)
                               +find-key-of-any-scalar+ (list (pack-numbers scalar)) wanted)))

(defun list-taken-scalars ()
  (let ((one (list (pack-numbers 1))))
    (list (make-question "scalar 1 for signatures" +make-signing-key+ one *base-key*)
          (make-question "scalar 1 for agreement" +make-agreement-key+ one (octets 1))
          (make-question "scalar -1" +find-key+
                         (list (pack-numbers (1- *order*))) (flip-key *base-key*)))))

(defun list-keys ()
  (append (list-published-keys)
          (list-checked-keys)
          (list-refused-keys)
          (list-taken-keys)
          (list-refused-scalars)
          (list-any-scalars)
          (list-taken-scalars)))

(defun list-table-points ()
  "The 15 points that Crypto::P256Base keeps, each at the lowest and at the highest step."
  (loop for place in '(0 63)
        append (loop for index from 1 below 16
                     for scalar = (loop for tooth below 4
                                        when (logbitp tooth index)
                                          sum (ash 1 (+ (* 64 tooth) place)))
                     when (< scalar *order*)
                       collect (make-question (format nil "table ~D at ~D" index place)
                                              +find-key+
                                              (list (pack-numbers scalar))
                                              (find-p-256-key scalar)))))

(provide :prime-curve-keys)
