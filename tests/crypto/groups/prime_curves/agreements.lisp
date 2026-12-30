;;;; ECDH over P-256 against NIST's file and Wycheproof.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :vectors (merge-pathnames "../../vectors.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../../json_vectors.lisp" *load-truename*))
(require :p-256 (merge-pathnames "../../models/p_256.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../../models/openssl_codes.lisp" *load-truename*))
(require :prime-curve-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :prime-curve-agreements
  (:use :cl :octets :questions :vectors :json-vectors :p-256 :prime-curve-works)
  (:export #:*salt* #:*label* #:ask-for-agreement #:list-agreements))

(in-package :prime-curve-agreements)

(defparameter *salt* (encode-text "salt"))
(defparameter *label* (encode-text "label"))

(defun ask-for-agreement (name private peer shared)
  "shared is nil when the program must refuse the key of the peer."
  (make-question name
                 +agree+
                 (list private peer *salt* *label*)
                 (if shared
                     (openssl-codes:derive-key "SHA256" shared *salt* *label* 32)
                     *refused*)))

(defun parse-key (block first second)
  "A whole key from two fields."
  (join-octets #(4)
               (parse-number (find-field block first))
               (parse-number (find-field block second))))

(defun list-published-agreements ()
  (loop for block in (find-nist-blocks "ECC_CDH_P256.txt")
        for index from 0
        for shared = (find-field block "ZIUT")
        when shared
          append (let ((private (parse-number (find-field block "dIUT"))))
                   (list (ask-for-agreement (format nil "NIST ECC CDH ~D" index)
                                            private
                                            (parse-key block "QCAVSx" "QCAVSy")
                                            (parse-number shared))
                         (make-question (format nil "NIST ECC CDH key ~D" index)
                                        +find-key+
                                        (list private)
                                        (parse-key block "QIUTx" "QIUTy"))))))

(defun ask-about-test (title test point is-right)
  (ask-for-agreement (format nil "Wycheproof ECDH ~A ~D" title (find-member test "tcId"))
                     (parse-number (find-member test "private"))
                     point
                     (when is-right
                       (find-hex test "shared"))))

(defun is-invalid (test)
  (string= (find-member test "result") "invalid"))

(defun list-point-agreements ()
  (loop for (nil test) in (list-wycheproof "ecdh_secp256r1_ecpoint_test.json")
        collect (ask-about-test "point" test (find-hex test "public") (not (is-invalid test)))))

(defparameter *key-heads*
  (list (parse-hex "3059301306072a8648ce3d020106082a8648ce3d030107034200")
        (parse-hex "3039301306072a8648ce3d020106082a8648ce3d030107032200"))
  "What stands before a whole and before a short point in the DER form of a key.")

(defun find-point (key)
  "The point inside the DER form of a key, or nil when the form is another one."
  (loop for head in *key-heads*
        for size = (length head)
        when (and (> (length key) size)
                  (equalp head (subseq key 0 size))
                  (= (length key) (+ 2 (aref head 1))))
          return (subseq key size)))

(defun is-on-curve (key)
  "A short key is taken for right, since it holds no y."
  (or (= (length key) 33)
      (let ((x-coordinate (read-big (subseq key 1 33)))
            (y-coordinate (read-big (subseq key 33))))
        (zerop (mod (- (expt x-coordinate 3) (* 3 x-coordinate) (- *curve-constant*)
                       (expt y-coordinate 2))
                    *prime*)))))

(defun name-pair (private point)
  (format nil "~A ~A" private (print-hex point)))

(defun list-seen-pairs ()
  "The keys of the file with bare points."
  (let ((seen (make-hash-table :test 'equal)))
    (loop for (nil test) in (list-wycheproof "ecdh_secp256r1_ecpoint_test.json")
          for pair = (name-pair (find-member test "private") (find-hex test "public"))
          do (setf (gethash pair seen) t))

    seen))

(defun list-key-agreements ()
  "The tests with a key in the form of DER, if its point is not in the other file."
  (loop with seen = (list-seen-pairs)
        for (nil test) in (list-wycheproof "ecdh_secp256r1_test.json")
        for point = (find-point (find-hex test "public"))
        when (and point (not (gethash (name-pair (find-member test "private") point) seen)))
          collect (ask-about-test "key" test point
                                  (and (not (is-invalid test)) (is-on-curve point)))))

(defun list-agreements ()
  (append (list-published-agreements)
          (list-point-agreements)
          (list-key-agreements)))

(provide :prime-curve-agreements)
