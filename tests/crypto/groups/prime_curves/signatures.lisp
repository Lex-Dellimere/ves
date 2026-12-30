;;;; ECDSA over P-256 against NIST's files, Wycheproof, RFC 6979 and OpenSSL.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :vectors (merge-pathnames "../../vectors.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../../json_vectors.lisp" *load-truename*))
(require :p-256 (merge-pathnames "../../models/p_256.lisp" *load-truename*))
(require :ecdsa (merge-pathnames "../../models/ecdsa.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../../models/openssl_digests.lisp" *load-truename*))
(require :openssl-p-256 (merge-pathnames "../../models/openssl_p_256.lisp" *load-truename*))
(require :openssl-ecdsa (merge-pathnames "../../models/openssl_ecdsa.lisp" *load-truename*))
(require :prime-curve-works (merge-pathnames "works.lisp" *load-truename*))
(require :prime-curve-keys (merge-pathnames "keys.lisp" *load-truename*))
(require :prime-curve-agreements (merge-pathnames "agreements.lisp" *load-truename*))

(defpackage :prime-curve-signatures
  (:use :cl :octets :questions :vectors :json-vectors :p-256 :ecdsa :seeded-random
        :openssl-digests :openssl-p-256 :openssl-ecdsa :prime-curve-works :prime-curve-keys
        :prime-curve-agreements)
  (:export #:list-signatures #:list-made-signatures #:list-forged-signatures
           #:list-against-openssl #:list-encodings))

(in-package :prime-curve-signatures)

(defconstant +last+ (1- (expt 2 256)))

(defparameter *yes* (octets 1))
(defparameter *no* (octets 0))

(defun shorten-digest (name message)
  "The first 256 bits of a hash, as a number of 32 bytes."
  (let ((digest (compute-digest name message)))
    (pack-numbers (read-big (subseq digest 0 (min 32 (length digest)))))))

(defun find-digest-name (block)
  "The section reads P-256,SHA-1 and OpenSSL says SHA1."
  (let ((section (find-field block "section")))
    (remove #\- (subseq section (1+ (position #\, section))))))

(defun is-published-right (block)
  (let ((result (find-field block "Result")))
    (or (null result) (char= (char result 0) #\P))))

(defun ask-about-published (name block)
  (flet ((find-number (field)
           (parse-number (find-field block field))))
    (make-question name
                   +verify+
                   (list (join-octets #(4) (find-number "Qx") (find-number "Qy"))
                         (shorten-digest (find-digest-name block) (find-octets block "Msg"))
                         (join-octets (find-number "R") (find-number "S")))
                   (if (is-published-right block) *yes* *no*))))

(defun list-published-signatures ()
  (loop for file in '("ECDSA_SigGen_P256.rsp" "ECDSA_SigVer_P256.rsp")
        append (loop for block in (find-nist-blocks file)
                     for index from 0
                     when (find-field block "R")
                       collect (ask-about-published (format nil "NIST ~A ~D" file index) block))))

(defun list-wycheproof-signatures ()
  (loop for size in '(256 512)
        for file = (format nil "ecdsa_secp256r1_sha~D_test.json" size)
        append (loop for (group test) in (list-wycheproof file)
                     for name = (format nil "Wycheproof ECDSA SHA-~D ~D"
                                        size (find-member test "tcId"))
                     for digest = (shorten-digest (format nil "SHA~D" size) (find-hex test "msg"))
                     for is-good = (string= (find-member test "result") "valid")
                     collect (make-question name
                                            +verify-encoded+
                                            (list (find-hex group "publicKey" "uncompressed")
                                                  digest
                                                  (find-hex test "sig"))
                                            (if is-good *yes* *no*)))))

(defun list-signatures ()
  (append (list-published-signatures)
          (list-wycheproof-signatures)))

(defun list-forgeries (key index)
  "Signatures that pass when verify compares r with the digest, or takes an r of 0. With a digest
and an r of 0 the sum is the point at infinity, whose x reads as 0."
  (append (loop for digest in (list (pack-numbers 5)
                                    (compute-digest "SHA256" (encode-text "forged")))
                for commitment = (mod (read-big digest) *order*)
                collect (make-question (format nil "forged r = digest, key ~D, digest ~A"
                                               index (print-hex (subseq digest 0 4)))
                                       +verify+
                                       (list key digest (pack-numbers commitment 1))
                                       *no*))
          (loop for number in (list 0 *order*)
                collect (make-question (format nil "forged r = 0, key ~D, digest ~(~X~)"
                                               index number)
                                       +verify+
                                       (list key (pack-numbers number) (pack-numbers 0 1))
                                       *no*))))

(defun list-forged-signatures ()
  (append (list-forgeries *base-key* 0)
          (list-forgeries (flip-key *base-key*) 1)))

(defparameter *example-scalar*
  #xC9AFA9D845BA75166B5C215767B1D6934E50C3DB36E89B127B8A622B120F6721
  "The private key of RFC 6979, section A.2.5.")

(defparameter *examples*
  (list (list "sample"
              #xEFD48B2AACB6A8FD1140DD9CD45E81D69D2C877B56AAF991C34D0EA84EAF3716
              #xF7CB1C942D657C41D436C7A1B6E29F65F3E900DBB9AFF4064DC4AB2F843ACDA8)
        (list "test"
              #xF1ABB023518351CD71D881567B1EA663ED3EFCF6C5132B354F28D3B0B7D38367
              #x019F4113742A2B14BD25926B49C649155F267E60D3814B4C0CC84250E46F0083)))

(defun list-examples ()
  (loop for (text commitment response) in *examples*
        collect (make-question (format nil "RFC 6979 ~A" text)
                               +sign+
                               (list (pack-numbers *example-scalar*)
                                     (compute-digest "SHA256" (encode-text text)))
                               (pack-numbers commitment response))))

(defun ask-for-signatures (index scalar digest extra)
  (let ((key (pack-numbers scalar)))
    (list (make-question (format nil "signature ~D" index)
                         +sign+ (list key digest) (sign-digest scalar digest))
          (make-question (format nil "hedged ~D" index)
                         +sign+ (list key digest extra) (sign-digest scalar digest :extra extra)))))

(defun list-drawn-signatures (source)
  "The first four digests are at the ends of their range and around the order."
  (loop with ends = (list 0 +last+ *order* (1- *order*))
        for scalar in (append (list 1 2 (- *order* 1) (- *order* 2))
                              (loop repeat 20
                                    collect (draw-range source 1 *order*)))
        for index from 0
        for digest = (if (< index (length ends))
                         (pack-numbers (elt ends index))
                         (draw-bytes source 32))
        append (ask-for-signatures index scalar digest (draw-bytes source 32))))

(defun list-made-signatures ()
  (append (list-examples)
          (list-drawn-signatures (make-chance 6979))
          (loop for scalar in (list 0 *order* +last+)
                collect (make-question (format nil "signature with scalar ~(~X~)" scalar)
                                       +sign+
                                       (list (pack-numbers scalar) (make-octets 32))
                                       *refused*))))

(defun ask-against-openssl (index one two digest)
  "The works that two scalars and a digest can check."
  (let* ((own (find-p-256-key one))
         (peer (find-p-256-key two))
         (private (pack-numbers one))
         (shared (agree-p-256 one peer))
         (signature (sign-digest-anew one digest)))
    (list (make-question (format nil "OpenSSL key ~D" index) +find-key+ (list private) own)
          (ask-for-agreement (format nil "OpenSSL ECDH ~D" index) private peer shared)
          (ask-for-agreement (format nil "OpenSSL ECDH short ~D" index)
                             private (shorten-key peer) shared)
          (make-question (format nil "OpenSSL ECDSA ~D" index)
                         +verify-encoded+ (list own digest signature) *yes*)
          (make-question (format nil "OpenSSL ECDSA refused ~D" index)
                         +verify-encoded+ (list own (flip-bit digest 0) signature) *no*))))

(defun list-against-openssl ()
  (loop with source = (make-chance 15)
        for index below 20
        for one = (draw-range source 1 *order*)
        for two = (draw-range source 1 *order*)
        append (ask-against-openssl index one two (draw-bytes source 32))))

(defun list-right-encodings ()
  "Numbers whose DER form needs a zero in front, or fewer bytes than 32."
  (loop with source = (make-chance 690)
        with ends = (list 0 1 127 128 255 256 (1- (expt 2 255)) (expt 2 255) +last+
                          (1- (expt 2 248)) (expt 2 247))
        for commitment in ends
        append (loop for response in (append ends (list (draw-below source (expt 2 256))))
                     for encoded = (encode-signature commitment response)
                     collect (make-question (format nil "DER of ~(~X and ~X~)" commitment response)
                                            +encode+
                                            (list encoded)
                                            (join-octets (pack-numbers commitment response)
                                                         encoded)))))

(defparameter *wrong-encodings*
  `(("nothing" "")
    ("a long form of the size" "308106020101020101")
    ("a byte after the end" "300602010102010100")
    ("a size one too large" "3007020101020101")
    ("a size one too small" "3005020101020101")
    ("a zero in front" "300702020001020101")
    ("a negative number" "3006020181020101")
    ("an empty number" "30050200020101")
    ("33 bytes with no zero"
     ,(format nil "3026022101~A020101" (print-hex (make-octets 32 #x11))))
    ("one number" "3003020101")
    ("three numbers" "3009020101020101020101")
    ("another tag" "3106020101020101")
    ("a number with another tag" "3006030101020101")
    ("no end" "30800201010201010000")))

(defun list-encodings ()
  (append (list-right-encodings)
          (loop for (name digits) in *wrong-encodings*
                collect (make-question (format nil "DER with ~A" name)
                                       +encode+ (list (parse-hex digits)) *refused*))))

(provide :prime-curve-signatures)
