;;;; X25519 against RFC 7748, Wycheproof and OpenSSL.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../../json_vectors.lisp" *load-truename*))
(require :modular (merge-pathnames "../../models/modular.lisp" *load-truename*))
(require :edwards-25519 (merge-pathnames "../../models/edwards_25519.lisp" *load-truename*))
(require :x-25519 (merge-pathnames "../../models/x_25519.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :openssl-codes (merge-pathnames "../../models/openssl_codes.lisp" *load-truename*))
(require :openssl-curve-25519
         (merge-pathnames "../../models/openssl_curve_25519.lisp" *load-truename*))
(require :curve-works (merge-pathnames "works.lisp" *load-truename*))

(defpackage :curve-exchange
  (:use :cl :octets :questions :groups :json-vectors :modular :edwards-25519 :x-25519
        :seeded-random :openssl-curve-25519 :curve-works)
  (:export #:list-published-exchanges #:list-drawn-exchanges #:list-low-exchanges
           #:list-wycheproof-exchanges #:list-low-points #:list-exchange-secrets
           #:list-exchange-leftovers))

(in-package :curve-exchange)

(defparameter *peer* (convert-point (multiply-point 12345 *base*))
  "A public key for the runs whose answer is not compared.")

(defparameter *salt* (encode-text "salt"))
(defparameter *label* (encode-text "label"))

(defun mark-good (octets)
  "An answer with a yes in front."
  (join-octets #(1) octets))

(defun list-wycheproof-exchanges ()
  (loop for (nil test) in (list-wycheproof "x25519_test.json")
        for shared = (find-hex test "shared")
        collect (make-question (format nil "Wycheproof X25519 ~D" (find-member test "tcId"))
                               +agree+
                               (list (find-hex test "private") (find-hex test "public"))
                               (if (every #'zerop shared)
                                   (make-octets 33)
                                   (mark-good shared)))))

(defparameter *published-products*
  '(("a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4"
     "e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c"
     "c3da55379de9c6908e94ea4df28d084f32eccf03491c71f754b4075577a28552")
    ("4b66e9d4d1b4673c5ad22691957d6af5c11b6421e0ea01d42ca4169e7918ba0d"
     "e5210f12786811d3f4b7959d0538ae2c31dbe7106fc03c3efc4cd549c715a493"
     "95cbde9476e8907d7aade45cb4b873f88b595a68799fa152e6f8f7647aac7957"))
  "Section 5.2 of RFC 7748: a scalar, a point and their product.")

(defun list-published-products ()
  (loop for (private public shared) in *published-products*
        collect (make-question "RFC 7748 section 5.2"
                               +agree+
                               (list (parse-hex private) (parse-hex public))
                               (mark-good (parse-hex shared)))))

(defun list-published-agreement ()
  "Section 6.1 of RFC 7748, both ways."
  (let ((alice (parse-hex "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a"))
        (bob (parse-hex "5dab087e624a8a4b79e17f8b83800ee66f3bb1292618b6fd1c2f8b27ff88e0eb"))
        (first (parse-hex "8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a"))
        (second (parse-hex "de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f"))
        (shared (parse-hex "4a5d9d5ba4ce2de1728e3bf480350f25e07e21c947d19e3376f09b3c1e161742")))
    (list (make-question "RFC 7748 section 6.1 Alice" +find-exchange-key+ (list alice) first)
          (make-question "RFC 7748 section 6.1 Bob" +find-exchange-key+ (list bob) second)
          (make-question "RFC 7748 section 6.1 one side"
                         +agree+ (list alice second) (mark-good shared))
          (make-question "RFC 7748 section 6.1 other side"
                         +agree+ (list bob first) (mark-good shared)))))

(defun list-published-exchanges ()
  (let ((base (write-little 9 32))
        (once (parse-hex "422c8e7a6227d7bca1350b3e2bb7279f7897b87bb6854b783c60e80311ae3079")))
    (append (list-published-products)
            (list-published-agreement)
            (list (make-question "RFC 7748 one iteration"
                                 +iterate+ (list base base #(1)) once)))))

(defun ask-for-exchange (index mine other)
  "The three works that a pair of private keys can check."
  (let* ((public (find-x-25519-key mine))
         (peer (find-x-25519-key other))
         (shared (agree-x-25519 mine peer))
         (label (join-octets public peer)))
    (list (make-question (format nil "random X25519 ~D" index)
                         +agree+ (list mine peer) (mark-good shared))
          (make-question (format nil "random X25519 key ~D" index)
                         +find-exchange-key+ (list mine) public)
          (make-question (format nil "X25519 with HKDF ~D" index)
                         +agree-and-extract+
                         (list mine peer *salt* label)
                         (openssl-codes:derive-key "SHA256" shared *salt* label 32)))))

(defun list-drawn-exchanges (source)
  (loop for index below 12
        for mine = (draw-bytes source 32)
        append (ask-for-exchange index mine (draw-bytes source 32))))

(defun list-low-points (y-coordinates)
  "The points of prime order among those with the given y."
  (loop for y-coordinate in y-coordinates
        for point = (decode-point (write-little y-coordinate 32))
        when (and point (is-same-point (multiply-point *order* point) *neutral*))
          collect point))

(defun list-low-products ()
  "Points whose u in X25519 is small."
  (list-low-points (loop for number from 2 below 200
                         for inverse = (invert-modulo (1+ number) *prime*)
                         collect (mod (* (1- number) inverse) *prime*))))

(defun list-low-exchanges (source)
  "Results near 0. The field leaves most of them with the prime added until they are settled."
  (cons (make-question "X25519 key of -1"
                       +find-exchange-key+
                       (list (write-little (1- (* 5 *order*)) 32))
                       (write-little 9 32))
        (loop for point in (list-low-products)
              for index below 8
              for private = (draw-bytes source 32)
              for inverse = (invert-modulo (clamp-scalar private) *order*)
              collect (make-question (format nil "low X25519 ~D" index)
                                     +agree+
                                     (list private
                                           (convert-point (multiply-point inverse point)))
                                     (mark-good (convert-point point))))))

(defun list-exchange-secrets ()
  (list (make-secret "X25519::derive_public_key"
                     (lambda (filling)
                       (make-probe +find-exchange-key+ (make-filling 32 filling)))
                     :fillings 3)
        (make-secret "X25519::agree and extract_root"
                     (lambda (filling)
                       (make-probe +agree-and-extract+
                                   (make-filling 32 filling) *peer* *salt* *label*))
                     :fillings 3)))

(defun list-exchange-parts (private)
  "The key, both coordinates that the ladder leaves, and the shared secret."
  (multiple-value-bind (x-coordinate z-coordinate) (find-ladder-end private *peer*)
    (list (cons "key" private)
          (cons "x of the ladder" x-coordinate)
          (cons "z of the ladder" z-coordinate)
          (cons "shared secret" (agree-x-25519 private *peer*)))))

(defun list-exchange-leftovers (private)
  (let* ((parts (list-exchange-parts private))
         (key (subseq parts 0 1)))
    (list (make-leftover "X25519::make_key alone"
                         (make-probe +make-exchange-key-alone+ private) key)
          (make-leftover "X25519::derive_public_key"
                         (make-probe +find-exchange-key+ private) key)
          (make-leftover "X25519::agree"
                         (make-probe +agree+ private *peer*) (subseq parts 0 3))
          (make-leftover "X25519::agree and extract_root"
                         (make-probe +agree-and-extract+ private *peer* *salt* *label*)
                         parts))))

(provide :curve-exchange)
