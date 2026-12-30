;;;; Values with one owner that are copied, and values that are built by hand.

(require :misuses (merge-pathnames "misuses.lisp" *load-truename*))

(defpackage :owner-misuses
  (:use :cl :misuses)
  (:export #:list-owner-misuses))

(in-package :owner-misuses)

(defparameter *owned*
  '(("a CCM key" "CCM::make_key(bytes)" "CCM::forget" 16)
    ("a GCM key" "GCM::make_key(bytes, 16)" "GCM::forget" 16)
    ("a CMAC key" "CMAC::make_key(bytes, 16)" "CMAC::forget" 16)
    ("an Ascon key" "AsconAEAD128::make_key(bytes)" "AsconAEAD128::forget" 16)
    ("a ChaCha20 key" "ChaCha20Poly1305::make_key(bytes)" "ChaCha20Poly1305::forget" 32)
    ("an HMAC key" "HMAC::make_key(bytes)" "HMAC::forget_key" 32)
    ("an HKDF root" "HKDF::make_root(bytes)" "HKDF::forget" 32)
    ("an X25519 key" "X25519::make_key(bytes)" "X25519::forget" 32)
    ("an Ed25519 key" "Ed25519::make_key(bytes)" "Ed25519::forget" 32)
    ("a random part for Ed25519" "Ed25519::make_random_bytes(bytes)" "Ed25519::forget_random" 32)
    ("a random part for ECDSA" "ECDSA::make_random_bytes(bytes)" "ECDSA::forget_random" 32)
    ("a random part for ML-KEM" "MLKEM::make_random_bytes(bytes)" "MLKEM::forget_random" 32)
    ("a seed for ML-KEM" "MLKEMKeys::make_seed(bytes)" "MLKEMKeys::forget_seed" 64)
    ("a key that wraps keys" "KeyWrap::make_key(bytes)" "KeyWrap::forget" 32)
    ("a boot stage" "DICE::start(bytes)" "DICE::forget" 32)
    ("a prefix of SHA-256" "SHA256::make_prefix(bytes)" "SHA256::drop_prefix" 64)
    ("a SHA-512 hash" "SHA512::start()" "SHA512::forget" 0)
    ("a SHA-3 hash" "SHA3::start_256()" "SHA3::forget" 0)
    ("a SHAKE128 stream" "SHAKE128::make_stream(\"text\")" "SHAKE128::forget" 0))
  "What makes a value, what ends it, and the count of bytes that it is made from.")

(defparameter *sealed-values*
  '(("a CCM key" "made: CCM::Key<16> = CCM::Key { schedule = [44] }")
    ("a GCM key"
     "made: GCM::Key<16> = GCM::Key { tag_size = 4, schedule = [44], hash_key = [4] }")
    ("a CMAC key"
     "made: CMAC::Key<16> = CMAC::Key { tag_size = 4, schedule = [44], subkey = [4] }")
    ("an Ascon key" "made = AsconAEAD128::Key { words = [2] }")
    ("a ChaCha20 key" "made = ChaCha20Poly1305::Key { bytes = [32] }")
    ("an HMAC key" "made = HMAC::Key { block = [64] }")
    ("an HKDF root" "made = HKDF::Root { bytes = [32] }")
    ("an X25519 key" "made = X25519::PrivateKey { bytes = [32] }")
    ("a shared secret of X25519" "made = X25519::SharedSecret { bytes = [32] }")
    ("an Ed25519 key"
     "made = Ed25519::SigningKey { scalar = [8], prefix = [32], verifier = [32] }")
    ("a key of ECDH" "made = ECDH::PrivateKey { scalar = [8] }")
    ("a shared secret of ECDH" "made = ECDH::Shared { bytes = [32] }")
    ("a public key of P-256" "made = P256Keys::PublicKey { point = 0 }")
    ("a public key of ML-KEM" "made: MLKEMKeys::PublicKey<2> = MLKEMKeys::PublicKey { "
     "vector = map(0..1, (_) -> [384]), seed = [32] }")
    ("a verified image" "made = BootManifest::Verified { "
     "load_address = 0, size = 1, entry = 64, security_version = 1, release = 1 }")
    ("a key for sectors" "made: XTS::Key<16> = XTS::Key { data = [44], place = [44] }")
    ("a key that wraps keys" "made: KeyWrap::Key<16> = KeyWrap::Key { schedule = [44] }")
    ("a boot stage" "made = DICE::Stage { identity = [32], storage = [32] }")
    ("a prefix of SHA-256" "made = SHA256::Prefix { state = [8] }")
    ("a nonce" "made: Nonces::Nonce<12> = Nonces::Nonce { bytes = [12] }"))
  "Values that only their own module may build. A number in brackets stands for so many zeros.")

(defun fill-in-zeros (text)
  (with-output-to-string (stream)
    (loop with start = 0
          for open = (position #\[ text :start start)
          while open
          do (let ((close (position #\] text :start open)))
               (write-string text stream :start start :end open)
               (write-string (write-zeros (parse-integer text :start (1+ open) :end close)) stream)
               (setf start (1+ close)))
          finally (write-string text stream :start start))))

(defun make-copy (name maker end count)
  (let* ((setup (append (when (plusp count)
                          (list (write-secret-bytes count)))
                        (list (format nil "owned = ~A" maker))))
         (ending (format nil "~A(owned)" end)))
    (make-misuse (format nil "~A is copied" name)
                 *moved*
                 (append setup (list ending))
                 (append setup (list "other = owned" ending (format nil "~A(other)" end))))))

(defun make-forgery (name &rest parts)
  (make-misuse (format nil "~A is built by hand" name)
               *sealed*
               '()
               (list (fill-in-zeros (format nil "~{~A~}" parts)))))

(defun list-owner-misuses ()
  (append (loop for row in *owned*
                collect (apply #'make-copy row))
          (loop for row in *sealed-values*
                collect (apply #'make-forgery row))))

(provide :owner-misuses)
