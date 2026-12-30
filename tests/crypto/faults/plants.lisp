;;;; The faults that go into a copy of the library, and the questions that must notice each.

(require :expected (merge-pathnames "expected.lisp" *load-truename*))

(defpackage :plants
  (:use :cl :expected)
  (:export #:plant #:plant-name #:plant-group #:plant-module #:plant-old #:plant-new
           #:plant-list-questions #:plant-has-images #:*plants*))

(in-package :plants)

(defstruct (plant (:constructor make-plant (name group module old new list-questions
                                             &key has-images)))
  "old becomes new in a module. With has-images the answers say where a boot loader jumps to."
  name group module old new list-questions has-images)

(defun write-lines (&rest lines)
  (format nil "~{~A~%~}" lines))

(defparameter *climb*
  (write-lines "            climb.tree = climb.tree >> height"
               "        }"))

(defparameter *write-response*
  (write-lines "        Numbers::write(signature[32..63], response.items)"))

(defparameter *step-back*
  (write-lines "        each(1..64, (index) -> step(room, choices, 64 - index))"))

(defparameter *reduce*
  (write-lines "        Scalars25519::reduce_product(room.items, 32)"))

(defparameter *mix*
  (write-lines "        mix(generator, extra, [], [])"
               ""))

(defparameter *first-look*
  (concatenate 'string
               "when has_form(manifest) and is_for(manifest, policy) "
               "and fits(manifest, policy) and is_new {"))

(defparameter *plants*
  (list
   (make-plant "boot without the first signature check" "boot" "boot_manifest.ves"
               (write-lines "        when is_signed(bytes) {")
               (write-lines "        when length(bytes) == 128 or is_signed(bytes) {")
               #'list-wrong-images
               :has-images t)
   (make-plant "boot without the first look at the policy" "boot" "boot_manifest.ves"
               *first-look*
               "when is_new or not is_new {"
               #'list-images-for-others
               :has-images t)
   (make-plant "boot without the digest check" "boot" "boot_manifest.ves"
               "Secrets::is_equal(digest, manifest.digest) and same_size {"
               "same_size or Secrets::is_equal(digest, manifest.digest) {"
               #'list-wrong-images
               :has-images t)
   (make-plant "Ed25519 with a wrong S" "curves" "ed_25519.ves"
               *reduce*
               (concatenate 'string
                            *reduce*
                            (write-lines "        room.items[32] = room.items[32] ^ 1"))
               #'list-spoiled-signatures)
   (make-plant "Ed25519 with a key that does not decode" "curves" "edwards_25519.ves"
               (write-lines "        in_range & on_curve & ((zero & (0 -% sign)) ^ 0xFFFF_FFFF)")
               (write-lines "        in_range & on_curve & zero & (0 -% sign)")
               #'list-undecoded-keys)
   (make-plant "ECDH with a product at infinity" "prime_curves" "p_256_points.ves"
               *step-back*
               (concatenate 'string
                            *step-back*
                            (write-lines "        Numbers::set(room.numbers[sum_z], P256::zero)"))
               #'list-answers-at-infinity)
   (make-plant "ECDSA with a wrong s" "prime_curves" "ecdsa.ves"
               *write-response*
               (concatenate 'string
                            (write-lines "        response.items[0] = response.items[0] ^ 1")
                            *write-response*)
               #'list-spoiled-digests)
   (make-plant "ECDSA with a first number above the order" "prime_curves" "hmac_generator.ves"
               (concatenate 'string *mix* (write-lines "        true"))
               (concatenate 'string
                            *mix*
                            (write-lines "        for index in 0..(length(filled) - 1) {"
                                         "            when generator.answered {"
                                         "                1 -> filled[index] = 0xFF"
                                         "                _ -> none"
                                         "            }"
                                         "        }"
                                         ""
                                         "        true"))
               #'list-second-numbers)
   (make-plant "SLH-DSA with a wrong first byte of the root" "slh_dsa" "slh_dsa.ves"
               *climb*
               (concatenate 'string
                            *climb*
                            (write-lines "" "        node[0] = node[0] ^ 1"))
               #'list-wrong-roots)
   (make-plant "SLH-DSA with a wrong last byte of the root" "slh_dsa" "slh_dsa.ves"
               *climb*
               (concatenate 'string
                            *climb*
                            (write-lines ""
                                         "        last: usize = climb.shape.size - 1"
                                         "        node[last] = node[last] ^ 1"))
               #'list-wrong-roots)))

(provide :plants)
