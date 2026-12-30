;;;; ML-DSA against NIST ACVP, Wycheproof and OpenSSL.

(require :groups (merge-pathnames "../../groups.lisp" *load-truename*))
(require :json-vectors (merge-pathnames "../../json_vectors.lisp" *load-truename*))
(require :seeded-random (merge-pathnames "../../models/seeded_random.lisp" *load-truename*))
(require :openssl-post-quantum
         (merge-pathnames "../../models/openssl_post_quantum.lisp" *load-truename*))
(require :lattice-works (merge-pathnames "works.lisp" *load-truename*))
(require :lattice-hints (merge-pathnames "hints.lisp" *load-truename*))

(defpackage :lattice-signatures
  (:use :cl :octets :questions :json-vectors :seeded-random :openssl-post-quantum :lattice-works
        :lattice-hints)
  (:export #:list-signature-questions))

(in-package :lattice-signatures)

(defconstant +modulus+ 8380417)

(defparameter *yes* (octets 1))
(defparameter *no* (octets 0))

(defun ask-about-test (keys test)
  "A test of ACVP also goes in with its message in parts."
  (let* ((level (find-member test "level"))
         (name (format nil "ML-DSA-~D ~A" level (find-member test "name")))
         (fields (list (parse-hex (aref keys (find-member test "key")))
                       (find-hex test "message")
                       (find-hex test "context")
                       (find-hex test "signature")))
         (wanted (if (find-member test "valid") *yes* *no*)))
    (cons (make-question name (find-verify-work level) fields wanted)
          (when (search "ACVP" name)
            (list (make-question (format nil "~A in parts" name)
                                 (find-verify-parts-work level) fields wanted))))))

(defun list-published-signatures ()
  (loop with document = (read-document "post_quantum/ml_dsa.json")
        with keys = (find-member document "keys")
        for test across (find-member document "cases")
        append (ask-about-test keys test)))

(defun list-key-pairs ()
  "The key given at the end must be the one the check began with."
  (let ((message (encode-text "two"))
        (other (find-public-key "ML-DSA-44" (make-octets 32 1))))
    (multiple-value-bind (key signature) (sign-message "ML-DSA-44" (make-octets 32) message)
      (loop for (name first last wanted) in `(("one key" ,key ,key ,*yes*)
                                              ("two keys" ,other ,key ,*no*)
                                              ("two keys back" ,key ,other ,*no*))
            collect (make-question (format nil "ML-DSA ~A" name)
                                   +verify-with-key-again+
                                   (list first message #() signature last)
                                   wanted)))))

(defparameter *halves*
  '((44 47 95232) (65 48 261888))
  "The work for the high parts of a level, and the gamma 2 of the standard.")

(defun split-value (value half)
  "The high and the low part of algorithm 36 in FIPS 204."
  (let* ((low (mod value (* 2 half)))
         (centred (if (> low half) (- low (* 2 half)) low))
         (rest (- value centred)))
    (if (= rest (1- +modulus+))
        (values 0 (1- centred))
        (values (floor rest (* 2 half)) centred))))

(defun find-high-part (value is-hinted half)
  "Algorithm 40 with a hint, and the high part of algorithm 37 without one."
  (multiple-value-bind (high low) (split-value value half)
    (let ((step (cond ((not is-hinted) 0)
                      ((plusp low) 1)
                      (t -1))))
      (mod (+ high step) (floor (1- +modulus+) (* 2 half))))))

(defun list-values (source half)
  "The numbers around each place where the high part changes, and others."
  (append (loop for edge from 0 below (+ +modulus+ half) by half
                append (loop for value from (- edge 2) to (+ edge 2)
                             when (< -1 value +modulus+)
                               collect value))
          (loop repeat 500
                collect (draw-below source +modulus+))))

(defun list-high-parts ()
  (loop with source = (make-chance "high parts")
        for (level work half) in *halves*
        for values = (list-values source half)
        for sent = (join-list (loop for value in values
                                    collect (write-little value 4)))
        append (loop for (name . mark) in `(("without" . ,(octets)) ("with" . ,*yes*))
                     for is-hinted = (string= name "with")
                     collect (make-question
                              (format nil "ML-DSA-~D high parts, ~A hints" level name)
                              work
                              (list sent mark)
                              (coerce (loop for value in values
                                            collect (find-high-part value is-hinted half))
                                      'octets)))))

(defstruct signed
  "A right signature of OpenSSL, from which the wrong ones are made."
  level key message context signature)

(defun name-signed (signed)
  (format nil "OpenSSL ML-DSA-~D" (signed-level signed)))

(defun sign-drawn (source level)
  (let* ((message (draw-bytes source 40))
         (context (encode-text "boot"))
         (seed (draw-bytes source 32)))
    (multiple-value-bind (key signature)
        (sign-message (format nil "ML-DSA-~D" level) seed message context)
      (make-signed :level level :key key :message message :context context
                   :signature signature))))

(defun refuse (signed name &key (key (signed-key signed)) (message (signed-message signed))
                             (context (signed-context signed))
                             (signature (signed-signature signed)))
  "One part of the four is another one."
  (make-question (format nil "~A ~A" (name-signed signed) name)
                 (find-verify-work (signed-level signed))
                 (list key message context signature)
                 *no*))

(defun list-changed-octets (source signed)
  "One bit changed in every part of the signature and of the key."
  (destructuring-bind (start columns size) (list-parts (signed-level signed))
    (let* ((signature (signed-signature signed))
           (key (signed-key signed))
           (middles (loop for column below columns
                          collect (+ start (* size column) (floor size 2))))
           (ends (list (+ start (* size columns)) (1- (length signature)))))
      (flet ((damage (octets place)
               (flip-bit octets (+ (* 8 place) (draw-below source 8)))))
        (append (loop for place in (append (list 0 (1- start)) middles ends)
                      collect (refuse signed (format nil "signature byte ~D" place)
                                      :signature (damage signature place)))
                (loop for place in (list 0 31 32 (floor (length key) 2) (1- (length key)))
                      collect (refuse signed (format nil "key byte ~D" place)
                                      :key (damage key place))))))))

(defun list-changed-messages (signed)
  (loop with message = (signed-message signed)
        for bad in (list (flip-bit message 0)
                         (subseq message 0 (1- (length message)))
                         (join-octets message #(0))
                         (octets))
        collect (refuse signed (format nil "message of ~D" (length bad)) :message bad)))

(defun list-changed-contexts (signed)
  (let* ((context (signed-context signed))
         (shorter (subseq context 0 3)))
    (append (loop for (name bad) in `(("nothing" ,(octets))
                                      ("a byte less" ,shorter)
                                      ("a byte more" ,(join-octets context #(0)))
                                      ("another letter" ,(encode-text "Boot"))
                                      ("256 bytes" ,(join-list (loop repeat 64
                                                                     collect context))))
                  collect (refuse signed (format nil "context of ~A" name) :context bad))
            (list (refuse signed "moved context"
                          :context shorter
                          :message (join-octets (subseq context 3) (signed-message signed)))))))

(defun list-wrong-sizes (signed)
  (let* ((signature (signed-signature signed))
         (key (signed-key signed))
         (start (first (list-parts (signed-level signed)))))
    (append (loop for bad in (list (octets)
                                   (subseq signature 0 start)
                                   (subseq signature 0 (1- (length signature)))
                                   (join-octets signature #(0)))
                  collect (refuse signed (format nil "signature of ~D" (length bad))
                                  :signature bad))
            (loop for bad in (list (octets)
                                   (subseq key 0 31)
                                   (subseq key 0 32)
                                   (subseq key 0 (1- (length key)))
                                   (join-octets key #(0)))
                  collect (refuse signed (format nil "key of ~D" (length bad)) :key bad)))))

(defun list-changed-signatures (level)
  (let* ((source (make-chance (format nil "ML-DSA-~D" level)))
         (signed (sign-drawn source level)))
    (append (list (make-question (name-signed signed)
                                 (find-verify-work level)
                                 (list (signed-key signed) (signed-message signed)
                                       (signed-context signed) (signed-signature signed))
                                 *yes*))
            (list-changed-octets source signed)
            (list-changed-messages signed)
            (list-changed-contexts signed)
            (list-wrong-sizes signed))))

(defun list-signature-questions ()
  (append (list-published-signatures)
          (list-key-pairs)
          (list-high-parts)
          (mapcan #'list-other-hints *signature-levels*)
          (mapcan #'list-lonely-hints '(65 87))
          (mapcan #'list-changed-signatures *signature-levels*)))

(provide :lattice-signatures)
