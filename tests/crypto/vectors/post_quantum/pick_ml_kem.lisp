;;;; Writes ml_kem.json: pick_ml_kem.lisp ACVP_FOLDER WYCHEPROOF_FOLDER

(require :base (merge-pathnames "../../base.lisp" *load-truename*))
(require :octets (merge-pathnames "../../models/octets.lisp" *load-truename*))
(require :openssl-digests (merge-pathnames "../../models/openssl_digests.lisp" *load-truename*))
(require :picking (merge-pathnames "../picking.lisp" *load-truename*))

(defpackage :pick-ml-kem
  (:use :cl :ves-base :ves-base/json :picking)
  (:import-from :octets #:parse-hex #:print-hex)
  (:import-from :openssl-digests #:compute-digest))

(in-package :pick-ml-kem)

(defparameter *levels* '(512 768 1024))

(defun shorten (&rest parts)
  "The digest that stands for a key or a cipher text in the answers."
  (print-hex (compute-digest "SHA3-256" (parse-hex (join-texts parts)))))

(defun make-case (name level work fields wanted)
  (make-json-object "name" name
                    "level" level
                    "work" work
                    "fields" (map 'simple-vector #'string-downcase fields)
                    "wanted" (string-downcase wanted)))

(defun join-words (test &rest names)
  (join-texts (loop for name in names
                    collect (find-word test name))))

(defun write-answer (code &rest parts)
  (format nil "~(~2,'0X~)~{~A~}" code parts))

;;; NIST

(defun list-acvp-tests (folder name)
  (list-tests (join-path folder name "internalProjection.json")))

(defun read-level (group)
  "The number in a name such as ML-KEM-512."
  (parse-integer (find-word group "parameterSet") :start (length "ML-KEM-")))

(defun make-new-key-case (group test)
  (make-case (format nil "ACVP ~D" (find-word test "tcId"))
             (read-level group)
             "generate"
             (list (join-words test "d" "z"))
             (shorten (find-word test "ek") (find-word test "dk"))))

(defun make-nist-case (group test count)
  "nil for a test that is left out. count says how many of its kind there were."
  (let ((name (join-present (format nil "ACVP tr1 ~D" (find-word test "tcId"))
                            (find-word test "reason")))
        (level (read-level group))
        (kind (find-word group "function"))
        (has-seed (string= (find-word group "keyFormat") "seed"))
        (has-passed (find-word test "testPassed" nil)))
    (flet ((make (work names wanted)
             (make-case name level work
                        (loop for name in names
                              collect (apply #'join-words test (split-words name)))
                        wanted)))
      (cond ((and (string= kind "encapsulation") (<= count 4))
             (make "encapsulate" '("ek" "m")
                   (write-answer 1 (find-word test "k") (shorten (find-word test "c")))))
            ((and (string= kind "decapsulation") has-seed)
             (make "open with seed" '("d z" "c") (write-answer 1 (find-word test "k"))))
            ((and (string= kind "decapsulation") (= count 1))
             (make "decapsulate" '("dk" "c") (write-answer 1 (find-word test "k"))))
            ((string= kind "encapsulationKeyCheck")
             (make "read key" '("ek") (write-answer (if has-passed 1 0))))
            ((and (string= kind "decapsulationKeyCheck") (<= count 2))
             (make "decapsulate" '("dk" "") (write-answer (if has-passed 2 0))))))))

(defun list-nist-cases (folder)
  (append (loop for (group . test) in (list-acvp-tests folder "ML-KEM-keyGen-FIPS203")
                collect (make-new-key-case group test))
          (loop with counts = (make-hash-table :test #'equal)
                for (group . test) in (list-acvp-tests folder "ML-KEM-encapDecap-FIPS203-tr1")
                for kind = (list (read-level group) (find-word group "function")
                                 (find-word group "keyFormat") (find-word test "reason"))
                for one = (make-nist-case group test (count-kind counts kind))
                when one
                  collect one)))

;;; Wycheproof

(defun list-numbered-tests (folder level kind)
  "Lists of how many of its kind there were, the name and the test."
  (loop with counts = (make-hash-table :test #'equal)
        with path = (join-path folder (format nil "mlkem_~D_~A.json" level kind))
        for (nil . test) in (list-tests path)
        for comment = (find-word test "comment")
        for flags = (coerce (find-word test "flags" #()) 'list)
        for start = (subseq comment 0 (search " seeds " comment))
        collect (list (count-kind counts (list (find-word test "result") flags start))
                      (join-present (format nil "Wycheproof ~A ~D ~D" kind level
                                            (find-word test "tcId"))
                                    comment)
                      test)))

(defun list-key-cases (folder level)
  (loop for (count name test) in (list-numbered-tests folder level "keygen_seed_test")
        when (<= count 10)
          collect (make-case name level "generate" (list (find-word test "seed"))
                             (shorten (find-word test "ek") (find-word test "dk")))))

(defun list-sealing-cases (folder level)
  "The driver takes a message of 32 bytes only."
  (loop for (count name test) in (list-numbered-tests folder level "encaps_test")
        for is-valid = (has-passed test)
        when (and (= (length (find-word test "m")) 64)
                  (<= count (if is-valid 4 6)))
          collect (make-case name level "encapsulate"
                             (list (find-word test "ek") (find-word test "m"))
                             (if is-valid
                                 (write-answer 1 (find-word test "K")
                                               (shorten (find-word test "c")))
                                 (write-answer 0)))))

(defun list-opening-cases (folder level)
  "The driver takes a seed of 64 bytes only."
  (loop for (count name test) in (list-numbered-tests folder level "test")
        for is-plain = (and (has-passed test) (zerop (length (find-word test "flags"))))
        when (and (= (length (find-word test "seed")) 128)
                  (<= count (if is-plain 6 12)))
          collect (make-case name level "open with seed"
                             (list (find-word test "seed") (find-word test "c"))
                             (if (has-passed test)
                                 (write-answer 1 (find-word test "K"))
                                 (write-answer 2)))))

(defun has-wrong-key (test)
  (intersection '("IncorrectDecapsulationKeyLength" "InvalidDecapsulationKey")
                (coerce (find-word test "flags") 'list)
                :test #'string=))

(defun list-long-key-cases (folder level)
  (loop for (nil name test) in (list-numbered-tests folder level "semi_expanded_decaps_test")
        collect (make-case name level "decapsulate"
                           (list (find-word test "dk") (find-word test "c"))
                           (cond ((has-passed test) (write-answer 1 (find-word test "K")))
                                 ((has-wrong-key test) (write-answer 0))
                                 (t (write-answer 2))))))

(defun list-google-cases (folder level)
  (append (list-key-cases folder level)
          (list-sealing-cases folder level)
          (list-opening-cases folder level)
          (list-long-key-cases folder level)))

(defun print-counts (cases)
  (loop for level in *levels*
        for works = (loop for one in cases
                          when (= (find-word one "level") level)
                            collect (find-word one "work"))
        do (dolist (work (sort (remove-duplicates works :test #'string=) #'string<))
             (print-line "~D ~A ~D" level work (count work works :test #'string=)))))

(defun main (&key words)
  (destructuring-bind (nist google) words
    (let ((picked (append (list-nist-cases nist)
                          (loop for level in *levels*
                                append (list-google-cases google level)))))
      (write-cases "post_quantum/ml_kem.json" picked)
      (print-counts picked)

      0)))

(run-driver #'main
            :about "Picks a few ML-KEM cases of each kind from NIST and Wycheproof."
            :words "the folder of the ACVP files and the folder of the Wycheproof files")
