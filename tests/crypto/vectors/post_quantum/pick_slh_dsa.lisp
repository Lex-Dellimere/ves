;;;; Writes slh_dsa.json: pick_slh_dsa.lisp ACVP_FOLDER

(require :base (merge-pathnames "../../base.lisp" *load-truename*))
(require :picking (merge-pathnames "../picking.lisp" *load-truename*))

(defpackage :pick-slh-dsa
  (:use :cl :ves-base :ves-base/json :picking))

(in-package :pick-slh-dsa)

(defparameter *sets* "SLH-DSA-SHA2-")

(defun is-in-library (group)
  "The sets of the draft SP 800-230 end with -24."
  (let ((name (find-word group "parameterSet")))
    (and (string= (find-word group "preHash") "pure")
         (starts-with *sets* name)
         (not (ends-with "-24" name)))))

(defun make-case (group test)
  (make-json-object "name" (format nil "ACVP ~D ~A" (find-word test "tcId")
                                   (find-word test "reason"))
                    "set" (subseq (find-word group "parameterSet") (length *sets*))
                    "valid" (find-word test "testPassed")
                    "key" (find-lowered test "pk")
                    "message" (find-lowered test "message")
                    "context" (find-lowered test "context")
                    "signature" (find-lowered test "signature")))

(defun is-kept (group test)
  "The refused signatures of one set stand for all, since each is long."
  (or (find-word test "testPassed")
      (ends-with "128s" (find-word group "parameterSet"))))

(defun list-cases (folder)
  "The first test for each reason in a set."
  (loop with counts = (make-hash-table :test #'equal)
        for (group . test) in (list-tests (join-path folder "SLH-DSA-sigVer-FIPS205-tr1"
                                                     "internalProjection.json"))
        for kind = (list (find-word group "tgId") (find-word test "reason"))
        when (and (is-in-library group)
                  (= (count-kind counts kind) 1)
                  (is-kept group test))
          collect (make-case group test)))

(defun main (&key words)
  (let ((picked (list-cases (first words))))
    (write-cases "post_quantum/slh_dsa.json" picked)

    (dolist (one picked 0)
      (print-line "~A ~A ~D" (find-word one "set") (find-word one "name")
                  (floor (length (find-word one "signature")) 2)))))

(run-driver #'main
            :about "Picks an SLH-DSA case for each reason from NIST."
            :words "the folder of the ACVP files")
