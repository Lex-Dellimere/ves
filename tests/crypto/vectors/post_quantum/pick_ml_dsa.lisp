;;;; Writes ml_dsa.json: pick_ml_dsa.lisp ACVP_FOLDER WYCHEPROOF_FOLDER

(require :base (merge-pathnames "../../base.lisp" *load-truename*))
(require :picking (merge-pathnames "../picking.lisp" *load-truename*))

(defpackage :pick-ml-dsa
  (:use :cl :ves-base :ves-base/json :picking))

(in-package :pick-ml-dsa)

(defconstant +kept-of-nist+ 2)
(defconstant +kept-of-google+ 3)

(defun is-pure (group)
  (and (string= (find-word group "signatureInterface") "external")
       (string= (find-word group "preHash") "pure")))

(defun read-level (group)
  "The number in a name such as ML-DSA-44."
  (parse-integer (find-word group "parameterSet") :start (length "ML-DSA-")))

(defun list-nist-cases (folder)
  "Pairs of a kind and a case."
  (loop for (group . test) in (list-tests (join-path folder "ML-DSA-sigVer-FIPS204"
                                                     "internalProjection.json"))
        for reason = (find-word test "reason")
        when (is-pure group)
          collect (cons (list "ACVP" (read-level group) reason)
                        (make-json-object
                         "name" (format nil "ACVP ~D ~A" (find-word test "tcId") reason)
                         "level" (read-level group)
                         "valid" (find-word test "testPassed")
                         "key" (find-lowered test "pk")
                         "message" (find-lowered test "message")
                         "context" (find-lowered test "context")
                         "signature" (find-lowered test "signature")))))

(defun name-kind (test level)
  "Each comment about a wrong hint is a kind of its own."
  (let ((flags (coerce (find-word test "flags") 'list)))
    (list* "Wycheproof" level (find-word test "result")
           (if (member "InvalidHintsEncoding" flags :test #'string=)
               (append flags (list (find-word test "comment")))
               flags))))

(defun list-google-cases (folder level)
  "Pairs of a kind and a case."
  (loop for (group . test) in (list-tests (join-path folder
                                                     (format nil "mldsa_~D_verify_test.json"
                                                             level)))
        collect (cons (name-kind test level)
                      (make-json-object
                       "name" (join-present (format nil "Wycheproof ~D" (find-word test "tcId"))
                                            (find-word test "comment"))
                       "level" level
                       "valid" (has-passed test)
                       "key" (find-word group "publicKey")
                       "message" (find-word test "msg")
                       "context" (find-word test "ctx")
                       "signature" (find-word test "sig")))))

(defun gather-kinds (pairs)
  "A list of the kind and its cases for each kind, in the order in which they come up."
  (loop with kinds = (make-hash-table :test #'equal)
        for (kind . one) in pairs
        do (push one (gethash kind kinds))
        finally (return (loop for kind being the hash-keys of kinds using (hash-value cases)
                              collect (cons kind (reverse cases))))))

(defun pick-shortest (kind cases)
  "The cases with the shortest messages."
  (let ((sorted (stable-sort cases #'< :key (lambda (one)
                                              (length (find-word one "message")))))
        (most (if (string= (first kind) "ACVP") +kept-of-nist+ +kept-of-google+)))
    (subseq sorted 0 (min most (length sorted)))))

(defun number-keys (cases)
  "Puts the number of its key into each case, and gives the keys."
  (let ((keys (sort (remove-duplicates (loop for one in cases
                                             collect (find-word one "key"))
                                       :test #'string=)
                    #'string<)))
    (dolist (one cases keys)
      (setf (gethash "key" one) (position (gethash "key" one) keys :test #'string=)))))

(defun write-picked (cases)
  (let ((keys (number-keys cases)))
    (write-text (find-vector-path "post_quantum/ml_dsa.json")
                (format nil "{\"keys\": ~A,~%\"cases\": [~%~A~%]}~%"
                        (write-value (coerce keys 'simple-vector))
                        (join-texts (mapcar #'write-value cases) (format nil ",~%"))))))

(defun main (&key words)
  (destructuring-bind (nist google) words
    (let ((picked (loop for (kind . cases) in (gather-kinds
                                               (append (list-nist-cases nist)
                                                       (loop for level in '(44 65 87)
                                                             append (list-google-cases google
                                                                                       level))))
                        append (pick-shortest kind cases))))
      (write-picked picked)
      (print-line "~D cases, ~D of them valid" (length picked)
                  (count-if (lambda (one)
                              (find-word one "valid"))
                            picked))

      0)))

(run-driver #'main
            :about "Picks a few ML-DSA cases of each kind from NIST and Wycheproof."
            :words "the folder of the ACVP files and the folder of the Wycheproof files")
