;;;; Writes AsconSP800232.json from a folder of NIST's ACVP files: pick_ascon.lisp FOLDER

(require :base (merge-pathnames "../../base.lisp" *load-truename*))
(require :picking (merge-pathnames "../picking.lisp" *load-truename*))

(defpackage :pick-ascon
  (:use :cl :ves-base :ves-base/json :picking))

(in-package :pick-ascon)

(defparameter *sizes* '("payloadLen" "adLen" "len" "outLen" "csLen"))

(defun has-whole-bytes (test)
  (every (lambda (size)
           (zerop (mod (find-word test size 0) 8)))
         *sizes*))

(defun list-kept-tests (folder name)
  (let ((path (join-path folder (format nil "Ascon-~A-SP800-232.json" name))))
    (coerce (loop for (nil . test) in (list-tests path)
                  when (has-whole-bytes test)
                    collect test)
            'simple-vector)))

(defun main (&key words)
  (let ((kept (apply #'make-json-object
                     (loop for name in '("AEAD128" "Hash256" "XOF128" "CXOF128")
                           collect name
                           collect (list-kept-tests (first words) name)))))
    (write-text (find-vector-path "nist/AsconSP800232.json")
                (format nil "~A~%" (write-value kept 1)))

    0))

(run-driver #'main
            :about "Picks the Ascon cases whose parts are whole bytes."
            :words "the folder of the ACVP files")
