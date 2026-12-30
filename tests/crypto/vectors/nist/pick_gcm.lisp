;;;; Copies the NIST CAVP cases of GCM that the library can run: pick_gcm.lisp FOLDER

(require :base (merge-pathnames "../../base.lisp" *load-truename*))
(require :picking (merge-pathnames "../picking.lisp" *load-truename*))

(defpackage :pick-gcm
  (:use :cl :ves-base :ves-base/patterns)
  (:import-from :picking #:find-vector-path))

(in-package :pick-gcm)

(defparameter *names*
  '("gcmEncryptExtIV128.rsp" "gcmEncryptExtIV256.rsp" "gcmDecrypt128.rsp" "gcmDecrypt256.rsp"))

(defparameter *part-start* "[Keylen = ")

(defun split-into-parts (text)
  "The head of a file, then each part from the line with the size of its key on."
  (loop with start = 0
        for next = (search *part-start* text :start2 (min (1+ start) (length text)))
        collect (subseq text start next)
        while next
        do (setf start next)))

(defun is-kept (part)
  (and (contains "[IVlen = 96]" part)
       (find-match "\\[Taglen = (96|128)\\]" part)))

(defun pick-parts (text)
  "NIST ends its lines with two characters, and the picked file does with one."
  (destructuring-bind (head . parts) (split-into-parts (remove #\Return text))
    (join-texts (cons head (remove-if-not #'is-kept parts)))))

(defun main (&key words)
  (dolist (name *names* 0)
    (write-text (find-vector-path (join-path "nist" name))
                (pick-parts (read-text (join-path (first words) name))))))

(run-driver #'main
            :about "Copies the GCM cases with a nonce of 96 bits and a tag of 96 or 128 bits."
            :words "the folder of the unpacked archive gcmtestvectors.zip")
