;;;; Writes two .rsp files from the text of NIST's examples: pick_sha_3_examples.lisp FOLDER

(require :base (merge-pathnames "../../base.lisp" *load-truename*))
(require :picking (merge-pathnames "../picking.lisp" *load-truename*))

(defpackage :pick-sha-3-examples
  (:use :cl :ves-base :ves-base/patterns)
  (:import-from :picking #:find-vector-path))

(in-package :pick-sha-3-examples)

(defparameter *long-message*
  (join-texts (loop repeat 200
                    collect "a3"))
  "The 1,600 bits that NIST hashes in its second example.")

(defun read-page (folder name)
  "The text of a page that pdftotext has written."
  (remove #\Page (read-text (join-path folder (format nil "~A.txt" name)))))

(defun find-bytes-after (printed head)
  "The bytes in hexadecimal that follow the last line with a heading."
  (loop with place = (+ (search head printed :from-end t) (length head))
        with found = '()
        for line in (rest (split-lines (subseq printed place)))
        for is-row = (match-whole "\\s*(?:[0-9A-F]{2}\\s*)+" line)
        while (or is-row (null found))
        when is-row
          do (setf found (append found (split-words line)))
        finally (return (string-downcase (join-texts found)))))

(defun write-examples (name first-lines examples)
  "The first lines are controls of format, and each example is a list of names and values."
  (write-text (find-vector-path (join-path "nist" name))
              (format nil "~{# ~?~%~}~{~%~{~A = ~A~%~}~}"
                      (loop for line in first-lines
                            append (list line '()))
                      examples)))

;;; Plain messages

(defun make-plain-example (folder name bits message part)
  (list "Name" name
        "Len" bits
        "Msg" message
        "Out" (find-bytes-after (read-page folder (format nil "~A_~A" name part))
                                (if (starts-with "SHAKE" name) "Output val is" "Hash val is"))))

(defun list-plain-examples (folder)
  (loop for name in '("SHA3-256" "SHA3-512" "SHAKE128" "SHAKE256")
        for long-part = (if (starts-with "SHAKE" name) "Msg1600" "1600")
        collect (make-plain-example folder name 0 "00" "Msg0")
        collect (make-plain-example folder name 1600 *long-message* long-part)))

;;; Messages with a customization

(defun write-hex (text)
  (format nil "~(~{~2,'0X~}~)" (coerce (encode-text text) 'list)))

(defun find-customization (sample)
  "NIST writes (null) for an empty one."
  (let ((found (second (find-match "S \\(as a character string\\) is\\s+\"(.*?)\"" sample))))
    (write-hex (if (string= found "(null)") "" found))))

(defun find-data (sample)
  "The first block of data, which stands before the output that is asked for."
  (find-bytes-after (subseq sample 0 (search "Requested" sample)) "Data is"))

(defun find-padded-message (sample)
  "What KMAC hands to cSHAKE: the padded key, the data and the size of the output."
  (join-texts (list (find-bytes-after sample "byte_padded stuff")
                    (find-data sample)
                    (find-bytes-after sample "Right_encoded L"))))

(defun list-samples (folder page count title name find-message)
  (loop with parts = (split-at-matches "Sample #\\d+" (read-page folder page))
        for number from 1 to count
        for sample = (elt parts number)
        collect (list "Sample" (format nil "~A ~D" title number)
                      "N" (write-hex name)
                      "S" (find-customization sample)
                      "Msg" (funcall find-message sample)
                      "Out" (find-bytes-after sample "Outval is"))))

(defun list-customized-examples (folder)
  (append (list-samples folder "cSHAKE_samples" 2 "cSHAKE128" "" #'find-data)
          (list-samples folder "KMAC_samples" 3 "KMAC128" "KMAC" #'find-padded-message)))

(defun main (&key words)
  (let ((folder (first words)))
    (write-examples "SHA3Examples.rsp"
                    '("Example values that NIST publishes for SHA-3 and SHAKE.")
                    (list-plain-examples folder))
    (write-examples "CSHAKE128Examples.rsp"
                    '("Example values that NIST publishes for cSHAKE128 and KMAC128."
                      "KMAC128 is cSHAKE128 with N = KMAC over the padded key, the message ~
                       and the output size.")
                    (list-customized-examples folder))

    0))

(run-driver #'main
            :about "Picks the examples of SHA-3, SHAKE, cSHAKE128 and KMAC128."
            :words "the folder with the pages of NIST, turned into text by pdftotext -layout")
