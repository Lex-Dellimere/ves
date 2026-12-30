;;;; Writes lms.json from the published files: pick_lms.lisp RFC_FOLDER ACVP_FOLDER

(require :base (merge-pathnames "../../base.lisp" *load-truename*))
(require :picking (merge-pathnames "../picking.lisp" *load-truename*))

(defpackage :pick-lms
  (:use :cl :ves-base :ves-base/patterns :ves-base/json :picking))

(in-package :pick-lms)

(defparameter *rfc-cases*
  '(("RFC 8554 F.1" "rfc8554.txt" "Test Case 1 Public Key" "Test Case 2 Private Key")
    ("RFC 8554 F.2" "rfc8554.txt" "Test Case 2 Public Key" nil)
    ("RFC 9858 A.1" "rfc9858.txt" "A.1.  Test Case 1" "A.2.  Test Vector")
    ("RFC 9858 A.3" "rfc9858.txt" "A.3.  Test Vector" "A.4.  Test Vector")
    ("RFC 9858 A.4" "rfc9858.txt" "A.4.  Test Vector" "Acknowledgements"))
  "The name of each case, its file, and the headings where it begins and where it ends.")

(defparameter *row* "^   (?:\\S.*?\\S|\\S)??\\s+([0-9a-f]{2,32})(?:\\s.*)?$"
  "A line with bytes in hexadecimal behind a name or none.")

(defparameter *parts*
  '(("HSS public key" . "key") ("Message" . "message") ("HSS signature" . "signature")))

(defun starts-trimmed (start line)
  (starts-with start (string-trim " " line)))

(defun find-part (line)
  "The part that a line begins, or nil."
  (unless (starts-with "   Test" line)
    (cdr (assoc-if (lambda (start)
                     (starts-trimmed start line))
                   *parts*))))

(defun find-row (line)
  "The digits in a line, or nil."
  (let ((digits (second (find-match *row* line))))
    (and digits
         (evenp (length digits))
         digits)))

(defun gather-parts (lines)
  "Names and values of the three parts."
  (loop with part = nil
        with rows = '()
        for line in lines
        do (setf part (or (find-part line) part))
           (when (and part (find-row line))
             (push (cons part (find-row line)) rows))
        finally (return (loop for (nil . name) in *parts*
                              collect name
                              collect (join-texts (loop for (owner . digits) in (reverse rows)
                                                        when (string= owner name)
                                                          collect digits))))))

(defun cut-lines (lines first last)
  "From the last line with the first heading up to the last one with the second, or to the end."
  (flet ((find-heading (heading)
           (position-if (lambda (line)
                          (starts-trimmed heading line))
                        lines
                        :from-end t)))
    (subseq lines (find-heading first) (and last (find-heading last)))))

(defun list-rfc-cases (folder)
  (loop for (name file first last) in *rfc-cases*
        for lines = (split-lines (read-text (join-path folder file)))
        collect (apply #'make-json-object "name" name "form" "HSS" "valid" t
                       (gather-parts (cut-lines lines first last)))))

(defun list-acvp-cases (folder)
  (loop for revision in '("1.0" "SP800-208")
        for path = (join-path folder (format nil "LMS-sigVer-~A" revision)
                              "internalProjection.json")
        append (loop for (group . test) in (list-tests path)
                     collect (make-json-object
                              "name" (format nil "ACVP LMS ~A ~D ~A" revision
                                             (find-word test "tcId") (find-word test "reason"))
                              "form" "LMS"
                              "valid" (find-word test "testPassed")
                              "key" (find-lowered group "publicKey")
                              "message" (find-lowered test "message")
                              "signature" (find-lowered test "signature")))))

(defun main (&key words)
  (destructuring-bind (rfc-folder acvp-folder) words
    (let ((picked (append (list-rfc-cases rfc-folder) (list-acvp-cases acvp-folder))))
      (write-cases "post_quantum/lms.json" picked)

      (dolist (one picked 0)
        (print-line "~A~{ ~D~}" (find-word one "name")
                    (loop for part in '("key" "message" "signature")
                          collect (floor (length (find-word one part)) 2)))))))

(run-driver #'main
            :about "Picks the LMS and HSS cases of RFC 8554, RFC 9858 and NIST."
            :words "the folder of the RFCs and the folder of the ACVP files")
