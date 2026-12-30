;;;; Writes the expected output of the two test programs of the texts of numbers.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :text-expected
  (:use :cl :ves-base :ves-base/patterns))

(in-package :text-expected)

(ves-loader:load-parts "reading" "writing")

(defun read-program (name)
  (read-text (project-path "tests/programs" name "src/main.ves")))

(defun write-expected (name lines)
  "Each line ends with a space, and the last says that the program ends with 0."
  (write-text (project-path "tests/programs" name "expected.txt")
              (format nil "~{~{~A~^ ~} ~%~}exit 0~%" lines)))

(defun make-signed (value bits)
  (let ((kept (logand value (1- (ash 1 bits)))))
    (- kept (ash (ash kept (- (1- bits))) bits))))

(defun list-values (source)
  (let ((listed (first (find-match "(?s)\\n    var values.*?\\]\\n" source))))
    (mapcar (lambda (found)
              (parse-integer (remove #\_ (first found) :start 2) :start 2 :radix 16))
            (find-matches "0x[0-9A-F_]+" listed))))

(defun list-value-columns (value)
  (list (format nil "~D" value)
        (format nil "~D" (make-signed value 64))
        (format nil "~X" value)
        (format nil "~4,'0X" value)
        (format nil "~B" value)
        (format nil "~8,'0B" (logand value #xFF))
        (write-float (logand value #x7F7FFFFF) 24 -149 127 32)
        (write-float (logand value #x7FEFFFFFFFFFFFFF) 53 -1074 1023 64)
        (write-steps (make-signed value 32) 16)
        (write-steps (make-signed value 16) 15)
        (write-steps (make-signed value 32) 31)))

(defun list-texts (source)
  "The texts that the program reads, each ended there by a written \\n."
  (let ((joined (join-texts (mapcar #'second
                                    (find-matches "read\\(out, line, \"(.*?)\"\\)" source)))))
    (butlast (split-text joined "\\n"))))

(defun list-text-columns (text)
  (list (read-float text 24 -149 127 32)
        (read-float text 53 -1074 1023 64)
        (read-steps text 16 32)
        (read-steps text 15 16)
        (read-steps text 31 32)
        (read-whole text 10 nil)
        (read-whole text 10 t)
        (read-whole text 16 nil)
        (read-whole text 2 nil)))

(defun main ()
  (let ((values (list-values (read-program "numbers_to_text")))
        (texts (list-texts (read-program "text_to_numbers"))))
    (write-expected "numbers_to_text" (mapcar #'list-value-columns values))
    (write-expected "text_to_numbers" (mapcar #'list-text-columns texts))
    (print-line "~D values and ~D texts" (length values) (length texts))

    (if (and values texts) 0 1)))

(run-driver #'main :about "Writes the expected output of the programs of the texts of numbers.")
