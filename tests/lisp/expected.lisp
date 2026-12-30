;;;; What a program printed, held against the file that says what it has to print.

(in-package :ves-tests)

(defun add-exit-line (output code)
  "The bytes of the output, and then a line with the exit code."
  (concatenate '(vector (unsigned-byte 8))
               output
               (map 'vector #'char-code (format nil "exit ~D~%" code))))

(defun describe-diff (expected printed &key (lines 3) (width 200))
  "The first lines of what diff says on two files, as one line."
  (let ((outcome (run-program (list "diff" expected printed) :join-errors t)))
    (join-first-lines (outcome-output outcome) lines :width width)))
