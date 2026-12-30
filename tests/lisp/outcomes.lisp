;;;; What a driver says about the end of a program and about its lines.

(in-package :ves-tests)

(defconstant timeout-code 124)
(defconstant signal-base 128)

(defun find-shell-code (outcome)
  "The exit code that a shell gives for a program under a limit of time."
  (cond ((outcome-timed-out outcome) timeout-code)
        ((outcome-signal outcome) (+ signal-base (outcome-signal outcome)))
        (t (outcome-code outcome))))

(defun join-first-lines (text count &key (width 200))
  "The first lines as one line, each cut to the width."
  (let ((lines (split-lines text)))
    (join-texts (loop for line in lines
                      repeat count
                      collect (cut-text line width))
                " ")))
