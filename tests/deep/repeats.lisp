;;;; Writes out the repeated lines of a program.

(defpackage :repeats
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:write-repeats))

(in-package :repeats)

(defun fill-line (line number)
  "{number}, {before} and {rest} stand for a round, the one before it and its rest by 5."
  (loop for (name value) in (list (list "{number}" number)
                                  (list "{before}" (1- number))
                                  (list "{rest}" (mod number 5)))
        do (setf line (replace-text line name (princ-to-string value))))

  line)

(defun fill-lines (lines first-number last-number)
  (loop for number from first-number to last-number
        append (loop for line in lines
                     collect (fill-line line number))))

(defun write-repeats (text)
  "The lines from \"repeat FIRST..LAST\" to \"end repeat\" stand once for each number."
  (let ((written '())
        (inside '())
        (bounds nil))
    (dolist (line (split-lines text))
      (let ((start (find-match "^repeat (\\d+)\\.\\.(\\d+)$" line)))
        (cond (start
               (setf bounds (mapcar #'parse-integer (rest start))))
              ((string= line "end repeat")
               (setf written (append (reverse (fill-lines (reverse inside)
                                                          (first bounds)
                                                          (second bounds)))
                                     written))
               (setf inside '())
               (setf bounds nil))
              (bounds
               (push line inside))
              (t
               (push line written)))))

    (format nil "~{~A~%~}" (reverse written))))

(provide :repeats)
