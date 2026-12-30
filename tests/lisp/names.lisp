;;;; The names that the filter on the command line takes.

(in-package :ves-tests)

(defun is-chosen (name filter)
  "Whether the pattern of the filter is found in the name. No filter takes every name."
  (or (null filter)
      (and (find-match filter name) t)))

(defun choose-names (names filter)
  (remove-if-not (lambda (name) (is-chosen name filter)) names))
