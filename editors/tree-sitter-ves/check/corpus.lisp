;;;; Runs the tests in test/corpus with no tool but the library.

(defpackage :ves-editors/corpus
  (:use :cl :ves-base :ves-base/patterns :ves-editors/parser-program :ves-editors/trees)
  (:export #:run-corpus))

(in-package :ves-editors/corpus)

(defparameter *test*
  (concatenate 'string
               "(?sm)^=+\\n(.*?)\\n((?::\\w+\\n)*)=+\\n\\n?"
               "(.*?)\\n-{3,}\\n(.*?)(?=^=+\\n|\\z)")
  "The name, the marks, the source and the tree of one test.")

(defun print-node (node with-fields)
  "The tree of a node the way the tests write it."
  (let ((field (if (and (tree-node-field node) with-fields)
                   (concatenate 'string (tree-node-field node) ": ")
                   ""))
        (kind (tree-node-kind node)))
    (cond ((tree-node-is-missing node)
           (format nil " ~A(MISSING ~:[\"~A\"~;~A~])" field (tree-node-is-named node) kind))
          ((tree-node-is-named node)
           (format nil " ~A(~A~{~A~})" field kind
                   (loop for child in (tree-node-children node)
                         collect (print-node child with-fields))))
          (t ""))))

(defun tighten (tree)
  (replace-matches "\\s+\\)" (join-texts (split-words tree) " ") ")"))

(defun check-tree (nodes place wanted)
  (let ((given (string-trim " " (print-node (svref nodes 0) (contains ": (" wanted)))))
    (unless (string= given wanted)
      (format nil "~A: wanted ~A, given ~A" place wanted given))))

(defun run-test (parser file test)
  "What is wrong with one test, or NIL."
  (destructuring-bind (name marks source tree) (rest test)
    (let ((place (format nil "~A: ~A" (base-name file) name))
          (nodes (read-tree parser (encode-text (format nil "~A~%" source)))))
      (if (contains ":error" marks)
          (unless (tree-node-is-broken (svref nodes 0))
            (format nil "~A is accepted" place))
          (check-tree nodes place (tighten tree))))))

(defun run-corpus (parser)
  "How many tests ran, and a line for each that is wrong."
  (let ((folder (find-grammar-file "test/corpus"))
        (count 0)
        (wrong '()))
    (dolist (file (list-files folder :pattern "*.txt"))
      (dolist (test (find-matches *test* (read-text (join-path folder file))))
        (incf count)

        (let ((fault (run-test parser file test)))
          (when fault
            (push fault wrong)))))

    (values count (reverse wrong))))
