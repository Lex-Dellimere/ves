;;;; ves show ast: the nodes of a function, each under the one that holds it.

(defpackage :tree-checks
  (:use :cl :ves-base :ves-base/patterns :checks :shown)
  (:export #:*tree-checks*))

(in-package :tree-checks)

(defparameter *tree-checks*
  '(gives-each-node-under-its-own holds-the-numbers-of-gaps holds-the-numbers-of-nested
    holds-the-numbers-of-guarded takes-a-reaction gives-the-unit-and-the-frame
    names-ast-in-the-help))

(defstruct node
  depth
  text
  line)

(defun gives-each-node-under-its-own ()
  (check-expected "guarded" (show "ast" "rows" "--function" "guarded")))

(defun list-nodes (text)
  (loop for (nil margin words line)
          in (find-matches "(?m)^( +)(\\S.*?)\\s+src/[\\w/]+\\.ves:(\\d+)$" text)
        collect (make-node :depth (floor (length margin) 4)
                           :text words
                           :line (parse-integer line))))

(defun check-depths (nodes)
  "A node is at most one level deeper than the last, and never above the line of its parent."
  (let ((lines '()))
    (dolist (node nodes)
      (let ((depth (node-depth node)))
        (check-that (format nil "~A is one level deeper at most" (node-text node))
                    (<= depth (1+ (length lines))))

        (setf lines (last lines (1- depth)))

        (when lines
          (check-that (format nil "~A stands below its parent" (node-text node))
                      (>= (node-line node) (first lines))))

        (push (node-line node) lines)))))

(defun list-function-lines (source function)
  "Pairs of a number and a line, without the last one."
  (let* ((lines (split-lines source))
         (start (position-if (lambda (line) (starts-with (format nil "~A(" function) line))
                             lines))
         (end (position-if (lambda (line) (member line '("}" "} $ {") :test #'string=))
                           lines :start start)))
    (loop for line in (subseq lines start end)
          for number from (1+ start)
          collect (list number line))))

(defun list-written-numbers (source function)
  "Pairs of a line and a number that stands there."
  (loop for (number line) in (list-function-lines source function)
        unless (starts-with "depth" (string-left-trim " " line))
          append (loop for (digits) in (find-matches "(?<![\\w.])\\d+(?!\\w)"
                                                     (replace-text line ".." " "))
                       collect (list number digits))))

(defun list-shown-numbers (nodes)
  (loop for node in nodes
        for (nil digits) = (find-match "^number  (\\d+)" (node-text node))
        when digits
          collect (list (node-line node) digits)))

(defun is-before (one two)
  (or (< (first one) (first two))
      (and (= (first one) (first two))
           (string< (second one) (second two)))))

(defun check-numbers (function)
  "Each number that is written in the function has a node on its line."
  (let ((nodes (list-nodes (show "ast" "rows" "--function" function))))
    (check-depths nodes)
    (check-same "the numbers"
                (sort (list-shown-numbers nodes) #'is-before)
                (sort (list-written-numbers (read-main "rows") function) #'is-before))))

(defun holds-the-numbers-of-gaps ()
  (check-numbers "gaps"))

(defun holds-the-numbers-of-nested ()
  (check-numbers "nested"))

(defun holds-the-numbers-of-guarded ()
  (check-numbers "guarded"))

(defun takes-a-reaction ()
  (check-line "^        for  *src/main\\.ves:\\d+$" (show "ast" "rows" "--reaction" "Main")))

(defun gives-the-unit-and-the-frame ()
  (check-line "^        type  vector3 of metres per seconds in sensor "
              (show "ast" "turning" "--function" "seen")))

(defun names-ast-in-the-help ()
  (check-help "ast"))
