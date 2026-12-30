;;;; The walk over the machine code has to find each secret branch, address and division alone.

(defpackage :secret-walk
  (:use :cl :ves-base :changed-compilers :secret-refusals)
  (:export #:test-walk))

(in-package :secret-walk)

(defparameter *silencing-changes*
  '(("ves/ir/builder.ves"
     "        when work.messages.quiet or Report::is_repeated(work, 1102, node) {
            true -> none
"
     "        when work.messages.quiet or node != 0 {
            true -> none
")
    ("ves/ir/builder.ves"
     "        when work.messages.quiet or Report::is_repeated(work, 1102, node) {
            true -> ret
"
     "        when work.messages.quiet or node != 0 {
            true -> ret
")
    ("ves/check/layouts/parts.ves"
     "Expressions::flow_error(work, 1102, node, \" is secret and is used as an index\")"
     "none")
    ("ves/check/choices/patterns.ves"
     "        when (marks & 2) != 0 {
            true -> {
"
     "        when (marks & 4) != 0 {
            true -> {
"))
  "They make a compiler whose front end says nothing about secrets.")

(defparameter *cases-without-a-branch* '(("LinuxThumb" "branch.ves"))
  "The code picks a value without a branch, which is allowed.")

(defun test-walk (compiler)
  (with-work-folder (folder)
    (judge-time-cases (make-changed-compiler compiler folder *silencing-changes*)
                      (set-difference (list-refused-cases)
                                      *cases-without-a-branch*
                                      :test #'equal))))
