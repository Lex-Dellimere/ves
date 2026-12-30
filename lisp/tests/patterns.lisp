;;;; Checks of regular expressions.

(defpackage :ves-base-tests/patterns
  (:use :cl :ves-base :ves-base-tests :ves-base/patterns))

(in-package :ves-base-tests/patterns)

(define-check "the first match with its groups"
  (demand-equal '("error[V0101]: no" "0101" "no" nil)
                (find-match "error\\[V(\\d+)\\]: (\\w+)( more)?" "an error[V0101]: no"))
  (demand-equal nil (find-match "x" "abc"))
  (demand-equal '("b") (find-match "(?m)^b$" (format nil "a~%b~%c"))))

(define-check "a match of the whole text"
  (demand-equal '("ab" "b") (match-whole "a(b)|c" "ab"))
  (demand-equal nil (match-whole "a|ab" "abc"))
  (demand-equal nil (match-whole "a" (format nil "a~%"))))

(define-check "all matches"
  (demand-equal '(("a1" "1") ("a22" "22")) (find-matches "a(\\d+)" "a1 b a22"))
  (demand-equal nil (find-matches "x" "abc")))

(define-check "replacing by a text and by a function"
  (demand-equal "\\1-\\1" (replace-matches "\\d+" "1-22" "\\1"))
  (demand-equal "<1>-<22>" (replace-matches "(\\d)\\d*" "1-22"
                                            (lambda (parts) (format nil "<~A>" (first parts)))))
  (demand-equal "b" (replace-matches "a(\\w)?" "ab" (lambda (parts) (second parts)))))

(define-check "splitting, with empty pieces"
  (demand-equal '("" "a" "b" "") (split-at-matches "[,;]" ",a;b,"))
  (demand-equal '("a") (split-at-matches "," "a")))

(define-check "a quoted pattern stands for itself"
  (demand-equal '("a.b(c)[0]") (find-match (quote-pattern "a.b(c)[0]") "xa.b(c)[0]")))

(define-check "patterns from several jobs at once"
  (demand-equal (loop for number below 400 collect (list (format nil "~D" number)))
                (run-jobs (lambda (number)
                            (find-match (format nil "~D" number) (format nil "x~Dy" number)))
                          (loop for number below 400 collect number)
                          :jobs 4)))
