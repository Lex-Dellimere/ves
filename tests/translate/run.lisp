;;;; Translates C with ves translate and holds the result to the C:
;;;; sbcl --script tests/translate/run.lisp [part of a name ...]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-parts "../live/checks" "../live/parts" "random_c" "translations"
                       "answer_tests" "firmware_tests" "gap_tests" "call_tests"
                       "comment_tests")

(defun main (&key words)
  (parts:run-parts '(:answer-tests :firmware-tests :gap-tests :call-tests :comment-tests)
                   words))

(ves-base:run-driver #'main
                     :about "Tests ves translate. VES names the compiler."
                     :words "parts of the names of the tests to run, or none for all")
