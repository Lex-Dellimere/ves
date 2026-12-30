;;;; Tests ves trace and ves replay on programs of this computer:
;;;; sbcl --script tests/live/trace.lisp [part of a name ...]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-parts "checks" "parts" "service" "processes" "sockets" "projects"
                       "made_projects" "dialog" "live_debugger" "tracing"
                       "trace/shell_trace_tests" "trace/editor_trace_tests")

(defun main (&key words)
  (parts:run-parts '(:shell-trace-tests :editor-trace-tests) words))

(ves-base:run-driver #'main
                     :about "Tests ves trace and ves replay. VES names the compiler."
                     :words "parts of the names of the tests to run, or none for all")
