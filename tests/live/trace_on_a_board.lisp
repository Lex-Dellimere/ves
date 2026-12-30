;;;; Tests ves trace and ves replay on the simulated Pico and Pico 2:
;;;; sbcl --script tests/live/trace_on_a_board.lisp [part of a name ...]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/json")
(ves-loader:load-parts "checks" "parts" "service" "processes" "sockets" "projects"
                       "made_projects" "dialog" "tracing" "connections"
                       "trace/board_trace_tests")

(defun main (&key words)
  (dialog:prepare-simulator)
  (parts:run-parts '(:board-trace-tests) words))

(ves-base:run-driver #'main
                     :about "Tests ves trace and ves replay on a board. VES names the compiler."
                     :words "parts of the names of the tests to run, or none for all")
