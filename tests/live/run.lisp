;;;; Tests ves live as a client drives it: sbcl --script tests/live/run.lisp [part of a name ...]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/json")
(ves-loader:load-parts "checks" "parts" "service" "processes" "sockets" "debug_tables"
                       "projects" "made_projects"
                       "message_tests" "build_tests" "run_tests" "stop_tests" "made_file_tests"
                       "board_tests" "own_board_tests" "start_tests" "table_tests"
                       "shell_tests" "disk_tests")

(defun main (&key words)
  (parts:run-parts '(:message-tests :build-tests :run-tests :stop-tests :made-file-tests
                     :board-tests :own-board-tests :start-tests :table-tests :shell-tests
                     :disk-tests)
                   words))

(ves-base:run-driver #'main
                     :about "Tests ves live, and ves run in a shell. VES names the compiler."
                     :words "parts of the names of the tests to run, or none for all")
