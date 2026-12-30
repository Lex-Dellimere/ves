;;;; Tests ves debug and the debugger of ves live:
;;;; sbcl --script tests/live/debug.lisp [part of a name ...]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-parts "checks" "parts" "service" "processes" "sockets" "projects"
                       "made_projects" "dialog" "live_debugger"
                       "debug/dialog_tests" "debug/pause_tests" "debug/board_dialog_tests"
                       "debug/condition_tests" "debug/register_tests" "debug/stand_tests"
                       "debug/reaction_tests" "debug/watch_tests" "debug/takeover_tests"
                       "debug/program_tests" "debug/raw_tests")

(defun main (&key words)
  (dialog:prepare-simulator)
  (parts:run-parts '(:dialog-tests :pause-tests :board-dialog-tests :condition-tests
                     :register-tests :stand-tests :reaction-tests :watch-tests :takeover-tests
                     :program-tests :raw-tests)
                   words))

(ves-base:run-driver #'main
                     :about "Tests ves debug and the debugger of ves live. VES names the compiler."
                     :words "parts of the names of the tests to run, or none for all")
