;;;; Loads what the two drivers for the played board need: the simulated chip, the board and the
;;;; tests.

(ves-loader:load-system "ves-base-texts/json")
(require :uiop)
(require :sb-bsd-sockets)

(defun list-simulator-files (folder last)
  "The files of the simulator up to the last one that is needed, as paths without .lisp."
  (with-open-file (stream (merge-pathnames "simulator.asd" folder))
    (loop for (nil name) in (getf (cddr (read stream)) :components)
          collect (sb-ext:native-namestring (merge-pathnames name folder))
          until (string= name last))))

(defparameter *simulator*
  (merge-pathnames "../../boards/simulator/"
                   (make-pathname :name nil :type nil :defaults *load-truename*)))

(apply #'ves-loader:load-parts (list-simulator-files *simulator* "pace"))

(ves-loader:load-parts "../checks" "../parts" "../service" "../processes" "../projects"
                       "../made_projects" "../live_debugger"
                       "private_view" "drives" "serial_ports" "played_board" "plain_program"
                       "lateness" "simulated_program" "cases"
                       "put_tests" "refusal_tests" "speaking_tests" "caller_tests" "live_tests"
                       "true_program_tests")
