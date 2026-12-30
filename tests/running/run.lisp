;;;; Tests ves run in a shell: sbcl --script tests/running/run.lisp [part of a name ...]

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/json")
(ves-loader:load-parts "checks" "parts" "projects" "made_projects"
                       "made_file_tests" "start_tests" "shell_tests" "disk_tests")

(defun main (&key words)
  (parts:run-parts '(:made-file-tests :start-tests :shell-tests :disk-tests)
                   words))

(ves-base:run-driver #'main
                     :about "Tests ves run in a shell. VES names the compiler."
                     :words "parts of the names of the tests to run, or none for all")
