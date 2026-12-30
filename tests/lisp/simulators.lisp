;;;; How a driver starts the simulated boards of tests/boards/simulator.

(in-package :ves-tests)

(defparameter *simulators* (project-path "tests/boards/simulator"))

(defun call-simulator (script &rest words)
  (append (list "sbcl" "--script" (join-path *simulators* script)) words))

(defun prepare-simulator ()
  "Makes the image of the simulator, so that no limit of time counts the minute that it can take."
  (let ((outcome (run-program (call-simulator "prepare.lisp") :join-errors t)))
    (unless (has-succeeded outcome)
      (error "the simulator can't be made: ~A" (outcome-output outcome)))))
