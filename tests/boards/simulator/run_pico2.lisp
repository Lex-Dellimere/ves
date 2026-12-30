;;;; Runs a program on the simulated Pico 2: sbcl --script run_pico2.lisp PROGRAM [OPTION...]

(load (merge-pathnames "start.lisp" *load-truename*))

(start:start-command "run-board")
