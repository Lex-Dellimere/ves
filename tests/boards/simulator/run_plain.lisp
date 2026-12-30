;;;; Runs a program without a board on the simulated core:
;;;; sbcl --script run_plain.lisp PROGRAM [OPTION...]

(load (merge-pathnames "start.lisp" *load-truename*))

(start:start-command "run-plain")
