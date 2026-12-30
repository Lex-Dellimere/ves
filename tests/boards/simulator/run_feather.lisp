;;;; Runs a program for the Feather, whose ports QEMU does not have, on the simulated core:
;;;; sbcl --script run_feather.lisp PROGRAM [OPTION...]

(load (merge-pathnames "start.lisp" *load-truename*))

(start:start-command "run-feather")
