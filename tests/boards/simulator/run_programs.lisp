;;;; Runs the programs of tests/programs on the simulated core:
;;;; sbcl --script run_programs.lisp COMPILER [WORD]

(load (merge-pathnames "start.lisp" *load-truename*))

(start:start-command "run-program-suite")
