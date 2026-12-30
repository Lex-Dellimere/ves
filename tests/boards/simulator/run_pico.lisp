;;;; Runs a program on the simulated Raspberry Pi Pico: sbcl --script run_pico.lisp PROGRAM [OPTION...]

(load (merge-pathnames "start.lisp" *load-truename*))

(start:start-command "run-pico")
