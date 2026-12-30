;;;; Joins a program on this computer to one on the simulated Pico 2, over its USB cable:
;;;; sbcl --script join_pico2.lisp PROGRAM HOST_PROGRAM [OPTION...]

(load (merge-pathnames "start.lisp" *load-truename*))

(start:start-command "run-cable")
