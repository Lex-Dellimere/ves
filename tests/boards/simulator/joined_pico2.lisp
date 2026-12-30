;;;; Runs two programs on two simulated Pico 2 boards whose first serial ports are joined:
;;;; sbcl --script joined_pico2.lisp ONE TWO [OPTION...]

(load (merge-pathnames "start.lisp" *load-truename*))

(start:start-command "run-joined")
