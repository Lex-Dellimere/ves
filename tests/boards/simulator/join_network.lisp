;;;; Joins the network card of a simulated Pico 2 to Linux as usb0:
;;;; unshare -rn sbcl --script join_network.lisp PROGRAM [OPTION...]

(load (merge-pathnames "start.lisp" *load-truename*))

(start:start-command "run-network")
