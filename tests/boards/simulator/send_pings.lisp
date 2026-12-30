;;;; Sends pings to a simulated Pico 2 with a USB network card and sees that each comes back:
;;;; sbcl --script send_pings.lisp PROGRAM [OPTION...]

(load (merge-pathnames "start.lisp" *load-truename*))

(start:start-command "run-pings")
