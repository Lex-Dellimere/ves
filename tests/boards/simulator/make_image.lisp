;;;; Loads the simulator and keeps it as an image: sbcl --script make_image.lisp IMAGE

(load (merge-pathnames "load_simulator.lisp" *load-truename*))

(sb-ext:save-lisp-and-die (second sb-ext:*posix-argv*) :toplevel #'commands:run-command)
