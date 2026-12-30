;;;; Loads the simulator for a script beside it, and compiles what has changed.

(require "asdf")

(asdf:load-asd (merge-pathnames "simulator.asd" *load-truename*))

(let ((*standard-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (asdf:load-system "simulator")))
