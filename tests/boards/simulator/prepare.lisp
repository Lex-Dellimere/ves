;;;; Makes the image of the simulator when none is kept: sbcl --script prepare.lisp
;;;; A test with a limit of time runs this first, since a loaded computer can take a minute for it.

(load (merge-pathnames "start.lisp" *load-truename*))

(start:find-image)
