;;;; Loads the base of the test drivers once, with its regular expressions and its JSON.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")

(provide :base)
