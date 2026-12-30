;;;; Loads the base of the project's Lisp programs once, with its regular expressions.

(load (merge-pathnames "../../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/patterns")

(provide :base)
