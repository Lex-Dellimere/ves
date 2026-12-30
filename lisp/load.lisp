;;;; Loads the base, for (load (merge-pathnames "../lisp/load.lisp" *load-truename*)) in a driver.

;; The loader is read at each start, and the interpreter begins with it at once.
(let ((sb-ext:*evaluator-mode* :interpret))
  (load (merge-pathnames "loader.lisp" *load-truename*)))

(ves-loader:load-system "ves-base")
