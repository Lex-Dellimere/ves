;;;; Loads the base and the parts that the test drivers share.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "code_size" "package" "names" "outcomes" "expected" "projects" "cases"
                       "simulators")
