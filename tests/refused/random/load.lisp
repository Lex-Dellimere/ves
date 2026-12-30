;;;; Loads the ways to break a program and what judges the answer of the compiler.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/patterns")

(ves-loader:load-parts "../../programs/random/shared/more_random" "byte_texts" "tokens"
                       "broken_words" "breaking" "conformance" "sources" "answers" "small")
