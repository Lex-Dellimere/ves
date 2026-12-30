(defsystem "ves-base-texts"
  :description "Regular expressions and JSON for the test drivers of Ves."
  :depends-on ("ves-base-texts/patterns" "ves-base-texts/json"))

(defsystem "ves-base-texts/patterns"
  :depends-on ("ves-base" "cl-ppcre")
  :pathname "texts"
  :components ((:file "patterns")))

(defsystem "ves-base-texts/json"
  :depends-on ("ves-base" :uiop "com.inuoe.jzon")
  :pathname "texts"
  :components ((:file "json")))
