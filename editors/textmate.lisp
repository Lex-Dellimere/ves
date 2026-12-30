;;;; Builds the TextMate grammar of Ves from the word tables.

(defpackage :ves-editors/textmate
  (:use :cl :ves-base :ves-base/json :ves-editors/tables)
  (:export #:make-grammar))

(in-package :ves-editors/textmate)

(defparameter *named-words*
  '(("storage.type" "type" "choice" "record" "layout" "journal" "states" "reactor" "interrupt"
     "connect" "module" "use" "extern" "reserve" "check")
    ("storage.modifier" "var" "ghost" "owns" "input" "output" "change" "take" "copy" "untrusted"
     "secret" "atomic" "dma")
    ("keyword.operator.word" "and" "or" "not" "as" "ref" "of" "per")
    ("constant.language" "none" "never" "true" "false")))

(defparameter *loose-types* '("fresh" "vector3" "text")
  "Words that are names unless they stand where only a type may.")

(defparameter *accesses* '("read" "write" "acknowledge" "consume"))

(defparameter *small* "[a-z]\\w*")
(defparameter *capital* "[A-Z]\\w*")
(defparameter *digits* "[0-9](?:_?[0-9])*")

(defparameter *not-field* "(?<![^.]\\.)"
  "A name behind one dot is a field. Two dots are the mark of a range.")

(defparameter *behind-colon*
  "(?:(?<=: )|(?<=\\bsecret )|(?<=\\buntrusted )|(?<=\\batomic ))")

(defparameter *operator* "[-+*][%|]?|[/%&|^<>]|<<|>>|[=!<>]=")

(defun match-one-of (words)
  (format nil "(?:~A)" (join-texts words "|")))

(defun without-words (words others)
  (remove-if (lambda (word) (member word others :test #'string=)) words))

(defun add-suffix (scope)
  (concatenate 'string scope ".ves"))

(defun make-captures (scopes)
  "scopes: the number of each group and its scope, one after the other."
  (apply #'make-json-object
         (loop for (number scope) on scopes by #'cddr
               collect (princ-to-string number)
               collect (make-json-object "name" (add-suffix scope)))))

(defun make-rule (&rest names-and-values)
  "An object without the names whose value is NIL."
  (apply #'make-json-object
         (loop for (name value) on names-and-values by #'cddr
               when value
                 collect name
                 and collect value)))

(defun make-match (pattern scope &rest group-scopes)
  "A rule for text on one line. scope: of the whole match, or NIL."
  (make-rule "match" pattern
             "name" (and scope (add-suffix scope))
             "captures" (and group-scopes (make-captures group-scopes))))

(defun make-span (begin end patterns &key scope inner-scope opening closing)
  "A rule for all from one match to another. opening, closing: the scopes of their groups."
  (make-rule "begin" begin
             "end" end
             "patterns" (coerce patterns 'vector)
             "name" (and scope (add-suffix scope))
             "contentName" (and inner-scope (add-suffix inner-scope))
             "beginCaptures" (and opening (make-captures opening))
             "endCaptures" (and closing (make-captures closing))))

(defun list-includes (&rest names)
  (loop for name in names
        collect (make-json-object "include" (concatenate 'string "#" name))))

(defun list-documentation-rules ()
  (let ((quotes '(0 "punctuation.definition.comment")))
    (list (make-match "@(?:module|type|function|doc)\\b" "storage.type.annotation")
          (make-span "\"\"\"" "\"\"\"" '()
                     :scope "comment.block.documentation"
                     :opening quotes
                     :closing quotes))))

(defun list-text-rules ()
  (let ((quotes '(0 "punctuation.definition.string"))
        (escape (make-match "\\\\." "constant.character.escape"))
        (value (make-match (format nil "(\\{)(~A(?:\\.~A)*)(\\})" *small* *small*) nil
                           1 "punctuation.section.embedded"
                           2 "variable.other"
                           3 "punctuation.section.embedded")))
    (list (make-span "\"" "\"|$" (list escape value)
                     :scope "string.quoted.double"
                     :opening quotes
                     :closing quotes))))

(defun list-number-rules (tables)
  (list (make-match "\\b0x[0-9A-Fa-f](?:_?[0-9A-Fa-f])*\\b" "constant.numeric.hex")
        (make-match (format nil "\\b(~A(?:\\.~A)?)(~A)\\b"
                            *digits* *digits* (match-one-of (tables-suffixes tables)))
                    nil
                    1 "constant.numeric"
                    2 "keyword.other.unit")
        (make-match (format nil "\\b~A(?:\\.~A)?e-?~A\\b" *digits* *digits* *digits*)
                    "constant.numeric.decimal")
        (make-match (format nil "\\b~A\\.~A\\b" *digits* *digits*) "constant.numeric.decimal")
        (make-match (format nil "\\b~A\\b" *digits*) "constant.numeric.integer")))

(defun list-claim-rules ()
  (let ((name (make-match (format nil "^\\s*(~A)\\b" *small*) nil
                          1 "entity.other.attribute-name"))
        (edge (make-match "\\b(?:rising|falling|both)\\s*$" "constant.language")))
    (list (make-span "(\\$)\\s*(\\{)" "\\}" (list* name edge (list-includes "values"))
                     :scope "meta.claims"
                     :opening '(1 "keyword.operator" 2 "punctuation.section.block")
                     :closing '(0 "punctuation.section.block")))))

(defun list-assembly-rules ()
  (let ((instruction (make-match "^\\s*([A-Za-z_.][\\w.]*)" nil 1 "support.function"))
        (number (make-match "\\b0x[0-9A-Fa-f]+\\b|\\b[0-9]\\w*\\b" "constant.numeric")))
    (list (make-span "\\b(asm)\\s+(touches)\\b([^{]*)(\\{)" "^\\s*(\\})" (list instruction number)
                     :scope "meta.assembly"
                     :opening '(1 "keyword.other"
                                2 "keyword.other"
                                3 "variable.language"
                                4 "punctuation.section.block")
                     :closing '(1 "punctuation.section.block")))))

(defun list-declaration-rules ()
  "The words with a meaning in one kind of declaration only."
  (list (make-match (format nil "^\\s*(unit|frame)\\s+(~A)\\s*$" *small*) nil
                    1 "storage.type"
                    2 "entity.name.type")
        (make-match (format nil "\\b(~A)\\s*(:)\\s*(frame|unit)\\b(?=\\s*(?:[,>]|$))" *capital*) nil
                    1 "entity.name.type"
                    2 "punctuation.separator"
                    3 "storage.type")
        (make-match (format nil "^\\s*(old)\\s+(?=~A\\s*:(?!:))" *small*) nil
                    1 "storage.modifier")
        (make-match "^\\s*(migrate)\\s+(from)\\b" nil
                    1 "keyword.other"
                    2 "keyword.other")
        (make-match (format nil "\\b(journal)\\s+(in)\\s+(~A)\\s+(version)\\b" *small*) nil
                    1 "storage.type"
                    2 "keyword.control"
                    3 "variable.other"
                    4 "keyword.other")
        (make-match "\\b(extern)\\s+(c)\\b" nil
                    1 "storage.type"
                    2 "keyword.other")))

(defun list-trigger-rules ()
  (list (make-match "\\b(on)\\s+(start)\\b" nil
                    1 "keyword.control"
                    2 "keyword.other")
        (make-match (format nil "\\b(on)\\s+(dma)\\s+(half|full)\\s+(~A)" *small*) nil
                    1 "keyword.control"
                    2 "keyword.other"
                    3 "keyword.other"
                    4 "variable.other")
        (make-match (format nil "\\b(on)\\s+(input)\\s+(~A)" *small*) nil
                    1 "keyword.control"
                    2 "keyword.other"
                    3 "variable.other")))

(defun list-measure-rules ()
  "The checksum and the length of a field, which name other fields."
  (list (make-match (format nil "\\b(checksum)\\s+(~A)(?:\\s+(from)\\s+(~A))?~A"
                            *small* *small* "(?=\\s*$|\\s+length\\b)")
                    nil
                    1 "keyword.other"
                    2 "entity.name.function"
                    3 "keyword.other"
                    4 "variable.other")
        (make-match (format nil "\\b(length)\\s+(~A)(?=(?:\\s+[-*+]\\s+[^\\s+*]+)*\\s*$)"
                            *small*)
                    nil
                    1 "keyword.other"
                    2 "variable.other")))

(defun list-loop-rules ()
  (list (make-match (format nil ",\\s*(reduce)\\s+(?=~A\\s*:(?!:))" *small*) nil
                    1 "keyword.control")
        (make-span "\\b(within)\\b(?=\\s+[\\w(][^=]*\\scycles\\b)" "\\b(cycles)\\b|$"
                   (list-includes "values")
                   :opening '(1 "keyword.control")
                   :closing '(1 "keyword.control"))))

(defun make-field-rule (tables)
  "The rest of a line that says where a field of a layout stands."
  (let ((others (without-words (find-place tables "field")
                               (append '("at" "byte" "bit" "big" "little") *accesses*))))
    (make-span "\\b(at)\\s+(byte|bit)\\b" "$"
               (list* (make-match (format nil "\\b(checksum)\\s+(~A)" *small*) nil
                                  1 "keyword.other"
                                  2 "entity.name.function")
                      (make-match (format nil "\\b(~A)\\b" (match-one-of *accesses*))
                                  "storage.modifier")
                      (make-match (format nil "(?<!\\.)\\b(~A)\\b" (match-one-of others))
                                  "keyword.other")
                      (list-includes "values"))
               :opening '(1 "keyword.other" 2 "keyword.other"))))

(defun list-field-rules (tables)
  (list (make-match (format nil "(?<=[\\w>\\]] )(?:big|little)\\b~A"
                            "(?=\\s+(?:at|length|checksum|after)\\b|\\s*$)")
                    "storage.modifier")
        (make-field-rule tables)
        (make-match "(?<=\\s)at(?=\\s+0x)" "keyword.other")))

(defun list-binding-rules (tables)
  "Names on the left of an equals sign, also those that are the word of a type."
  (list (make-match (format nil "(?:^\\s*|(?<=[{,] ))~A(?=\\s*=(?!=))"
                            (match-one-of (tables-types tables)))
                    "variable.other")
        (make-span "^\\s*(\\()(?=[\\w, ]+\\)\\s*=(?!=))" "\\)"
                   (list* (make-match (format nil "\\b~A\\b" *small*) "variable.other")
                          (list-includes "numbers" "marks"))
                   :opening '(1 "punctuation.section")
                   :closing '(0 "punctuation.section"))))

(defun list-place-rules (tables)
  "The words that have a meaning in one place only."
  (append (list-declaration-rules)
          (list-trigger-rules)
          (list-measure-rules)
          (list-loop-rules)
          (list-field-rules tables)
          (list-binding-rules tables)))

(defun make-word-rule (scope words)
  (make-match (format nil "\\b~A\\b" (match-one-of words)) scope))

(defun list-keyword-rules (tables)
  (let ((others (without-words (tables-reserved tables)
                               (loop for (nil . words) in *named-words* append words))))
    (append (loop for (scope . words) in *named-words*
                  collect (make-word-rule scope words))
            (list (make-word-rule "keyword.control" others)))))

(defun list-type-word-rules (tables)
  "The words of the basic types, which are names beside an operator and before a colon."
  (let ((firm (match-one-of (without-words (tables-types tables) *loose-types*)))
        (loose (match-one-of *loose-types*)))
    (values
     (list (make-match (format nil "~A(?<!\\bas )\\b~A(?=\\s(?:~A)\\s|\\s+as\\b)"
                               *not-field* firm *operator*)
                       "variable.other")
           (make-match (format nil "(?:(?<=[-+*/%&|^] )|(?<=\\bfor ))~A\\b(?!::)" firm)
                       "variable.other"))
     (list (make-match (format nil "~A~A\\b" *behind-colon* loose) "support.type")
           (make-match "\\bfresh(?=<)|\\bvector3(?= (?:of|in)\\b)" "support.type")
           (make-match (format nil "~A\\b~A\\b(?!\\s*:(?!:)|\\()" *not-field* firm)
                       "support.type")))))

(defun list-declared-name-rules ()
  (list (make-match (format nil "\\b(type|reactor)\\s+(~A)" *capital*) nil
                    1 "storage.type"
                    2 "entity.name.type")
        (make-match (format nil "\\b(module|use)\\s+(~A(?:::~A)*)" *capital* *capital*) nil
                    1 "storage.type"
                    2 "entity.name.namespace")
        (make-match (format nil "\\b~A(?=::)" *capital*) "entity.name.namespace")))

(defun list-used-name-rules (tables)
  (list (make-match (format nil "(?<!:)~A\\b~A(?=\\()"
                            *not-field* (match-one-of (tables-functions tables)))
                    "support.function")
        (make-match (format nil "~A\\b~A(?=\\()" *not-field* *small*) "entity.name.function")
        (make-match (format nil "\\b~A\\b" *capital*) "entity.name.type")
        (make-match (format nil "(\\.)(~A)\\b" *small*) nil
                    1 "punctuation.accessor"
                    2 "variable.other.property")))

(defun list-name-rules (tables)
  (multiple-value-bind (name-rules type-rules) (list-type-word-rules tables)
    (append name-rules
            (list-declared-name-rules)
            type-rules
            (list-used-name-rules tables))))

(defun list-mark-rules ()
  (list (make-match "->|::|\\.\\." "punctuation.separator")
        (make-match "[+\\-*][%|]|<<|>>|[=!<>]=|[-+*/%&|^<>=]" "keyword.operator")
        (make-match "[?!$~]" "keyword.operator.contract")
        (make-match "[,:;.]" "punctuation.separator")
        (make-match "[()\\[\\]{}]" "punctuation.section")))

(defun make-part (rules)
  (make-json-object "patterns" (coerce rules 'vector)))

(defun make-repository (tables)
  (make-json-object
   "documentation" (make-part (list-documentation-rules))
   "texts" (make-part (list-text-rules))
   "numbers" (make-part (list-number-rules tables))
   "claims" (make-part (list-claim-rules))
   "assembly" (make-part (list-assembly-rules))
   "places" (make-part (list-place-rules tables))
   "keywords" (make-part (list-keyword-rules tables))
   "names" (make-part (list-name-rules tables))
   "marks" (make-part (list-mark-rules))
   "values" (make-part (list-includes "texts" "numbers" "names" "keywords" "marks"))))

(defun make-grammar (tables)
  (make-json-object
   "name" "Ves"
   "scopeName" "source.ves"
   "patterns" (coerce (list-includes "documentation" "claims" "assembly" "places" "values")
                      'vector)
   "repository" (make-repository tables)))
