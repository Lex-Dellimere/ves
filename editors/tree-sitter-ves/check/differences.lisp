;;;; Each place where the grammar and the compiler's parser do not agree, with an example of it.

(defpackage :ves-editors/differences
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:list-examples #:example-name #:example-text #:example-parser-takes
           #:example-grammar-takes #:is-refused-file #:is-known-difference))

(in-package :ves-editors/differences)

(defstruct example
  name text parser-takes grammar-takes)

(defparameter *parser-takes*
  '(("a name that starts with an underscore" "_limit: u8 = 1~%")
    ("a type behind a module that starts with a small letter" "a: Format::hex = 1~%")
    ("a value on the left of an assignment" "f() = none {~%    1 + 2 = 3~%}~%")
    ("a tuple type with one item" "a: (u8) = 1~%")
    ("a tuple type with no items" "a: () = 1~%")
    ("a case with a tag, a value and a rule" "type A: choice -> u8 {~%    B = 1: u8~%}~%")
    ("a period that is no quantity" "reactor A {~%    on every 100 {~%    }~%}~%")
    ("a mode in a check" "check for every change a: u8 { a == a }~%")
    ("a pattern where a dma reaction names its half"
     "reactor A {~%    on dma half ring((a, b)) {~%    }~%}~%")
    ("a claim with a capital letter" "a: u8 = 1 $ {~%    Public~%}~%")
    ("a claim named by a keyword" "a: u8 = 1 $ {~%    layout~%}~%")
    ("code in a quote that is no code"
     "a() = code {~%    quote {~%        + type 3~%    }~%}~%")
    ("assembly on the line of its brace"
     "a() = never {~%    asm touches sp { nop }~%} $ {~%    naked~%}~%")
    ("var before a placement" "var a: Pins at 0x40~%")
    ("a space inside a doc tag" "@ doc \"\"\"~%One.~%\"\"\"~%a: u8 = 1~%"))
  "The parser takes these and the grammar does not, because the reference has no such form.")

(defun repeat-text (text count)
  (join-texts (make-list count :initial-element text)))

(defparameter *grammar-takes*
  (list*
   (list "brackets nested too deeply"
         (format nil "a: u32 = ~A1~A~~%" (repeat-text "(" 300) (repeat-text ")" 300)))
   (list "too many operators" (format nil "a: u32 = ~A1~~%" (repeat-text "1 + " 3000)))
   '(("a value with claims that do not let it start empty" "a: u8 $ {~%    public~%}~%")
     ("a C function whose claims have no stack"
      "extern c \"a\" {~%    b() = u8 $ {~%        c~%    }~%}~%")
     ("a number too large for 64 bits" "a: u64 = 99999999999999999999~%")
     ("a text in a claim that is no name" "a: u8 = 1 $ {~%    pins \"b\"~%}~%")
     ("a number with a word right behind it in a claim" "a: u8 = 1 $ {~%    pins 40b~%}~%")
     ("a type with brackets as an argument" "a: u32 = bits(b, [u8; 4])~%")
     ("a list of types as an argument" "a: u32 = bits(b, Maybe<u8>)~%")
     ("a type in a state as an argument" "a: u32 = bits(b, Usart in On)~%")
     ("a cast before <" "a: bool = b as u8 < 5~%")
     ("a line end between a module and ::" "a: u8 = b(Memory~%    ::view(c))~%")
     ("a line end between a bracket and ->" "a: u8 = b((c)~%    -> c)~%")
     ("a list of types right before =" "a: Maybe<u8>= Nothing~%")
     ("a number with a zero in front" "a: u16 = 0755~%")
     ("a type named as in C" "half(value: int) = i32 -> 1~%")
     ("a field of type none" "type A: record {~%    a: none~%}~%")
     ("a name of type none" "f() = none {~%    a: none = 300~%}~%")
     ("a time that is no whole number of nanoseconds"
      "reactor A {~%    on every 0.0015us {~%    }~%}~%")
     ("a case of a module in assembly"
      "a() = never {~%    asm touches sp {~%        b Boot::Round~%    }~%} $ {~%    naked~%}~%")
     ("a ret with no value in front of a brace"
      "f() = none {~%    when a or ret {~%        _ -> none~%    }~%}~%")
     ;; A half typed name keeps its colours, though V0112 refuses it.
     ("a small name with a capital letter in it" "fooBar: u8 = 1~%")))
  "The grammar takes these and the parser does not.")

(defparameter *both-take*
  '(("claims behind a body with an arrow" "a() = u8 -> 1 $ {~%    public~%}~%")
    ("arguments of a claim with no comma" "a: u8 = 1 $ {~%    pins b c~%}~%")
    ("a comma behind the last argument" "a: u8 = b(1, 2,)~%")
    ("a comma behind the last item of a tuple" "a: (u8, u8) = (1, 2,)~%")
    ("a comma behind the last item of an array" "a: [u8; 2] = [1, 2,]~%")
    ("a comma behind the last pattern of an array" "[a, b,] = c~%")
    ("a rest between two patterns" "[a, .., b] = c~%")
    ("a range of a range" "a: u8 = 1..2..3~%")
    ("not behind a comparison" "a: bool = b == not c~%")
    ("ret inside a value" "f() = u8 {~%    a = g(ret 1)~%}~%")
    ("a member of a reactor behind a reaction"
     "reactor A {~%    on start {~%    }~%~%    var a: u8 = 1~%}~%")
    ("a doc on one line" "@doc \"\"\"One.\"\"\"~%a: u8 = 1~%")
    ("an address that is no number" "a: Pins at b + 4~%")
    ("a wait limit with a name" "f() = none {~%    wait a within limit cycles~%}~%")
    ("statements in a migration"
     "type A: journal in b version 2 {~%    c: u8 = 1~%~
      ~4Tmigrate from 1 {~%        d()~%    }~%}~%")
    ("items beside a module" "a: u8 = 1~%~%module B {~%    c: u8 = 1~%}~%")
    ("the backslash in a text" "a: text = \"one\\n\"~%"))
  "Both take these, and the reference has no such form.")

(defparameter *refused-files*
  '("tests/refused/linux/characters_and_numbers/V0102_number_past_64_bits.ves"
    "tests/refused/linux/characters_and_numbers/V0102_period_with_a_part.ves"
    "tests/refused/linux/characters_and_numbers/V0102_zero_in_front.ves"
    "tests/refused/linux/names_and_nesting/V0116_nested_too_deeply.ves"
    "tests/refused/linux/names_and_nesting/V0116_too_many_operators.ves"
    "tests/refused/linux/unknown_types/V0201_type_of_c.ves"
    "tests/refused/linux/wrong_types/V0510_field_of_no_value.ves"
    "tests/refused/linux/wrong_types/V0510_name_of_the_type_none.ves")
  "Files that the compiler has to refuse and the grammar takes, each for a reason above.")

(defparameter *changed-lines*
  '("^\\s*(?!(?:var )?[a-z]\\w*(?:\\.[a-z]\\w*|\\[.*?\\])*(?:: [^=]*)? = )[^=]*[^=!<>]=(?!=).*[^{]$"
    "^\\s*[a-z][^=]*[<>!=]= [^=]*[^=!<>]=(?!=)"
    "^\\s*\"[^\"]*\" = "
    "^\\s*[0-9]\\w* = "
    "\\bon dma half \\w+\\((?![a-z_]\\w*\\))"
    ": *\\([^()]*?\\b(?:[A-Z]\\w*::)+[a-z]\\w*"
    "\\b_\\w"
    "[A-Z]\\w*(?:[a-zA-Z]_|_[a-zA-Z])"
    "\\(\\s*\\w*\\s*,?\\s*\\) (?:->|=|if|in)|: \\(\\s*\\w*\\s*,?\\s*\\)|\\(\\s*\\w+\\s*\\),.*->"
    "(?:[:=<]|: *(?:\\w+ )?\\[) *(?:[A-Z]\\w*::)+[a-z]\\w*"
    "\\b(?:none|never|type) (?:in|of)\\b|\\b(?:none|never|type)<"
    "~"
    "\\bon every\\b")
  "What a changed line holds that the parser takes and the grammar does not.")

(defparameter *refused-codes* '(102 112 201 208 423 802 510)
  "A number, a small name with a capital letter, an unknown small type, words behind an entry that
takes none or a number that is missing, a value or C function that
lacks a claim, and a type that no value has.")

(defparameter *open-claims* "\\$ *\\{[^{}]*\\z")

(defun make-examples (rows parser-takes grammar-takes)
  (loop for (name control) in rows
        collect (make-example :name name
                              :text (format nil control)
                              :parser-takes parser-takes
                              :grammar-takes grammar-takes)))

(defun list-examples ()
  (append (make-examples *parser-takes* t nil)
          (make-examples *grammar-takes* nil t)
          (make-examples *both-take* t t)))

(defun is-refused-file (name)
  (member name *refused-files* :test #'string=))

(defun matches-any (pattern texts)
  (some (lambda (text) (find-match pattern text)) texts))

(defun is-known-refusal (source code changed)
  "Whether the parser refuses a source for a reason above that the grammar does not see."
  (or (member code *refused-codes*)
      (matches-any "^\\s*(?:::|->)" changed)
      (and (= code 110) (matches-any "^\\s*[a-z]\\w* *\"" changed))
      (and (= code 110) (matches-any "^\\s*pins [^\"]*, *\"" changed))
      (and (matches-any "^\\s*[a-z]\\w* .*[A-Z]\\w*::" changed)
           (find-match "\\basm\\b" source))))

(defun find-end-of-line (source start)
  (or (position #\Newline source :start start) (length source)))

(defun is-in-claims (source end)
  "Whether the line before this place, or the one behind it, is an entry of a claims block."
  (let ((next-end (if (< end (length source))
                      (find-end-of-line source (1+ end))
                      end)))
    (or (find-match *open-claims* (subseq source 0 end))
        (find-match *open-claims* (subseq source 0 next-end)))))

(defun is-known-acceptance (source place changed)
  "Whether the grammar refuses a source for a reason above that the parser does not see."
  (let* ((line-start (1+ (or (position #\Newline source :end place :from-end t) -1)))
         (line-end (find-end-of-line source line-start))
         (around (subseq source (max 0 (- line-start 200)) line-end)))
    (or (find-match "\\basm\\b[^{}]*\\{[^{}]*\\z" (subseq source 0 place))
        (matches-any "\\b(?:quote|asm)\\b" (cons around changed))
        (is-in-claims source line-end)
        (some (lambda (pattern) (matches-any pattern changed)) *changed-lines*))))

(defun is-known-difference (source changed &key code place)
  "Whether two parsers that disagree do so for a reason above, seen in the changed lines.
code: of the error of the compiler's parser, or NIL. place: of the error of the grammar."
  (if code
      (is-known-refusal source code changed)
      (is-known-acceptance source place changed)))
