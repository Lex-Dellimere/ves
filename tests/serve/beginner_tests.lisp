;;;; Mistakes of a first day: words and signs of other languages.

(defpackage :beginner-tests
  (:use :cl :ves-base :checks :text-places :workspace :fixes))

(in-package :beginner-tests)

;;; Programs with one place left open

(defparameter *exits* "Linux::exit(0)")
(defparameter *one* (format nil "one() = u32 -> 1~%~%"))
(defparameter *two* (format nil "two: u32 = 2~%~%"))
(defparameter *same* (format nil "same(n: u32) = u32 -> n~%~%"))
(defparameter *pair* (format nil "Pair {~%    a: u32~%    b: u32~%}~%~%"))
(defparameter *record* (format nil "type Pair: record {~%    a: u32~%    b: u32~%}~%~%"))
(defparameter *total* (format nil "type Pair: record {~%    total: u32~%}~%~%"))
(defparameter *returned* (format nil "one() = u32 {~%    ret 1~%}~%~%"))
(defparameter *braced* (format nil "one() = u32 {~%    1~%}~%~%"))
(defparameter *exits-with-n* "Linux::exit(wrap(n, u8))")

(defparameter *choice* '("    true -> Linux::exit(0)" "    false -> Linux::exit(1)" "}"))

(defun write-typed (line)
  (program line *exits-with-n*))

(defparameter *typed* (write-typed "n: u32 = 1"))

(defun write-count (line)
  (program "var n: u32 = 1" line *exits-with-n*))

(defun write-truth (value)
  (apply #'program "a = true" (format nil "b = ~A" value) "when b {" *choice*))

(defun write-single-truth (value)
  (apply #'program (format nil "b = ~A" value) "when b {" *choice*))

(defun write-comparison (value)
  (apply #'program "n: u32 = 1" (format nil "b = ~A" value) "when b {" *choice*))

(defun write-when (head)
  (apply #'program "n: u32 = 1" (format nil "when ~A{" head) *choice*))

(defun write-pick (sign)
  (program "n: u32 = 1"
           "when n {"
           (format nil "    0 ~A Linux::exit(1)" sign)
           "    _ -> Linux::exit(0)"
           "}"))

(defun write-named (top)
  "A program that calls one()."
  (program-below top "Linux::exit(wrap(one(), u8))"))

(defun write-call (argument)
  (program-below *same* "n: u32 = 1" (format nil "Linux::exit(wrap(same(~A), u8))" argument)))

(defun write-pair (sign)
  (program-below *record*
                 (format nil "p = Pair { a~A1, b = 2 }" sign)
                 "Linux::exit(wrap(p.a, u8))"))

(defun write-total (field)
  (program-below *total*
                 "p = Pair { total = 1 }"
                 (format nil "Linux::exit(wrap(p.~A, u8))" field)))

(defun write-size (function)
  (program "xs: [u8; 3] = [1, 2, 3]" (format nil "Linux::exit(wrap(~A(xs), u8))" function)))

(defun write-range (range)
  (program (format nil "for i in ~A {" range) "    _ = i" "}" *exits*))

(defun write-short-name (sign)
  (program-below *one* (format nil "n ~A one()" sign) *exits-with-n*))

;;; Mistakes with a fix. A sum that never leaves its type has two of them: one starts again at the
;;; other end and one stops there.

(defun write-both-counts (control)
  "The texts with % and with | behind the sign."
  (loop for ending in '("%" "|")
        collect (write-count (format nil control ending))))

(defparameter *mended-signs*
  `(("a semicolon" ,(write-typed "n: u32 = 1;") ,*typed*)
    ("&&" ,(write-truth "a && a") ,(write-truth "a and a"))
    ("||" ,(write-truth "a || a") ,(write-truth "a or a"))
    ("!" ,(write-truth "!a") ,(write-truth "not a"))
    ("! with a space" ,(write-truth "! a") ,(write-truth "not a"))
    ("+=" ,(write-count "n += 1") ,@(write-both-counts "n = n +~A 1"))
    ("-=" ,(write-count "n -= 1") ,@(write-both-counts "n = n -~A 1"))
    ("*=" ,(write-count "n *= 2") ,@(write-both-counts "n = n *~A 2"))
    ("++" ,(write-count "n++") ,@(write-both-counts "n = n +~A 1"))
    ("->" ,(write-named (replace-once *braced* "=" "->")) ,(write-named *braced*))
    (": result" ,(write-named (replace-once *braced* "() =" "():")) ,(write-named *braced*))
    ("=>" ,(write-pick "=>") ,(write-pick "->"))
    ("& at a call" ,(write-call "&n") ,(write-call "n"))
    ("..=" ,(write-range "0..=3") ,(write-range "0..3"))
    ("= in a when" ,(write-when "n = 1 ") ,(write-when "n == 1 "))
    ("a dot after a module" ,(program "Linux.exit(0)") ,(program *exits*))
    ("===" ,(write-comparison "n === 1") ,(write-comparison "n == 1"))
    ("!==" ,(write-comparison "n !== 1") ,(write-comparison "n != 1"))
    ("<>" ,(write-comparison "n <> 1") ,(write-comparison "n != 1"))
    ("a comma after a field"
     ,(program-below (replace-once *record* "a: u32" "a: u32,") *exits*)
     ,(program-below *record* *exits*))
    ("a colon in a record value" ,(write-pair ": ") ,(write-pair " = "))
    (":=" ,(write-short-name ":=") ,(write-short-name "="))
    ("== in a declaration" ,(write-typed "n: u32 == 1") ,*typed*)))

(defparameter *mended-words*
  `(("return" ,(write-named (replace-once *returned* "ret" "return")) ,(write-named *returned*))
    ("let" ,(write-typed "let n: u32 = 1") ,*typed*)
    ("const"
     ,(write-named (join-texts (list "const " *two* *one*)))
     ,(write-named (join-texts (list *two* *one*))))
    ("mut"
     ,(program "mut n: u32 = 1" "n = 2" *exits-with-n*)
     ,(program "var n: u32 = 1" "n = 2" *exits-with-n*))
    ("fn" ,(write-named (join-texts (list "fn " *one*))) ,(write-named *one*))
    ("def" ,(write-named (join-texts (list "def " *one*))) ,(write-named *one*))
    ("change at a call" ,(write-call "change n") ,(write-call "n"))
    ("mut at a call" ,(write-call "mut n") ,(write-call "n"))
    ("struct"
     ,(program-below (join-texts (list "struct " *pair*)) *exits*)
     ,(program-below *record* *exits*))
    ("uint32" ,(write-typed "n: uint32 = 1") ,*typed*)
    ("uint8_t"
     ,(program "n: uint8_t = 1" "Linux::exit(n)")
     ,(program "n: u8 = 1" "Linux::exit(n)"))
    ("True" ,(write-single-truth "True") ,(write-single-truth "true"))
    ("the type first" ,(write-typed "u32 n = 1") ,*typed*)
    ("then" ,(write-when "n == 1 then ") ,(write-when "n == 1 "))
    ("len" ,(write-size "len") ,(write-size "length"))
    ("a field name" ,(write-total "totl") ,(write-total "total"))))

;;; Mistakes that have no single fix

(defparameter *left-alone*
  `(("a semicolon between" ,(program "n: u32 = 1; m: u32 = 2" *exits*))
    ("! before a comparison" ,(write-truth "!a == a"))
    ("&& with no spaces" ,(write-truth "a&&a"))
    ("-= with a longer value" ,(write-count "n -= 1 + 0"))
    ("++ on a call" ,(program-below *one* "one()++" *exits*))
    ("a dot on a value" ,(program "n: u32 = 1" "n.print()" *exits*))
    ("= after a number in a row"
     ,(program "n: u32 = 1" "when n {" "    0 -> 1 = n" "    _ -> none" "}"))))

;;; Mistakes at the very end of the text

(defparameter *last-signs* '("||" "&&" "!" ";" "++" "->" "=" "=>" "..=" ":" "," "." "&"))

(defparameter *last-words*
  (list "struct P {" "one(): u32" "when a =" "same(&" "same(change" "n: uint32" "Linux.exit"
        (format nil "type P: record {~%    a: u32,")
        "for i in 0..=" "const" "let mut" "a ===" "a !==" "a <>" "a :=" "u32 n =" "n: u32 =="
        "when a then {" "len(" "P { a:" "p.totl"))

(defun list-cut-programs ()
  (append (loop for sign in *last-signs*
                collect (format nil "reactor Main {~%    on start {~%        a = true ~A" sign))
          *last-words*))

;;; The tests

(defparameter *errors* '("error["))

(defun list-errors (workspace text)
  "What the build says of the text."
  (write-file workspace text)
  (list-refusals workspace :kinds *errors*))

(defmacro with-beginner ((workspace) &body body)
  "Binds a small program that an editor has open."
  `(with-workspace (,workspace (make-files "build.ves" (read-source "build.ves")
                                           *main* (program *exits*)))
     (open-file ,workspace)
     (check-main ,workspace)
     ,@body))

(defun check-mended (rows)
  (with-beginner (workspace)
    (check-each (lambda (row)
                  (check-fixes workspace
                               (show-text workspace (second row))
                               (cddr row)
                               :kinds *errors*))
                rows)))

(defun test-signs-of-other-languages ()
  (check-mended *mended-signs*))

(defun test-words-of-other-languages ()
  (check-mended *mended-words*))

(defun check-left-alone (workspace text)
  (check-that "the build tells an error" (list-errors workspace text))

  (let ((shown (list-shown workspace (show-text workspace text))))
    (when shown
      (check-same "fixes"
                  (ask-fixes workspace (ves-base/json:find-json (first shown) "range"))
                  '()))))

(defun test-mistakes-without-a-single-fix ()
  (with-beginner (workspace)
    (check-each (lambda (row)
                  (check-left-alone workspace (second row)))
                *left-alone*)))

(defun test-mistakes-at-the-very-end ()
  (with-beginner (workspace)
    (check-each (lambda (text)
                  (check-that "the build tells an error" (list-errors workspace text)))
                (list-cut-programs)
                :name #'identity)))
