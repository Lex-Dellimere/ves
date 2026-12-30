;;;; The source of a Ves program that divides by fixed numbers and prints a total for each of them.
(defpackage :division-program
  (:use :common-lisp :division-cases)
  (:export #:write-program))

(in-package :division-program)

(defparameter *settings*
  "build: Project = Project {
    entry = \"src/main.ves\",
    target = ~a,
    image = Image { format = ELF },
    proof = Errors,
    faults = Restart { limit = 0, within = 1s, then = Exit },
}
")

(defparameter *mix*
  "mix(total: u64, value: u64) = u64 {
    (total ^ value) *% 0x9E37_79B9_7F4A_7C15 +% (total >> 29)
}
")

(defparameter *functions*
  "
type Given~d: ~a ? ~d..~d

quotient_~d(value: Given~d) = ~a -> value / ~d

rest_~d(value: Given~d) = ~a -> value % ~d

given_~d: [Given~d; ~d] = [~{~d~^, ~}]

try_~d() = u64 {
    for value in given_~d, reduce total: u64 = 0 {
        first = mix(total, wrap(quotient_~d(value), u64))
        mix(first, wrap(rest_~d(value), u64))
    }
}
")

(defparameter *print-total*
  "        total_~d = try_~d()
        Log::info(\"{total_~d}\")
")

(defun write-functions (output number division)
  (let ((kind (division-kind division))
        (divisor (division-divisor division))
        (values (division-values division)))
    (format output *functions*
            number kind (division-least division) (division-most division)
            number number kind divisor
            number number kind divisor
            number number (length values) values
            number number number number)))

(defun write-reactor (output count)
  (format output "~%reactor Main {~%    on start {~%")

  (dotimes (number count)
    (format output *print-total* number number number))

  (format output "        Linux::exit(0)~%    }~%}~%"))

(defun write-program (folder target divisions)
  (let ((source (uiop:subpathname folder "src/main.ves")))
    (ensure-directories-exist source)

    (with-open-file (output (uiop:subpathname folder "build.ves") :direction :output)
      (format output *settings* target))

    (with-open-file (output source :direction :output)
      (write-string *mix* output)

      (loop for division in divisions
            for number from 0
            do (write-functions output number division))

      (write-reactor output (length divisions)))))
