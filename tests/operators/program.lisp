;;;; The frame of an operator program and the files of its folder.

(in-package :operators)

(defun name-printer (integer-type)
  (if (type-is-signed integer-type) "number" "unsigned"))

(defun write-show-call (integer-type text expression)
  "The line that prints the text, whose value the expression gives."
  (format nil "    Show::~A(out, ~A)"
          (if (string= expression "{x} - {y}") "number" (name-printer integer-type))
          text))

(defun write-main (count integer-type body)
  (format nil "reactor Main {
    owns out: Stdout = stdout
    owns given: Arguments = arguments

    on start {
        var values: [~A; ~D] = map(0..~D, (_) -> 0 as ~A)
        for index in 0..~D {
            values[index] = wrap(Show::argument(given, index + 1), ~A)
        }

~A
        Linux::exit(0)
    }
}"
          (type-name integer-type) count (1- count) (type-name integer-type)
          (1- count) (type-name integer-type) body))

(defun save-program (programs name &key source arguments rows)
  (loop for (path text) in (list (list "src/main.ves" source)
                                 (list "arguments.txt" (format nil "~{~D~^ ~}" arguments))
                                 (list "expected.txt"
                                       (format nil "~{~A~%~}exit 0" rows)))
        do (write-text (join-path programs name path) (format nil "~A~%" text))))
