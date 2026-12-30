;;;; Reads the public functions of Math::Float32 and Math::Float64, and writes a program with each.
(defpackage :public-functions
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:list-calls #:write-calls))

(in-package :public-functions)

(defparameter *type-pattern* "type (\\w+): (?:f\\d+ \\? [^$\\n]*?) \\$")
(defparameter *function-pattern*
  "(?m)^    (\\w+)\\((.*?)\\) = (\\w+|Maybe<\\w+>)( [?!] .*?)? \\{$")
(defparameter *parameter-pattern* "(\\w+): (\\w+)")

(defun find-types (text)
  "The names of the types that are floats with a range."
  (mapcar #'second (find-matches *type-pattern* text)))

(defun name-type (module types word)
  "A type of the module with the module's name before it, and any other word as it is."
  (if (member word types :test #'string=)
      (format nil "~A::~A" module word)
      word))

(defun write-call (bits types match)
  "A function that hands its arguments on, so that they are known only at run time."
  (destructuring-bind (name given result rule) (rest match)
    (let ((module (format nil "Math::Float~A" bits))
          (parameters (mapcar #'rest (find-matches *parameter-pattern* given))))
      (flet ((name-own-type (word)
               (name-type module types word)))
        (format nil "call_~A_~A(~{~{~A: ~A~}~^, ~}) = ~A~@[~A~] -> ~A::~A(~{~A~^, ~})~%"
                name
                bits
                (loop for (parameter type) in parameters
                      collect (list parameter (name-own-type type)))
                (replace-matches "\\w+" result (lambda (word)
                                                 (name-own-type (first word))))
                rule
                module
                name
                (mapcar #'first parameters))))))

(defun list-calls (folder)
  "One call for each public function in the files of FOLDER. Kernels take raw bits and stay out."
  (loop for bits in '("32" "64")
        for text = (read-text (join-path folder (format nil "float~A.ves" bits)))
        for types = (find-types text)
        append (loop for match in (find-matches *function-pattern* text)
                     unless (contains "raw: u" (third match))
                       collect (write-call bits types match))))

(defun write-calls (calls ending)
  "The text of a program. ENDING is the call that ends it."
  (format nil "~A~%~%~{~A~%~}~A~%        ~A~%    }~%}~%"
          (format nil "use Math::Float32~%use Math::Float64")
          calls
          (format nil "reactor Main {~%    on start {")
          ending))
