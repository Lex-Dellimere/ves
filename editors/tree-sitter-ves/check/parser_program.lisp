;;;; Builds the generated parser with the system's tree-sitter library.

(defpackage :ves-editors/parser-program
  (:use :cl :ves-base)
  (:export #:find-grammar-file #:run-or-stop #:build-parser-program #:build-emacs-library))

(in-package :ves-editors/parser-program)

(defparameter *library-folders* '("/usr/lib" "/usr/lib64" "/usr/local/lib"))

(defparameter *flags* '("-std=c11" "-Wall" "-Wextra" "-Wno-unused-parameter"))

(defun find-grammar-file (&rest parts)
  (apply #'project-path "editors/tree-sitter-ves" parts))

(defun run-or-stop (words)
  (let ((outcome (run-program words :join-errors t)))
    (unless (has-succeeded outcome)
      (error "~A fails: ~A" (first words) (cut-text (outcome-output outcome) 2000)))))

(defun list-library-folders ()
  (loop for folder in *library-folders*
        when (is-folder folder)
          collect folder
          and append (loop for name in (list-folders folder :pattern "*-linux-gnu")
                           collect (join-path folder name))))

(defun find-library ()
  "The library of tree-sitter that the system has."
  (or (loop for folder in (list-library-folders)
            for names = (list-files folder :pattern "libtree-sitter.so*")
            when names
              return (join-path folder (first names)))
      (error "no libtree-sitter.so in ~A" (join-texts (list-library-folders) " "))))

(defun find-write-time (path)
  (file-write-date (sb-ext:parse-native-namestring path)))

(defun is-older (made sources)
  "Whether the made file is missing or no newer than one of its sources."
  (or (not (is-file made))
      (some (lambda (source) (<= (find-write-time made) (find-write-time source))) sources)))

(defun list-headers ()
  (loop for name in (list-files (find-grammar-file "src") :pattern "*.h")
        collect (find-grammar-file "src" name)))

(defun compile-part (folder source level headers)
  "Compiles one C file if it changed, and gives the path of the object file."
  (let ((made (join-path folder (concatenate 'string (base-name source ".c") ".o"))))
    (when (is-older made (cons source headers))
      (run-or-stop (append (list "cc" level) *flags*
                           (list "-I" (find-grammar-file "src") "-c" source "-o" made))))

    made))

(defun build-parser-program (folder)
  "Builds the program that answers questions about sources, and gives its path."
  (let ((program (join-path folder "parses"))
        (objects (list (compile-part folder (find-grammar-file "src/parser.c") "-O0" '())
                       (compile-part folder (find-grammar-file "src/scanner.c") "-O2"
                                     (list-headers))
                       (compile-part folder (find-grammar-file "check/parses.c") "-O2" '()))))
    (run-or-stop (append '("cc") objects (list (find-library) "-o" program)))
    program))

(defun build-emacs-library (folder)
  "Builds the parser as the shared library that Emacs loads."
  (run-or-stop (list "cc" "-shared" "-fPIC" "-O1"
                     "-I" (find-grammar-file "src")
                     (find-grammar-file "src/parser.c")
                     (find-grammar-file "src/scanner.c")
                     "-o" (join-path folder "libtree-sitter-ves.so"))))
