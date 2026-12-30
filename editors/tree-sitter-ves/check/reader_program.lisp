;;;; Builds a program of the compiler's own lexer and parser that prints what they read.

(defpackage :ves-editors/reader-program
  (:use :cl :ves-base :ves-base/patterns :ves-editors/parser-program)
  (:export #:build-reader-program))

(in-package :ves-editors/reader-program)

(defparameter *settings-changes*
  '(("\"tools/main.ves\"" . "\"src/main.ves\"")
    ("[\"ves\", \"tools\"]" . "[\"src\"]"))
  "What differs between the settings of the compiler and those of the reader.")

(defparameter *known-fields* '(("kind" . "Module") ("start" . "start") ("count" . "count")))

(defparameter *empty-values*
  '(("bool" . "false")
    ("Words::Span" . "Words::Span { start = 0, count = 0 }")))

(defparameter *kinds-head* "module Kinds {
    use Base::Text
    use Source::Tokens
    use Source::Files
    use Source::Tree
    use Source::Words

")

(defun list-cases (path name)
  "The cases of a choice type in a source file."
  (let ((body (second (find-match (format nil "(?s)type ~A: choice[^{]*\\{(.*?)\\}" name)
                                  (read-text path)))))
    (mapcar #'first (find-matches "[A-Z]\\w*" body))))

(defun find-value (name kind)
  "What a field of a new file record holds."
  (or (rest (assoc name *known-fields* :test #'string=))
      (rest (assoc kind *empty-values* :test #'string=))
      "0"))

(defun write-new-file (path)
  "A function in Ves that makes a file record. Its fields come from the source of the compiler."
  (let ((body (second (find-match "(?s)type File: record \\{(.*?)\\}" (read-text path)))))
    (format nil "    new_file(start: u32, count: u32) = Files::File {~%~
                 ~8TFiles::File {~%~
                 ~:{            ~A = ~A,~%~}~
                 ~8T}~%~
                 ~4T} $ {~%~
                 ~8Tpublic~%~
                 ~4T}~%"
            (loop for (nil name kind) in (find-matches "(\\w+): ([\\w:]+)" body)
                  collect (list name (find-value name kind))))))

(defun write-names (function kind cases)
  "A function in Ves that writes the name of a case."
  (format nil "    ~A(change buffer: Text::Buffer, kind: ~A) = none {~%~
               ~8Twhen kind {~%~
               ~:{            ~A -> Text::write(buffer, \"~A\")~%~}~
               ~8T}~%~
               ~4T} $ {~%~
               ~8Tpublic~%~
               ~4T}~%"
          function
          kind
          (loop for case in cases collect (list case case))))

(defun write-kinds (source)
  (concatenate 'string
               *kinds-head*
               (write-new-file (join-path source "source/files.ves"))
               (string #\Newline)
               (write-names "write_node" "Tree::NodeKind"
                            (list-cases (join-path source "source/tree.ves") "NodeKind"))
               (string #\Newline)
               (write-names "write_token" "Tokens::TokenKind"
                            (list-cases (join-path source "source/tokens.ves") "TokenKind"))
               (format nil "}~%")))

(defun write-settings ()
  (let ((settings (read-text (project-path "build.ves"))))
    (loop for (old . new) in *settings-changes*
          do (setf settings (replace-once settings old new)))

    settings))

(defun prepare-project (folder)
  (let ((source (join-path folder "src")))
    (when (is-folder folder)
      (delete-folder folder))

    (copy-folder (project-path "ves") source)
    (write-text (join-path folder "build.ves") (write-settings))
    (copy-file (find-grammar-file "check/reader/main.ves") (join-path source "main.ves"))
    (write-text (join-path source "kinds.ves") (write-kinds source))))

(defun build-reader-program (folder compiler)
  "Builds the reader in the folder and gives the path of the program."
  (prepare-project folder)

  (let ((outcome (run-program (list compiler folder) :stack :unlimited))
        (program (join-path folder "build/program")))
    (unless (and (has-succeeded outcome) (is-file program))
      (error "the reader does not build: ~A" (outcome-errors outcome)))

    program))
