;;;; Checks the files that a script or the tree-sitter tool makes, the queries and the corpus.

(defpackage :ves-editors/check-made
  (:use :cl :ves-base :ves-editors/word-files :ves-editors/parser-program :ves-editors/trees
        :ves-editors/corpus :ves-editors/bench)
  (:export #:check-words #:check-generated #:check-tool #:check-queries #:check-corpus))

(in-package :ves-editors/check-made)

(defparameter *made-files* '("parser.c" "node-types.json"))

(defparameter *tool-files* '("grammar.js" "words.json" "package.json" "tree-sitter.json"))

(defun check-words (bench)
  (declare (ignore bench))

  (let ((stale (list-stale-files)))
    (make-finding :name "word lists"
                  :is-failing stale
                  :facts (if stale "run editors/words.lisp" "as the compiler has them")
                  :examples stale)))

(defun check-generated (bench)
  (declare (ignore bench))

  (let ((outcome (run-program '("sha256sum" "--check" "--quiet" "src/made_from.txt")
                              :folder (find-grammar-file))))
    (make-finding :name "generated parser"
                  :is-failing (not (has-succeeded outcome))
                  :facts (if (has-succeeded outcome)
                             "made from this grammar.js"
                             "older than its source")
                  :examples (split-lines (outcome-output outcome)))))

(defun list-tool-variables (folder)
  "Keeps the settings and the built parsers of the tool in the folder."
  (loop for name in '("XDG_CACHE_HOME" "XDG_CONFIG_HOME" "TREE_SITTER_LIBDIR")
        collect (cons name folder)))

(defun generate-again (tool folder)
  "Makes the parser in the folder and says whether it is the same."
  (dolist (name *tool-files*)
    (copy-file (find-grammar-file name) (join-path folder name)))

  (let ((outcome (run-program (list tool "generate" "--abi" "14")
                              :folder folder
                              :environment (list-tool-variables folder))))
    (and (has-succeeded outcome)
         (every (lambda (name)
                  (has-same-bytes (join-path folder "src" name) (find-grammar-file "src" name)))
                *made-files*))))

(defun run-tool-tests (tool folder)
  (let ((outcome (run-program (list tool "test")
                              :folder (find-grammar-file)
                              :environment (list-tool-variables folder))))
    (make-finding :name "tool's own test run"
                  :is-failing (not (has-succeeded outcome))
                  :facts (join-texts (remove-if-not (lambda (line) (starts-with "Total" line))
                                                    (split-lines (outcome-output outcome)))
                                     " "))))

(defun check-tool (bench)
  "Compares the parser with the one that the tool in TREE_SITTER makes."
  (let ((tool (environment-text "TREE_SITTER")))
    (if tool
        (with-work-folder (work :parent (bench-folder bench))
          (let ((is-same (generate-again tool work)))
            (list (make-finding :name "parser made again"
                                :is-failing (not is-same)
                                :facts (if is-same "the same" "not the same"))
                  (run-tool-tests tool work))))
        (make-finding :name "parser made again"
                      :facts "not checked, TREE_SITTER names no tool"))))

(defun check-queries (bench)
  (let ((names (list-files (find-grammar-file "queries") :pattern "*.scm"))
        (wrong '()))
    (dolist (name names)
      (with-parser (parser (bench-parser-program bench))
        (dolist (answer (ask-parser-lines parser "query"
                                          (read-bytes (find-grammar-file "queries" name))))
          (push (format nil "~A at letter ~A" name answer) wrong))))

    (make-finding :name "queries"
                  :is-failing wrong
                  :facts (format nil "~D files read" (length names))
                  :examples (reverse wrong))))

(defun check-corpus (bench)
  (with-parser (parser (bench-parser-program bench))
    (multiple-value-bind (count wrong) (run-corpus parser)
      (make-finding :name "corpus"
                    :is-failing (or wrong (zerop count))
                    :facts (format nil "~D tests, ~D wrong" count (length wrong))
                    :examples wrong))))
