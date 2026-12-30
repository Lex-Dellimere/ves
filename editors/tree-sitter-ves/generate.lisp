;;;; Makes src/parser.c from grammar.js. TREE_SITTER names the tree-sitter command, version 0.25.

(require "asdf")

(defparameter *grammar-folder* (uiop:pathname-directory-pathname *load-truename*))

;; Emacs 30 reads no parser newer than version 14.
(defparameter *parser-version* "14")

(defparameter *sources* '("grammar.js" "words.json"))

(defun find-tree-sitter ()
  (or (uiop:getenvp "TREE_SITTER") "tree-sitter"))

(defun make-parser ()
  (uiop:run-program (list (find-tree-sitter) "generate" "--abi" *parser-version*)
                    :directory *grammar-folder*
                    :output :interactive
                    :error-output :interactive))

(defun write-checksums ()
  "Notes which sources the parser was made from, for the check of the editor files."
  (uiop:run-program (cons "sha256sum" *sources*)
                    :directory *grammar-folder*
                    :output (merge-pathnames "src/made_from.txt" *grammar-folder*)
                    :if-output-exists :supersede))

(defun main ()
  (handler-case (progn (make-parser) (write-checksums))
    (error (problem)
      (format *error-output* "~A~%" problem)
      (uiop:quit 1))))

(main)
