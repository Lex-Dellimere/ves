;;;; Runs every check of the editor files.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts")
(ves-loader:load-parts "tables" "settings" "textmate" "word_files")

(apply #'ves-loader:load-parts
       (mapcar (lambda (name) (concatenate 'string "tree-sitter-ves/check/" name))
               '("listings" "parser_program" "trees" "reader_program" "code_views"
                 "word_classes" "shapes" "folding" "queries" "neovim" "vscode" "scopes"
                 "damage" "recovery" "corpus" "differences" "fits" "emacs_reports" "bench"
                 "check_made" "check_parsing" "check_colours" "check_lines" "check_emacs"
                 "check_typing")))

(defpackage :ves-editors/check
  (:use :cl :ves-base
        :ves-editors/bench :ves-editors/check-made :ves-editors/check-parsing
        :ves-editors/check-colours :ves-editors/check-lines :ves-editors/check-emacs
        :ves-editors/check-typing))

(in-package :ves-editors/check)

(defparameter *checks*
  '(("words" . check-words)
    ("generated" . check-generated)
    ("tool" . check-tool)
    ("queries" . check-queries)
    ("corpus" . check-corpus)
    ("files" . check-files)
    ("differences" . check-differences)
    ("mutations" . check-mutations)
    ("names" . check-names)
    ("shapes" . check-shapes)
    ("highlights" . check-highlights)
    ("folds" . check-folds)
    ("indents" . check-indents)
    ("begun" . check-begun)
    ("code" . check-code)
    ("textmate" . check-textmate)
    ("emacs" . check-emacs)
    ("recovery" . check-recovery)
    ("edits" . check-edits)
    ("time" . check-time)))

(defun list-chosen (names)
  "The checks with these names, or all of them."
  (if names
      (loop for name in names
            collect (or (assoc name *checks* :test #'string=)
                        (error "there is no check ~A" name)))
      *checks*))

(defun run-check (bench check)
  "Gives a list of findings. A fault in a check is one of them."
  (handler-case
      (let ((found (funcall (cdr check) bench)))
        (if (listp found) found (list found)))
    (error (fault)
      (list (make-finding :name (car check)
                          :is-failing t
                          :facts "stopped"
                          :examples (list (princ-to-string fault)))))))

(defun run-checks (bench checks)
  "Runs the checks one after the other and gives how many findings fail."
  (loop for check in checks
        sum (let ((findings (run-check bench check)))
              (mapc #'print-finding findings)
              (count-if #'finding-is-failing findings))))

(defun read-share (text)
  "The two numbers of a share such as 2/5."
  (mapcar #'parse-integer (split-text text "/")))

(defun check-in-folder (folder only all seed files part)
  (let* ((checks (list-chosen only))
         (bench (prepare-bench folder
                               :compiler (environment-text "VES" (project-path "seed/ves"))
                               :seed seed
                               :takes-all all
                               :files files
                               :share (read-share part)))
         (count (run-checks bench checks)))
    (print-line (if (zerop count) "every check passes" "~D checks fail") count)
    (if (zerop count) 0 1)))

(defun main (&key only all seed files part words)
  (if words
      (check-in-folder (make-folder-path (first words)) only all seed files part)
      (with-work-folder (work)
        (check-in-folder work only all seed files part))))

(defun make-folder-path (folder)
  "Makes the folder if it is missing and gives its full path."
  (make-folder folder)
  (real-path folder))

(run-driver #'main
            :about "Runs every check of the editor files."
            :words "a folder that keeps what is built for the next run"
            :options '(("--only NAME" :texts nil "runs this check, and may come several times")
                       ("--all" :flag nil "gives TextMate and Emacs every file")
                       ("--seed N" :whole 1 "changes the random edits")
                       ("--files TEXT" :texts nil "takes files with this text in their name")
                       ("--part N/M" :text "1/1" "takes the Nth of M equal shares of the files")))
