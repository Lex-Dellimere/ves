;;;; Holds every text under explanations to the compiler, and ves explain to the texts.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "explained_texts" "source_codes" "text_checks" "command_checks")

(defpackage :run-explain-tests
  (:use :cl :ves-base :explained-texts :text-checks :command-checks))

(in-package :run-explain-tests)

(defstruct check
  "Find gives a list of faults."
  name
  find)

(defun list-command-checks (paths)
  (loop for (name function) in '(("the codes of the compiler" find-code-faults)
                                 ("each text as its file" find-print-faults)
                                 ("the spellings of a code" find-spelling-faults)
                                 ("unknown codes" find-unknown-code-faults)
                                 ("the list of codes" find-list-faults))
        collect (let ((function function))
                  (make-check :name name :find (lambda () (funcall function paths))))))

(defun list-text-checks (paths)
  (loop for path in paths
        collect (let ((path path))
                  (make-check :name (base-name path ".txt")
                              :find (lambda () (find-text-faults path))))))

(defun choose-paths (paths words)
  (remove-if-not (lambda (path)
                   (some (lambda (word) (contains word (base-name path))) words))
                 paths))

(defun main (&key words)
  (let* ((paths (list-text-files))
         (checks (if words
                     (list-text-checks (choose-paths paths words))
                     (append (list-text-checks paths) (list-command-checks paths)))))
    (report-tally (check-all (lambda (check)
                               (let ((faults (funcall (check-find check))))
                                 (and faults (join-texts faults "; "))))
                             checks
                             :name #'check-name)
                  "texts and answers of ves explain hold")))

(run-driver #'main
            :about "Tests the texts of the error codes. VES names the compiler."
            :words "parts of codes such as V05, or none for all")
