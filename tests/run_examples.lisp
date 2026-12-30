;;;; Builds every project under examples, and holds what examples/count prints against wc.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-examples
  (:use :cl :ves-base :ves-tests))

(in-package :run-examples)

(defun list-examples ()
  (mapcar (lambda (path) (folder-of (join-path "examples" path)))
          (list-files (project-path "examples") :pattern "build.ves" :is-deep t)))

(defun name-example (example)
  (replace-text example "/" "_"))

(defun check-build (compiler example work)
  (let* ((folder (join-path work (name-example example)))
         (old-build (join-path folder "build")))
    (copy-folder (project-path example) folder)

    (when (is-folder old-build)
      (delete-folder old-build))

    (let ((built (build-project compiler folder :seconds 60)))
      (cond ((not (is-executable (join-path folder "build/program")))
             (format nil "does not build: ~A" (join-first-lines (outcome-errors built) 3)))
            ((not (has-succeeded built))
             (format nil "builds, and the compiler ends with ~A" (find-shell-code built)))))))

(defun check-count (work)
  (let ((program (join-path work "examples_count/build/program")))
    (if (is-executable program)
        (judge-count program)
        "is not built, so it counts nothing")))

(defun judge-count (program)
  (let* ((text (project-path "docs/spec.md"))
         (counted (run-program (list program text) :join-errors t :seconds 60))
         (printed (string-right-trim '(#\Newline) (outcome-output counted)))
         (by-wc (split-words (outcome-output (run-program (list "wc" "-lwc" text))))))
    (destructuring-bind (lines words bytes &rest others) by-wc
      (declare (ignore others))

      (cond ((string/= printed (format nil "~A lines, ~A words, ~A bytes" lines words bytes))
             (format nil "printed ~A, and wc counts ~A ~A ~A" printed lines words bytes))
            ((not (has-succeeded counted))
             (format nil "ends with ~A" (find-shell-code counted)))))))

(defun main ()
  (with-work-folder (work)
    (let ((compiler (find-compiler)))
      (flet ((check-example (example)
               (if (eq example :count)
                   (check-count work)
                   (check-build compiler example work)))
             (name-item (example)
               (if (eq example :count)
                   "examples_count"
                   (name-example example))))
        (report-tally (check-all #'check-example
                                 (append (list-examples) (list :count))
                                 :jobs 1
                                 :name #'name-item)
                      "examples hold")))))

(run-driver #'main :about "Builds every project under examples.")
