;;;; Tries every check line of the library modules, which a build of a project leaves out.

(load (merge-pathnames "lisp/load.lisp" *load-truename*))

(defpackage :run-library-checks
  (:use :cl :ves-base :ves-tests))

(in-package :run-library-checks)

(defun has-check-line (text)
  (some (lambda (line) (starts-with "    check for every" line))
        (split-lines text)))

(defun list-modules-of (folder)
  "The modules of every file below the folder that has a check line."
  (loop for path in (list-files folder :pattern "*.ves" :is-deep t)
        for text = (read-text (join-path folder path))
        when (has-check-line text)
          append (loop for line in (split-lines text)
                       when (starts-with "module " line)
                         collect (second (split-words line)))))

(defun list-modules (home)
  (sort (append (list-modules-of (join-path home "core"))
                (list-modules-of (join-path home "stdlib")))
        #'string<))

(defun write-main (folder modules)
  (copy-file (project-path "tests/programs/shared/build.ves") (join-path folder "build.ves"))
  (write-text (join-path folder "src/main.ves")
              (format nil "~{use ~A~%~}~%reactor Main {
    on start {
        Linux::exit(0)
    }
}
" modules)))

(defun main ()
  (with-work-folder (work)
    (let* ((compiler (find-compiler))
           (modules (list-modules (folder-of (folder-of compiler))))
           (folder (join-path work "all")))
      (write-main folder modules)

      (let ((checked (run-program (list compiler "check" folder "library") :join-errors t)))
        (cond ((and modules (has-succeeded checked))
               (print-line "the check lines of ~D library modules hold" (length modules))
               0)
              (t
               (print-line "FAIL ~A" (if modules
                                         (join-first-lines (outcome-output checked) 4)
                                         "no library module has a check line"))
               1))))))

(run-driver #'main :about "Tries every check line of the library modules.")
