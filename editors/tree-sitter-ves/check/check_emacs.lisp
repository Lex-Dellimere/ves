;;;; Checks the folds, indents and faces that ves-mode gives in Emacs.

(defpackage :ves-editors/check-emacs
  (:use :cl :ves-base
        :ves-editors/parser-program :ves-editors/folding :ves-editors/emacs-reports
        :ves-editors/bench :ves-editors/check-lines :ves-editors/check-colours)
  (:export #:check-emacs))

(in-package :ves-editors/check-emacs)

(defparameter *begun-lines* 300 "How many emptied lines Emacs indents, unless it takes all files.")

(defstruct begun
  "A file with an emptied line. wanted: the indent that the line had."
  path place number wanted)

(defun list-begun (bench folder)
  "Writes files with an emptied line and gives where each stands."
  (let ((begun '()))
    (block writing
      (map-emptied
       (lambda (source number text)
         (when (and (not (bench-takes-all bench)) (= (length begun) *begun-lines*))
           (return-from writing))

         (let ((path (join-path folder (format nil "~D.ves" (length begun)))))
           (write-text path text)
           (push (make-begun :path path
                             :place (name-line source number)
                             :number number
                             :wanted (find-indent (svref (list-lines source) number)))
                 begun)))
       bench))

    (reverse begun)))

(defun check-begun-lines (bench)
  (with-work-folder (work :parent (bench-folder bench))
    (let* ((begun (list-begun bench work))
           (indents (list-begun-indents (bench-folder bench)
                                        (loop for line in begun
                                              collect (cons (begun-path line)
                                                            (begun-number line)))))
           (wrong (loop for line in begun
                        for given in indents
                        unless (= given (begun-wanted line))
                          collect (format nil "~A ~D wanted, ~D given"
                                          (begun-place line) (begun-wanted line) given))))
      (make-finding :name "begun in Emacs"
                    :is-failing (or (> (length wrong) (floor (length begun) 100))
                                    (/= (length begun) (length indents))
                                    (null begun))
                    :facts (format nil "~D emptied lines, ~D differ"
                                   (length begun) (length wrong))
                    :examples wrong))))

(defun find-report (reports source)
  (gethash (source-path source) reports))

(defun check-moved (bench sources reports)
  "The lines of formatted files that Emacs would indent in another way."
  (let* ((laid-out (list-laid-out-sources bench))
         (kept (remove-if-not (lambda (source) (member source laid-out)) sources))
         (moved (loop for source in kept
                      append (loop for line in (reverse (report-moved (find-report reports source)))
                                   collect (format nil "~A:~A" (source-name source) line)))))
    (make-finding :name "indents in Emacs"
                  :is-failing (or moved (null kept))
                  :facts (format nil "~D files, ~D lines moved" (length kept) (length moved))
                  :examples moved)))

(defun list-foldable (sources)
  "The cases of the formatter hold code that is laid out badly."
  (remove-if (lambda (source) (contains "format/cases" (source-name source))) sources))

(defun check-sample (bench)
  (let* ((sources (list-sample bench))
         (reports (read-reports (bench-folder bench) (mapcar #'source-path sources))))
    (list (compare-folds "folds in Emacs"
                         bench
                         (list-foldable sources)
                         (lambda (source)
                           (report-folds (find-report reports source))))
          (check-moved bench sources reports)
          (compare-faces bench
                         sources
                         (lambda (source)
                           (report-faces (find-report reports source)))))))

(defun check-emacs (bench)
  (cond ((has-emacs)
         (build-emacs-library (bench-folder bench))
         (cons (check-begun-lines bench) (check-sample bench)))
        (t
         (make-finding :name "Emacs" :facts "not checked, there is no emacs"))))
