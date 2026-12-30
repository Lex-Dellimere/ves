;;;; The programs that the formatter must not change: projects and cases that have to build.

(in-package :run-same-programs)

(defparameter *builds* '("builds" "prints" "faults" "warns" "reports"))

(defstruct sample
  "A program with its files, each as its path and its text."
  name
  files)

(defun read-project-files (root folder)
  "Its .ves files, without those that a build left, and the shared build.ves if it has none."
  (let* ((paths (remove-if (lambda (path)
                             (member "build" (split-text path "/") :test #'string=))
                           (list-files folder :pattern "*.ves" :is-deep t)))
         (files (loop for path in paths
                      collect (cons path (read-text (join-path folder path))))))
    (unless (assoc "build.ves" files :test #'string=)
      (push (cons "build.ves" (read-text (join-path root "tests/programs/shared/build.ves")))
            files))

    files))

(defun list-project-samples (root)
  (loop for base in '("tests/programs" "tests/boards" "examples")
        append (loop for name in (list-folders (join-path root base))
                     for folder = (join-path root base name)
                     when (and (is-folder (join-path folder "src"))
                               (not (starts-with "refused" name)))
                       collect (make-sample :name (format nil "~A/~A" base name)
                                            :files (read-project-files root folder)))))

(defun read-case-files (root kase)
  (let ((files (loop for source in (kase-sources kase)
                     collect (cons (source-path source) (join-source source)))))
    (unless (find-source kase "build.ves")
      (setf files (append files
                          (list (cons "build.ves"
                                      (make-case-build (kase-target kase)
                                                       (kase-level kase)
                                                       root))))))

    files))

(defun add-show (root files)
  "The files with the shared show.ves, if one of them calls it and none holds it."
  (if (and (some (lambda (file) (contains "Show::" (cdr file))) files)
           (not (assoc "src/show.ves" files :test #'string=)))
      (append files
              (list (cons "src/show.ves"
                          (read-text (join-path root "tests/programs/shared/show.ves")))))
      files))

(defun list-case-samples (root)
  (loop with folder = (join-path root "tests/reference")
        for file in (list-files folder :pattern "*.cases")
        append (loop for kase in (read-cases (join-path folder file) file)
                     when (member (first (split-words (kase-want kase))) *builds*
                                  :test #'string=)
                       collect (make-sample :name (format nil "~A ~A" file (kase-name kase))
                                            :files (read-case-files root kase)))))

(defun list-samples (root)
  (loop for sample in (append (list-project-samples root) (list-case-samples root))
        do (setf (sample-files sample) (add-show root (sample-files sample)))
        collect sample))
