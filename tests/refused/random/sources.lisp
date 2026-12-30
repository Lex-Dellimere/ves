;;;; Reads the programs that the random run breaks, from the tests of a project.

(defpackage :sources
  (:use :cl :byte-texts :conformance)
  (:import-from :ves-base/files #:is-file)
  (:import-from :ves-base/folders #:is-folder #:join-path #:list-files #:list-folders #:base-name)
  (:import-from :ves-base/texts #:ends-with #:replace-once #:starts-with)
  (:export #:source #:source-name #:source-files #:read-sources))

(in-package :sources)

(defparameter *main-path* "src/main.ves")

(defstruct source
  "A program with its files, each a pair of a path and a text."
  name
  files)

(defun list-folder-files (folder start)
  "Pairs of a path and a text, first the files of a folder and then those of the ones inside it."
  (append (loop for name in (list-files folder :pattern "*.ves")
                for path = (format nil "~a~a" start name)
                unless (starts-with "build/" path)
                  collect (cons path (read-byte-text (join-path folder name))))
          (loop for name in (list-folders folder)
                append (list-folder-files (join-path folder name)
                                          (format nil "~a~a/" start name)))))

(defun join-files (files more-files)
  "The files with the others over them. One that stands in both keeps its place."
  (append (loop for file in files
                collect (or (assoc (car file) more-files :test #'string=) file))
          (loop for file in more-files
                unless (assoc (car file) files :test #'string=)
                  collect file)))

(defun find-file (name files)
  (cdr (assoc name files :test #'string=)))

(defun read-shared-files (root)
  (loop for (name shared-name) in '(("build.ves" "build.ves") ("src/show.ves" "show.ves"))
        collect (cons name
                      (read-byte-text (join-path root "tests" "programs" "shared" shared-name)))))

(defun make-single-source (name shared-files path &rest more-files)
  "A source with one main file, which stands at the path."
  (make-source :name name
               :files (join-files shared-files
                                  (cons (cons *main-path* (read-byte-text path)) more-files))))

(defun read-refused-programs (root shared-files)
  (loop with folder = (join-path root "tests" "refused" "linux")
        for name in (sort (list-files folder :pattern "*.ves" :is-deep t) #'string<
                          :key #'base-name)
        collect (make-single-source (format nil "refused/~a" (base-name name))
                                    shared-files
                                    (join-path folder name))))

(defun read-crypto-files (root)
  "What the crypto programs share. It stands in src, but for the build file."
  (let* ((files (list-folder-files (join-path root "tests" "crypto" "shared") "src/"))
         (build-content (find-file "src/build.ves" files)))
    (join-files (remove "src/build.ves" files :key #'car :test #'string=)
                (list (cons "build.ves" build-content)))))

(defun read-programs-in (folder shared-files)
  "Whole programs, each in a folder of its own."
  (loop for name in (list-folders folder)
        for files = (list-folder-files (join-path folder name) "")
        when (find-file *main-path* files)
          collect (make-source :name (format nil "~a/~a" (base-name folder) name)
                               :files (join-files shared-files files))))

(defun read-math-programs (root shared-files)
  (let* ((folder (join-path root "tests" "math_fixed" "programs"))
         (harness-path (join-path folder "harness.ves")))
    (when (is-folder folder)
      (loop with harness = (cons "src/harness.ves" (read-byte-text harness-path))
            for name in (remove "harness.ves" (list-files folder) :test #'string=)
            collect (make-single-source (format nil "math_fixed/~a" name)
                                        shared-files
                                        (join-path folder name)
                                        harness)))))

(defun widen-lanes (build-content)
  "The build file for loops of 256 bits."
  (replace-once build-content "proof = " (format nil "lanes = 256,~%    proof = ")))

(defun read-own-programs (root shared-files)
  "Programs that only this run uses, each with narrow and with wide loops."
  (loop with folder = (join-path root "tests" "refused" "random" "programs")
        with wide-build = (cons "build.ves" (widen-lanes (find-file "build.ves" shared-files)))
        for name in (list-files folder)
        for source = (make-single-source (format nil "random/~a" name)
                                         shared-files
                                         (join-path folder name))
        collect source
        collect (make-source :name (format nil "random/~a with 256 bits" name)
                             :files (join-files (source-files source) (list wide-build)))))

(defun read-projects (folder)
  (loop for name in (list-folders folder)
        for project = (join-path folder name)
        when (is-file (join-path project "build.ves"))
          collect (make-source :name (format nil "~a/~a" (base-name folder) name)
                               :files (list-folder-files project ""))))

(defun read-conformance (root)
  (loop for (name . files) in (read-chapters (read-byte-text
                                              (join-path root "tests" "conformance.md")))
        collect (make-source :name name
                             :files (reduce (lambda (joined file) (join-files joined (list file)))
                                            files
                                            :initial-value '()))))

(defun read-sources (root)
  (let* ((shared-files (read-shared-files root))
         (crypto-files (join-files shared-files (read-crypto-files root)))
         (tests (join-path root "tests")))
    (append (read-programs-in (join-path tests "programs") shared-files)
            (read-refused-programs root shared-files)
            (read-programs-in (join-path tests "crypto" "programs") crypto-files)
            (read-programs-in (join-path tests "secrets" "programs") shared-files)
            (read-programs-in (join-path tests "float") shared-files)
            (read-math-programs root shared-files)
            (read-own-programs root shared-files)
            (read-projects (join-path tests "boards"))
            (read-projects (join-path tests "refused_projects"))
            (read-conformance root))))
