;;;; Copies of the small programs that the tests of the compiler and of ves live run.

(defpackage :test-programs
  (:use :cl :ves-base)
  (:export #:assemble-program))

(in-package :test-programs)

(defparameter *tests* (folder-of (this-folder)))

(defun assemble-program (name folder)
  "A copy of a project below tests/. Those of the compiler's tests share two files."
  (when (starts-with "programs/" name)
    (let ((shared (join-path *tests* "programs/shared")))
      (copy-file (join-path shared "build.ves") (join-path folder "build.ves"))
      (copy-file (join-path shared "show.ves") (join-path folder "src/show.ves"))))

  (copy-folder (join-path *tests* name) folder :except '("build")))
