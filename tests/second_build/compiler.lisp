;;;; Makes the second compiler. Its programs keep each name in memory too, and compare both at every
;;;; read, so a value that was joined wrongly ends them with V9002 at that line.

(in-package :second-build)

(defparameter *parts-of-the-compiler*
  '("ves" "tools" "core" "stdlib" "targets" "chips" "boards" "templates"))

(defparameter *settings-place* "ves/kept/second_opinion.ves")

(defparameter *plain-line* "is_wanted: bool = false")

(defparameter *comparing-line* "is_wanted: bool = true")

(defparameter *seconds-of-a-build* 300)

(defun copy-sources (folder)
  (dolist (name *parts-of-the-compiler*)
    (copy-folder (project-path name) (join-path folder name)))

  (copy-file (project-path "build.ves") (join-path folder "build.ves")))

(defun ask-for-comparisons (folder)
  (let ((path (join-path folder *settings-place*)))
    (unless (contains *plain-line* (read-text path))
      (error "~a has no line ~a" *settings-place* *plain-line*))

    (replace-in-file path *plain-line* *comparing-line*)))

(defun build-sources (compiler folder)
  "Builds the sources in the folder and gives the path of what came out."
  (let ((built (build-project compiler folder :seconds *seconds-of-a-build* :stack :unlimited)))
    (unless (has-succeeded built)
      (error "the compiler does not build: ~a" (join-first-lines (outcome-errors built) 4)))

    (join-path folder "build" "program")))

(defun make-compiler (compiler folder &key compares)
  "Copies the sources and builds a compiler from them. It stands beside its library."
  (copy-sources folder)

  (when compares
    (ask-for-comparisons folder))

  (let ((place (join-path folder "build" "ves")))
    (copy-file (build-sources compiler folder) place)

    place))
