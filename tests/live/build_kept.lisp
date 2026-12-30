;;;; Builds a project with its values kept, as an editor does before it debugs:
;;;; sbcl --script tests/live/build_kept.lisp FOLDER

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/json")
(ves-loader:load-parts "checks" "service")

(defpackage :build-kept
  (:use :cl :ves-base :checks :service))

(in-package :build-kept)

(defun print-message (message)
  (let ((place (read-field message "place")))
    (format *error-output* "~A[~A]: ~A~%at ~A:~D~%"
            (read-field message "severity")
            (read-field message "code")
            (read-field message "message")
            (read-field place "file")
            (1+ (read-field place "start" "line")))))

(defun main (&key words)
  (with-service (service)
    (let ((result (ask service "build"
                       "path" (real-path (first words))
                       "keeps_values" t)))
      (map nil #'print-message (read-field result "diagnostics"))

      (if (read-field result "succeeded")
          0
          1))))

(run-driver #'main
            :about "Builds a project with its values kept. VES names the compiler."
            :words "the folder of the project")
