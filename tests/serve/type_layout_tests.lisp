;;;; Where the parts of a type lie in memory, as ves/layout gives them.

(defpackage :type-layout-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace))

(in-package :type-layout-tests)

(defparameter *samples* (read-source "samples.ves"))
(defparameter *layouts* (parse-json (read-source "type_layouts.json"))
  "What the answer has to hold for the place behind each of these words.")

(defmacro with-samples ((workspace) &body body)
  "Binds a program for a board, with types of each kind."
  `(with-workspace (,workspace (make-files "build.ves" (read-source "build_feather.ves")
                                           *main* *samples*))
     (open-file ,workspace)
     (check-main ,workspace)
     ,@body))

(defun ask-layout (workspace words)
  "The layout at the place behind the words."
  (ask-file workspace "ves/layout"
            :more (list "position" (find-mark *samples* (format nil "~A^" words)))))

(defun drop-place (field)
  (let ((copy (add-fields field)))
    (remhash "place" copy)
    copy))

(defun check-layout (answer wanted)
  (loop for name being the hash-keys of wanted using (hash-value value)
        for found = (read-field answer name)
        do (check-same name
                       (if (string= name "fields")
                           (map 'vector #'drop-place found)
                           found)
                       value)))

(defun test-layout-of-each-kind-of-type ()
  (with-samples (workspace)
    (check-same "messages of the build" (list-refusals workspace) '())
    (check-each (lambda (words)
                  (check-layout (ask-layout workspace words) (gethash words *layouts*)))
                (loop for words being the hash-keys of *layouts* collect words)
                :name #'identity)))

(defun cut-place (thing)
  (cut-range *samples* (read-field thing "place" "range")))

(defun test-places-of-a-type-and-a-field ()
  (with-samples (workspace)
    (let ((layout (ask-layout workspace "type Sam")))
      (check-same "the words at the type" (cut-place layout) "Sample")
      (check-same "the words at a field" (cut-place (read-field layout "fields" 2)) "time"))))

(defun test-values-lead-to-their-type ()
  (with-samples (workspace)
    (loop for (words type) in `((,(format nil "~%las") "Sample") ("turn(ord" "Order")
                                (", samp" "Sample") ("var ke" "Sample") ("    chan" "Sample")
                                ("Tur" "Order"))
          do (check-same (format nil "the type at ~S" words)
                         (read-field (ask-layout workspace words) "name")
                         type))))

(defun test-number-has-no-layout ()
  (with-samples (workspace)
    (dolist (words '("    roun" "reactor Ma"))
      (check-same (format nil "the layout at ~S" words) (ask-layout workspace words) nil))))
