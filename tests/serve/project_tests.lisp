;;;; Files that belong to no project, and several projects open at once.

(defpackage :project-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :text-places :editor :workspace :fixes))

(in-package :project-tests)

(defparameter *loose* "loose.ves")
(defparameter *settings* (list-lines "size: u16 = 14" "" "double: u32 = size * 2"))

(defun list-loose-codes (workspace text)
  "The messages on the file that belongs to no project."
  (read-fields (list-shown workspace (show-text workspace text *loose*) *loose*) "code"))

(defmacro with-folder ((workspace) &body body)
  "Binds a folder that is no project, with a file that no project has."
  `(let ((folder (join-path *work-folder* "folder")))
     (write-text (join-path folder "src/other.ves")
                 (list-lines "this file is no part of anything"))

     (with-workspace (,workspace folder)
       (open-file ,workspace :name *loose* :text *settings*)
       ,@body)))

(defun test-file-of-no-project ()
  (with-folder (workspace)
    (check-same "messages" (list-loose-codes workspace *settings*) '())
    (check-parts (hover-text workspace "^double" *loose*) "28")
    (check-same "messages on a value that does not fit"
                (list-loose-codes workspace (replace-once *settings* "14" "140000"))
                '("V0501"))
    (check-same "messages on a program" (list-loose-codes workspace (program "Linux::exit(3)")) '())
    (check-parts (hover-text workspace "Linux::^exit" *loose*) "Ends the process")))

(defparameter *sensor* "sensor/src/main.ves")
(defparameter *tips* "tips/src/main.ves")

(defun copy-projects (folder)
  (dolist (name '("sensor" "tips"))
    (copy-folder (join-path (this-folder) "projects" name) (join-path folder name))))

(defun find-library-file (workspace)
  "The file in which the library declares exit."
  (cut-uri (read-field (ask-at workspace "definition" "Linux::^exit" :name *sensor*) "uri")))

(defun ask-in-library (workspace path mark)
  "The description of a name in a file that has no place in the folder."
  (let ((editor (workspace-editor workspace)))
    (open-text editor path)

    (read-field (request editor
                         "textDocument/hover"
                         (add-fields (make-file-item path)
                                     "position" (find-mark (read-text-of editor path) mark)))
                "contents" "value")))

(defun test-several-projects ()
  (with-folder (workspace)
    (copy-projects (workspace-folder workspace))
    (show-text workspace (program "Linux::exit(3)") *loose*)
    (open-file workspace :name *sensor*)
    (open-file workspace :name *tips*)

    (loop for (name mark words) in `((,*sensor* "Sensor::^sort" "Sorts one reading.")
                                     (,*tips* "Tips::^no_copy" "copy reading")
                                     (,*loose* "Linux::^exit" "Ends the process")
                                     (,*sensor* "Sensor::^sort" "Sorts one reading."))
          do (check-parts (hover-text workspace mark name) words))

    (check-parts (ask-in-library workspace (find-library-file workspace) "    ^exit(code")
                 "Ends the process")
    (check-parts (hover-text workspace "Sensor::^sort" *sensor*) "Sorts one reading.")))
