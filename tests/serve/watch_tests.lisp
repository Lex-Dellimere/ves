;;;; Files that change on the disk, outside of the editor.

(defpackage :watch-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :fixes
        :stopped-checks :other-file-tests))

(in-package :watch-tests)

(defconstant +made+ 1)
(defconstant +changed+ 2)

(defun tell-of-file (workspace name kind)
  (notify (workspace-editor workspace)
          "workspace/didChangeWatchedFiles"
          (make-json-object "changes"
                            (vector (make-json-object "uri" (make-uri (locate workspace name))
                                                      "type" kind)))))

(defun knows-module (workspace &optional (name *main*))
  "Whether the service describes the function of the module where the program uses it."
  (ask-at workspace "hover" *use* :name name))

;;; Projects that begin later

(defun test-project-file-that-comes-later ()
  "The first answer after the word of a build.ves is right."
  (with-halves (workspace)
    (delete-path (locate workspace "build.ves"))
    (write-file workspace *module* *other*)
    (open-and-rest workspace)
    (show-text workspace *user*)
    (check-that "the module is unknown without a project" (not (knows-module workspace)))

    (write-file workspace (read-source "build.ves") "build.ves")
    (tell-of-file workspace "build.ves" +made+)
    (check-main workspace)
    (check-that "the module is known" (knows-module workspace))))

(defparameter *inner* "inner/src/main.ves")

(defun test-nearer-project-that-comes-later ()
  "A build.ves in a folder inside a project makes a project of its own there."
  (with-halves (workspace)
    (open-and-rest workspace)
    (write-file workspace *user* *inner*)
    (write-file workspace *module* "inner/src/other.ves")
    (open-file workspace :name *inner*)
    (settle (workspace-editor workspace) (locate workspace *inner*))
    (check-that "the module is unknown without its project"
                (not (knows-module workspace *inner*)))

    (write-file workspace (read-source "build.ves") "inner/build.ves")
    (tell-of-file workspace "inner/build.ves" +made+)
    (settle (workspace-editor workspace) (locate workspace *inner*))
    (check-that "the module is known" (knows-module workspace *inner*))
    (check-main workspace)
    (check-that "the outer project is known too" (ask-at workspace "hover" "h^alf(value"))))

;;; Changes of files that nobody opened

(defun list-renamed-lines (workspace name)
  "The lines of a file in which a new name for the function changes something."
  (let* ((answer (ask-at workspace "rename" *use* :more '("newName" "two")))
         (edits (find-json (read-field answer "changes") (make-uri (locate workspace name)))))
    (read-fields (or edits #()) "range" "start" "line")))

(defun test-rename-after-a-change-that-nobody-told ()
  "A rename edits a file that is not open by the text that it has on the disk."
  (with-halves (workspace)
    (write-file workspace *module* *other*)
    (open-and-rest workspace)
    (show-text workspace *user*)

    (loop for count in '(0 3 1)
          for ends = (make-string count :initial-element #\Newline)
          do (write-file workspace (join-texts (list ends *module*)) *other*)
             (check-same (format nil "lines with ~D more above" count)
                         (list-renamed-lines workspace *other*)
                         (list (1+ count))))))

(defparameter *sensor* "src/tools/sensor.ves")
(defparameter *watching*
  (parse-json "{\"textDocument\": {\"publishDiagnostics\": {}},
\"workspace\": {\"didChangeWatchedFiles\": {\"dynamicRegistration\": true}}}"))
(defparameter *not-watching* (parse-json "{\"textDocument\": {\"publishDiagnostics\": {}}}"))

(defun list-wishes (notices)
  "The requests of the service among the messages."
  (remove-if-not (lambda (notice)
                   (nth-value 1 (find-json notice "id")))
                 notices))

(defun grant-wish (workspace wish)
  (send-message (workspace-editor workspace)
                (make-json-object "jsonrpc" "2.0" "id" (read-field wish "id") "result" 'null)))

(defun check-wish (wish)
  (check-same "what the service asks" (read-field wish "method") "client/registerCapability")
  (check-same "what it wants to hear of"
              (read-field wish "params" "registrations" 0 "method")
              "workspace/didChangeWatchedFiles"))

(defun test-file-that-changes-outside ()
  (with-workspace (workspace (copy-project "sensor") :session (:abilities *watching*))
    (open-file workspace)

    (let ((wishes (list-wishes (check-main workspace))))
      (check-same "the count of wishes" (length wishes) 1)
      (check-wish (first wishes))
      (grant-wish workspace (first wishes)))

    (write-file workspace
                (replace-once (read-text (locate workspace *sensor*))
                              "    level_of("
                              "    height_of(")
                *sensor*)
    (tell-of-file workspace *sensor* +changed+)
    (check-parts (format nil "~{~A~%~}" (list-first-lines (check-main workspace))) "level_of")))

(defun test-editor-that-can-not-watch ()
  (with-workspace (workspace (copy-project "sensor") :session (:abilities *not-watching*))
    (open-file workspace)
    (check-same "wishes" (list-wishes (check-main workspace)) '())))
