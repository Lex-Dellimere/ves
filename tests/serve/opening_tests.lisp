;;;; The first moments of a service: the hello, searches before a file is open, a first bad check.

(defpackage :opening-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :stopped-checks))

(in-package :opening-tests)

(defparameter *invalid-request* -32600)

(defun test-second-hello ()
  (with-halves (workspace)
    (let ((answer (request (workspace-editor workspace)
                           "initialize"
                           (make-json-object "processId" 'null
                                             "rootUri" (make-uri (workspace-folder workspace))
                                             "capabilities" (make-json-object)))))
      (check-same "the answer" (find-json answer "code") *invalid-request*))

    (open-and-rest workspace)
    (check-parts (read-field (ask-at workspace "hover" "l^imit") "contents" "value") "limit")))

(defun find-symbol-file (workspace name)
  "The file that declares the name, by a search in the whole project, or NIL."
  (let ((symbols (request (workspace-editor workspace)
                          "workspace/symbol"
                          (make-json-object "query" name))))
    (loop for symbol across (or symbols #())
          when (string= (read-field symbol "name") name)
            return (cut-uri (read-field symbol "location" "uri")))))

(defun test-search-before-a-file-is-open ()
  (with-halves (workspace)
    (check-same "the file with half" (find-symbol-file workspace "half") (locate workspace))
    (open-and-rest workspace)
    (check-same "the file once it is open" (find-symbol-file workspace "half") (locate workspace))))

(defun test-search-in-a-folder-with-no-project ()
  (with-halves (workspace)
    (delete-path (locate workspace "build.ves"))
    (check-same "the file with half" (find-symbol-file workspace "half") nil)))

(defun test-marks-before-the-first-good-check ()
  "When the first check ends early the service knows no file, and still answers."
  (with-halves (workspace)
    (open-file workspace)
    (kill-check (stop-check workspace))

    (let ((marks (ask-at workspace "documentHighlight" "l^imit")))
      (check-that "there are no marks yet" (or (null marks) (is-same marks #()))))

    (show-text workspace (format nil "~A~%" *halves*))
    (check-that "there are marks after a good check"
                (plusp (length (ask-at workspace "documentHighlight" "l^imit"))))))

(defun has-refused (answer)
  (and answer
       (nth-value 1 (find-json answer "message"))))

(defun test-project-keeps-its-name ()
  "The compiler finds the project by the name build, so nobody may rename it."
  (with-halves (workspace)
    (open-and-rest workspace)
    (open-file workspace :name "build.ves")
    (check-main workspace)
    (check-that "the service refuses at once"
                (has-refused (ask-at workspace "prepareRename" "b^uild" :name "build.ves")))
    (check-that "it refuses the new name"
                (has-refused (ask-at workspace "rename" "b^uild"
                                     :name "build.ves"
                                     :more '("newName" "made"))))))
