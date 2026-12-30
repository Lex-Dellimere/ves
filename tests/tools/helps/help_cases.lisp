;;;; Reads the programs of helps_as_code.cases, and what goes around them.

(defpackage :help-cases
  (:use :cl :ves-base :ves-base/patterns :small-projects)
  (:export #:read-cases #:help-case-code #:help-case-places #:name-case #:write-settings
           #:write-program))

(in-package :help-cases)

(defparameter *path* (join-path (this-folder) "../helps_as_code.cases"))
(defparameter *header* "=== (V\\d{4}) ([^:]*?)(?: for (\\w+))?(?:: (.*))?")

(defparameter *board-main*
  (format nil "reactor Main {~%    on start {~%        Log::info(\"up\")~%    }~%}~%"))

(defstruct help-case
  "Places say where the code of each help goes, as far as the case tells it."
  code
  name
  board
  places
  (lines '()))

(defun name-case (case)
  (format nil "~A ~A" (help-case-code case) (help-case-name case)))

(defun split-places (text)
  (when text
    (loop for place in (split-text text ";")
          collect (string-trim " " place))))

(defun read-header (line)
  "The case that a line starts, or NIL."
  (destructuring-bind (&optional whole code name board places) (match-whole *header* line)
    (cond (whole
           (make-help-case :code code :name name :board board :places (split-places places)))
          ((starts-with "===" line)
           (error "this line of helps_as_code.cases is no case: ~A" line)))))

(defun read-cases ()
  (let ((cases '()))
    (dolist (line (split-lines (read-text *path*)))
      (let ((case (read-header line)))
        (if case
            (push case cases)
            (push line (help-case-lines (first cases))))))

    (dolist (case cases)
      (setf (help-case-lines case) (reverse (help-case-lines case))))

    (reverse cases)))

;;; Projects

(defun write-settings (case)
  "The build.ves of a program for a board is the first one in the conformance tests."
  (if (help-case-board case)
      (let ((text (second (split-text (read-text (project-path "tests/conformance.md")) "```"))))
        (replace-text (replace-matches "board = \\w+"
                                       (format nil "~A~%" (string-trim '(#\Newline) text))
                                       (format nil "board = ~A" (help-case-board case)))
                      "proof = Timing"
                      "proof = Contracts"))
      (read-settings :proof "Contracts")))

(defun needs-main (case body)
  "V0221 is about a program without a reactor."
  (not (or (contains "reactor " body)
           (string= (help-case-code case) "V0221"))))

(defun write-program (case)
  (let ((body (string-trim '(#\Newline) (join-texts (help-case-lines case) (string #\Newline)))))
    (format nil "~A~%~@[~%~A~]" body
            (and (needs-main case body)
                 (if (help-case-board case) *board-main* *good-main*)))))
