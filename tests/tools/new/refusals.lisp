;;;; What ves new refuses, and that it writes nothing then.

(defpackage :refusals
  (:use :cl :ves-base :checks :new-projects)
  (:export #:check-writes-over-nothing #:check-empty-folder #:check-wrong-names #:check-good-names
           #:check-usage #:check-wrong-boards))

(in-package :refusals)

(defun list-contents (folder)
  "Each folder below it, and each file with its text and its time."
  (append (list-folders folder :is-deep t)
          (loop for name in (list-files folder :is-deep t)
                for path = (join-path folder name)
                collect (list name (file-write-date path) (read-text path)))))

(defun check-refusal (folder words start &key (most-lines 1))
  (let* ((outcome (apply #'run-new folder words))
         (errors (outcome-errors outcome))
         (lines (split-lines errors)))
    (check-same "the exit code" (outcome-code outcome) 1)
    (check-same "the output" (outcome-output outcome) "")
    (check-that (format nil "~S starts with ~S" errors start) (starts-with start errors))
    (check-that "the errors end with a line" (ends-with (string #\Newline) errors))
    (check-that "there are few lines" (<= (length lines) most-lines))
    (check-that "no line is over 100 columns" (every (lambda (line) (<= (length line) 100)) lines))

    errors))

(defun check-empty (folder)
  (check-same "what a refused command made" (list-contents folder) '()))

(defun check-writes-over-nothing (folder)
  (write-text (join-path folder "full/notes.txt") "mine")
  (write-text (join-path folder "hidden/.settings") "mine")
  (write-text (join-path folder "file") "mine")
  (make-folder (join-path folder "nested/src"))

  (let ((before (list-contents folder)))
    (check-that "the hidden file is in the list" (assoc "hidden/.settings"
                                                        (remove-if #'stringp before)
                                                        :test #'string=))

    (check-each (lambda (words)
                  (check-same "the message"
                              (check-refusal folder words "ves new: ")
                              (format nil "ves new: ~A is there already and is not an empty ~
                                           folder. Pick another name.~%"
                                      (first words))))
                (loop for name in '("full" "hidden" "nested" "file")
                      collect (list name)
                      collect (list name (first (list-boards))))
                :name #'identity)
    (check-same "the files" (list-contents folder) before)))

(defun check-empty-folder (folder)
  (make-folder (join-path folder "empty"))
  (check-same "the exit code" (outcome-code (run-new folder "empty")) 0)
  (check-that "the folder is filled" (is-file (join-path folder "empty/src/main.ves"))))

(defun write-long-name (size)
  (make-string size :initial-element #\a))

(defun check-wrong-names (folder)
  (check-each (lambda (name)
                (check-refusal folder (list name)
                               "ves new: a name starts with a letter or digit, "))
              (list "" "." ".." "a/b" "/a" ".hidden" "-x" "_x" "two words" (write-long-name 65)
                    "é")
              :name #'identity)
  (check-empty folder))

(defun check-good-names (folder)
  (check-each (lambda (name)
                (check-same "the exit code" (outcome-code (run-new folder name)) 0))
              (list "9lives" "My-robot_2.v1" (write-long-name 64) "frame")
              :name #'identity))

(defun check-usage (folder)
  "Without a name it says how to use it, and which boards there are."
  (let ((errors (check-refusal folder '() "ves new: type ves new blinky, or ves new blinky BOARD "
                               :most-lines 2)))
    (check-that "the boards are listed"
                (ends-with (format nil "Boards: ~{~A~^, ~}.~%" (list-boards)) errors)))

  (check-refusal folder (list "x" (first (list-boards)) "more")
                 "ves new: give a name and at most one ")
  (check-empty folder))

(defun check-wrong-boards (folder)
  (check-each (lambda (board)
                (check-refusal folder (list "x" board)
                               "ves new: there is no board of that name."
                               :most-lines 2))
              (list "Nope" "Feather" "Linux" (format nil "~A/" (first (list-boards))))
              :name #'identity)
  (check-empty folder))
