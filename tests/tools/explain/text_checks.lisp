;;;; Holds the text of a code to the compiler: its first program gives the code at the marked line,
;;;; and its second builds without a word.

(defpackage :text-checks
  (:use :cl :ves-base :ves-base/patterns :explained-texts)
  (:export #:*codes-while-running* #:find-text-faults))

(in-package :text-checks)

(defparameter *codes-of-warnings* '(221 222 223 224 226 227 228 229 903 1516))
(defparameter *codes-while-running* '(704 1006 1007 1511 1805))
(defparameter *longest-first-sentence* 91)

(defparameter *message-pattern*
  "(?m)^(error|warning)\\[V(\\d{4})\\]: .*\\nat (?:.*?/)?((?:src/[\\w/]+|build)\\.ves):(\\d+)")

;;; What the compiler and the program say

(defun build-project (folder project)
  (loop for (path . lines) in (project-files project)
        do (write-text (join-path folder path) (format nil "~{~A~%~}" lines)))

  (run-program (list (find-compiler) folder) :seconds 60))

(defun read-found-messages (printed)
  "The kind, code, path and line of each."
  (loop for (nil kind code path line) in (find-matches *message-pattern* printed)
        collect (list kind (parse-integer code) path (parse-integer line))))

(defun run-built-program (folder)
  (let* ((outcome (run-program (list (join-path folder "build/program")) :seconds 20))
         (errors (outcome-errors outcome)))
    (cond ((outcome-timed-out outcome) "nothing in 20 seconds")
          ((string= errors "") "nothing")
          (t (cut-text errors 200)))))

;;; The faults of each part

(defun find-meaning-faults (text)
  (let ((size (length (find-first-sentence text))))
    (append (unless (<= 1 (count-sentences (first (read-parts text))) 3)
              '("the meaning is not one to three sentences"))
            (unless (<= 1 size *longest-first-sentence*)
              '("the first sentence is missing or too long for the list")))))

(defun find-running-faults (folder code project built)
  "A program for a board has no run here."
  (cond ((not (has-succeeded built))
         (list (format nil "it does not build: ~A" (cut-text (outcome-errors built) 200))))
        ((is-for-this-computer project)
         (let ((printed (run-built-program folder)))
           (unless (contains (name-code code) printed)
             (list (format nil "it builds and says: ~A" printed)))))))

(defun find-message-faults (code project built)
  (let ((found (read-found-messages (outcome-errors built)))
        (wanted (list* (if (member code *codes-of-warnings*) "warning" "error")
                       code
                       (first (project-marks project)))))
    (unless (equal found (list wanted))
      (list (format nil "it gives ~S, not ~S"
                    (or found (cut-text (outcome-errors built) 200))
                    wanted)))))

(defun find-wrong-program-faults (code project)
  (if (= (length (project-marks project)) 1)
      (with-work-folder (folder)
        (let ((built (build-project folder project)))
          (if (member code *codes-while-running*)
              (find-running-faults folder code project built)
              (find-message-faults code project built))))
      (list (format nil "the program that stops marks ~D lines"
                    (length (project-marks project))))))

(defun find-build-faults (project)
  (with-work-folder (folder)
    (let ((built (build-project folder project)))
      (unless (and (has-succeeded built)
                   (string= (outcome-errors built) ""))
        (list (format nil "the program put right says: ~A"
                      (cut-text (outcome-errors built) 200)))))))

(defun find-right-program-faults (project)
  (append (when (project-marks project)
            '("the program put right marks a line"))
          (mapcan #'find-build-faults (list-proof-levels project))))

(defun find-text-faults (path)
  "A list of texts."
  (let ((text (read-text path))
        (code (read-code path)))
    (destructuring-bind (meaning wrong right reason) (read-parts text)
      (declare (ignore meaning reason))

      (append (find-prose-faults text)
              (find-meaning-faults text)
              (find-wrong-program-faults code (read-project wrong))
              (find-right-program-faults (read-project right))))))
