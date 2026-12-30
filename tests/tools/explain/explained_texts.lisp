;;;; Reads the texts under explanations: their four parts, and the programs in them.

(defpackage :explained-texts
  (:use :cl :ves-base :ves-base/patterns)
  (:export #:list-text-files #:name-code #:read-code #:read-parts #:find-first-sentence
           #:count-sentences #:project-files #:project-marks #:read-project #:list-proof-levels
           #:find-prose-faults #:is-for-this-computer))

(in-package :explained-texts)

(defparameter *headings*
  '("What it means"
    "A program that stops with it, at the line marked >"
    "The same program put right"
    "Why, and what to do"))

(defparameter *margin* "    ")

(defstruct project
  "Files are pairs of a path and its lines. A mark is a list of a path and the number of a line."
  (files '())
  (marks '()))

;;; Names

(defun list-text-files ()
  (let ((folder (project-path "explanations")))
    (loop for name in (list-files folder :pattern "V*.txt")
          collect (join-path folder name))))

(defun name-code (code)
  (format nil "V~4,'0D" code))

(defun read-code (path)
  "The number in the name of the file."
  (parse-integer (base-name path ".txt") :start 1))

;;; Parts

(defun strip-empty-lines (lines)
  "Without those at the start and at the end."
  (let ((first (position "" lines :test #'string/=))
        (last (position "" lines :test #'string/= :from-end t)))
    (if first
        (subseq lines first (1+ last))
        (error "a part is empty"))))

(defun read-parts (text)
  "The lines of the four parts. It is a fault when a heading is missing or in another place."
  (let* ((lines (split-text text (string #\Newline)))
         (places (loop for heading in *headings*
                       collect (position heading lines :test #'string=))))
    (unless (and (notany #'null places)
                 (zerop (first places))
                 (apply #'< places))
      (error "the four headings are not there in order"))

    (loop for (start end) on places
          collect (strip-empty-lines (subseq lines (1+ start) end)))))

(defun list-sentences (part)
  "What stands before each point that ends a sentence, from the start of the part on."
  (let ((prose (join-texts part " ")))
    (loop for (piece . rest) on (split-at-matches "(?<=\\.)(?: |$)" prose)
          when (ends-with "." piece)
            collect piece)))

(defun count-sentences (part)
  (length (list-sentences part)))

(defun find-first-sentence (text)
  (or (first (list-sentences (first (read-parts text))))
      ""))

;;; Programs

(defun read-template (kind)
  "The build.ves that ves new writes for the board, or for Linux."
  (split-lines (read-text (project-path "templates" kind "build.ves"))))

(defun drop-last-empty-lines (lines)
  (let ((last (position "" lines :test #'string/= :from-end t)))
    (subseq lines 0 (if last (1+ last) 0))))

(defun find-board (line)
  "The board of a line that names a project of ves new."
  (second (match-whole "In src/main\\.ves of ves new NAME (\\w+)" line)))

(defun find-path (line)
  "The path of a line that says where the program below it stands."
  (if (find-board line)
      "src/main.ves"
      (second (match-whole "In (build\\.ves|journals\\.txt|src/[a-z0-9_/]+\\.ves)" line))))

(defun split-files (part)
  "Pairs of a path and the lines below it. What stands above the first path is src/main.ves."
  (let ((files (list (list "src/main.ves"))))
    (dolist (line part)
      (let ((path (find-path line)))
        (if path
            (push (list path) files)
            (push line (rest (first files))))))

    (loop for (path . lines) in (reverse files)
          when lines
            collect (cons path (drop-last-empty-lines (reverse lines))))))

(defun is-marked (line)
  (starts-with ">   " line))

(defun cut-margin (line)
  (cond ((string= line "") "")
        ((or (starts-with *margin* line) (is-marked line)) (subseq line (length *margin*)))
        (t (error "a program line is not indented: ~A" line))))

(defun list-marks (files)
  (loop for (path . lines) in files
        append (loop for line in lines
                     for number from 1
                     when (is-marked line)
                       collect (list path number))))

(defun read-project (part)
  "The program in a part. A build.ves that the part leaves out is that of ves new."
  (let* ((written (split-files part))
         (files (loop for (path . lines) in written
                      collect (cons path (mapcar #'cut-margin lines)))))
    (make-project :files (if (assoc "build.ves" files :test #'string=)
                             files
                             (cons (cons "build.ves"
                                         (read-template (or (some #'find-board part) "Linux")))
                                   files))
                  :marks (list-marks written))))

(defun find-build-lines (project)
  (cdr (assoc "build.ves" (project-files project) :test #'string=)))

(defun is-for-this-computer (project)
  (some (lambda (line) (contains "target = LinuxX86_64" line))
        (find-build-lines project)))

(defun list-proof-levels (project)
  "The project as it is written, and at proof = Errors when it stands at another level."
  (let* ((written (find-build-lines project))
         (at-errors (loop for line in written
                          collect (replace-matches "proof = \\w+" line "proof = Errors"))))
    (if (equal written at-errors)
        (list project)
        (list project
              (make-project :files (cons (cons "build.ves" at-errors)
                                         (remove "build.ves" (project-files project)
                                                 :key #'car :test #'string=)))))))

;;; Prose

(defun has-bad-letters (line)
  (or (find (code-char #x2013) line)
      (find (code-char #x2014) line)
      (find #\Tab line)
      (string/= line (string-right-trim '(#\Space #\Tab #\Return) line))))

(defun find-prose-faults (text)
  (loop for line in (split-text text (string #\Newline))
        for number from 1
        when (> (length line) 100)
          collect (format nil "line ~D is over 100 columns" number)
        when (has-bad-letters line)
          collect (format nil "line ~D holds a dash, a tab or an end space" number)))
