;;;; Holds ves explain to the texts, and the texts to the codes that the compiler can print.

(defpackage :command-checks
  (:use :cl :ves-base :ves-base/patterns :explained-texts :source-codes)
  (:import-from :text-checks #:*codes-while-running*)
  (:export #:find-code-faults #:find-print-faults #:find-spelling-faults
           #:find-unknown-code-faults #:find-list-faults))

(in-package :command-checks)

(defparameter *codes-passed-as-numbers* '(1702)
  "The source hands them on in a way that list-source-codes does not follow.")

(defparameter *most-seconds* 2
  "For two runs of ves explain without a code.")

(defun explain (words &key folder)
  (run-program (list* (find-compiler) "explain" words) :folder folder :seconds 20))

;;; Codes

(defun list-codes-without-text ()
  "Those that without_text.txt names with a reason."
  (loop for line in (split-lines (read-text (join-path (this-folder) "without_text.txt")))
        for (nil code) = (find-match "^V(\\d{4})  .+$" line)
        when code
          collect (parse-integer code)))

(defun describe-codes (words codes)
  "NIL without codes, or a list of one text."
  (when codes
    (list (format nil "~A:~{ ~A~}" words (mapcar #'name-code (sort (copy-list codes) #'<))))))

(defun find-code-faults (paths)
  (let ((printed (append (list-source-codes (project-path "ves") (project-path "tools"))
                         *codes-while-running*
                         *codes-passed-as-numbers*))
        (explained (mapcar #'read-code paths))
        (waiting (list-codes-without-text)))
    (append (describe-codes "no text and not listed"
                            (remove-duplicates
                             (set-difference printed (append explained waiting))))
            (describe-codes "listed as without a text and has one"
                            (intersection explained waiting))
            (describe-codes "a text for a code that the compiler never prints"
                            (set-difference explained printed)))))

;;; One text

(defun is-text-of (path outcome)
  (and (has-succeeded outcome)
       (string= (outcome-output outcome) (read-text path))))

(defun find-print-faults (paths)
  (loop for path in paths
        for name = (base-name path ".txt")
        for outcome = (explain (list name))
        unless (and (is-text-of path outcome)
                    (string= (outcome-errors outcome) ""))
          collect (format nil "~A is not printed as its file" name)))

(defun find-spelling-faults (paths)
  (let* ((path (first (last paths)))
         (name (base-name path ".txt"))
         (number (subseq name 1))
         (short (string-left-trim "0" number)))
    (append (loop for control in '("~A" "V~A" "v~A")
                  append (loop for digits in (list number short)
                               for word = (format nil control digits)
                               unless (is-text-of path (explain (list word)))
                                 collect (format nil "~A is not read as ~A" word name)))
            (with-work-folder (folder)
              (unless (is-text-of path (explain (list name) :folder folder))
                '("the texts are not found from another folder"))))))

;;; Codes that are not there

(defun find-nearest (code codes)
  "The lower one of two that are as near."
  (first (sort (copy-list codes) #'<
               :key (lambda (other)
                      (+ (* 2 (abs (- other code)))
                         (if (> other code) 1 0))))))

(defun find-middle (codes)
  "A code as far from the one below as from the one above."
  (loop for (low high) on codes
        for distance = (- high low)
        when (and (> distance 1) (evenp distance))
          return (/ (+ low high) 2)))

(defun is-refusal (outcome line)
  (and (eql (outcome-code outcome) 1)
       (string= (outcome-output outcome) "")
       (string= (outcome-errors outcome) (format nil "~A~%" line))))

(defun find-unknown-code-faults (paths)
  (let ((codes (mapcar #'read-code paths)))
    (append (loop for code in (list 1 500 (find-middle codes) 9999)
                  for outcome = (explain (list (princ-to-string code)))
                  unless (is-refusal outcome
                                     (format nil "ves explain: there is no text for ~A. ~
                                                  The nearest code with a text is ~A."
                                             (name-code code)
                                             (name-code (find-nearest code codes))))
                    collect (format nil "~D gives ~S" code (outcome-errors outcome)))
            (loop for word in '("hello" "V" "v" "12345" "V05011" "-1" "" "V5x1" "W0501")
                  for outcome = (explain (list word))
                  unless (is-refusal outcome
                                     "ves explain: a code is V and four digits, such as V0501")
                    collect (format nil "~S gives ~S" word (outcome-errors outcome))))))

;;; The list of codes

(defun read-code-section ()
  "The lines of the reference on error codes."
  (let* ((reference (read-text (project-path "docs/reference.md")))
         (start (search "## 26. Error codes" reference))
         (end (search "## 27." reference)))
    (split-lines (subseq reference start end))))

(defun read-group-titles ()
  "Maps the hundreds of a code to the title of its group in the reference."
  (loop with titles = (make-hash-table)
        with title = nil
        for line in (read-code-section)
        for (nil code) = (find-match "^- V(\\d{4})" line)
        do (when (find-match "^[^- ].*:$" line)
             (setf title (cut-ending ":" line)))

           (when code
             (setf (gethash (floor (parse-integer code) 100) titles) title))
        finally (return titles)))

(defun list-wanted-lines (paths)
  "What ves explain prints without a code."
  (loop with titles = (read-group-titles)
        with last-title = nil
        for path in paths
        for title = (gethash (floor (read-code path) 100) titles)
        unless (equal title last-title)
          append (if last-title (list "" title) (list title)) into lines
        collect (format nil "  ~A  ~A" (base-name path ".txt")
                        (find-first-sentence (read-text path)))
          into lines
        do (setf last-title title)
        finally (return (append lines
                                '("" "ves explain V0501 prints the whole text of one code.")))))

(defun measure-seconds (function)
  (let ((start (get-internal-real-time)))
    (funcall function)
    (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

(defun find-list-faults (paths)
  (let* ((outcome (explain '()))
         (printed (outcome-output outcome))
         (difference (describe-difference (format nil "~{~A~%~}" (list-wanted-lines paths))
                                          printed))
         (seconds (measure-seconds (lambda ()
                                     (explain '())
                                     (explain '())))))
    (append (find-prose-faults printed)
            (unless (and (has-succeeded outcome)
                         (string= (outcome-errors outcome) ""))
              (list (format nil "it fails: ~A" (cut-text (outcome-errors outcome) 100))))
            (when difference
              (list (format nil "the list differs: ~A" difference)))
            (unless (string= printed (outcome-output (explain '())))
              '("two runs differ"))
            (when (> seconds *most-seconds*)
              (list (format nil "two runs took ~,1F seconds" seconds))))))
