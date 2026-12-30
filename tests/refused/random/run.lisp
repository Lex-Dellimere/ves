;;;; Breaks the test programs at random and demands a normal answer from the compiler for each one.

(load (merge-pathnames "load.lisp" *load-truename*))

(defpackage :broken-programs
  (:use :cl :ves-base :ves-base/patterns :breaking :sources :broken-answers :small-projects))

(in-package :broken-programs)

(defparameter *most-kept* 5)

(defstruct finding
  "An answer that is not normal, with the program that got it."
  text
  seed
  source-name
  ways
  files
  said)

(defun break-program (seed sources only)
  "The name of the source, its broken files and the ways that broke them."
  (let* ((chance (make-chance seed))
         (source (choose chance sources))
         (all-files (map 'vector #'source-files sources)))
    (multiple-value-bind (files ways) (break-files chance (source-files source) all-files only)
      (values (source-name source) files ways))))

(defun try-seed (seed sources compiler only)
  "A finding, or NIL when the compiler gives a normal answer."
  (with-work-folder (folder)
    (multiple-value-bind (source-name files ways) (break-program seed sources only)
      (write-project folder files)

      (multiple-value-bind (text said) (find-odd-answer compiler folder)
        (when text
          (make-finding :text text
                        :seed seed
                        :source-name source-name
                        :ways ways
                        :files files
                        :said said))))))

(defun list-groups (findings)
  "Lists of the findings with the same text, the longest first."
  (let ((texts (remove-duplicates (mapcar #'finding-text findings) :test #'string= :from-end t)))
    (stable-sort (loop for text in texts
                       collect (remove text findings :key #'finding-text :test-not #'string=))
                 #'>
                 :key #'length)))

(defun print-group (group)
  (let ((finding (first group)))
    (print-line "~5d  ~a   first: ~d from ~a with ~{~a~^, ~}"
                (length group)
                (finding-text finding)
                (finding-seed finding)
                (finding-source-name finding)
                (finding-ways finding))))

(defun keep-group (group keep)
  (let ((name (string-trim "_" (cut-text (replace-matches "[^A-Za-z0-9]+"
                                                          (finding-text (first group))
                                                          "_")
                                         90))))
    (loop for finding in group
          repeat *most-kept*
          for folder = (join-path keep name (format nil "~d" (finding-seed finding)))
          do (write-project folder (finding-files finding))
             (write-text (join-path folder "said.txt") (finding-said finding)))))

(defun report-findings (findings keep)
  (dolist (group (list-groups findings))
    (print-group group)

    (when keep
      (keep-group group keep))))

(defun break-programs (first count minutes jobs only keep)
  "Tries the seeds and gives the exit code."
  (let* ((compiler (find-compiler))
         (sources (coerce (read-sources (project-path)) 'vector))
         (results (run-jobs (lambda (seed) (try-seed seed sources compiler only))
                            (loop for seed from first below (+ first count)
                                  collect seed)
                            :jobs jobs
                            :minutes minutes))
         (findings (remove nil results)))
    (report-findings findings keep)
    (print-line "~d of ~d broken programs get a normal answer, the next is ~d"
                (- (length results) (length findings))
                (length results)
                (+ first (length results)))

    (if (and results (null findings)) 0 1)))

(defun main (&key first count minutes jobs only keep small)
  (if small
      (make-small (find-compiler) small)
      (break-programs first count minutes jobs only keep)))

(run-driver #'main
            :about "Breaks test programs at random. VES names the compiler."
            :options '(("--first SEED" :whole 0 "the first seed")
                       ("--count N" :whole 1000 "how many programs")
                       ("--minutes N" :number 0 "after this time no program starts")
                       ("--jobs N" :whole nil "how many run at a time")
                       ("--only WAY" :text nil "breaks each program in this one way")
                       ("--keep FOLDER" :text nil "where projects go that get an odd answer")
                       ("--small FOLDER" :text nil "cuts such a project down to a small one")))
