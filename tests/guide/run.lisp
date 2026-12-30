;;;; Builds every listing of the guide and of the reference, and checks every message they quote.

;; run.lisp [part of a first line or of a case name] [-v]. VES names the compiler and WORK_IN the
;; folder for scratch builds. listings.txt says how a listing that needs more than itself is built,
;; and messages.cases holds one program for each message the two files quote.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))

(defpackage :run-guide
  (:use :cl :ves-base :ves-base/patterns :ves-tests))

(in-package :run-guide)

(defparameter *sources* (this-folder))
(defparameter *documents* '("learn-ves.md" "reference.md"))
(defparameter *compiler* (find-compiler))

(ves-loader:load-parts "documents" "projects" "checks" "cases")

(defstruct problem
  listing
  words)

(defun sort-listings (blocks table part)
  "The listings to build, and the blocks of another kind, whose key holds the part."
  (let ((listings nil)
        (others nil))
    (dolist (block-of blocks)
      (let* ((key (key-of (block-of-text block-of)))
             (how (rest (assoc key table :test #'string=))))
        (when (or (null part) (contains part key))
          (if (find-setting how "kind")
              (push (make-listing :block-of block-of :how how) others)
              (push (make-listing :block-of block-of :how how) listings)))))

    (values (nreverse listings) (nreverse others))))

(defun list-unused (table blocks)
  "The keys of the table that no block has."
  (let ((keys (mapcar (lambda (block-of) (key-of (block-of-text block-of))) blocks)))
    (sort (loop for (key) in table
                unless (member key keys :test #'string=)
                  collect key)
          #'string<)))

(defun is-program (block-of table)
  (let ((how (rest (assoc (key-of (block-of-text block-of)) table :test #'string=))))
    (not (find-setting how "kind"))))

(defun check-listings (listings source promises work)
  (let ((folders (loop for number from 0 below (length listings)
                       collect (join-path work (format nil "listing_~D" number)))))
    (run-jobs (lambda (pair)
                (judge-listing (first pair) (second pair) source promises))
              (mapcar #'list folders listings))))

(defun check-commands (others work)
  (loop for listing in others
        for text = (block-of-text (listing-block-of listing))
        for words = (and (equal (find-setting (listing-how listing) "kind") "commands")
                         (judge-commands work text))
        when words
          collect (make-problem :listing listing :words words)))

(defun print-problem (problem)
  (let ((block-of (listing-block-of (problem-listing problem))))
    (print-line "FAIL ~A:~D [~A]: ~A"
                (block-of-document block-of)
                (block-of-number block-of)
                (key-of (block-of-text block-of))
                (problem-words problem))))

(defun main (&key words)
  (let* ((parts (remove-if (lambda (word) (starts-with "-" word)) words))
         (part (first parts))
         (is-verbose (and (member "-v" words :test #'string=) t))
         (table (read-table (join-path *sources* "listings.txt")))
         (blocks (loop for document in *documents*
                       append (read-blocks document)))
         (promises (loop for block-of in blocks
                         when (quotes-message block-of)
                           append (list-promises-of block-of)))
         (programs (remove-if #'quotes-message blocks))
         (source (remove-if-not (lambda (block-of) (is-program block-of table)) programs)))
    (with-work-folder (work :parent (environment-text "WORK_IN" (project-path "build")))
      (multiple-value-bind (listings others) (sort-listings programs table part)
        (let* ((results (check-listings listings source promises work))
               (all-cases (read-cases (join-path *sources* "messages.cases")))
               (said (run-cases all-cases part work))
               (problems (append (loop for listing in listings
                                       for words-of in results
                                       when words-of
                                         collect (make-problem :listing listing :words words-of))
                                 (check-commands others work))))
          (mapc #'print-problem problems)

          (multiple-value-bind (checked missing) (check-promises promises said part is-verbose)
            (let ((is-spare (report-spare all-cases promises (list-unused table programs) part))
                  (good (- (length listings)
                           (count-if-not (lambda (problem)
                                           (find-setting (listing-how (problem-listing problem))
                                                         "kind"))
                                         problems))))
              (print-line "~D of ~D listings build, ~D of ~D messages match, ~D blocks are ~
                           grammar or tool output"
                          good (length listings) (- checked missing) checked (length others))

              (if (or problems (plusp missing) is-spare (zerop (+ (length listings) checked)))
                  1
                  0))))))))

(run-driver #'main
            :about "Builds every listing of the guide and of the reference."
            :words "[part of a first line or of a case name] [-v]")
