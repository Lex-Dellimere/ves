;;;; Plants one small change at a time in the library and keeps what stopped it, if anything did.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :targets (merge-pathnames "runs/targets.lisp" *load-truename*))
(require :builds (merge-pathnames "runs/builds.lisp" *load-truename*))
(require :library-copy (merge-pathnames "runs/library_copy.lisp" *load-truename*))
(require :releases (merge-pathnames "runs/releases.lisp" *load-truename*))
(require :library (merge-pathnames "changes/library.lisp" *load-truename*))
(require :trials (merge-pathnames "changes/trials.lisp" *load-truename*))
(require :kits (merge-pathnames "changes/kits.lisp" *load-truename*))
(require :judge (merge-pathnames "changes/judge.lisp" *load-truename*))
(require :kept (merge-pathnames "changes/kept.lisp" *load-truename*))
(require :report (merge-pathnames "changes/report.lisp" *load-truename*))

(defpackage :mutate
  (:use :cl :ves-base :targets :builds :library-copy :releases :library :trials :kits :judge :kept
        :report))

(in-package :mutate)

(defparameter *first-modules*
  '("counters" "nonces" "replay" "boot_manifest" "sealed_file" "random" "noise" "hmac" "hkdf"
    "oscore" "oscore_keys" "cbor" "sdls_header" "sdls_commands" "sdls_telemetry"
    "mav_link_signing" "cha_cha_20_poly_1305" "secrets")
  "The protocols come before the arithmetic, which vectors test best.")

(defun choose-sources (library names)
  "The named modules, or all."
  (let ((all (mapcar #'source-name (library-sources library))))
    (loop for name in (or names
                          (append *first-modules*
                                  (set-difference all *first-modules* :test #'string=)))
          collect (find-source library name))))

(defun take-turns (lists)
  "The first of each list, then the second of each."
  (loop while (some #'identity lists)
        append (loop for list in lists
                     when list
                       collect (first list))
        do (setf lists (mapcar #'rest lists))))

(defun choose-planted (library sources sample)
  "All changes, or so many of each module. The keys of a sample are the lowest ones."
  (let ((lists (loop for source in sources
                     collect (list-planted library source))))
    (if (zerop sample)
        (apply #'append lists)
        (take-turns (loop for planted in lists
                          for sorted = (sort planted #'string< :key #'planted-key)
                          collect (subseq sorted 0 (min sample (length sorted))))))))

(defun mark-tests (groups)
  "A name for the test files of groups, which is another one when a file changes."
  (apply #'make-digest
         (loop for group in (sort (copy-list groups) #'string<)
               for folder = (test-path "programs" group)
               collect (read-text (test-path "groups" (format nil "~A.lisp" group)))
               append (loop for path in (list-files folder :pattern "*.ves" :is-deep t)
                            collect (read-text (join-path folder path))))))

(defun list-open (library sources sample kept)
  "The changes that still have to be judged."
  (loop with marks = (loop for source in sources
                           collect (cons source (mark-tests (list-groups-of library source))))
        for planted in (choose-planted library sources sample)
        for mark = (cdr (assoc (planted-source planted) marks))
        when (is-open (gethash (planted-key planted) kept) mark)
          collect (cons planted mark)))

(defun list-reaching-groups (library planted-list)
  (loop with groups = '()
        for source in (remove-duplicates (mapcar #'planted-source planted-list))
        do (setf groups (union groups (list-groups-of library source) :test #'string=))
        finally (return (sort groups #'string<))))

(defun order-trials (library planted trials)
  "The trials of the groups that reach the module of a change, the nearest first."
  (loop for group in (list-groups-of library (planted-source planted))
        for trial = (find group trials :key #'trial-group :test #'string=)
        when trial
          collect trial))

(defun judge-all (library open kept target cores minutes)
  "Judges changes until the time is over. Each verdict is written down at once."
  (let ((trials (list-trials (list-reaching-groups library (mapcar #'car open))
                             target
                             (lambda (group)
                               (list-catching-names kept group))
                             cores))
        (shelf (open-kits cores target))
        (owned-types (loop for source in (library-sources library)
                           append (list-owned-types (source-text source)))))
    (run-jobs (lambda (marked)
                (destructuring-bind (planted . mark) marked
                  (keep-row (make-row (planted-key planted)
                                      (source-name (planted-source planted))
                                      mark
                                      (judge-change planted shelf
                                                    (order-trials library planted trials)
                                                    target owned-types)))))
              open
              :jobs cores
              :minutes minutes)))

(defun main (&key words minutes cores show sample target)
  (let* ((library (read-library (find-library) (choose-groups '())))
         (sources (choose-sources library words)))
    (unless show
      (let* ((kept (read-kept))
             (open (list-open library sources sample kept)))
        (when open
          (judge-all library open kept target cores minutes))))

    (report-changes library sources (read-kept))

    0))

(run-driver #'main
            :about "Plants one fault at a time in the library and says what stops it."
            :options `(("--minutes" :number 18 "after so many minutes no change is planted")
                       ("--cores" :whole 2 "how many are judged at a time")
                       ("--show" :flag nil "only prints what earlier runs have found")
                       ("--sample" :whole 0 "plants only so many in each module")
                       ("--target" ,*all-targets* "LinuxX86_64" "the processor"))
            :words "the names of modules, or none for all")
