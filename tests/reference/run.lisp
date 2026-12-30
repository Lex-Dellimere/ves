;;;; Checks every case of the files beside it: run.lisp [part of a file name] [part of a case name].

;; A case starts with a line "=== NAME: WANT" and holds src/main.ves. "--- PATH" adds a file.
;; WANT is one of: builds, stops CODE LINE, warns CODE LINE, prints TEXT, logs TEXT,
;; faults CODE LINE, reports TEXT, omits TEXT, says TEXT, values JSON.
;; logs reads standard error, where Log writes on Linux. On a board TEXT is the log.
;; In the lines of says, reports and omits one space stands for many.
;; "at LEVEL" sets the proof level, else Errors, and "for TARGET" the target or board.
;; VES is the compiler, JOBS the cases at a time, and -v prints every case with its messages.

(load (merge-pathnames "../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/json")

(defpackage :run-reference
  (:use :cl :ves-base :ves-base/patterns :ves-tests))

(in-package :run-reference)

(defparameter *cases* (this-folder))
(defparameter *root* (environment-text "ROOT" (project-path "")))
(defparameter *compiler* (real-path (environment-text "VES" (join-path *root* "build/ves"))))

(ves-loader:load-parts "projects" "judges")

(defstruct result
  kase
  wrong
  printed)

(defun has-wide-lanes ()
  (contains "avx512f" (read-text "/proc/cpuinfo")))

(defun runs-here (kase)
  "A processor without AVX-512 can't run a program that is built for lanes of 512 bits."
  (let ((build (find-source kase "build.ves")))
    (not (and build (contains "lanes = 512" (join-source build))))))

(defun list-case-files (part)
  (loop for name in (list-files *cases* :pattern "*.cases")
        when (or (null part) (contains part name))
          collect (list (join-path *cases* name) name)))

(defun list-cases (file-part case-part)
  (let ((cases (loop for (path name) in (list-case-files file-part)
                     append (read-cases path name))))
    (remove-if-not (lambda (kase)
                     (or (null case-part) (contains case-part (kase-name kase))))
                   cases)))

(defun leave-out-wide (cases)
  (if (has-wide-lanes)
      cases
      (progn
        (dolist (kase cases)
          (unless (runs-here kase)
            (print-line "left out, since this processor has no AVX-512: ~A" (kase-name kase))))

        (remove-if-not #'runs-here cases))))

(defun print-twice-named (cases)
  (let ((counts (make-hash-table :test 'equal))
        (twice nil))
    (dolist (kase cases)
      (when (= 2 (incf (gethash (kase-name kase) counts 0)))
        (push (kase-name kase) twice)))

    (dolist (name (sort twice #'string<))
      (print-line "two cases have the name ~A" name))))

(defun check-values (kase folder)
  (make-result :kase kase
               :wrong (judge-values folder (subseq (kase-want kase) 7))
               :printed ""))

(defun check-build (kase folder)
  (let ((outcome (run-program (list *compiler* folder) :seconds *seconds*)))
    (if (outcome-timed-out outcome)
        (make-result :kase kase
                     :wrong (format nil "the compiler took over ~D s" *seconds*)
                     :printed "")
        (let* ((printed (concatenate 'string
                                     (outcome-output outcome)
                                     (outcome-errors outcome)))
               (build (make-build :outcome outcome
                                  :printed printed
                                  :messages (find-placed-messages printed)))
               (want (kase-want kase))
               (space (position #\Space want)))
          (make-result :kase kase
                       :wrong (judge-build (subseq want 0 space)
                                           (if space (subseq want (1+ space)) "")
                                           kase
                                           folder
                                           build)
                       :printed printed)))))

(defun check-case (kase work)
  (let ((folder (join-path work (replace-text (kase-place kase) ":" "_"))))
    (write-project kase folder)

    (if (starts-with "values " (kase-want kase))
        (check-values kase folder)
        (check-build kase folder))))

(defun report-stopped (kase fault)
  (make-result :kase kase
               :wrong (format nil "stopped: ~A" (describe-fault fault))
               :printed ""))

(defun print-result (result is-verbose)
  (let ((kase (result-kase result))
        (wrong (result-wrong result)))
    (when (or wrong is-verbose)
      (print-line "~A ~A ~A wants ~A: ~A"
                  (if wrong "FAIL" "ok")
                  (kase-place kase)
                  (kase-name kase)
                  (kase-want kase)
                  (or wrong "")))

    (when is-verbose
      (print-line (result-printed result)))))

(defun report-results (results is-verbose)
  (let ((good (count nil results :key #'result-wrong)))
    (dolist (result results)
      (print-result result is-verbose))

    (print-line "~D of ~D cases hold" good (length results))

    (if (and results (= good (length results))) 0 1)))

(defun main (&key words)
  (let* ((is-verbose (and (member "-v" words :test #'string=) t))
         (parts (remove-if (lambda (word) (starts-with "-" word)) words)))
    (with-work-folder (work :parent (environment-text "WORK_IN" (join-path *root* "build")))
      (let ((cases (leave-out-wide (list-cases (first parts) (second parts)))))
        (print-twice-named cases)

        (report-results (run-jobs (lambda (kase) (check-case kase work))
                                  cases
                                  :on-fault #'report-stopped)
                        is-verbose)))))

(run-driver #'main
            :about "Checks every case of the files beside it."
            :words "[part of a file name] [part of a case name] [-v]")
