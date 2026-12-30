;;;; What a group brings to the judging of changes: a sound program, questions and a time limit.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :groups (merge-pathnames "../groups.lisp" *load-truename*))
(require :builds (merge-pathnames "../runs/builds.lisp" *load-truename*))
(require :answers (merge-pathnames "../runs/answers.lisp" *load-truename*))

(defpackage :trials
  (:use :cl :questions :groups :builds :answers)
  (:import-from :ves-base #:read-bytes #:print-line #:outcome-code #:outcome-signal
                #:outcome-timed-out #:has-succeeded #:run-jobs)
  (:import-from :ves-base/patterns #:replace-matches)
  (:export #:trial #:trial-group #:trial-program #:trial-few #:trial-whole #:trial-seconds
           #:list-trials #:find-wrong-question))

(in-package :trials)

(defconstant +few+ 60 "How many questions stand for all, beside those that caught a change before.")

(defconstant +most-octets+ 4096 "Longer questions take part only when all do.")

(defstruct (trial (:constructor make-trial (group program few whole seconds)))
  "program holds bytes, few and whole hold questions, and seconds is how long a run may take."
  group program few whole seconds)

;;; Questions

(defun find-size (question)
  (reduce #'+ (question-fields question) :key #'length))

(defun name-kind (question)
  "The name without the words that hold a digit."
  (replace-matches "\\S*\\d\\S*" (question-name question) ""))

(defun list-kinds (questions)
  "The short questions as lists, one for each kind."
  (loop with kinds = (make-hash-table :test #'equal)
        for question in questions
        when (<= (find-size question) +most-octets+)
          do (push question (gethash (name-kind question) kinds))
        finally (return (loop for kind being the hash-values of kinds
                              collect (reverse kind)))))

(defun find-extremes (questions)
  "The smallest and the largest question."
  (let ((sorted (stable-sort (copy-list questions) #'< :key #'find-size)))
    (list (first sorted) (first (last sorted)))))

(defun choose-few (questions names)
  "The named questions, and the smallest and largest of each kind while there is room."
  (loop with chosen = (remove-if-not (lambda (question)
                                       (member (question-name question) names :test #'string=))
                                     questions)
        with most = (+ +few+ (length names))
        for question in (mapcan #'find-extremes (list-kinds questions))
        while (< (length chosen) most)
        do (pushnew question chosen)
        finally (return chosen)))

;;; Runs

(defun describe-bad-end (outcome)
  "nil for a run that ended well."
  (cond ((outcome-timed-out outcome) "no end")
        ((outcome-signal outcome) (format nil "signal ~D" (outcome-signal outcome)))
        ((not (has-succeeded outcome)) (format nil "exit ~D" (outcome-code outcome)))))

(defun check-batch (program target batch seconds)
  (multiple-value-bind (answers outcome) (ask-questions program target batch :seconds seconds)
    (if (outcome-timed-out outcome)
        (describe-bad-end outcome)
        (or (loop for question in batch
                  unless (is-right question (pop answers))
                    return (question-name question))
            (describe-bad-end outcome)))))

(defun find-wrong-question (program target questions seconds)
  "The name of the first question with a wrong answer, or how a run ended badly, or nil."
  (loop for batch in (list-batches questions)
        thereis (check-batch program target batch seconds)))

;;; Trials

(defconstant +most-seconds+ 120)

(defun measure-run (program target questions)
  "What was wrong, or nil, and the seconds that it took."
  (let* ((started (get-internal-real-time))
         (wrong (find-wrong-question program target questions +most-seconds+)))
    (values wrong
            (/ (- (get-internal-real-time) started) internal-time-units-per-second))))

(defun prepare-trial (group target names)
  "nil for a group that fails without a fault."
  (let* ((program (build-group group target :use "changes_sound"))
         (questions (funcall (group-list-questions (find-group group)))))
    (multiple-value-bind (wrong seconds) (measure-run program target questions)
      (if wrong
          (print-line "~A fails without a fault and is left out: ~A" group wrong)
          (make-trial group (read-bytes program) (choose-few questions names) questions
                      (ceiling (+ 2 (* 5 seconds))))))))

(defun list-trials (groups target list-names jobs)
  "list-names gives the questions of a group that caught a change before."
  (mapc #'find-group groups)

  (remove nil (run-jobs (lambda (group)
                          (prepare-trial group target (funcall list-names group)))
                        groups
                        :jobs jobs)))

(provide :trials)
