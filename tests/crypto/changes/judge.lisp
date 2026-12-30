;;;; Says what stops a planted change: the compiler, a proof, a vector or the check for erasing.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :unproven (merge-pathnames "../runs/unproven.lisp" *load-truename*))
(require :releases (merge-pathnames "../runs/releases.lisp" *load-truename*))
(require :finder (merge-pathnames "finder.lisp" *load-truename*))
(require :library (merge-pathnames "library.lisp" *load-truename*))
(require :trials (merge-pathnames "trials.lisp" *load-truename*))
(require :kits (merge-pathnames "kits.lisp" *load-truename*))

(defpackage :judge
  (:use :cl :unproven :releases :finder :library :trials :kits)
  (:import-from :ves-base #:read-bytes)
  (:import-from :ves-base/patterns #:find-match)
  (:export #:verdict #:make-verdict #:verdict-result #:verdict-code #:verdict-group #:verdict-case
           #:verdict-size #:verdict-reached #:has-survived #:judge-change))

(in-package :judge)

(defstruct verdict
  "result is refused, unproven, caught, not erased, same program, left or no group. code is that of
the compiler, and case names the question of the group that got a wrong answer, or the secret that
stays. reached lists the groups whose programs the change alters."
  result code group case size reached)

(defun has-survived (verdict)
  (member (verdict-result verdict) '("left" "same program") :test #'string=))

(defun find-refusal-code (messages)
  (or (second (find-match "error\\[(V\\d+)\\]" messages))
      "crash"))

(defun ask-trial (trial program target)
  "The few questions that stand for all go first."
  (loop for (size questions) in (list (list "few" (trial-few trial))
                                      (list "whole" (trial-whole trial)))
        for wrong = (find-wrong-question program target questions (trial-seconds trial))
        when wrong
          return (make-verdict :result "caught" :group (trial-group trial) :case wrong :size size)
        finally (return (make-verdict :result "left"))))

(defun try-group (kit trial target)
  (multiple-value-bind (program messages) (build-in-kit kit (trial-group trial))
    (cond ((null program)
           (make-verdict :result "refused" :code (find-refusal-code messages)))
          ((equalp (read-bytes program) (trial-program trial))
           (make-verdict :result "same program"))
          (t
           (ask-trial trial program target)))))

(defun add-reached (verdict groups)
  "The groups come in the reverse order."
  (setf (verdict-reached verdict) (reverse groups))

  verdict)

(defun try-groups (kit trials target)
  "The verdict of the first group that stops the change, or else one for all of them."
  (loop with reached = '()
        for trial in trials
        for verdict = (try-group kit trial target)
        for result = (verdict-result verdict)
        when (string= result "refused")
          return verdict
        when (string/= result "same program")
          do (push (trial-group trial) reached)
        when (string= result "caught")
          return (add-reached verdict reached)
        finally (return (add-reached (make-verdict :result (if reached "left" "same program"))
                                     reached))))

(defun check-proof (kit trials verdict)
  "A missing proof counts more than a wrong answer, since no test had to find it."
  (let ((code (find-unproven-code
               (nth-value 1 (build-in-kit kit (trial-group (first trials)) :proof "Errors")))))
    (when code
      (setf (verdict-result verdict) "unproven")
      (setf (verdict-code verdict) code))

    verdict))

(defun check-releases (planted owned-types verdict)
  (let* ((text (apply-change (source-text (planted-source planted)) (planted-change planted)))
         (complaint (first (list-complaints (list-owned-types text) owned-types))))
    (when complaint
      (setf (verdict-result verdict) "not erased")
      (setf (verdict-case verdict) complaint))

    verdict))

(defun judge-change (planted shelf trials target owned-types)
  "trials are those of the groups that reach the module, the nearest first."
  (if (null trials)
      (make-verdict :result "no group")
      (with-planted-kit (kit shelf planted)
        (let ((verdict (try-groups kit trials target)))
          (unless (string= (verdict-result verdict) "refused")
            (check-proof kit trials verdict))

          (when (has-survived verdict)
            (check-releases planted owned-types verdict))

          verdict))))

(provide :judge)
