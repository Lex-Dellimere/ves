;;;; Cuts a program of reactors that fails down to a small one that fails in the same way.

(defpackage :reactors-reducing
  (:use :cl :ves-base :random-platforms :reactors-parts :reactors-lines)
  (:import-from :ves-base/seeded-random #:make-chance)
  (:import-from :routines #:program-untried)
  (:import-from :random-judging
                #:judge-program #:make-verdict #:verdict-kind #:verdict-detail)
  (:import-from :random-projects #:write-project)
  (:import-from :reactors #:write-network #:make-habits #:make-network-program)
  (:import-from :reactors-model #:run-network)
  (:import-from :reactors-print #:print-network)
  (:export #:cut-down))

(in-package :reactors-reducing)

(defstruct trial
  network
  compiler
  platform)

(defun make-trial-program (trial)
  (let ((network (trial-network trial)))
    (make-network-program network (run-network network) :most-faults 2)))

(defun judge-trial (trial)
  (let ((program (make-trial-program trial)))
    (if (program-untried program)
        (make-verdict :kind :skipped :detail (second (program-untried program)))
        (with-work-folder (folder)
          (judge-program (trial-compiler trial) folder program (trial-platform trial))))))

(defun find-failure (verdict)
  "How a program fails, which a smaller one has to keep, or NIL."
  (let ((detail (verdict-detail verdict)))
    (case (verdict-kind verdict)
      (:refused (list :refused detail))
      (:wrong (list :different))
      (:broken (if (starts-with "the compiler:" detail)
                   (list :broken)
                   (list :different))))))

(defun is-still-failing (trial failure)
  (equal (find-failure (judge-trial trial)) failure))

(defun try-without-reaction (trial failure reactor reaction)
  "True when the reaction could go."
  (let ((before (reactor-reactions reactor)))
    (setf (reactor-reactions reactor) (remove reaction before))

    (or (is-still-failing trial failure)
        (progn
          (setf (reactor-reactions reactor) before)

          nil))))

(defun try-without-line (trial failure statement)
  (setf (statement-is-dropped statement) t)

  (or (is-still-failing trial failure)
      (progn
        (setf (statement-is-dropped statement) nil)

        nil)))

(defun cut-lines (trial failure statements)
  "Drops each line of the list, the last one first. True when one went."
  (let ((changed nil))
    (dolist (statement (reverse statements) changed)
      (unless (statement-is-dropped statement)
        (when (try-without-line trial failure statement)
          (setf changed t))))))

(defun cut-reaction (trial failure reaction)
  "Cuts the lines of a reaction and then those inside them."
  (let ((changed (cut-lines trial failure (reaction-lines reaction))))
    (dolist (statement (reaction-lines reaction) changed)
      (unless (statement-is-dropped statement)
        (dolist (block-lines (statement-blocks statement))
          (when (cut-lines trial failure block-lines)
            (setf changed t)))))))

(defun cut-reactor (trial failure reactor)
  (let ((changed nil))
    (dolist (reaction (reverse (reactor-reactions reactor)))
      (when (try-without-reaction trial failure reactor reaction)
        (setf changed t)))

    (dolist (reaction (reactor-reactions reactor) changed)
      (when (cut-reaction trial failure reaction)
        (setf changed t)))))

(defun list-parts (network)
  "The reactors in the order of their names, without the log."
  (sort (remove (network-log network) (network-order network))
        #'string<
        :key #'reactor-name))

(defun cut-once (trial failure)
  "One round over all reactors. True when something went."
  (let ((changed nil))
    (dolist (reactor (list-parts (trial-network trial)) changed)
      (when (cut-reactor trial failure reactor)
        (setf changed t)))))

(defun print-verdict (verdict)
  (format t "~a ~a~%"
          (case (verdict-kind verdict)
            (:right "same")
            (:wrong "different")
            (t (string-downcase (verdict-kind verdict))))
          (or (verdict-detail verdict) "")))

(defun keep-small (trial keep seed)
  (let ((kept (join-path keep (format nil "small_~d" seed))))
    (when (is-folder kept)
      (delete-folder kept))

    (make-folder kept)
    (write-project kept (make-trial-program trial) (trial-platform trial))))

(defun cut-down (seed &key compiler platform keep)
  "Gives the exit code: 1 when the program of the seed does not fail."
  (let* ((network (write-network (make-chance seed) (make-habits)))
         (trial (make-trial :network network :compiler compiler :platform platform))
         (verdict (judge-trial trial))
         (failure (find-failure verdict)))
    (print-verdict verdict)

    (if (not failure)
        1
        (progn
          (loop while (cut-once trial failure))

          (format t "~a~%" (print-network network))
          (print-verdict (judge-trial trial))

          (when keep
            (keep-small trial keep seed))

          0))))
