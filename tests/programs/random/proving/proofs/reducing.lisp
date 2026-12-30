;;;; Cuts a program with a false proof down to a small one, by taking out what it does not need.

(defpackage :proofs-reducing
  (:use :cl :ves-base :expressions-nodes :proofs)
  (:import-from :expressions-types #:*address-bits*)
  (:import-from :expressions-model #:missing-name)
  (:import-from :expressions-judging #:find-address-bits)
  (:import-from :argument-runs #:prepare-folder #:build-program)
  (:import-from :proofs-texts #:*helpers*)
  (:import-from :proofs-judging #:judge-program #:find-level)
  (:export #:cut-down))

(in-package :proofs-reducing)

;; What a cut is judged with.
(defstruct trial
  program
  folder
  compiler
  platform
  seed)

(defun judge-trial (trial)
  (judge-program (trial-program trial)
                 (trial-folder trial)
                 (trial-compiler trial)
                 (trial-platform trial)
                 (trial-seed trial)))

(defun builds-cut (trial)
  (not (build-program (trial-compiler trial)
                      (trial-folder trial)
                      (write-marked-text (trial-program trial)))))

(defun is-still-false (trial first-kind)
  (handler-case (eq (judge-trial trial) first-kind)
    (missing-name () nil)
    (storage-condition () nil)))

(defun list-cut-places (program)
  "The parts at the top, and behind them every line."
  (let* ((draft (proof-program-draft program))
         (second-reactor (draft-second-reactor draft))
         (tops (append (draft-body draft)
                       (coerce (draft-items draft) 'list)
                       (when second-reactor
                         (second-reactor-lines second-reactor)))))
    (append tops
            (remove-if-not (lambda (node)
                             (eq (node-role node) :line))
                           (list-every-node draft)))))

(defun cut-pass (trial first-kind)
  "Drops each part without which the program is wrong in the same way. True if one went."
  (let ((changed nil))
    (dolist (node (list-cut-places (trial-program trial)) changed)
      (unless (node-is-dropped node)
        (setf (node-is-dropped node) t)

        (if (and (builds-cut trial) (is-still-false trial first-kind))
            (setf changed t)
            (setf (node-is-dropped node) nil))))))

(defun print-verdict (kind detail)
  (format t "~a ~a~%"
          (case kind
            (:right "same")
            (:wrong "different")
            (t (string-downcase kind)))
          detail))

(defun cut-trial (trial first-kind)
  (loop while (cut-pass trial first-kind))

  (let ((text (write-marked-text (trial-program trial))))
    (build-program (trial-compiler trial) (trial-folder trial) text)
    (format t "~a~%" (subseq text (length *helpers*))))

  (multiple-value-bind (kind detail) (judge-trial trial)
    (print-verdict kind detail)))

(defun cut-down (seed &key compiler platform keep)
  "Prints the small program of a seed that is false or prints something else. Gives 0."
  (declare (ignore keep))

  (let ((*address-bits* (find-address-bits platform)))
    (with-work-folder (folder)
      (prepare-folder folder platform (find-level))
      (format t "=== ~d~%" seed)

      (let ((trial (make-trial :program (write-program seed)
                               :folder folder
                               :compiler compiler
                               :platform platform
                               :seed seed)))
        (multiple-value-bind (kind detail) (judge-trial trial)
          (print-verdict kind detail)

          (when (member kind '(:false :wrong))
            (cut-trial trial kind))))))

  0)
