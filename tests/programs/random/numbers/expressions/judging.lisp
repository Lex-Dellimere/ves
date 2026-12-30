;;;; Says of one program of expressions whether each run prints and ends as the model says.

(defpackage :expressions-judging
  (:use :cl :ves-base)
  (:import-from :random-platforms #:platform-name)
  (:import-from :random-judging #:make-verdict #:verdict-kind #:verdict-detail)
  (:import-from :argument-runs #:prepare-folder #:build-program #:run-once #:describe-runs)
  (:import-from :expressions #:make-seed-draft #:work-out-runs)
  (:import-from :expressions-types #:*address-bits*)
  (:import-from :expressions-text #:print-draft)
  (:import-from :expressions-model #:model-run-arguments #:model-run-output #:model-run-code
                #:model-run-faults)
  (:export #:judge-in-folder #:judge-draft #:find-address-bits))

(in-package :expressions-judging)

(defparameter *known-codes* '("V0412" "V0413" "V0502" "V0503" "V0504" "V0508")
  "A program that faults on the arguments may be refused with one of these.")

(defun find-address-bits (platform)
  (if (search "64" (platform-name platform)) 64 32))

(defun is-known-refusal (code words runs)
  "Whether the compiler may refuse the program: its proofs see that a run has to fault."
  (or (and (member code *known-codes* :test #'string=)
           (some (lambda (run) (plusp (model-run-faults run))) runs))
      (and (string= code "V0412") (contains " breaks ?" words))
      (contains "time of this division" words)))

(defun judge-message (message runs)
  (let ((found (find "error" (read-messages message) :key #'message-kind :test #'string=)))
    (if found
        (let ((code (message-code found))
              (words (message-words found)))
          (values (if (is-known-refusal code words runs) :known :refused)
                  (format nil "~a ~a" code words)))
        (values :broken (subseq message (max 0 (- (length message) 200)))))))

(defun judge-runs (folder platform runs)
  (dolist (run runs (values :right ""))
    (let ((wanted (list (model-run-output run) (model-run-code run) (model-run-faults run)))
          (got (run-once folder platform (model-run-arguments run))))
      (unless (equal wanted got)
        (return (values :wrong (describe-runs (model-run-arguments run) wanted got)))))))

(defun judge-draft (draft folder compiler platform)
  "The kind of the verdict, its detail and the names that the text read on lines of their own."
  (multiple-value-bind (runs skipped) (work-out-runs draft)
    (if skipped
        (values :skipped skipped nil)
        (multiple-value-bind (text unread) (print-draft draft)
          (let ((message (build-program compiler folder text)))
            (multiple-value-bind (kind detail)
                (if message
                    (judge-message message runs)
                    (judge-runs folder platform runs))
              (values kind detail unread)))))))

(defun judge-new-program (seed folder compiler platform)
  (handler-case
      (multiple-value-bind (kind detail)
          (judge-draft (make-seed-draft seed) folder compiler platform)
        (make-verdict :seed seed :kind kind :detail detail))
    (storage-condition ()
      (make-verdict :seed seed :kind :skipped :detail "recursion"))))

(defun judge-in-folder (seed folder compiler platform)
  "The verdict on one program, which is built in the folder."
  (let ((*address-bits* (find-address-bits platform)))
    (prepare-folder folder platform)

    (judge-new-program seed folder compiler platform)))
