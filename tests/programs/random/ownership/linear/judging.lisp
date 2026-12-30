;;;; Says of the forms of one program of handles whether the compiler and the runs treat them right.

(defpackage :linear-judging
  (:use :cl :ves-base :argument-runs)
  (:import-from :ves-base/seeded-random #:make-chance #:choose)
  (:import-from :random-judging #:make-verdict #:verdict-note)
  (:import-from :linear #:write-program #:print-program)
  (:import-from :linear-changes #:change-program)
  (:import-from :linear-model #:check-ledger)
  (:export #:judge-in-folder #:judge-forms #:describe-verdicts #:count-refusals
           #:form-name #:form-kind #:form-detail #:form-text))

(in-package :linear-judging)

(defparameter *most-words* 110)

(defparameter *changed-forms* 8)

(defparameter *arguments-tried* 7)

(defstruct form
  "One form of a program: valid, or changed with a number."
  name
  kind
  detail
  text)

(defun judge-handles (folder platform)
  "Each run has to end with 0 and to make, end and lend every handle the right way."
  (loop for number below *arguments-tried*
        for (output code) = (run-once folder platform (list number))
        for wrong = (check-ledger output)
        unless (and (string= wrong "") (eql code 0))
          return (values :wrong (format nil "n = ~d: ~a ends ~a" number wrong code))
        finally (return (values :right ""))))

(defun judge-form (name writer compiler folder platform)
  (let* ((text (print-program writer))
         (message (build-program compiler folder text)))
    (multiple-value-bind (kind detail)
        (if message
            (read-compiler-words message *most-words*)
            (judge-handles folder platform))
      (make-form :name name :kind kind :detail detail :text text))))

(defun write-changed-form (seed chooser)
  "The program of the seed with one to three changes."
  (let ((writer (write-program seed)))
    (loop repeat (choose chooser '(1 1 2 3))
          do (change-program writer chooser))

    writer))

(defun judge-forms (seed folder compiler platform)
  "The valid form of the program of a seed and then its changed forms, each judged. The folder has
to be prepared."
  (let ((valid (judge-form "valid" (write-program seed) compiler folder platform))
        (chooser (make-chance (+ seed 7))))
    (cons valid
          (loop for number below *changed-forms*
                collect (judge-form (format nil "changed ~d" number)
                                    (write-changed-form seed chooser)
                                    compiler
                                    folder
                                    platform)))))

(defun is-valid-form (form)
  (string= (form-name form) "valid"))

(defun is-failure (form)
  "A changed form may be refused, the valid one may not."
  (or (member (form-kind form) '(:wrong :broken))
      (and (is-valid-form form) (eq (form-kind form) :refused))))

(defun save-form (form folder platform)
  "Leaves a failing form as a project of its own, for --keep."
  (let ((kept (join-path folder (format nil "~a_~(~a~)"
                                        (replace-text (form-name form) " " "_")
                                        (form-kind form)))))
    (prepare-folder kept platform "Contracts")
    (write-text (join-path kept "src" "main.ves") (form-text form))))

(defun describe-failure (form)
  (format nil "~a ~(~a~): ~a" (form-name form) (form-kind form) (form-detail form)))

(defun note-changed-forms (forms)
  "A cons of how many changed forms were refused and how many there are."
  (let ((changed (remove-if #'is-valid-form forms)))
    (cons (count :refused changed :key #'form-kind)
          (length changed))))

(defun sum-up (seed forms)
  "One verdict on all forms."
  (let ((failures (remove-if-not #'is-failure forms))
        (note (note-changed-forms forms)))
    (if failures
        (make-verdict :seed seed
                      :kind (if (find :broken failures :key #'form-kind) :broken :wrong)
                      :detail (join-texts (mapcar #'describe-failure failures) "; ")
                      :note note)
        (make-verdict :seed seed :kind :right :note note))))

(defun judge-in-folder (seed folder compiler platform)
  "The verdict on one program and its changed forms, which are built in the folder."
  (prepare-folder folder platform "Contracts")

  (let ((forms (judge-forms seed folder compiler platform)))
    (dolist (form forms)
      (when (is-failure form)
        (save-form form folder platform)))

    (sum-up seed forms)))

(defun count-refusals (verdicts)
  "The changed forms of the verdicts that were refused, and all their changed forms."
  (loop for verdict in verdicts
        for note = (verdict-note verdict)
        when note
          sum (car note) into refused
          and sum (cdr note) into total
        finally (return (values refused total))))

(defun describe-verdicts (verdicts)
  (format nil "~d changed forms in them refused" (values (count-refusals verdicts))))
