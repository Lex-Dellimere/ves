;;;; Random programs full of claims: what the compiler proves has to hold for every argument.

(defpackage :proofs
  (:use :cl :expressions-nodes)
  (:import-from :ves-base/texts #:join-texts)
  (:import-from :expressions-writer #:make-program-writer #:writer-prover #:writer-declared
                #:declared-ruled #:declared-records #:write-draft)
  (:import-from :expressions-text #:print-draft #:print-marked-draft)
  (:import-from :proofs-claims #:make-hunt #:hunt-narrow #:hunt-record #:hunt-helpers
                #:hunt-late-helpers #:make-proof-hooks)
  (:import-from :proofs-texts #:*helpers*)
  (:export #:write-program #:proof-program-writer #:proof-program-hunt #:proof-program-draft
           #:proof-program-unread #:proof-program-simplified #:write-full-text
           #:write-marked-text))

(in-package :proofs)

(defstruct proof-program
  writer
  hunt
  draft
  ;; The names that the last full text read on lines of their own.
  unread
  ;; The functions whose last value was made plain, since it was refused.
  (simplified '()))

(defun add-table-of-four (draft)
  "The list of the fixed text, which the model holds before all other values."
  (let ((tables (make-growing)))
    (add-item (cons "table_of_four"
                    (make-node (list "table_of_four")
                               'expressions-model:work-constant
                               (list (vector 11 22 33 44))))
              tables)
    (loop for entry across (draft-tables draft)
          do (add-item entry tables))

    (setf (draft-tables draft) tables)))

(defun write-program (seed &optional (size expressions:*size*))
  (let* ((writer (make-program-writer seed size))
         (hunt (make-hunt writer)))
    (setf (writer-prover writer) (make-proof-hooks hunt))
    (dolist (kind (hunt-narrow hunt))
      (add-item kind (declared-ruled (writer-declared writer))))

    (add-item (hunt-record hunt) (declared-records (writer-declared writer)))

    (let ((draft (write-draft writer)))
      (add-table-of-four draft)

      (make-proof-program :writer writer :hunt hunt :draft draft))))

(defun join-helpers (entries)
  (join-texts (mapcar #'cdr entries)))

(defun write-around (program text)
  "The program with the fixed text and the helpers around it."
  (let ((hunt (proof-program-hunt program)))
    (concatenate 'string
                 *helpers*
                 (join-helpers (hunt-helpers hunt))
                 text
                 (join-helpers (hunt-late-helpers hunt)))))

(defun write-full-text (program)
  (multiple-value-bind (text unread) (print-draft (proof-program-draft program))
    (setf (proof-program-unread program) unread)

    (write-around program text)))

(defun is-blank (letter)
  (member letter '(#\Space #\Newline #\Tab #\Return)))

(defun read-marks (marked nodes)
  "The text without its marks, and for each line the innermost node that holds it."
  (let ((holders (make-hash-table))
        (open-nodes '())
        (line 1)
        (place 0)
        (text (make-string-output-stream)))
    (loop while (< place (length marked))
          do (let ((letter (char marked place)))
               (cond
                 ((char= letter (code-char 1))
                  (let ((end (position (code-char 2) marked :start place)))
                    (push (aref nodes (parse-integer marked :start (1+ place) :end end))
                          open-nodes)
                    (setf place end)))
                 ((char= letter (code-char 3)) (pop open-nodes))
                 (t (cond
                      ((char= letter #\Newline) (incf line))
                      ((and open-nodes (not (is-blank letter)))
                       (setf (gethash line holders) (first open-nodes))))
                    (write-char letter text)))

               (incf place)))

    (values (get-output-stream-string text) holders)))

(defun write-marked-text (program)
  "The full text, and for each line the innermost statement or item that holds it."
  (write-full-text program)

  (multiple-value-bind (marked nodes)
      (print-marked-draft (proof-program-draft program) (proof-program-unread program))
    (read-marks (write-around program marked) nodes)))
