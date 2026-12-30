;;;; The cases of a run: each instruction once, with its line and whether only a chip may run it.

(in-package :assembly-instructions)

(defstruct test-case
  text
  is-for-chip
  line)

(defun list-line-texts (kind setup table line chance)
  "The instructions of the line, plain and in an IT block, or :unknown."
  (let ((texts (list-texts kind setup table line chance)))
    (if (and (not (eq texts :unknown)) (find-names table "cond") (starts-with "thumb" kind))
        (let ((in-choice (list-texts kind setup table line chance :in-choice t)))
          (if (eq in-choice :unknown)
              texts
              (append texts in-choice)))
        texts)))

(defun is-skipped (setup text)
  (and (setup-skip setup)
       (find-match (format nil "\\A(?:~A)" (setup-skip setup)) text)))

(defun list-cases (kind setup table only)
  "The cases, and the lines that have an operand of no known class."
  (let ((chance (make-chance (parse-integer (environment-text "SEED" "5"))))
        (seen (make-hash-table :test 'equal))
        (cases nil)
        (without nil))
    (dolist (line (table-lines table))
      (when (contains only line)
        (let ((texts (list-line-texts kind setup table line chance)))
          (if (eq texts :unknown)
              (push line without)
              (dolist (text texts)
                (unless (or (gethash text seen) (is-skipped setup text))
                  (setf (gethash text seen) t)
                  (push (make-test-case :text text :is-for-chip (starts-with "!" line) :line line)
                        cases)))))))

    (values (reverse cases) (reverse without))))
