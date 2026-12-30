;;;; Cuts a program of changes that fails down to a small one that fails in the same way.

(defpackage :changes-reducing
  (:use :cl :ves-base :changes-declarations :changes-statements :changes-writer :changes-texts)
  (:import-from :changes-judging #:judge-draft)
  (:import-from :random-judging #:verdict-kind #:verdict-detail)
  (:import-from :random-projects #:write-project)
  (:import-from :changes #:write-run-programs)
  (:export #:cut-down))

(in-package :changes-reducing)

(defstruct trial
  "A program as it is cut and how it failed at first."
  draft
  folder
  compiler
  platform
  first-kind
  first-detail)

(defun judge-trial (trial)
  (judge-draft (trial-draft trial)
               (trial-folder trial)
               (trial-compiler trial)
               (trial-platform trial)))

(defun is-still-failing (trial)
  "A refused program has to be refused with the same code."
  (let ((verdict (judge-trial trial)))
    (and (eq (verdict-kind verdict) (trial-first-kind trial))
         (or (not (eq (verdict-kind verdict) :refused))
             (equal (verdict-detail verdict) (trial-first-detail trial))))))

(defun list-inner-shelves (shelf)
  "The shelf and those of the statements inside its statements."
  (cons shelf
        (loop for statement in (shelf-items shelf)
              append (loop for part in (statement-parts statement)
                           when (nested-p part)
                             append (list-inner-shelves (nested-shelf part))))))

(defun list-shelves (draft)
  "The list of the functions first, then every list of statements."
  (let ((functions (draft-functions draft)))
    (cons functions
          (loop for (nil . shelf) in (shelf-items functions)
                append (list-inner-shelves shelf)))))

(defun try-without (trial shelf index)
  "Takes out one item and puts it back unless the program fails as before. True if it went."
  (let ((before (shelf-items shelf)))
    (setf (shelf-items shelf) (append (subseq before 0 index) (nthcdr (1+ index) before)))

    (or (is-still-failing trial)
        (progn
          (setf (shelf-items shelf) before)

          nil))))

(defun cut-shelf (trial shelf)
  "Tries each item of the list, the last one first. True when one went."
  (let ((is-changed nil))
    (loop for index from (1- (length (shelf-items shelf))) downto 0
          when (try-without trial shelf index)
            do (setf is-changed t))

    is-changed))

(defun cut-once (trial)
  "One round over all lists. True when something went."
  (let ((is-changed nil))
    (dolist (shelf (list-shelves (trial-draft trial)) is-changed)
      (when (cut-shelf trial shelf)
        (setf is-changed t)))))

(defun print-verdict (verdict)
  (format t "~a ~a~%"
          (case (verdict-kind verdict)
            (:right "same")
            (:wrong "different")
            (t (string-downcase (verdict-kind verdict))))
          (or (verdict-detail verdict) "")))

(defun print-functions-left (draft)
  "The part of the program that the seed made: what stands before the printing."
  (let* ((text (print-draft draft))
         (start (length *declarations*)))
    (format t "~a~%" (subseq text start (search "show_window(change" text :start2 start)))))

(defun keep-small (trial keep seed)
  (let ((kept (join-path keep (format nil "small_~d" seed))))
    (when (is-folder kept)
      (delete-folder kept))

    (make-folder kept)
    (write-project kept
                   (first (write-run-programs (trial-draft trial)))
                   (trial-platform trial))))

(defun cut-trial (trial verdict)
  "Cuts until nothing more goes, and prints what is left."
  (setf (trial-first-kind trial) (verdict-kind verdict))
  (setf (trial-first-detail trial) (verdict-detail verdict))

  (loop while (cut-once trial))

  (print-functions-left (trial-draft trial))
  (print-verdict (judge-trial trial)))

(defun cut-down (seed &key compiler platform keep)
  "Gives the exit code: 1 when the program of the seed does not fail."
  (with-work-folder (folder)
    (let* ((trial (make-trial :draft (make-seed-draft seed)
                              :folder folder
                              :compiler compiler
                              :platform platform))
           (verdict (judge-trial trial)))
      (print-verdict verdict)

      (if (member (verdict-kind verdict) '(:wrong :broken :refused))
          (progn
            (cut-trial trial verdict)

            (when keep
              (keep-small trial keep seed))

            0)
          1))))
