;;;; Random programs with interrupts at several levels, judged by a model of the core. BOARD names
;;;; the board, FeatherF405 by default.

(defpackage :levels
  (:use :cl :ves-base :boards :levels-text :levels-model :levels-judging)
  (:import-from :routines #:make-program)
  (:export #:write-program #:judge-in-folder #:summarize #:print-stats))

(in-package :levels)

(defparameter *most-refusals-named* 8)

(defun write-program (seed &key plain &allow-other-keys)
  "The wanted lines are those of the model, none when the program runs too long."
  (let* ((board (find-own-board))
         (plan (draw-board-plan seed board plain))
         (text (print-plan plan (board-lines board))))
    (make-program :text text
                  :wanted (values (run-core (make-core plan (board-lines board))))
                  :proof "Flow"
                  :most-faults *most-faults*)))

(defun judge-in-folder (compiler folder seed &key plain full &allow-other-keys)
  (let ((board (find-own-board)))
    (judge-plan compiler folder board (draw-board-plan seed board plain) :full full)))

(defun mask-numbers (text)
  "The text with the letter N in place of each number."
  (with-output-to-string (masked)
    (loop with is-inside = nil
          for letter across text
          do (cond ((not (digit-char-p letter))
                    (write-char letter masked)
                    (setf is-inside nil))
                   ((not is-inside)
                    (write-char #\N masked)
                    (setf is-inside t))))))

(defun count-texts (texts)
  "A cons of each text and how often it came, the most frequent first."
  (let ((counts (make-hash-table :test #'equal))
        (seen '()))
    (dolist (text texts)
      (when (= (incf (gethash text counts 0)) 1)
        (push text seen)))

    (stable-sort (loop for text in (reverse seen)
                       collect (cons text (gethash text counts)))
                 #'>
                 :key #'cdr)))

(defun list-notes-of (notes kind)
  (loop for (note-kind . note) in notes
        when (eq note-kind kind)
          collect note))

(defun summarize (notes)
  "The notes are conses of a verdict's kind and its note: a clock, or what a refusal says."
  (let ((refusals (count-texts (mapcar (lambda (words) (cut-text (mask-numbers words) 90))
                                       (list-notes-of notes :refused)))))
    (append (loop for (words . count) in refusals
                  repeat *most-refusals-named*
                  collect (format nil "refused ~d: ~a" count words))
            (list (format nil "clocks: ~{~a~^, ~}"
                          (loop for (clock . count) in (count-texts (list-notes-of notes :right))
                                collect (format nil "~d ~a" count clock)))))))

(defun measure-seed (seed board plain)
  "What a program reaches, and whether it ends in time."
  (let ((core (make-core (draw-board-plan seed board plain) (board-lines board))))
    (multiple-value-bind (lines code) (run-core core)
      (declare (ignore lines))

      (list (core-deepest core) (count-all-faults core) (core-asked core)
            (core-printed-count core) (core-full core) (and code t)))))

(defun print-stats (seeds &key plain)
  "Says what the programs of the seeds reach in the model."
  (let ((rows (mapcar (lambda (seed) (measure-seed seed (find-own-board) plain)) seeds)))
    (loop for name in '("levels at once" "faults" "lines asked for" "lines printed"
                        "full rings met")
          for index from 0
          for counts = (sort (mapcar (lambda (row) (nth index row)) rows) #'<)
          do (print-line "~a median ~d most ~d"
                         name (nth (floor (length counts) 2) counts) (car (last counts))))

    (print-line "programs that meet a full ring ~d" (count-if #'plusp rows :key #'fifth))
    (print-line "too long ~d of ~d" (count nil rows :key #'sixth) (length rows))))
