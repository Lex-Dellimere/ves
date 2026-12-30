;;;; Changes of statements and rows: left out, cut to fewer bits, or answered by a neighbour.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :tokens (merge-pathnames "tokens.lisp" *load-truename*))
(require :modules (merge-pathnames "modules.lisp" *load-truename*))
(require :finder (merge-pathnames "finder.lisp" *load-truename*))
(require :token-changes (merge-pathnames "token_changes.lisp" *load-truename*))

(defpackage :block-changes
  (:use :cl :tokens :modules :finder)
  (:import-from :ves-base #:contains #:split-words #:cut-ending)
  (:import-from :ves-base/patterns #:find-match #:find-matches #:replace-matches)
  (:import-from :token-changes #:find-swap)
  (:export #:change-function))

(in-package :block-changes)

(defstruct (row (:constructor make-row (first before start last)))
  "The pattern of a row reaches from first to before, and its answer from start to last."
  first before start last)

(defun is-one-of (word words)
  (member word words :test #'string=))

(defun find-on-level (module first last wanted)
  "The first place outside all brackets that holds a word, or nil."
  (find-if (lambda (at) (string= (read-word module at) wanted)) (list-level module first last)))

;;; Statements

(defun find-opening (module place)
  "The brace that opens the rows of a when or the body of a for."
  (let* ((opening (loop for at = (1+ place) then (pass-part module at)
                        when (string= (read-word module at) "{")
                          return at))
         (after (1+ (find-partner module opening))))
    (if (string= (read-word module after) "{")
        after
        opening)))

(defun has-no-result (module place)
  "Whether a for only does work."
  (let ((head (read-words module place (find-opening module place))))
    (not (or (contains ", reduce" head) (contains ", collect" head)))))

(defun cut-high-bits (finder first equals last)
  "Keeps fewer bits of a number that a statement sets, if it has a wide type or grows."
  (let* ((module (finder-module finder))
         (value (read-words module (1+ equals) last))
         (name (string-right-trim '(#\Space #\Newline) (read-words module first (1- equals)))))
    (when (and (not (find #\Newline value))
               (not (is-number value))
               (or (find-match ": (u32|u64|usize)$" name)
                   (find-match "\\+[%|]? (1|length\\(\\w+\\))$" value)))
      (dolist (kept '("0xF" "0xFF" "0xFFFF"))
        (add-change finder "high bits" (1+ equals) last (format nil "(~A) & ~A" value kept))))))

(defun makes-name (finder first equals)
  "Whether a statement gives a value to a name that is not there yet."
  (let* ((module (finder-module finder))
         (word (read-word module first)))
    (cond ((string= word "var") t)
          ((null equals) nil)
          ((and (= equals (1+ first)) (string/= word "_"))
           (not (is-one-of word (finder-places finder))))
          (t (is-one-of (read-word module (1+ first)) '(":" "{"))))))

(defun leave-out-statement (finder first last is-result)
  (add-change finder "statement" first last (if is-result "none" "")))

(defun change-statement (finder first last is-result)
  "Leaves a statement out, or cuts the high bits of the number that it keeps."
  (let* ((module (finder-module finder))
         (word (read-word module first))
         (equals (and (not (is-one-of word '("when" "for")))
                      (find-on-level module first last "=")))
         (is-loop (and (string= word "for") (has-no-result module first))))
    (when (string= word "var")
      (push (read-word module (1+ first)) (finder-places finder)))

    (when equals
      (cut-high-bits finder first equals last))

    (unless (or (makes-name finder first equals)
                (and is-result (not equals) (not is-loop)))
      (leave-out-statement finder first last is-result))))

(defun change-block (finder opening gives-nothing)
  (loop for ((first last) . later) on (list-statements (finder-module finder) opening)
        for is-result = (and (null later) (not gives-nothing))
        do (change-statement finder first last is-result)
           (change-expression finder first last (not is-result))))

;;; Rows

(defun read-row (module first last)
  (let ((arrow (find-on-level module first last "->")))
    (make-row first (1- arrow) (1+ arrow) last)))

(defun mark-row-pattern (finder row)
  "What stands behind an if is a condition and no pattern."
  (let* ((module (finder-module finder))
         (arrow (1+ (row-before row)))
         (guard (loop for at from (row-first row) below arrow
                      when (string= (read-word module at) "if")
                        return at)))
    (mark-pattern finder (row-first row) (or guard arrow))))

(defun list-bound-names (module row)
  (loop for (name) in (find-matches "\\b[a-z]\\w*"
                                    (read-words module (row-first row) (row-before row)))
        unless (find-swap name)
          collect name))

(defun change-answer (finder row other)
  "Gives a row the answer of another one, unless that answer needs a name of its pattern."
  (let* ((module (finder-module finder))
         (answer (read-words module (row-start other) (row-last other))))
    (unless (some (lambda (name) (find-match (format nil "\\b~A\\b" name) answer))
                  (list-bound-names module other))
      (add-change finder "row" (row-start row) (row-last row) answer))))

(defun swap-conditions (finder one two)
  "Gives each of two rows the condition of the other."
  (let ((module (finder-module finder)))
    (add-change finder "row" (row-first one) (row-before two)
                (concatenate 'string
                             (read-word module (row-first two))
                             (subseq (module-text module)
                                     (find-end module (row-before one))
                                     (find-start module (row-first two)))
                             (read-word module (row-first one))))))

(defun is-yes-or-no (module rows)
  (equal (sort (loop for row in rows
                     collect (read-words module (row-first row) (row-before row)))
               #'string<)
         '("false" "true")))

(defun change-rows (finder opening is-quiet)
  (let* ((module (finder-module finder))
         (rows (loop for (first last) in (list-statements module opening)
                     collect (read-row module first last))))
    (dolist (row rows)
      (mark-row-pattern finder row))

    (loop for (row . later) on rows
          do (change-answer finder row (or (first later) (first rows)))
             (if (string= (read-word module (row-start row)) "{")
                 (change-block finder (row-start row) is-quiet)
                 (change-expression finder (row-start row) (row-last row) is-quiet)))

    (when (is-yes-or-no module rows)
      (swap-conditions finder (first rows) (second rows)))))

;;; Expressions and functions

(defun change-branch (finder place is-quiet)
  "Changes a when or a for, and gives the place where it ends."
  (let* ((module (finder-module finder))
         (opening (find-opening module place)))
    (if (string= (read-word module place) "when")
        (change-rows finder opening is-quiet)
        (change-block finder opening (has-no-result module place)))

    (change-expression finder (1+ place) (1- opening))

    (find-partner module opening)))

(defun change-expression (finder first last &optional is-quiet)
  "Finds the branches and loops in an expression, also those inside brackets. A when that starts it
has no result if is-quiet."
  (loop with place = first
        while (<= place last)
        do (when (is-one-of (read-word (finder-module finder) place) '("when" "for"))
             (setf place (change-branch finder place (and is-quiet (= place first)))))

           (incf place)))

(defun list-changed-parameters (module first)
  "The names of the parameters that a function may change."
  (loop for part in (list-parts module (1+ first))
        for (mode name) = (split-words (replace-matches "\\s+" part " "))
        when (is-one-of mode '("change" "take" "copy"))
          collect (cut-ending ":" name)))

(defun change-function (finder first last)
  (let* ((module (finder-module finder))
         (body (find-function-body module first last)))
    (setf (finder-places finder) (list-changed-parameters module first))

    (if body
        (change-block finder body
                      (find-match "= none( \\?| \\{)" (read-words module first body)))
        (change-expression finder (1+ (find-on-level module first last "->")) last))))

(provide :block-changes)
