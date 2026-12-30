;;;; Changes that one token calls for: numbers, texts, operators, indexes, shifts, ranges and calls.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :tokens (merge-pathnames "tokens.lisp" *load-truename*))
(require :modules (merge-pathnames "modules.lisp" *load-truename*))
(require :finder (merge-pathnames "finder.lisp" *load-truename*))
(require :chains (merge-pathnames "chains.lisp" *load-truename*))

(defpackage :token-changes
  (:use :cl :tokens :modules :finder :chains)
  (:import-from :ves-base/patterns #:find-match #:match-whole)
  (:export #:find-swap #:change-token))

(in-package :token-changes)

(defparameter *swaps*
  '(("+%" . "-%") ("-%" . "+%") ("+" . "-") ("-" . "+") ("+|" . "+%") ("-|" . "-%")
    ("<" . "<=") ("<=" . "<") (">" . ">=") (">=" . ">") ("==" . "!=") ("!=" . "==")
    ("<<" . ">>") (">>" . "<<") ("min" . "max") ("max" . "min")
    ("true" . "false") ("false" . "true")))

(defconstant +long-table+ 16
  "In a table with more values each value gets only one change.")

(defun is-one-of (word words)
  (member word words :test #'string=))

(defun find-swap (word)
  (cdr (assoc word *swaps* :test #'string=)))

;;; Numbers

(defun is-in-long-table (module place)
  (loop with start = place
        while (and (plusp start)
                   (or (is-one-of (read-word module start) (list "," *line-end*))
                       (is-number (read-word module start))))
        do (decf start)
        finally (return (and (string= (read-word module start) "[")
                             (> (length (list-spans module start)) +long-table+)))))

(defun list-steps (module place value)
  "How far a number moves. The size and the filling of a list may only grow and shrink."
  (let ((before (read-word module (1- place)))
        (after (read-word module (1+ place))))
    (cond ((and (string= after "]") (string= before ";")) '(1))
          ((and (string= after "]") (string= (read-word module (- place 2)) ";")) '(-1))
          ((is-in-long-table module place) (if (evenp value) '(1) '(-1)))
          ((zerop value) '(1))
          (t '(1 -1)))))

(defun change-number (finder place)
  (let* ((module (finder-module finder))
         (word (read-word module place))
         (value (find-value word)))
    (dolist (step (list-steps module place value))
      (add-change finder "constant" place place (write-like word (+ value step))))

    (when (and (> value 1)
               (or (string= (read-word module (1- place)) "&")
                   (string= (read-word module (1+ place)) "&")))
      (add-change finder "mask" place place
                  (write-like word (ldb (byte (1- (integer-length value)) 0) value))))))

;;; Texts and operators

(defun change-text (finder place)
  (let ((word (read-word (finder-module finder) place)))
    (add-change finder "text" place place
                (format nil "\"~A~A"
                        (if (char= (char word 1) #\a) "b" "a")
                        (subseq word 2)))))

(defun is-sign (module place)
  "Whether < or > is a bracket around type arguments, or - stands before a number."
  (let ((word (read-word module place))
        (text (module-text module)))
    (cond ((is-one-of word '("<" ">"))
           (not (and (char= (char text (1- (find-start module place))) #\Space)
                     (char= (char text (find-end module place)) #\Space))))
          ((string= word "-") (is-edge (read-word module (1- place)))))))

(defun change-operator (finder place)
  (let ((word (read-word (finder-module finder) place)))
    (add-change finder
                (if (is-one-of word '("true" "false")) "answer" "operator")
                place place (find-swap word))))

;;; Indexes, shifts and ranges

(defun change-by-one (finder kind first last form)
  "form writes the words between the tokens with one more and one less."
  (loop with words = (read-words (finder-module finder) first last)
        for sign in '("+%" "-%")
        do (add-change finder kind first last (format nil form words sign))))

(defun change-index (finder place)
  "Numbers in an index have changes of their own."
  (let* ((module (finder-module finder))
         (end (find-partner module place)))
    (unless (or (string= (read-word module (1- end)) "[")
                (string= (read-word module (1+ place)) *line-end*)
                (loop for at in (list-level module (1+ place) (1- end))
                      for word = (read-word module at)
                      thereis (or (is-one-of word '(".." ";" ",")) (is-number word))))
      (change-by-one finder "index" (1+ place) (1- end) "(~A) ~A 1"))))

(defun find-count-end (module place)
  "The last token of the count behind a shift."
  (let* ((first (1+ place))
         (last (if (string= (read-word module first) "(")
                   (find-partner module first)
                   first)))
    (loop while (or (string= (read-word module (1+ last)) ".")
                    (string= (read-word module last) "."))
          do (incf last))

    (if (string= (read-word module (1+ last)) "(")
        (find-partner module (1+ last))
        last)))

(defun change-shift (finder place)
  (let* ((module (finder-module finder))
         (last (find-count-end module place)))
    (unless (find-match "\\b\\d" (read-words module (1+ place) last))
      (change-by-one finder "shift" (1+ place) last "(~A ~A 1)"))))

(defun is-plain-name (word)
  (match-whole "[a-z]\\w*" word))

(defun change-range-ends (finder place)
  (let* ((module (finder-module finder))
         (before (read-word module (1- place)))
         (after (read-word module (1+ place))))
    (when (and (is-one-of (read-word module (+ place 2)) (list ")" "]" "," "{" *line-end*))
               (is-plain-name after))
      (add-change finder "range" (1+ place) (1+ place) (format nil "(~A -% 1)" after)))

    (when (and (is-plain-name before)
               (is-edge (read-word module (- place 2))))
      (add-change finder "range" (1- place) (1- place) (format nil "(~A +% 1)" before)))))

;;; Calls

(defun find-types (finder place)
  "The types of the parameters of the function that is called at a round bracket."
  (let* ((module (finder-module finder))
         (owner (if (string= (read-word module (- place 2)) "::")
                    (read-word module (- place 3))
                    (finder-path finder))))
    (gethash (format nil "~A::~A" owner (read-word module (1- place)))
             (finder-signatures finder))))

(defun swap-two-arguments (finder one two)
  (let ((module (finder-module finder)))
    (destructuring-bind ((first first-end) (second second-end)) (list one two)
      (add-change finder "arguments" first second-end
                  (concatenate 'string
                               (read-words module second second-end)
                               (subseq (module-text module)
                                       (find-end module first-end)
                                       (find-start module second))
                               (read-words module first first-end))))))

(defun swap-arguments (finder place)
  "Swaps two arguments of one type in a call of a function of the library."
  (let ((types (find-types finder place))
        (spans (list-spans (finder-module finder) place)))
    (when (and (= (length types) (length spans))
               (not (is-item-start finder (1- place))))
      (loop for (one . later) on spans
            for (type . later-types) on types
            do (loop for two in later
                     for other in later-types
                     when (string= type other)
                       do (swap-two-arguments finder one two))))))

(defun is-indexed (word)
  (match-whole "\\w+|\\]|\\)|\".*\"" word))

(defun change-token (finder place)
  "The changes that the token at a place calls for."
  (let* ((module (finder-module finder))
         (word (read-word module place))
         (before (read-word module (1- place))))
    (cond ((is-number word) (change-number finder place))
          ((and (char= (char word 0) #\") (> (length word) 2)) (change-text finder place))
          ((and (find-swap word)
                (not (is-in-pattern finder place))
                (not (is-sign module place)))
           (change-operator finder place))
          ((is-chained word) (change-chain finder place))
          ((string= word "not")
           (add-change finder "condition" place (1+ place) (read-word module (1+ place))))
          ((and (string= word "[") (is-indexed before)) (change-index finder place))
          ((and (string= word "(") (is-plain-name before)) (swap-arguments finder place))
          ((string= word "..") (change-range-ends finder place)))

    (when (is-one-of word '("<<" ">>"))
      (change-shift finder place))))

(provide :token-changes)
