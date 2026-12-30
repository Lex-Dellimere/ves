;;;; Random rules that a caller holds word for word, or nearly so, as programs with their judge.

(defpackage :same-rules
  (:use :cl :ves-base/seeded-random :more-random :same-rules-reader)
  (:import-from :routines #:make-program)
  (:import-from :ves-base/texts #:replace-text)
  (:export #:*targets* #:write-questions #:question-rule #:question-held #:question-program
           #:judge-refusal))

(in-package :same-rules)

(defparameter *targets* #("LinuxX86_64"))

(defparameter *function-count* 6)

(defparameter *signs* '("<" "<=" ">" ">=" "==" "!="))

(defparameter *change-tries* 20)

(defparameter *program* "zero: atomic u32 = 0

nothing: atomic u32 = 0

needs_NUMBER(one: u8, two: u8) = u8 ? RULE -> 1

ask_NUMBER(one: u8, two: u8) = u8 {
    when HELD {
        true -> needs_NUMBER(one, two)
        false -> 0
    }
}

reactor Main {
    on start {
        z: u8 = wrap(Atomic::read(zero), u8)
        y: u8 = wrap(Atomic::read(nothing), u8)
        made_NUMBER = ask_NUMBER(z, y)
        Log::info(\"{made_NUMBER}\")
        Linux::exit(0)
    }
}
")

(defstruct question
  "One function of a seed: its rule, the rule that its caller tests and the program of the two."
  rule
  held
  program)

(defun draw-term (source)
  "The words of a byte, or of a byte with one operator and a number."
  (let* ((name (choose-one-of source "one" "two"))
         (number (choose-one-of source 2 3 4 5 7 8 16))
         (way (draw-below source 5))
         ;; The Python draws a mask and a distance for every term, also when it takes neither.
         (mask (choose-one-of source 1 3 7 12 15))
         (distance (draw-range source 1 6)))
    (case way
      (1 (list "(" name "%" (princ-to-string number) ")"))
      (2 (list "(" name "&" (princ-to-string mask) ")"))
      (3 (list "(" name ">>" (princ-to-string distance) ")"))
      (t (list name)))))

(defun draw-test (source)
  (let* ((term (draw-term source))
         (most (if (= (length term) 1) 200 6))
         (sign (choose source *signs*))
         (number (draw-range source 1 most)))
    (append term (list sign (princ-to-string number)))))

(defun find-other-word (word)
  (if (string= word "and") "or" "and"))

(defun draw-rule (source)
  "One to three tests with the same word between them, which may be denied or joined to one more."
  (let* ((parts (choose-one-of source 1 2 2 2 3))
         (word (choose-one-of source "and" "or"))
         (rule (append (draw-test source)
                       (loop repeat (1- parts)
                             append (cons word (draw-test source))))))
    (cond
      ((is-chosen source 0.15d0)
       (append (list "not" "(") rule (list ")")))
      ((is-chosen source 0.2d0)
       (append (list "(") rule (list ")" (find-other-word word)) (draw-test source)))
      (t rule))))

(defun is-one-of (word words)
  (member word words :test #'string=))

(defun set-word (words place word)
  (let ((changed (copy-list words)))
    (setf (nth place changed) word)

    changed))

(defun swap-joining-words (words)
  (loop for word in words
        collect (if (is-one-of word '("and" "or"))
                    (find-other-word word)
                    word)))

(defun is-compared-number (words place)
  "Whether the word at the place is the number of a comparison."
  (and (every #'digit-char-p (nth place words))
       (is-one-of (nth (1- place) words) *signs*)))

(defun move-number (source word)
  (let ((step (choose-one-of source -1 1)))
    (princ-to-string (max 1 (+ (parse-integer word) step)))))

(defun try-change (source rule place)
  "The rule with the word at the place changed, or nothing when that word stays."
  (let ((word (nth place rule)))
    (cond
      ((is-one-of word *signs*)
       (set-word rule place (choose source (remove word *signs* :test #'string=))))
      ((is-one-of word '("one" "two"))
       (set-word rule place (if (string= word "one") "two" "one")))
      ((is-one-of word '("and" "or"))
       (swap-joining-words rule))
      ((is-compared-number rule place)
       (set-word rule place (move-number source word))))))

(defun change-rule (source rule)
  "The rule with one word of it changed."
  (or (loop repeat *change-tries*
              thereis (try-change source rule (draw-below source (length rule))))
      rule))

(defun print-words (words)
  (format nil "~{~a~^ ~}" words))

(defun print-text (number rule held)
  (let* ((numbered (replace-text *program* "NUMBER" (princ-to-string number)))
         (asking (replace-text numbered "RULE" (print-words rule))))
    (replace-text asking "HELD" (print-words held))))

(defun judge-built (rule held)
  "What a build that succeeds gets wrong: a pair that it takes as proven and that breaks the rule."
  (let ((pair (find-broken-pair (read-rule rule) (read-rule held))))
    (when pair
      (format nil "taken as proven for ~d and ~d: ~a gives ~a"
              (first pair) (second pair) (print-words held) (print-words rule)))))

(defun judge-refusal (question code)
  "What a build that fails with the code gets wrong: a caller with the very same rule has to build."
  (let ((rule (question-rule question)))
    (when (and (is-one-of code '("V0410" "V0413"))
               (equal rule (question-held question))
               (may-hold (read-rule rule)))
      (format nil "refused with its own rule: ~a" (print-words rule)))))

(defun make-judged-program (number rule held)
  "The program may log anything. Its judge looks at the rules once it has built."
  (make-program :text (print-text number rule held)
                :target (aref *targets* 0)
                :judge (lambda (lines)
                         (declare (ignore lines))
                         (judge-built rule held))))

(defun draw-question (source number)
  (let* ((rule (draw-rule source))
         (held (if (is-chosen source 0.5d0) rule (change-rule source rule))))
    (make-question :rule rule
                   :held held
                   :program (make-judged-program number rule held))))

(defun write-questions (seed)
  "The functions of a seed, each with a program of its own."
  (let ((source (make-chance (format nil "same rules ~d" seed))))
    (loop for number below *function-count*
          collect (draw-question source number))))
