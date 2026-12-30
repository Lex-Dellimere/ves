;;;; Guards that a use of a list stands behind, and the places such a use takes.

(defpackage :out-of-range-guards
  (:use :cl :ves-base/seeded-random :more-random :out-of-range-model :out-of-range-writer
        :out-of-range-expressions)
  (:import-from :steps #:make-statement #:statement-lines #:list-lines #:run-statements)
  (:import-from :routines #:make-expression #:expression-text #:expression-work #:work-out)
  (:import-from :out-of-range-checks #:write-check #:write-use)
  (:import-from :out-of-range-parts #:write-part)
  (:export #:write-after #:write-guarded))

(in-package :out-of-range-guards)

(defun make-place (text name list-name work)
  "A place in a list, worked out from the value of the name and the length of the list."
  (make-expression :text text
                   :work (lambda (environment)
                           (funcall work
                                    (read-variable environment name)
                                    (length (read-variable environment list-name))))))

(defun draw-place (writer name list-name)
  "A place near the value of the name, or counted from the end of the list."
  (let* ((source (writer-source writer))
         (distance (choose source '(0 0 0 0 1 -1 1 2)))
         (size (find-size writer list-name))
         (is-fixed (not (is-changing writer list-name)))
         (way (draw-fraction source)))
    (cond
      ((< way 0.12d0)
       (make-place (if is-fixed
                       (format nil "(~d - ~a)" size name)
                       (format nil "(length(~a) - ~a)" list-name name))
                   name
                   list-name
                   (lambda (value length) (- length value))))
      ((< way 0.24d0)
       (make-place (if is-fixed
                       (format nil "(~d - ~a)" (1- size) name)
                       (format nil "((length(~a) - 1) - ~a)" list-name name))
                   name
                   list-name
                   (lambda (value length) (- length 1 value))))
      (t
       (make-place (cond
                     ((zerop distance) name)
                     ((plusp distance) (format nil "(~a + ~d)" name distance))
                     (t (format nil "(~a - ~d)" name (- distance))))
                   name
                   list-name
                   (lambda (value length)
                     (declare (ignore length))
                     (+ value distance)))))))

(defun write-after (writer scope list-name name indent)
  "What stands behind a guard of the name against the list: a part of it, or one item."
  (if (< (draw-fraction (writer-source writer)) (* *part-share* 3))
      (write-part writer scope indent name list-name)
      (write-use writer list-name (draw-place writer name list-name) indent)))

(defstruct size-test
  "A test of a value against the length of a list, as its text and as work on both."
  text
  holds)

(defun list-bound-tests (name length-text)
  (flet ((make (control holds)
           (make-size-test :text (format nil control name length-text) :holds holds)))
    (list (make "~a < ~a" #'<)
          (make "~a < ~a" #'<)
          (make "~a <= ~a" #'<=)
          (make "~1@*~a > ~0@*~a" (lambda (value length) (> length value)))
          (make "~a + 1 < ~a" (lambda (value length) (< (+ value 1) length)))
          (make "~a + 1 <= ~a" (lambda (value length) (<= (+ value 1) length)))
          (make "~a != ~a" #'/=)
          (make "~a - 1 < ~a" (lambda (value length) (< (- value 1) length))))))

(defun list-wrong-tests (name length-text)
  "Tests that hold for a place which is outside of the list."
  (flet ((make (control holds)
           (make-size-test :text (format nil control name length-text) :holds holds)))
    (list (make "~a >= ~a" #'>=)
          (make "~a >= ~a" #'>=)
          (make "~a > ~a" #'>)
          (make "~a == ~a" #'=)
          (make "~1@*~a <= ~0@*~a" (lambda (value length) (<= length value))))))

(defun make-test-work (test name list-name)
  "The work of a test on a name and the length of a list."
  (lambda (environment)
    (funcall (size-test-holds test)
             (read-variable environment name)
             (length (read-variable environment list-name)))))

(defun add-floor (writer scope name guard)
  "Puts a test that the name is not too low before the guard, for some names."
  (let* ((source (writer-source writer))
         (bound (find-bound scope name)))
    (cond
      ((and (< (draw-fraction source) 0.5d0) (< (bound-low bound) 0))
       (let ((least (choose source '(0 0 -1 1))))
         (make-expression
          :text (format nil "(~a >= ~a) and (~a)"
                        name (print-literal least) (expression-text guard))
          :work (lambda (environment)
                  (and (>= (read-variable environment name) least)
                       (work-out guard environment))))))
      ((and (< (draw-fraction source) 0.2d0)
            (<= (bound-low bound) 0)
            (> (bound-high bound) 1))
       (make-expression
        :text (format nil "(~a > 0) and (~a)" name (expression-text guard))
        :work (lambda (environment)
                (and (> (read-variable environment name) 0) (work-out guard environment)))))
      (t guard))))

(defun make-return-line (writer scope name list-name length-text guard way)
  "A statement that returns unless the guard holds, as its text and the test that goes on."
  (let ((source (writer-source writer)))
    ;; The Python draws a fraction here that it doesn't use.
    (draw-fraction source)

    (cond
      ((< way 0.2d0)
       (make-expression :text (format nil "_ = (~a) or ret sum" (expression-text guard))
                        :work (expression-work guard)))
      ((< way 0.36d0)
       (make-wrong-return writer scope name list-name length-text))
      (t
       (let* ((test (draw-test writer scope))
              (link (choose source '("or" "and")))
              (is-either (string= link "or")))
         (make-expression
          :text (format nil "_ = ((~a) ~a (~a)) or ret sum"
                        (expression-text guard) link (expression-text test))
          :work (lambda (environment)
                  (if is-either
                      (or (work-out guard environment) (work-out test environment))
                      (and (work-out guard environment) (work-out test environment))))))))))

(defun make-wrong-return (writer scope name list-name length-text)
  "Returns when a test of a wrong place holds."
  (let* ((source (writer-source writer))
         (wrong (choose source (list-wrong-tests name length-text)))
         (is-wrong (make-test-work wrong name list-name)))
    (if (and (< (bound-low (find-bound scope name)) 0) (< (draw-fraction source) 0.6d0))
        (make-expression
         :text (format nil "_ = ((~a < 0) or (~a)) and ret sum" name (size-test-text wrong))
         :work (lambda (environment)
                 (not (or (< (read-variable environment name) 0) (funcall is-wrong environment)))))
        (make-expression
         :text (format nil "_ = (~a) and ret sum" (size-test-text wrong))
         :work (lambda (environment) (not (funcall is-wrong environment)))))))

(defun write-early-return (writer scope indent depth name list-name length-text guard way)
  (let* ((source (writer-source writer))
         (goes-on (make-return-line writer scope name list-name length-text guard way))
         (line (margin-line indent "~a" (expression-text goes-on)))
         (steps (append
                 (when (< (draw-fraction source) 0.35d0)
                   (list (write-step writer scope indent (1+ depth))))
                 (loop repeat (choose source '(1 1 2))
                       collect (write-after writer scope list-name name indent)))))
    (make-statement
     :lines (cons line (list-lines steps))
     :work (lambda (environment)
             (unless (work-out goes-on environment)
               (leave-function))

             (run-statements steps environment)))))

(defun write-guarded-row (writer scope indent depth word name list-name)
  "One row of the when over a pair, and the statements that it runs."
  (let ((source (writer-source writer)))
    (if (< (draw-fraction source) 0.45d0)
        (values (list (margin-line indent "    ~a -> none" word)) '())
        (let* ((head (margin-line indent "    ~a -> {" word))
               (first-steps (when (< (draw-fraction source) 0.25d0)
                              (list (write-step writer scope (+ indent 2) (1+ depth)))))
               (steps (append first-steps
                              (list (write-after writer scope list-name name (+ indent 2))))))
          (values (append (list head) (list-lines steps) (list (margin-line indent "    }")))
                  steps)))))

(defun write-pair-guard (writer scope indent depth name list-name guard)
  "The guard and a second test, with a row for three of the four ways."
  (let* ((test (draw-test writer scope))
         (head (margin-line indent "when (~a, ~a) {"
                            (expression-text guard) (expression-text test)))
         (row-lines '())
         (row-steps '()))
    (dolist (word '("(true, true)" "(true, false)" "(false, true)"))
      (multiple-value-bind (lines steps)
          (write-guarded-row writer scope indent depth word name list-name)
        (push lines row-lines)
        (push steps row-steps)))

    (make-pair-statement indent
                         (cons head (apply #'append (reverse row-lines)))
                         (reverse row-steps)
                         guard
                         test)))

(defun make-pair-statement (indent lines rows guard test)
  (make-statement
   :lines (append lines
                  (list (margin-line indent "    _ -> none") (margin-line indent "}")))
   :work (lambda (environment)
           (let* ((holds (work-out guard environment))
                  (also-holds (work-out test environment))
                  (place (cond
                           ((and holds also-holds) 0)
                           (holds 1)
                           (also-holds 2))))
             (when place
               (run-statements (nth place rows) environment))))))

(defun write-truth-guard (writer scope indent depth name list-name guard)
  (let* ((source (writer-source writer))
         (head (list (margin-line indent "when ~a {" (expression-text guard))
                     (margin-line indent "    true -> {")))
         (steps (append
                 (when (< (draw-fraction source) 0.35d0)
                   (list (write-step writer scope (+ indent 2) (1+ depth))))
                 (loop repeat (choose source '(1 1 2))
                       collect (write-after writer scope list-name name (+ indent 2))))))
    (make-statement
     :lines (append head
                    (list-lines steps)
                    (list (margin-line indent "    }")
                          (margin-line indent "    false -> none")
                          (margin-line indent "}")))
     :work (lambda (environment)
             (when (work-out guard environment)
               (run-statements steps environment))))))

(defun choose-guard (writer scope name list-name length-text)
  "A test that a place is inside of the list, with its work."
  (let* ((tests (list-bound-tests name length-text))
         (is-short (and (< (bound-high (find-bound scope name)) 9)
                        (not (is-changing writer list-name))))
         (test (choose (writer-source writer) (if is-short (subseq tests 0 4) tests))))
    (make-expression :text (size-test-text test)
                     :work (make-test-work test name list-name))))

(defun is-idle-guard (writer scope name list-name)
  "Whether a guard against a list of a fixed length could never fail for the name."
  (let ((bound (find-bound scope name))
        (last-place (and (not (is-changing writer list-name))
                         (1- (find-size writer list-name)))))
    (and last-place
         (not (and (< (bound-low bound) last-place) (<= last-place (1- (bound-high bound))))))))

(defun write-guard-of-name (writer scope indent depth name list-name guard)
  (let ((way (draw-fraction (writer-source writer))))
    (cond
      ((< way 0.5d0)
       (write-early-return writer scope indent depth name list-name
                           (print-length writer list-name) guard way))
      ((< way 0.66d0)
       (write-pair-guard writer scope indent depth name list-name guard))
      (t
       (write-truth-guard writer scope indent depth name list-name guard)))))

(defun print-length (writer list-name)
  (if (is-changing writer list-name)
      (format nil "length(~a)" list-name)
      (format nil "~d" (find-size writer list-name))))

(defun write-guarded (writer scope indent depth)
  "A test of a name against the length of a list, and uses of the list behind it."
  (let* ((source (writer-source writer))
         (dyn (writer-changing-lists writer))
         (list-name (choose source (append dyn (last dyn) '("list" "table"))))
         (name (choose source (remove-if (lambda (other) (eql 0 (search "len" other)))
                                         (list-names scope))))
         (guard (choose-guard writer scope name list-name (print-length writer list-name))))
    (if (is-idle-guard writer scope name list-name)
        (write-check writer scope indent)
        (write-guard-of-name writer scope indent depth name list-name
                             (add-floor writer scope name guard)))))
