;;;; Draws a statement of any form, among them assignments and the rows of a when.

(defpackage :out-of-range-statements
  (:use :cl :ves-base/seeded-random :more-random :out-of-range-model :out-of-range-writer
        :out-of-range-expressions)
  (:import-from :steps #:make-statement #:statement-lines)
  (:import-from :routines #:expression-text #:work-out)
  (:import-from :out-of-range-checks #:write-check)
  (:import-from :out-of-range-rules #:write-rule #:write-lent)
  (:import-from :out-of-range-parts #:write-part)
  (:import-from :out-of-range-growing #:write-growing)
  (:import-from :out-of-range-guards #:write-guarded)
  (:import-from :out-of-range-loops #:write-walk #:write-kept #:write-each #:write-counted)
  (:export #:write-statement))

(in-package :out-of-range-statements)

(defun make-assignment (indent name text work)
  (make-simple-statement indent
                         (format nil "~a = ~a" name text)
                         (lambda (environment)
                           (write-variable environment name (funcall work environment)))))

(defun write-assignment (writer scope indent)
  "A value that fits the type of a variable, as it is or wrapped or held."
  (let* ((source (writer-source writer))
         (name (choose source (list-variables-in writer scope)))
         (type (find-variable-type writer name))
         (number (draw-exact writer scope 2)))
    (note-changed writer name)

    (cond
      ((and (<= (find-type-low type) (operand-low number))
            (<= (operand-high number) (find-type-high type))
            (< (operand-low number) (operand-high number)))
       (make-assignment indent name (operand-text number) (operand-work number)))
      ((= (operand-low number) (operand-high number))
       (let ((held (clamp-to (operand-low number) type)))
         (make-assignment indent name (print-literal held) (constantly held))))
      (t
       (let* ((word (choose source '("wrap" "clamp")))
              (convert (if (string= word "wrap") #'wrap-to #'clamp-to)))
         (make-assignment indent
                          name
                          (format nil "~a(~a, ~a)" word (operand-text number) type)
                          (lambda (environment)
                            (funcall convert (work-out-operand number environment) type))))))))

(defun write-truth-row (writer scope indent depth word)
  "One row of a when over a test, as its lines and its statement, which may be :leave or NIL."
  (let ((source (writer-source writer)))
    (cond
      ((and (string= word "false") (< (draw-fraction source) 0.5d0))
       (values (list (margin-line indent "    false -> none")) nil))
      ((and (< (draw-fraction source) 0.07d0) (plusp depth))
       (values (list (margin-line indent "    ~a -> ret sum" word)) :leave))
      (t
       (let* ((head (margin-line indent "    ~a -> {" word))
              (body (write-block writer scope (+ indent 2) (1+ depth)
                                 (choose source '(1 1 2 3)))))
         (values (append (list head)
                         (statement-lines body)
                         (list (margin-line indent "    }")))
                 body))))))

(defun run-row (row environment)
  (cond
    ((eq row :leave) (leave-function))
    (row (run-statement row environment))))

(defun write-when (writer scope indent depth)
  "A when over a test, with a row for each truth."
  (let* ((test (draw-test writer scope))
         (head (margin-line indent "when ~a {" (expression-text test))))
    (multiple-value-bind (true-lines true-row)
        (write-truth-row writer scope indent depth "true")
      (multiple-value-bind (false-lines false-row)
          (write-truth-row writer scope indent depth "false")
        (make-statement
         :lines (append (list head) true-lines false-lines (list (margin-line indent "}")))
         :work (lambda (environment)
                 (run-row (if (work-out test environment) true-row false-row)
                          environment)))))))

(defun write-number-rows (writer scope indent depth)
  "A when over a name with a row for a range of it, or NIL when the name has too few numbers."
  (let* ((source (writer-source writer))
         (name (choose source (list-names scope)))
         (bound (find-bound scope name))
         (numbers (remove-if-not (lambda (number)
                                   (<= (bound-low bound) number (bound-high bound)))
                                 '(0 1 3 7 8 31 100))))
    (when (and (>= (length numbers) 3) (> (- (bound-high bound) (bound-low bound)) 8))
      (destructuring-bind (low high) (sort (choose-some source numbers 2) #'<)
        (let* ((head (list (margin-line indent "when ~a {" name)
                           (margin-line indent "    ~d..~d -> {" low high)))
               (inside (write-block writer scope (+ indent 2) (1+ depth) (choose source '(1 2))))
               (middle (list (margin-line indent "    }") (margin-line indent "    _ -> {")))
               (outside (write-block writer scope (+ indent 2) (1+ depth) 1)))
          (make-statement
           :lines (append head
                          (statement-lines inside)
                          middle
                          (statement-lines outside)
                          (list (margin-line indent "    }") (margin-line indent "}")))
           :work (lambda (environment)
                   (run-statement (if (<= low (read-variable environment name) high)
                                      inside
                                      outside)
                                  environment))))))))

(defun write-maybe-value (writer scope indent)
  (let ((number (draw-exact writer scope 1)))
    (note-changed writer "m")

    (make-simple-statement
     indent
     (if (< (operand-low number) (operand-high number))
         (format nil "m = Some(clamp(~a, u16))" (operand-text number))
         (format nil "m = Some(~d)" (clamp-to (operand-low number) "u16")))
     (lambda (environment)
       (write-variable environment "m"
                       (clamp-to (work-out-operand number environment) "u16"))))))

(defun write-maybe-read (writer scope indent depth)
  (let* ((source (writer-source writer))
         (item (format nil "x~d" (take-number writer)))
         (head (list (margin-line indent "when m {")
                     (margin-line indent "    Some(~a) -> {" item)))
         (body (write-block writer (add-bound scope item 0 65535) (+ indent 2) (1+ depth)
                            (choose source '(1 2)))))
    (make-statement
     :lines (append head
                    (statement-lines body)
                    (list (margin-line indent "        _ = ~a" item)
                          (margin-line indent "    }")
                          (margin-line indent "    Nothing -> none")
                          (margin-line indent "}")))
     :work (lambda (environment)
             (let ((value (read-variable environment "m")))
               (unless (eq value :nothing)
                 (write-variable environment item value)
                 (run-statement body environment)))))))

(defun write-maybe (writer scope indent depth)
  "Sets the Maybe of the function, or reads it in a when."
  (if (is-chosen (writer-source writer) 0.45d0)
      (write-maybe-value writer scope indent)
      (write-maybe-read writer scope indent depth)))

(defun write-common (writer scope indent depth way)
  "The forms that the first draw of a statement chooses among."
  (cond
    ((< way 0.3d0) (write-check writer scope indent))
    ((< way 0.5d0) (write-assignment writer scope indent))
    ((>= depth 3) (write-check writer scope indent))
    ((< way 0.68d0) (write-when writer scope indent depth))
    (t
     (or (and (< way 0.78d0) (write-number-rows writer scope indent depth))
         (if (and (< way 0.86d0) (writer-is-maybe writer))
             (write-maybe writer scope indent depth)
             (write-counted writer scope indent depth))))))

(defun write-statement (writer scope indent depth)
  (let* ((source (writer-source writer))
         (way (draw-fraction source)))
    (cond
      ((and (writer-is-growing writer) (< depth 3) (is-chosen source *walk-share*))
       (write-walk writer scope indent depth))
      ((and (writer-is-growing writer) (is-chosen source 0.3d0))
       (write-growing writer scope indent depth))
      ((and (is-chosen source 0.09d0) (< depth 3) (not (writer-is-in-each writer)))
       (write-each writer scope indent depth))
      ((is-chosen source *part-share*) (write-part writer scope indent))
      ((is-chosen source 0.14d0) (write-lent writer indent))
      ((is-chosen source 0.16d0) (write-rule writer scope indent))
      ((and (is-chosen source 0.27d0) (< depth 3))
       (if (is-chosen source 0.6d0)
           (write-guarded writer scope indent depth)
           (write-kept writer scope indent depth)))
      (t (write-common writer scope indent depth way)))))
