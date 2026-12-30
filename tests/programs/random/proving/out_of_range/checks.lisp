;;;; Statements with one check: an item of a list, a narrowing, a division and a shift.

(defpackage :out-of-range-checks
  (:use :cl :ves-base/seeded-random :out-of-range-model :out-of-range-writer
        :out-of-range-expressions)
  (:import-from :routines #:make-expression #:expression-text #:work-out)
  (:export #:replace-item #:draw-unsigned #:write-check #:write-use))

(in-package :out-of-range-checks)

(defun replace-item (items place item)
  "A list with one item replaced."
  (let ((changed (copy-list items)))
    (setf (nth place changed) item)

    changed))

(defun draw-unsigned (writer scope depth)
  "An exact number that is never below zero."
  (let ((number (draw-exact writer scope depth)))
    (if (minusp (operand-low number))
        (make-operand :text (format nil "max([~a, 0])" (operand-text number))
                      :work (lambda (environment)
                              (max (work-out-operand number environment) 0))
                      :low 0
                      :high (max (operand-high number) 0))
        number)))

(defun add-item-to-sum (environment list-name place line)
  (let ((items (read-variable environment list-name)))
    (unless (< -1 place (length items))
      (fail-check line "V0504"))

    (change-sum environment (lambda (sum) (+ (* sum 31) (nth place items))))))

(defun write-item (environment list-name place item line)
  (let ((items (read-variable environment list-name)))
    (unless (< -1 place (length items))
      (fail-check line "V0504"))

    (write-variable environment list-name (replace-item items place item))))

(defun write-read-check (list-name index indent)
  (let ((line (margin-line indent "sum = (sum *% 31) +% ~a[~a]"
                           list-name (expression-text index))))
    (make-checked-statement
     (list line)
     (lambda (environment)
       (add-item-to-sum environment list-name (work-out index environment) line)))))

(defun write-write-check (writer list-name index item indent)
  (note-changed writer list-name)

  (let ((line (margin-line indent "~a[~a] = ~d" list-name (expression-text index) item)))
    (make-checked-statement
     (list line)
     (lambda (environment)
       (write-item environment list-name (work-out index environment) item line)))))

(defun write-item-check (writer scope indent)
  (let* ((source (writer-source writer))
         (list-name (choose source (mapcar #'car (writer-sizes writer))))
         (index (drop-limits (draw-unsigned writer scope (choose source '(0 1 1 2))))))
    (if (or (string/= list-name "list") (< (draw-fraction source) 0.5d0))
        (write-read-check list-name index indent)
        (write-write-check writer list-name index (draw-below source 9) indent))))

(defun list-narrowed-variables (writer scope)
  (remove-if (lambda (name) (char= (char name 0) #\x))
             (list-variables-in writer scope)))

(defun print-narrowing (name text type)
  "A number below zero stands in parentheses before as."
  (if (eql 0 (search "(-" text))
      (format nil "~a = (~a) as ~a" name text type)
      (format nil "~a = ~a as ~a" name text type)))

(defun write-narrowing (writer scope indent)
  (let* ((number (draw-exact writer scope 2))
         (name (choose (writer-source writer) (list-narrowed-variables writer scope)))
         (type (find-variable-type writer name)))
    (note-changed writer name)

    (let ((line (margin-line indent "~a" (print-narrowing name (operand-text number) type))))
      (make-checked-statement
       (list line)
       (lambda (environment)
         (let ((value (work-out-operand number environment)))
           (unless (is-in-type value type)
             (fail-check line "V0508"))

           (write-variable environment name value)))))))

(defun write-division (writer scope indent)
  (let* ((source (writer-source writer))
         (left (draw-name writer scope))
         (right (draw-exact writer scope 1))
         (sign (choose source '("/" "%")))
         (is-quotient (string= sign "/"))
         (line (margin-line indent "sum = sum +% wrap(~a ~a ~a, u32)"
                            (operand-text left) sign (operand-text right))))
    (make-checked-statement
     (list line)
     (lambda (environment)
       (let ((one (work-out-operand left environment))
             (two (work-out-operand right environment)))
         (when (zerop two)
           (fail-check line "V0502"))

         (add-to-sum environment
                     (if is-quotient (cut-quotient one two) (find-rest one two))))))))

(defun write-shift (writer scope indent)
  (let* ((source (writer-source writer))
         (distance (draw-unsigned writer scope 1))
         (is-left (< (draw-fraction source) 0.5d0))
         (line (margin-line indent "sum = (sum *% 7) +% (sum ~a ~a)"
                            (if is-left "<<" ">>") (operand-text distance))))
    (make-checked-statement
     (list line)
     (lambda (environment)
       (let ((places (work-out-operand distance environment)))
         (when (>= places 32)
           (fail-check line "V0503"))

         (change-sum environment
                     (lambda (sum)
                       (+ (* sum 7) (ash sum (if is-left places (- places)))))))))))

(defun write-check (writer scope indent)
  "A statement with one check in it."
  (let ((way (draw-fraction (writer-source writer))))
    (cond
      ((< way 0.5d0) (write-item-check writer scope indent))
      ((< way 0.7d0) (write-narrowing writer scope indent))
      ((< way 0.87d0) (write-division writer scope indent))
      (t (write-shift writer scope indent)))))

(defun write-thousand-check (index indent)
  (let ((line (margin-line indent "sum = sum +% wrap(1000 / (~a), u32)" (expression-text index))))
    (make-checked-statement
     (list line)
     (lambda (environment)
       (let ((divisor (work-out index environment)))
         (when (zerop divisor)
           (fail-check line "V0502"))

         (add-to-sum environment (cut-quotient 1000 divisor)))))))

(defun write-narrowed-use (writer index indent)
  (let* ((type (choose (writer-source writer) '("u8" "i8" "u16")))
         (line (margin-line indent "sum = sum +% wrap((~a) as ~a, u32)"
                            (expression-text index) type)))
    (make-checked-statement
     (list line)
     (lambda (environment)
       (let ((number (work-out index environment)))
         (unless (is-in-type number type)
           (fail-check line "V0508"))

         (add-to-sum environment number))))))

(defun write-use (writer list-name index indent)
  "Reads or writes an item of the list, or divides or narrows by the same number."
  (let ((way (draw-fraction (writer-source writer))))
    (cond
      ((< way 0.6d0) (write-read-check list-name index indent))
      ((and (< way 0.75d0) (member list-name '("list" "la" "lb") :test #'string=))
       (write-write-check writer list-name index 9 indent))
      ((< way 0.85d0) (write-thousand-check index indent))
      (t (write-narrowed-use writer index indent)))))
