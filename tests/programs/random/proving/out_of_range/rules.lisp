;;;; Calls with a rule or a promise, values of types with a rule, and calls that change values.

(defpackage :out-of-range-rules
  (:use :cl :ves-base/seeded-random :out-of-range-model :out-of-range-writer
        :out-of-range-expressions)
  (:import-from :steps #:make-statement)
  (:import-from :routines #:make-expression #:expression-text #:work-out)
  (:export #:write-rule #:write-lent))

(in-package :out-of-range-rules)

(defun draw-whole (writer scope type)
  "An expression whose value fits the type."
  (let* ((source (writer-source writer))
         (number (draw-exact writer scope (choose source '(0 1 2)))))
    (when (= (operand-low number) (operand-high number))
      (setf number (make-variable scope (choose source (list-variables-in writer scope)))))

    (if (and (<= (find-type-low type) (operand-low number))
             (<= (operand-high number) (find-type-high type)))
        (drop-limits number)
        (make-expression :text (format nil "clamp(~a, ~a)" (operand-text number) type)
                         :work (lambda (environment)
                                 (clamp-to (work-out-operand number environment) type))))))

(defun make-checked-sum (line work)
  "A checked statement of one line that triples the sum and adds what the function gives."
  (make-checked-statement
   (list line)
   (lambda (environment)
     (let ((added (funcall work environment)))
       (change-sum environment (lambda (sum) (+ (* sum 3) added)))))))

(defun write-difference-call (writer scope indent)
  (let* ((one (draw-whole writer scope "u32"))
         (two (draw-whole writer scope "u32"))
         (line (margin-line indent "sum = (sum *% 3) +% part(~a, ~a)"
                            (expression-text one) (expression-text two))))
    (make-checked-sum line
                      (lambda (environment)
                        (let ((low (work-out one environment))
                              (high (work-out two environment)))
                          (unless (< low high)
                            (fail-check line "V0410"))

                          (- high low))))))

(defun write-near-call (writer scope indent)
  (let* ((number (draw-whole writer scope "i32"))
         (line (margin-line indent "sum = (sum *% 3) +% wrap(near(~a), u32)"
                            (expression-text number))))
    (make-checked-sum line
                      (lambda (environment)
                        (let ((value (work-out number environment)))
                          (unless (and (< -5 value) (<= value 60))
                            (fail-check line "V0410"))

                          (+ value 4))))))

(defun write-pick-call (writer scope indent)
  (let* ((list-name (choose (writer-source writer) '("some" "some" "table")))
         (place (draw-whole writer scope "u32"))
         (line (margin-line indent "sum = (sum *% 3) +% pick(~a, ~a)"
                            list-name (expression-text place))))
    (make-checked-sum line
                      (lambda (environment)
                        (let ((items (read-variable environment list-name))
                              (index (work-out place environment)))
                          (unless (< index (length items))
                            (fail-check line "V0410"))

                          (nth index items))))))

(defun write-promised-call (writer scope indent)
  (let* ((number (draw-whole writer scope "u32"))
         (line (margin-line indent "sum = (sum *% 3) +% (100 / (100 - promised(~a)))"
                            (expression-text number))))
    (make-checked-sum line
                      (lambda (environment)
                        (let ((value (mod (work-out number environment) 107)))
                          (when (> value 99)
                            (fail-check :promise "V0411"))

                          (floor 100 (- 100 value)))))))

(defun write-even (writer scope indent)
  (let ((number (draw-exact writer scope 2)))
    (note-changed writer "ev")

    (let ((line (margin-line indent "ev = (~a) as Even" (operand-text number))))
      (make-checked-statement
       (list line)
       (lambda (environment)
         (let ((value (work-out-operand number environment)))
           (unless (<= 0 value 65535)
             (fail-check line "V0508"))

           (when (oddp value)
             (fail-check line "V0417"))

           (write-variable environment "ev" value)))))))

(defun write-span-field (writer scope indent)
  (let* ((field (choose (writer-source writer) '("low" "high")))
         (number (draw-whole writer scope "u32")))
    (note-changed writer "sp")

    (let ((line (margin-line indent "sp.~a = ~a" field (expression-text number)))
          (is-low (string= field "low")))
      (make-checked-statement
       (list line)
       (lambda (environment)
         (let* ((value (work-out number environment))
                (low (if is-low value (read-variable environment "sp.low")))
                (high (if is-low (read-variable environment "sp.high") value)))
           (when (> low high)
             (fail-check line "V0417"))

           (write-variable environment "sp.low" low)
           (write-variable environment "sp.high" high)))))))

(defun write-span-read (writer indent)
  "Reads the record and the even number. It has no check."
  (let ((divisor (1+ (choose (writer-source writer) '(0 1 5)))))
    (make-simple-statement
     indent
     (format nil "sum = (sum *% 3) +% ((sp.high - sp.low) / ~d) +% (ev >> 1)" divisor)
     (lambda (environment)
       (let ((width (- (read-variable environment "sp.high")
                       (read-variable environment "sp.low")))
             (half (ash (read-variable environment "ev") -1)))
         (change-sum environment
                     (lambda (sum) (+ (* sum 3) (floor width divisor) half))))))))

(defun write-rule (writer scope indent)
  "A call with a rule, a promise that later code believes, or a type and a record with a rule."
  (case (draw-below (writer-source writer) 8)
    (0 (write-difference-call writer scope indent))
    (1 (write-near-call writer scope indent))
    (2 (write-pick-call writer scope indent))
    (3 (write-promised-call writer scope indent))
    ((4 5) (write-even writer scope indent))
    (6 (write-span-field writer scope indent))
    (t (write-span-read writer indent))))

(defun write-reset (writer indent)
  (note-changed writer "r")

  (make-simple-statement indent
                         "reset(r)"
                         (lambda (environment)
                           (write-variable environment "r.b" 200)
                           (write-variable environment "r.c" -1))))

(defun write-record (writer indent)
  (note-changed writer "r")

  (let ((number (choose (writer-source writer) '(0 3 9))))
    (make-simple-statement indent
                           (format nil "r = Spot { a = ~d, b = r.b, c = 7 }" number)
                           (lambda (environment)
                             (write-variable environment "r.a" number)
                             (write-variable environment "r.c" 7)))))

(defun write-raise (writer indent)
  "A function adds to a variable that it borrows."
  (let* ((source (writer-source writer))
         (name (choose source (mapcar #'car (writer-variables writer))))
         (type (find-variable-type writer name))
         (added (choose source '(1 3 100))))
    (note-changed writer name)

    (make-simple-statement
     indent
     (format nil "raise_~(~a~)(~a, ~d)" type name added)
     (lambda (environment)
       (change-variable environment name (lambda (value) (wrap-to (+ value added) type)))))))

(defun write-lent (writer indent)
  "A function changes a variable, a field or the whole record."
  (let ((way (draw-below (writer-source writer) 4))
        (has-record (find-variable-type writer "r.a")))
    (cond
      ((and (= way 0) has-record) (write-reset writer indent))
      ((and (= way 1) has-record) (write-record writer indent))
      (t (write-raise writer indent)))))
