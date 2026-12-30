;;;; A choice in memory or as a parameter, whose cases a function reads.

(defpackage :moved-choices
  (:use :cl :ves-base/seeded-random :numbers-model :moved-operations :moved-rows)
  (:export #:write-held-choice #:read-choice #:held-choice-head #:held-choice-reading
           #:held-choice-first-pick #:held-choice-first-shown #:held-choice-is-given
           #:held-choice-text))

(in-package :moved-choices)

(defparameter *case-kind-bits* '(8 16 32 64))

(defstruct choice-case
  name
  kind
  low
  high)

(defun draw-case-kind (source bits)
  (find-whole-kind (format nil "~a~d" (choose source '("u" "i")) bits)))

(defun write-choice-type (source number)
  "A choice whose cases have one size, and the text of its type."
  (let* ((bits (choose source *case-kind-bits*))
         (plain (draw-case-kind source bits))
         (other (draw-case-kind source bits))
         (low (draw-inclusive source (max (number-kind-low plain) -20) 20))
         (high (+ low (draw-inclusive source 1 30)))
         (cases (list (make-choice-case :name "Few" :kind plain :low low :high high)
                      (make-choice-case :name "Many" :kind plain
                                        :low (number-kind-low plain)
                                        :high (number-kind-high plain))
                      (make-choice-case :name "Other" :kind other
                                        :low (number-kind-low other)
                                        :high (number-kind-high other)))))
    (values cases
            (format nil "type Mixed~a: choice -> u8 {~%~{~a~}}~%~%"
                    number
                    (loop for case in cases
                          collect (format nil "    ~a~a: ~a~@[ ? ~a~]~%"
                                          (choice-case-name case)
                                          number
                                          (number-kind-name (choice-case-kind case))
                                          (when (string= (choice-case-name case) "Few")
                                            (format nil "~d..~d" low high))))))))

(defstruct reading
  "What a function reads its choice from."
  place
  cases
  number)

(defun write-gap (bound other case)
  (make-part :text (format nil "(~a - ~a)" bound (part-text other))
             :work (lambda (values) (- (gethash "payload" values) (run-part other values)))
             :low (- (choice-case-low case) (part-high other))
             :high (- (choice-case-high case) (part-low other))))

(defun write-case-test (scope reading case total bound roll)
  "A row that tests what the case holds: its text and its work."
  (let* ((source (scope-source scope))
         (low (choice-case-low case))
         (high (choice-case-high case))
         (held (make-part :text bound
                          :work (lambda (values) (gethash "payload" values))
                          :low low
                          :high high))
         (drawn (choose source (append (scope-near scope)
                                       (list low high 9 15 21 100 1000 70000))))
         (limit (limit-number drawn low (1- high)))
         (gap (write-gap bound (choose source (scope-base scope)) case))
         (used (if (and (> roll 0.6d0) (fits-word (part-low gap) (part-high gap))) gap held)))
    (multiple-value-bind (one-text one) (write-term source used)
      (multiple-value-bind (two-text two) (write-term source held)
        (values (format nil "            ~a~a(~a) -> when ~a > ~d {
                true -> ~a +% ~a
                false -> ~a +% ~a +% 1
            }
"
                        (choice-case-name case) (reading-number reading) bound bound limit
                        total one-text total two-text)
                (lambda (values)
                  (add-to total values (if (> (gethash "payload" values) limit)
                                           (funcall one values)
                                           (1+ (funcall two values))))))))))

(defun write-case-row (scope reading case total)
  (let* ((source (scope-source scope))
         (bound (format nil "held_~d" (draw-below source 1000000)))
         (roll (draw-fraction source)))
    (if (< roll 0.2d0)
        (values (format nil "            ~a~a(_) -> ~a +% 1~%"
                        (choice-case-name case) (reading-number reading) total)
                (lambda (values) (add-to total values 1)))
        (write-case-test scope reading case total bound roll))))

(defun read-choice (scope reading total)
  "The next total from what a choice holds: the text and the work."
  (let ((rows '())
        (works '()))
    (dolist (case (reading-cases reading))
      (multiple-value-bind (text work) (write-case-row scope reading case total)
        (push text rows)
        (push (cons (choice-case-name case) work) works)))

    (values (format nil "(when ~a {~%~{~a~}        })" (reading-place reading) (reverse rows))
            (lambda (values)
              (destructuring-bind (name . value) (gethash "choice" values)
                (setf (gethash "payload" values) value)
                (funcall (cdr (assoc name works :test #'string=)) values))))))

(defstruct held-choice
  "The choice of one function: its type, the values it takes and how it is read."
  head
  reading
  ;; The case name and the work of the value that the function reads.
  first-pick
  ;; The first case as it stands in the source, for a function that is given its choice.
  first-shown
  is-given
  text)

(defun write-shown-case (scope number case)
  "A value of the case as it stands in the source, and its case name with its work."
  (let* ((source (scope-source scope))
         (parameter (choose source (scope-base scope)))
         (kind (choice-case-kind case))
         (name (choice-case-name case)))
    (if (string= name "Few")
        (let ((value (draw-inclusive source (choice-case-low case) (choice-case-high case))))
          (values (format nil "~a~a(~d)" name number value)
                  (cons name (constantly value))))
        (values (format nil "~a~a(wrap(~a, ~a))"
                        name number (part-text parameter) (number-kind-name kind))
                (cons name (lambda (values) (cut-to (run-part parameter values) kind)))))))

(defun print-list-lines (number parameter shown)
  "A list of choices in memory, of which the last parameter picks the one to write over."
  (destructuring-bind (name . kind) parameter
    (format nil "    var list: [Mixed~a; 3] = [~{~a~^, ~}]~%    ~
                 list[1 + (bits(~a, u~d) & 1)] = ~a~%"
            number shown name (number-kind-bits (find-whole-kind kind)) (second shown))))

(defun write-held-choice (scope number parameters)
  (let ((source (scope-source scope)))
    (multiple-value-bind (cases head) (write-choice-type source number)
      (let* ((first-case (choose source cases))
             (second-case (choose source cases))
             (shown '())
             (picks '()))
        (dolist (case (list first-case second-case (first cases)))
          (multiple-value-bind (text pick) (write-shown-case scope number case)
            (push text shown)
            (push pick picks)))

        (setf shown (reverse shown))
        (setf picks (reverse picks))

        (let ((is-given (< (draw-fraction source) 0.5d0)))
          (make-held-choice
           :head head
           :reading (make-reading :place (if is-given "kind" "list[0]")
                                  :cases cases
                                  :number number)
           :first-pick (first picks)
           :first-shown (first shown)
           :is-given is-given
           :text (if is-given
                     ""
                     (print-list-lines number (car (last parameters)) shown))))))))

