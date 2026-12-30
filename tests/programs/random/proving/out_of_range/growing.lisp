;;;; Lists that grow and shrink: appends, takes, shortening and copies, bare or under a test.

(defpackage :out-of-range-growing
  (:use :cl :ves-base/seeded-random :more-random :out-of-range-model :out-of-range-writer
        :out-of-range-expressions)
  (:import-from :steps #:make-statement #:statement-lines)
  (:export #:write-growing #:write-copy #:find-other-list))

(in-package :out-of-range-growing)

(defparameter *most-items* 6)

(defun find-other-list (name)
  (if (string= name "la") "lb" "la"))

(defun append-item (environment name item line)
  (let ((items (read-variable environment name)))
    (when (>= (length items) *most-items*)
      (fail-check line "V0504"))

    (write-variable environment name (append items (list item)))))

(defun take-last-item (environment name line)
  (let ((items (read-variable environment name)))
    (unless items
      (fail-check line "V0504"))

    (change-sum environment (lambda (sum) (+ (* sum 3) (first (last items)))))
    (write-variable environment name (butlast items))))

(defun make-append (name number indent)
  "A checked append of the number, cut to a byte."
  (let ((line (margin-line indent "Bounded::append(~a, ~a)" name (operand-text number))))
    (make-checked-statement
     (list line)
     (lambda (environment)
       (append-item environment
                    name
                    (wrap-to (work-out-operand number environment) "u8")
                    line)))))

(defun make-take (name indent)
  (let ((line (margin-line indent "sum = (sum *% 3) +% Bounded::take_last(~a)" name)))
    (make-checked-statement
     (list line)
     (lambda (environment)
       (take-last-item environment name line)))))

(defun draw-byte (writer scope)
  "A leaf as a byte, with the text that says so."
  (let ((number (draw-leaf writer scope)))
    (make-operand
     :text (if (< (operand-low number) (operand-high number))
               (format nil "wrap(~a, u8)" (operand-text number))
               (format nil "~d" (wrap-to (operand-low number) "u8")))
     :work (operand-work number)
     :low (operand-low number)
     :high (operand-high number))))

(defun find-length (environment name)
  (length (read-variable environment name)))

(defun make-guard (text name test)
  "A test on the length of a list, as its text and as work."
  (list (format nil text (format nil "length(~a)" name))
        (lambda (environment) (funcall test (find-length environment name)))))

(defun list-guards (name)
  (list (make-guard "~a < 6" name (lambda (size) (< size 6)))
        (make-guard "~a != 6" name (lambda (size) (/= size 6)))
        (make-guard "~a <= 5" name (lambda (size) (<= size 5)))
        (make-guard "~a < 5" name (lambda (size) (< size 5)))
        (make-guard "~a > 0" name (lambda (size) (> size 0)))))

(defun choose-guard (writer name)
  (let ((source (writer-source writer)))
    ;; The Python draws a fraction here that it doesn't use.
    (draw-fraction source)

    (choose source (list-guards name))))

(defun draw-more (writer scope indent depth share)
  "A statement before a check, or NIL."
  (when (and (< (draw-fraction (writer-source writer)) share) (< depth 3))
    (write-step writer scope (+ indent 2) (1+ depth))))

(defun list-lines-of (statement)
  (if statement
      (statement-lines statement)
      '()))

(defun run-if-there (statement environment)
  (when statement
    (run-statement statement environment)))

(defun write-guarded-append (writer scope indent depth name number)
  "An append under a test of the length, which may clear the list instead."
  (destructuring-bind (test-text test-work) (choose-guard writer name)
    (let* ((head (list (margin-line indent "when ~a {" test-text)
                       (margin-line indent "    true -> {")))
           (more (draw-more writer scope indent depth 0.2d0))
           (added (make-append name number (+ indent 2)))
           (is-clearing (< (draw-fraction (writer-source writer)) 0.4d0))
           (other (if is-clearing
                      (margin-line indent "    false -> Bounded::clear(~a)" name)
                      (margin-line indent "    false -> none"))))
      (make-statement
       :lines (append head
                      (list-lines-of more)
                      (statement-lines added)
                      (list (margin-line indent "    }") other (margin-line indent "}")))
       :work (lambda (environment)
               (cond
                 ((funcall test-work environment)
                  (run-if-there more environment)
                  (run-statement added environment))
                 (is-clearing (write-variable environment name '()))))))))

(defun write-guarded-take (writer scope indent depth name)
  "A take under a when over the length."
  (let* ((head (list (margin-line indent "when length(~a) {" name)
                     (margin-line indent "    0 -> none")
                     (margin-line indent "    _ -> {")))
         (more (draw-more writer scope indent depth 0.25d0))
         (taken (make-take name (+ indent 2))))
    (make-statement
     :lines (append head
                    (list-lines-of more)
                    (statement-lines taken)
                    (list (margin-line indent "    }") (margin-line indent "}")))
     :work (lambda (environment)
             (when (read-variable environment name)
               (run-if-there more environment)
               (run-statement taken environment))))))

(defun write-append (writer scope indent depth name way)
  (let ((number (draw-byte writer scope)))
    (if (< way 2)
        (make-append name number indent)
        (write-guarded-append writer scope indent depth name number))))

(defun write-clear (name indent)
  (make-simple-statement indent
                         (format nil "Bounded::clear(~a)" name)
                         (lambda (environment) (write-variable environment name '()))))

(defun draw-new-size (writer scope)
  "A leaf that is never below zero, or a small number in its place."
  (let ((number (draw-leaf writer scope))
        (other (choose (writer-source writer) '(1 2 3))))
    (if (and (<= 0 (operand-low number)) (< (operand-low number) (operand-high number)))
        number
        (make-operand :text (format nil "~d" other)
                      :work (constantly other)
                      :low other
                      :high other))))

(defun write-shortening (writer scope indent name)
  (let* ((number (draw-new-size writer scope))
         (line (margin-line indent "Bounded::shorten(~a, ~a)" name (operand-text number))))
    (make-checked-statement
     (list line)
     (lambda (environment)
       (let ((items (read-variable environment name))
             (size (work-out-operand number environment)))
         (unless (<= size (length items))
           (fail-check line "V0410"))

         (write-variable environment name (subseq items 0 size)))))))

(defun write-copy (name indent)
  (let ((other (find-other-list name)))
    (make-simple-statement indent
                           (format nil "~a = ~a" name other)
                           (lambda (environment)
                             (write-variable environment name
                                             (read-variable environment other))))))

(defun write-helper-call (writer name indent)
  "A call of a function of the program that takes an item away or adds one."
  (if (< (draw-fraction (writer-source writer)) 0.5d0)
      (make-simple-statement
       indent
       (format nil "drop_one(~a)" name)
       (lambda (environment) (change-variable environment name #'butlast)))
      (make-simple-statement
       indent
       (format nil "add_one(~a, 7)" name)
       (lambda (environment)
         (change-variable environment
                          name
                          (lambda (items)
                            (if (< (length items) *most-items*)
                                (append items (list 7))
                                items)))))))

(defun write-growing (writer scope indent depth)
  "A statement that changes the length of a list, which has to be noted as changed."
  (let* ((source (writer-source writer))
         (name (choose source '("la" "lb"))))
    (note-changed writer name)

    (let ((way (draw-below source 12)))
      (cond
        ((< way 5) (write-append writer scope indent depth name way))
        ((= way 5) (make-take name indent))
        ((< way 8) (write-guarded-take writer scope indent depth name))
        ((= way 8) (write-clear name indent))
        ((= way 9) (write-shortening writer scope indent name))
        ((= way 10) (write-copy name indent))
        (t (write-helper-call writer name indent))))))
