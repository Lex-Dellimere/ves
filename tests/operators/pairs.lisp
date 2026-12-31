;;;; The program that gives each operator every pair of edge values.

(in-package :operators)

(defun is-plain-arithmetic (text)
  (member text '("{x} + {y}" "{x} - {y}" "{x} * {y}") :test #'string=))

(defun write-made-line (integer-type number text)
  (let ((width (and (is-plain-arithmetic text)
                    (if (or (type-is-signed integer-type) (string= text "{x} - {y}"))
                        "i64"
                        "u64"))))
    (format nil "    made_~D~@[: ~A~] = ~A" number width (fill-form text "x" "y"))))

(defun write-calculation (integer-type)
  "The function calculate, which prints what every operator makes of x and y."
  (let ((made nil)
        (shown nil))
    (loop for form in (list-forms integer-type)
          for number from 0
          do (push (write-made-line integer-type number (form-text form)) made)
             (push (write-show-call integer-type (format nil "made_~D" number) (form-text form))
                   shown))

    (loop for form in (list-comparisons)
          for number from 0
          do (push (format nil "    test_~D = x ~A y" number (form-text form)) made)
             (push (format nil "    Show::truth(out, test_~D)" number) shown))

    (format nil "calculate(change out: Stdout, x: ~A, y: ~A) = none {
~{~A~^~%~}
    Show::line(out)
}

"
            (type-name integer-type)
            (type-name integer-type)
            (append (reverse made) (list "") (reverse shown)))))

(defun write-pair-row (forms left right)
  (format nil "~{~A ~}"
          (loop for form in forms
                collect (funcall (form-act form) left right))))

(defun write-pairs (programs integer-type)
  (let* ((edges (list-edges integer-type))
         (forms (append (list-forms integer-type) (list-comparisons)))
         (body "        each(values, (x) -> each(values, (y) -> calculate(out, x, y)))"))
    (save-program programs (format nil "pairs_~A" (type-name integer-type))
                  :source (format nil "~A~A"
                                  (write-calculation integer-type)
                                  (write-main (length edges) integer-type body))
                  :arguments edges
                  :rows (loop for left in edges
                              append (loop for right in edges
                                           collect (write-pair-row forms left right))))))
