;;;; The tests and the rows of a when that give a function its next total.

(defpackage :moved-rows
  (:use :cl :ves-base/seeded-random :numbers-model :moved-operations)
  (:import-from :numbers-text #:print-literal)
  (:export #:scope #:make-scope #:scope-source #:scope-base #:scope-made #:scope-near
           #:write-rows #:write-term #:add-to))

(in-package :moved-rows)

(defstruct scope
  "What the rows of one function may read."
  source
  base
  made
  near)

(defun find-comparison (mark)
  (cond ((string= mark "<") #'<)
        ((string= mark "<=") #'<=)
        ((string= mark ">") #'>)
        ((string= mark ">=") #'>=)
        ((string= mark "==") #'=)
        (t #'/=)))

(defun write-written-side (scope one)
  "A written number at or next to an end, within the range of the other side."
  (let* ((source (scope-source scope))
         (drawn (choose source (append (scope-near scope)
                                       (list 0 1 -1 5 100 127 128 255 256
                                             (part-low one) (part-high one)))))
         (away (choose source '(-1 0 1)))
         (number (limit-number (+ drawn away) (part-low one) (part-high one))))
    (make-part :text (print-literal number (find-whole-kind "i64"))
               :work (constantly number)
               :low number
               :high number)))

(defun write-condition (scope)
  "The text of a test and the function that works it out."
  (let* ((source (scope-source scope))
         (base (scope-base scope))
         (made (scope-made scope))
         (marks '("<" "<=" ">" ">=" "==" "!="))
         (one (choose source (append base base made)))
         (two nil))
    (if (< (draw-fraction source) 0.6d0)
        (setf two (choose source (or (remove one base) made)))
        (progn
          (setf two (write-written-side scope one))
          (when (or (member one base) (starts-with-wrap (part-text one)))
            (setf marks (list-open-marks (part-low one) (part-high one) (part-low two))))))

    (let ((mark (choose source marks)))
      (values (format nil "~a ~a ~a" (part-text one) mark (part-text two))
              (work-both (find-comparison mark) one two)))))

(defun starts-with-wrap (text)
  (eql (search "wrap(" text) 0))

(defun write-term (source operation)
  "A multiple of an operation as i64."
  (let ((factor (choose source '(1 3 1000))))
    (values (format nil "wrap(~a, i64) *% ~d" (part-text operation) factor)
            (lambda (values)
              (* (cut-bits (run-part operation values) 64 t) factor)))))

(defun add-to (total values number)
  (cut-bits (+ (gethash total values) number) 64 t))

(defun write-test-rows (scope total depth)
  (multiple-value-bind (text test) (write-condition scope)
    (multiple-value-bind (one-text one) (write-rows scope total (1- depth))
      (multiple-value-bind (two-text two) (write-rows scope total (1- depth))
        (values (format nil "(when ~a {~%            true -> ~a~%            false -> ~a~%~
                             ~8t})"
                        text one-text two-text)
                (lambda (values)
                  (funcall (if (funcall test values) one two) values)))))))

(defun write-range-rows (scope total)
  (let* ((source (scope-source scope))
         (one (choose source (scope-base scope)))
         (drawn (choose source (append (scope-near scope) '(9 100 0))))
         (cut (limit-number drawn (part-low one) (1- (part-high one)))))
    (multiple-value-bind (below-text below) (write-rows scope total 0)
      (multiple-value-bind (above-text above) (write-rows scope total 0)
        (values (format nil "(when ~a {~%            ~d..~d -> ~a~%            ~d..~d -> ~a~%~
                             ~8t})"
                        (part-text one)
                        (part-low one) cut below-text
                        (1+ cut) (part-high one) above-text)
                (lambda (values)
                  (funcall (if (<= (run-part one values) cut) below above) values)))))))

(defun write-rows (scope total depth)
  "An expression that gives the next total: its text and its work."
  (let ((source (scope-source scope)))
    (cond
      ((and (plusp depth) (< (draw-fraction source) 0.8d0))
       (write-test-rows scope total depth))
      ((and (plusp depth) (< (draw-fraction source) 0.5d0))
       (write-range-rows scope total))
      (t
       (multiple-value-bind (text work)
           (write-term source (choose source (or (scope-made scope) (scope-base scope))))
         (values (format nil "~a +% ~a" total text)
                 (lambda (values)
                   (add-to total values (funcall work values)))))))))

