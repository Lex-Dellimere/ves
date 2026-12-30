;;;; Random functions with f32 and f64 in loops, rows, lists and calls, compared with a model.

(defpackage :floats
  (:use :cl :ves-base/seeded-random :more-random :routines :steps
        :floats-model :floats-helpers :floats-numbers)
  (:export #:*targets* #:write-program))

(in-package :floats)

(defparameter *targets*
  #("LinuxThumb" "LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxThumb" "LinuxRISCV32"))

(defparameter *function-count* 4)

(defparameter *arguments* '(0 3 70001 #xFFFFFFFF))

(defparameter *step-makers*
  '((draw-set-float . 34) (draw-set-whole . 8) (draw-set-item . 14) (draw-branch . 14)
    (draw-add-item . 8) (draw-swap . 6) (draw-mix . 4)))

;; The names that a function declares. Types and starts are alists in the order of the names,
;; and a start gives the first value out of n.
(defstruct variables
  types
  starts
  lists
  (changed '()))

;; What the statements of one function are drawn with.
(defstruct writer
  source
  maker
  variables
  (made 0)
  is-long)

(defstruct float-function
  name
  variables
  steps)

(defun as-signed (number)
  (if (logbitp 31 number)
      (- number (ash 1 32))
      number))

(defun widen-unsigned (number)
  (logior (ash number 32) (logand (* number 77) #xFFFFFFFF)))

(defun widen-signed (number)
  (* (as-signed number) 3000000001))

(defparameter *whole-starts*
  (list (list "i32" "wrap(n, i32)" #'as-signed)
        (list "u64" "((n as u64) << 32) | (n *% 77)" #'widen-unsigned)
        (list "i64" "(wrap(n, i32) as i64) * 3000000001" #'widen-signed)))

(defun make-float-start (source type)
  "The start of a number with a point, out of n."
  (let* ((text (choose source *literals*))
         (times (written-value text type)))
    (make-expression
     :text (format nil "clamp((n as ~a) * ~a, ~a)" type text type)
     :work (lambda (number)
             (convert-number (* (convert-number number type) times) type)))))

(defun make-whole-start (type)
  (destructuring-bind (text work) (rest (assoc type *whole-starts* :test #'string=))
    (make-expression :text text :work work)))

(defun draw-point-types (source)
  (let ((count (choose-one-of source 2 3 4 6 10)))
    (append (list "f32" "f64")
            (loop repeat (- count 2)
                  collect (choose-one-of source "f32" "f32" "f64")))))

(defun declare-numbers (source)
  "The types and the starts of the numbers of a function."
  (let* ((points (loop for type in (draw-point-types source)
                       for at from 0
                       collect (cons (format nil "point~d" at) type)))
         (point-starts (loop for (name . type) in points
                             collect (cons name (make-float-start source type))))
         (wide (choose-some source '("u64" "i64") (choose-one-of source 0 1 2)))
         (wholes (loop for type in (cons "i32" wide)
                       collect (cons (format nil "whole_~a" type) type)))
         (whole-starts (loop for (name . type) in wholes
                             collect (cons name (make-whole-start type)))))
    (make-variables :types (append points wholes)
                    :starts (append point-starts whole-starts))))

(defun draw-lists (source)
  (let ((count (choose-one-of source 1 2 2)))
    (loop for name in (subseq '("left" "right") 0 count)
          collect (cons name (choose source (cons "f32" *shape-names*))))))

(defun draw-float-name (writer &optional wanted-type)
  "A number with a point, which the statement then changes, and its type."
  (let* ((types (variables-types (writer-variables writer)))
         (fitting (loop for (name . type) in types
                        when (and (is-float-type type)
                                  (or (null wanted-type) (string= type wanted-type)))
                          collect name))
         (name (choose (writer-source writer) fitting)))
    (values name (rest (assoc name types :test #'string=)))))

(defun mark-changed (writer name)
  (pushnew name (variables-changed (writer-variables writer)) :test #'string=))

(defun make-set-name (writer name number)
  (mark-changed writer name)

  (make-statement :lines (list (format nil "~a = ~a" name (expression-text number)))
                  :work (lambda (given)
                          (setf (gethash name given) (work-out number given)))))

(defun draw-set-float (writer names depth)
  (declare (ignore depth))

  (multiple-value-bind (name type) (draw-float-name writer)
    (make-set-name writer
                   name
                   (draw-number (writer-maker writer)
                                type
                                names
                                (choose-one-of (writer-source writer) 1 2 3)))))

(defun draw-set-whole (writer names depth)
  (declare (ignore depth))

  (let* ((source (writer-source writer))
         (types (variables-types (writer-variables writer)))
         (name (choose source (loop for (name . type) in types
                                    when (is-whole-type type)
                                      collect name)))
         (type (rest (assoc name types :test #'string=)))
         (number (draw-number (writer-maker writer)
                              (choose-one-of source "f32" "f64")
                              names
                              1)))
    (make-set-name writer
                   name
                   (make-expression
                    :text (format nil "clamp(~a, ~a)" (expression-text number) type)
                    :work (lambda (given)
                            (convert-number (work-out number given) type))))))

(defun draw-list-of (writer)
  "The name of a list and the type of its items."
  (let ((lists (variables-lists (writer-variables writer))))
    (assoc (choose (writer-source writer) (mapcar #'car lists)) lists :test #'string=)))

(defun draw-set-item (writer names depth)
  (declare (ignore depth))

  (destructuring-bind (name . type) (draw-list-of writer)
    (let* ((index (draw-index (writer-maker writer) names))
           (item (draw-item (writer-maker writer) type names)))
      (mark-changed writer name)

      (make-statement
       :lines (list (format nil "~a[~a] = ~a"
                            name (expression-text index) (expression-text item)))
       :work (lambda (given)
               (let ((place (work-out index given)))
                 (setf (aref (gethash name given) place) (work-out item given))))))))

(defun print-branch (test yes no)
  (append (list (format nil "when ~a {" (expression-text test))
                "    true -> {"
                (indent-lines (statement-lines yes) 2)
                "    }")
          (if no
              (list "    false -> {" (indent-lines (statement-lines no) 2) "    }" "}")
              (list "    false -> none" "}"))))

(defun draw-branch (writer names depth)
  (declare (ignore depth))

  (let* ((test (draw-test (writer-maker writer) names))
         (yes (draw-step writer names 2))
         (no (when (< (draw-fraction (writer-source writer)) 0.6d0)
               (draw-step writer names 2))))
    (make-statement :lines (print-branch test yes no)
                    :work (lambda (given)
                            (cond
                              ((work-out test given) (funcall (statement-work yes) given))
                              (no (funcall (statement-work no) given)))))))

(defun add-to-sum (given times item)
  (setf (gethash "sum" given)
        (logand (+ (* (gethash "sum" given) times) item) #xFFFFFFFF)))

(defun draw-add-item (writer names depth)
  (declare (ignore depth))

  (destructuring-bind (name . type) (draw-list-of writer)
    (let* ((index (draw-index (writer-maker writer) names))
           (shape (find-shape type))
           (times (choose-one-of (writer-source writer) 1 3 31)))
      (make-statement
       :lines (list (format nil "sum = (sum *% ~d) +% ~a(~a[~a])"
                            times (shape-helper shape) name (expression-text index)))
       :work (lambda (given)
               (let ((item (aref (gethash name given) (work-out index given))))
                 (add-to-sum given times (funcall (shape-mix shape) item))))))))

(defun make-swap-work (near far by)
  (lambda (given)
    (let ((more (work-out by given))
          (held (gethash near given)))
      (setf (gethash near given) (convert-number (gethash far given) "f32"))
      (setf (gethash far given) (convert-number (+ held more) "f64")))))

(defun draw-swap (writer names depth)
  (declare (ignore depth))

  (let* ((near (draw-float-name writer "f32"))
         (far (draw-float-name writer "f64"))
         (by (draw-number (writer-maker writer) "f32" names 1))
         (held-name (format nil "by~d" (incf (writer-made writer)))))
    (mark-changed writer near)
    (mark-changed writer far)

    (make-statement :lines (list (format nil "~a: f32 = ~a" held-name (expression-text by))
                                 (format nil "two_steps(~a, ~a, ~a)" near far held-name))
                    :work (make-swap-work near far by))))

(defun draw-mix (writer names depth)
  (declare (ignore names depth))

  (multiple-value-bind (name type) (draw-float-name writer)
    (let ((shape (find-shape type)))
      (make-statement
       :lines (list (format nil "sum = sum ^ ~a(~a)" (shape-helper shape) name))
       :work (lambda (given)
               (setf (gethash "sum" given)
                     (logxor (gethash "sum" given)
                             (funcall (shape-mix shape) (gethash name given)))))))))

(defun draw-step (writer names depth)
  (let ((makers (if (< depth 2)
                    (append *step-makers* '((draw-loop . 14)))
                    *step-makers*)))
    (funcall (choose-weighted (writer-source writer) makers) writer names depth)))

(defun draw-early (writer names)
  "A value at the start of a round, which the round may read, and its name with its type."
  (let* ((source (writer-source writer))
         (type (choose-one-of source "f32" "f64"))
         (number (draw-number (writer-maker writer) type names (choose-one-of source 1 2)))
         (name (format nil "early~d" (incf (writer-made writer)))))
    (values (make-statement
             :lines (list (format nil "~a: ~a = ~a" name type (expression-text number)))
             :work (lambda (given)
                     (setf (gethash name given) (work-out number given))))
            (cons name type))))

(defun draw-round (writer names depth)
  "The statements of a round and the names at its end."
  (let* ((source (writer-source writer))
         (counts (if (and (writer-is-long writer) (= depth 0))
                     '(6 9 14 20)
                     '(1 2 3 4 5)))
         (early-steps (loop repeat (choose-one-of source 0 0 2 4 7)
                            collect (multiple-value-bind (step entry) (draw-early writer names)
                                      (setf names (append names (list entry)))
                                      step)))
         (steps (loop repeat (choose source counts)
                      collect (draw-step writer names (1+ depth)))))
    (values (append early-steps steps) names)))

(defun make-loop-work (name last-round steps)
  (lambda (given)
    (loop for at from 0 to last-round
          do (setf (gethash name given) at)
             (run-statements steps given))))

(defun draw-loop (writer names depth)
  (let* ((name (format nil "at~d" (incf (writer-made writer))))
         (last-round (choose-one-of (writer-source writer) 1 2 3 6)))
    (multiple-value-bind (steps inner-names)
        (draw-round writer (append names (list (cons name "at"))) depth)
      (let ((lines (append (list-lines steps)
                           (loop for (inner-name) in (nthcdr (length names) inner-names)
                                 collect (format nil "_ = ~a" inner-name)))))
        (make-statement
         :lines (list (format nil "for ~a in 0..~d {" name last-round)
                      (indent-lines lines 1)
                      "}")
         :work (make-loop-work name last-round steps))))))

(defun write-function (source name)
  (let* ((variables (declare-numbers source))
         (lists (draw-lists source))
         (writer (make-writer :source source
                              :maker (make-maker :source source :lists lists)
                              :variables variables
                              :is-long (< (draw-fraction source) 0.15d0)))
         (names (cons (cons "n" "u32") (variables-types variables))))
    (setf (variables-lists variables) lists)

    (make-float-function :name name
                         :variables variables
                         :steps (loop repeat (choose-one-of source 1 1 2)
                                      collect (draw-loop writer names 0)))))

(defun print-mixed (name type)
  "The bits of a number of the type, as a u32."
  (cond
    ((is-float-type type) (format nil "~a(~a)" (shape-helper (find-shape type)) name))
    ((string= type "i32") (format nil "wrap(~a, u32)" name))
    (t (format nil "wrap(~a ^ (~a >> 32), u32)" name name))))

(defun work-out-mixed (value type)
  (cond
    ((is-float-type type) (funcall (shape-mix (find-shape type)) value))
    ((string= type "i32") (logand value #xFFFFFFFF))
    (t (mix-wide value))))

(defun print-var-keyword (variables name)
  (if (member name (variables-changed variables) :test #'string=)
      "var "
      ""))

(defun print-declarations (variables)
  (append
   (loop for (name . type) in (variables-types variables)
         for (nil . start) in (variables-starts variables)
         collect (format nil "~a~a: ~a = ~a"
                         (print-var-keyword variables name) name type (expression-text start)))
   (loop for (name . type) in (variables-lists variables)
         for items = (make-list 4 :initial-element (shape-text (find-shape type)))
         collect (format nil "~a~a: [~a; 4] = [~{~a~^, ~}]"
                         (print-var-keyword variables name) name type items))))

(defun print-sums (variables)
  (append
   (loop for (name . type) in (variables-types variables)
         collect (format nil "sum = (sum *% 31) +% ~a" (print-mixed name type)))
   (loop for (name . type) in (variables-lists variables)
         collect (format nil "sum = reduce(~a, sum, (total, item) -> (total *% 31) +% ~a(item))"
                         name (shape-helper (find-shape type))))))

(defun print-function (function)
  (let* ((variables (float-function-variables function))
         (lines (append (list "var sum: u32 = n")
                        (print-declarations variables)
                        (list-lines (float-function-steps function))
                        (print-sums variables)
                        (list "sum"))))
    (format nil "~a(n: u32) = u32 {~%~a~%}~%~%"
            (float-function-name function) (indent-lines lines 1))))

(defun make-start-state (variables number)
  (let ((given (make-hash-table :test #'equal)))
    (setf (gethash "n" given) number)
    (setf (gethash "sum" given) number)

    (loop for (name . start) in (variables-starts variables)
          do (setf (gethash name given) (work-out start number)))

    (loop for (name . type) in (variables-lists variables)
          do (setf (gethash name given)
                   (make-array 4 :initial-element (shape-value (find-shape type)))))

    given))

(defun add-up (variables given)
  "The sum of the bits of every number at the end of a function."
  (loop for (name . type) in (variables-types variables)
        do (add-to-sum given 31 (work-out-mixed (gethash name given) type)))

  (loop for (name . type) in (variables-lists variables)
        do (loop for item across (gethash name given)
                 do (add-to-sum given 31 (funcall (shape-mix (find-shape type)) item))))

  (gethash "sum" given))

(defun work-out-function (function number)
  (let* ((variables (float-function-variables function))
         (given (make-start-state variables number)))
    (run-statements (float-function-steps function) given)

    (add-up variables given)))

(defun print-call-lines (function number)
  (let ((made (format nil "~a_~d" (float-function-name function) number)))
    (list (format nil "~a = ~a(z +% ~d)" made (float-function-name function) number)
          (format nil "Log::info(\"~a {~a}\")" made made))))

(defun print-text (functions)
  (let ((text (add-used-helpers (format nil "~{~a~}" (mapcar #'print-function functions))))
        (lines (cons "z = Atomic::read(zero)"
                     (loop for function in functions
                           append (loop for number in *arguments*
                                        append (print-call-lines function number))))))
    (format nil "zero: atomic u32 = 0~%~%~a~a" text (print-reactor lines))))

(defun list-wanted (functions)
  (loop for function in functions
        append (loop for number in *arguments*
                     collect (format nil "~a_~d ~d"
                                     (float-function-name function)
                                     number
                                     (work-out-function function number)))))

(defun write-program (seed)
  "An operation of the model that leaves the range of a double gives an infinity."
  (sb-int:with-float-traps-masked (:overflow :invalid :inexact :underflow :divide-by-zero)
    (let* ((source (make-chance (format nil "floats ~d" seed)))
           (proof (choose-one-of source "Flow" "Errors"))
           (functions (loop for at below *function-count*
                            collect (write-function source (format nil "function~d" at)))))
      (make-program :text (print-text functions)
                    :wanted (list-wanted functions)
                    :proof proof))))
