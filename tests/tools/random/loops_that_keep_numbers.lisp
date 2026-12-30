;;;; Random loops that keep numbers, compared with the same steps done here. ves fmt lays out every
;;;; second program first, which writes a loop over one call as each.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(ves-loader:load-parts "pieces" "program_runs")

(defpackage :loops-that-keep-numbers
  (:use :cl :ves-base :pieces :program-runs)
  (:export #:write-program #:main))

(in-package :loops-that-keep-numbers)

(defparameter *large* '(70001 70002 351923535 65536 4096 1000003 #x12345678))
(defparameter *variables* '("a" "b" "c" "two.p" "two.q"))
(defparameter *table* '(3 1 4 1 5))
(defparameter *givens* '(0 2 5 9))
(defparameter *function-count* 10)

(defvar *word-bits* 64
  "The size of a usize on the target of the program.")

(defstruct expression
  "Compute takes the values by name."
  text
  compute)

(defstruct place
  "Where a step stands: the names that it may read and how deep it lies. Counts holds the number of
the last name that the function made."
  chance
  names
  depth
  counts)

(defun read-value (values name)
  (gethash name values))

(defun write-value (values name value)
  (setf (gethash name values) value))

(defun compute (expression values)
  (funcall (expression-compute expression) values))

(defun wrap-word (number)
  (ldb (byte *word-bits* 0) number))

(defun go-deeper (place &rest names)
  (make-place :chance (place-chance place)
              :names (append (place-names place) names)
              :depth (1+ (place-depth place))
              :counts (place-counts place)))

(defun is-chosen (place share)
  (< (draw-fraction (place-chance place)) share))

(defun choose-name (place)
  (choose (place-chance place) (place-names place)))

(defun count-name (place)
  "The number for a name that the function doesn't have yet."
  (incf (first (place-counts place))))

(defun draw-size (place share)
  "A large number for that share of the calls, else a small one."
  (if (is-chosen place share)
      (choose (place-chance place) *large*)
      (draw-below (place-chance place) 12)))

(defun draw-span (place first-limit length-limit)
  (let ((first (draw-below (place-chance place) first-limit)))
    (list first (+ first (draw-below (place-chance place) length-limit)))))

;;; Expressions

(defun draw-name-use (place)
  (let ((name (choose-name place)))
    (make-expression :text name :compute (lambda (values) (read-value values name)))))

(defun draw-constant (place level)
  (let ((number (draw-size place 0.3d0)))
    (make-expression :text (if (zerop level)
                               (write-row "~D" number)
                               (write-row "(~D as usize)" number))
                     :compute (constantly number))))

(defun make-pair-expression (control function one two)
  (make-expression :text (write-row control (expression-text one) (expression-text two))
                   :compute (lambda (values)
                              (funcall function (compute one values) (compute two values)))))

(defun draw-largest (place one two)
  (let ((least (draw-below (place-chance place) 6)))
    (if (is-chosen place 0.6d0)
        (make-expression :text (write-row "max([~D, ~A])" least (expression-text one))
                         :compute (lambda (values) (max least (compute one values))))
        (make-pair-expression "max([~A, ~A, 1])" (lambda (left right) (max left right 1))
                              one two))))

(defun draw-operation (place level kind)
  (let* ((one (draw-expression place (1+ level)))
         (two (draw-expression place (1+ level))))
    (ecase kind
      (3 (make-pair-expression "(~A +% ~A)" (lambda (left right) (wrap-word (+ left right)))
                               one two))
      (4 (make-pair-expression "min([~A, ~A, 30])" (lambda (left right) (min left right 30))
                               one two))
      (5 (make-expression :text (write-row "(~A % 7)" (expression-text one))
                          :compute (lambda (values) (mod (compute one values) 7))))
      (6 (draw-largest place one two)))))

(defun draw-expression (place &optional (level 0))
  (let ((kind (choose (place-chance place) (if (< level 2) '(0 1 2 3 4 5 6 6 6) '(0 1 2)))))
    (case kind
      ((0 1) (draw-name-use place))
      (2 (draw-constant place level))
      (t (draw-operation place level kind)))))

;;; Steps with a Maybe

(defun draw-maybe-choice (place slot)
  "The first variable gets what the slot holds."
  (let* ((name (write-row "at_~D" (count-name place)))
         (variable (first *variables*))
         (there (draw-block (go-deeper place name)))
         (missing (draw-block (go-deeper place)))
         (keep (make-row-piece (write-row "~A = ~A" variable name)
                               (lambda (values)
                                 (write-value values name (read-value values slot))
                                 (write-value values variable (read-value values slot))))))
    (add-empty-row (make-choice-piece (write-row "when ~A" slot)
                                      `((,(write-row "Some(~A)" name)
                                         ,(join-pieces (list keep there)))
                                        ("Nothing" ,missing))
                                      (lambda (values)
                                        (if (read-value values slot) 0 1))))))

(defun draw-new-maybe (place slot)
  (let ((number (draw-expression place)))
    (make-row-piece (write-row "~A = Some(~A)" slot (expression-text number))
                    (lambda (values)
                      (write-value values slot (compute number values))))))

(defun draw-maybe-step (place)
  (let ((slot (choose (place-chance place) '("slot" "spare"))))
    (cond ((and (< (place-depth place) 3) (is-chosen place 0.4d0))
           (draw-maybe-choice place slot))
          ((is-chosen place 0.3d0)
           (make-row-piece (write-row "~A = Nothing" slot)
                           (lambda (values) (write-value values slot nil))))
          (t (draw-new-maybe place slot)))))

;;; Steps that set a variable

(defun draw-record (place)
  (let* ((one (draw-expression place))
         (two (draw-expression place)))
    (make-row-piece (write-row "two = Two { p = ~A, q = ~A }"
                               (expression-text one) (expression-text two))
                    (lambda (values)
                      (let ((left (compute one values))
                            (right (compute two values)))
                        (write-value values "two.p" left)
                        (write-value values "two.q" right))))))

(defun draw-chosen-value (place variable)
  "A when that gives a constant for some numbers and an expression for the others, or the other way
round."
  (let* ((name (choose-name place))
         (span (draw-span place 9 6))
         (size (draw-size place 0.2d0))
         (constant (make-expression :text (write-row "~D" size) :compute (constantly size)))
         (number (draw-expression place 1))
         (is-constant-first (is-chosen place 0.5d0))
         (inside (if is-constant-first constant number))
         (outside (if is-constant-first number constant)))
    (destructuring-bind (first last) span
      (make-piece :rows (list (write-row "~A = when ~A {" variable name)
                              (write-row "    ~D..~D -> ~A" first last (expression-text inside))
                              (write-row "    _ -> ~A" (expression-text outside))
                              "}"
                              "")
                  :action (lambda (values)
                            (write-value values
                                         variable
                                         (compute (if (<= first (read-value values name) last)
                                                      inside
                                                      outside)
                                                  values)))))))

(defun draw-assignment (place variable)
  "A variable that would get itself gets 3."
  (let* ((drawn (draw-expression place))
         (number (if (string= (expression-text drawn) variable)
                     (make-expression :text "3" :compute (constantly 3))
                     drawn)))
    (make-row-piece (write-row "~A = ~A" variable (expression-text number))
                    (lambda (values)
                      (write-value values variable (compute number values))))))

(defun draw-setting (place variable)
  (cond ((is-chosen place 0.15d0) (draw-record place))
        ((is-chosen place 0.5d0) (draw-chosen-value place variable))
        (t (draw-assignment place variable))))

;;; Steps with blocks inside

(defparameter *signs* '(("==" . =) ("!=" . /=) ("<" . <) (">" . >)))

(defun draw-comparison (place)
  (let* ((name (choose-name place))
         (size (choose (place-chance place) *large*))
         (sign (choose (place-chance place) (mapcar #'car *signs*)))
         (compare (cdr (assoc sign *signs* :test #'string=)))
         (one (draw-block (go-deeper place)))
         (two (draw-block (go-deeper place))))
    (add-empty-row (make-choice-piece (write-row "when ~A ~A ~D" name sign size)
                                      `(("true" ,one) ("false" ,two))
                                      (lambda (values)
                                        (if (funcall compare (read-value values name) size)
                                            0
                                            1))))))

(defun draw-range-choice (place)
  (let ((name (choose-name place)))
    (destructuring-bind (first last) (draw-span place 9 6)
      (let* ((inside (draw-block (go-deeper place)))
             (outside (draw-block (go-deeper place))))
        (add-empty-row (make-choice-piece (write-row "when ~A" name)
                                          `((,(write-row "~D..~D" first last) ,inside)
                                            ("_" ,outside))
                                          (lambda (values)
                                            (if (<= first (read-value values name) last)
                                                0
                                                1))))))))

;;; Loops

(defun make-loop (counter span body)
  (destructuring-bind (first last) span
    (make-piece :rows (append (wrap-rows (write-row "for ~A in ~D..~D" counter first last)
                                         (piece-rows body))
                              '(""))
                :action (lambda (values)
                          (loop for index from first to last
                                do (write-value values counter index)
                                   (do-piece body values))))))

(defun draw-single-call (place variable counter)
  "The one call of a loop that ves fmt writes as each."
  (let ((number (draw-expression (go-deeper place counter))))
    (make-row-piece (write-row "note(~A, (~A) +% ~A)" variable (expression-text number) counter)
                    (lambda (values)
                      (write-value values
                                   variable
                                   (wrap-word (+ (compute number values)
                                                 (read-value values counter))))))))

(defun make-kept-sum (counter)
  "The first variable takes the counter into account."
  (let ((variable (first *variables*)))
    (make-row-piece (write-row "~A = (~:*~A *% 3) +% ~A" variable counter)
                    (lambda (values)
                      (write-value values
                                   variable
                                   (wrap-word (+ (* 3 (read-value values variable))
                                                 (read-value values counter))))))))

(defun draw-loop (place variable)
  (let* ((counter (write-row "at_~D" (count-name place)))
         (span (draw-span place 4 5)))
    (make-loop counter
               span
               (if (is-chosen place 0.45d0)
                   (draw-single-call place variable counter)
                   (join-pieces (list (draw-block (go-deeper place counter))
                                      (make-kept-sum counter)))))))

(defun draw-reduction (place variable)
  (let* ((number (count-name place))
         (counter (write-row "at_~D" number))
         (sum (write-row "sum_~D" number))
         (start (first (place-names place)))
         (last (draw-below (place-chance place) 5))
         (value (draw-expression (go-deeper place counter sum)))
         (name (choose-name (go-deeper place counter)))
         (wanted (draw-below (place-chance place) 6)))
    (make-piece :rows (append (wrap-rows (write-row "~A = for ~A in 0..~D, reduce ~A: usize = ~A"
                                                    variable counter last sum start)
                                         (list (write-row "when ~A {" name)
                                               (write-row "    ~D -> ~A" wanted
                                                          (expression-text value))
                                               (write-row "    _ -> ~A +% ~A" sum counter)
                                               "}"))
                              '(""))
                :action (lambda (values)
                          (loop with total = (read-value values start)
                                for index from 0 to last
                                do (write-value values counter index)
                                   (write-value values sum total)
                                   (setf total
                                         (if (= (read-value values name) wanted)
                                             (compute value values)
                                             (wrap-word (+ total index))))
                                finally (write-value values variable total))))))

;;; Blocks

(defun draw-step (place)
  (let ((kind (draw-below (place-chance place) (if (< (place-depth place) 3) 8 4)))
        (variable (choose (place-chance place) *variables*)))
    (cond ((is-chosen place 0.2d0) (draw-maybe-step place))
          ((< kind 4) (draw-setting place variable))
          ((and (= kind 4) (is-chosen place 0.5d0)) (draw-comparison place))
          ((< kind 6) (draw-range-choice place))
          ((= kind 6) (draw-loop place variable))
          (t (draw-reduction place variable)))))

(defun draw-block (place)
  (draw-pieces (draw-range (place-chance place) 1 4)
               (lambda () (draw-step place))))

;;; The program

(defparameter *head*
  '("table: [usize; 5] = [3, 1, 4, 1, 5]" ""
    "note(change x: usize, y: usize) = none {" "    x = y" "}" ""
    "type Two: record of usize {" "    p" "    q" "}" ""))

(defparameter *starts*
  '("var a: usize = 0" "var b: usize = 2" "var c: usize = given"
    "var two: Two = Two { p = 1, q = given }" "var slot: Maybe<usize> = Nothing"
    "var spare: Maybe<usize> = Some(given)"))

(defun write-table-use (result name)
  (list ""
        (write-row "~A = when ~A {" result name)
        (write-row "    0..4 -> table[~A]" name)
        (write-row "    _ -> ~A" name)
        "}"))

(defun write-slot-use (result name missing)
  (list ""
        (write-row "~A = when ~A {" result name)
        "    Some(at) -> when at {"
        "        0..4 -> table[at]"
        "        _ -> at"
        "    }"
        (write-row "    Nothing -> ~D" missing)
        "}"))

(defun list-ends ()
  (append (write-table-use "first" "a")
          (write-table-use "second" "b")
          (write-table-use "third" "two.p")
          (write-slot-use "fourth" "slot" 77)
          (write-slot-use "fifth" "spare" 78)
          '(""
            "left = (first *% 31) +% (second *% 7) +% c +% (third *% 5) +% two.q"
            "wrap(left +% (fourth *% 11) +% (fifth *% 13), u32)")))

(defun make-values (given)
  (let ((values (make-hash-table :test 'equal)))
    (loop for (name value) in `(("a" 0) ("b" 2) ("c" ,given) ("given" ,given) ("two.p" 1)
                                ("two.q" ,given) ("slot" nil) ("spare" ,given))
          do (write-value values name value))

    values))

(defun look-up (number missing)
  "What the ends of a function make of a number, or of a slot without one."
  (cond ((null number) missing)
        ((< number 5) (nth number *table*))
        (t number)))

(defun compute-result (block given)
  (let ((values (make-values given)))
    (do-piece block values)

    (flet ((use (name &optional missing)
             (look-up (read-value values name) missing)))
      (wrap-number (+ (* 31 (use "a"))
                      (* 7 (use "b"))
                      (read-value values "c")
                      (* 5 (use "two.p"))
                      (read-value values "two.q")
                      (* 11 (use "slot" 77))
                      (* 13 (use "spare" 78)))))))

(defun write-function (number block)
  (append (wrap-rows (write-row "work_~D(given: usize) = u32" number)
                     (append *starts* (piece-rows block) (list-ends)))
          '("")))

(defun write-main ()
  (wrap-rows "reactor Main"
             (append '("owns out: Stdout = stdout" "")
                     (wrap-rows "on start"
                                (append '("var names: Bounded<u8, 16> = Bounded()")
                                        (loop for number below *function-count*
                                              append (loop for given in *givens*
                                                           collect (write-call number given)))
                                        '("Bounded::append(names, 1)" "Linux::exit(0)"))))))

(defun write-call (number given)
  (write-row "Show::unsigned(out, work_~D(length(names) +% ~D))" number given))

(defun draw-function (chance)
  (draw-block (make-place :chance chance
                          :names (append *variables* '("given"))
                          :depth 0
                          :counts (list 0))))

(defun write-program (seed target)
  (let* ((*word-bits* (if (is-target-of-64-bits target) 64 32))
         (chance (make-chance seed))
         (blocks (loop repeat *function-count*
                       collect (draw-function chance))))
    (make-program :text (join-lines (append *head*
                                            (loop for block in blocks
                                                  for number from 0
                                                  append (write-function number block))
                                            (write-main)))
                  :numbers (loop for block in blocks
                                 append (loop for given in *givens*
                                              collect (compute-result block given))))))

(defun main (&key count words)
  (compare-programs #'write-program
                    :count count
                    :targets words
                    :proof "Flow"
                    :is-laid-out #'oddp))

(run-driver #'main
            :about "Tests numbers that a loop keeps. VES names the compiler."
            :options '(("--count N" :whole 20 "the number of programs for each target"))
            :words "targets such as LinuxArm64, or none for all")
