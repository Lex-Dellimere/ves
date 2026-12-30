;;;; Random loops that hand numbers, cases and records from one round to the next, compared with the
;;;; same steps done here.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(ves-loader:load-parts "pieces" "program_runs")

(defpackage :values-between-rounds
  (:use :cl :ves-base :pieces :program-runs)
  (:export #:write-program #:main))

(in-package :values-between-rounds)

(defparameter *function-count* 8)
(defparameter *inputs* '(0 3 1000))

(defstruct expression
  "Compute takes the values by name."
  text
  compute)

(defstruct form
  "One way to hold a value. Reading is the text that makes a number of a name, and number does the
same to the value."
  name
  type
  reading
  number)

(defstruct holder
  "A name of the function with its form and the expression that it starts with."
  name
  form
  start
  (is-changed nil))

(defstruct parts
  "What a function works with."
  chance
  holders
  (loop-count 0))

(defun read-value (values name)
  (gethash name values))

(defun write-value (values name value)
  (setf (gethash name values) value))

(defun compute (expression values)
  (funcall (expression-compute expression) values))

;;; Forms

(defun convert-kind (held)
  (destructuring-bind (name . number) held
    (cond ((string= name "Small") number)
          ((string= name "Wide") (wrap-number (1+ number)))
          (t 7))))

(defun convert-pair (held)
  (wrap-number (+ (* 3 (car held)) (cdr held))))

(defparameter *forms*
  (list (make-form :name "number" :type "u32" :reading "~A" :number #'identity)
        (make-form :name "maybe" :type "Maybe<u32>" :reading "of_maybe(~A)"
                   :number (lambda (held) (or held 5)))
        (make-form :name "kind" :type "Kind" :reading "of_kind(~A)" :number #'convert-kind)
        (make-form :name "pair" :type "Pair" :reading "of_pair(~A)" :number #'convert-pair)))

(defun write-reading (holder)
  (write-row (form-reading (holder-form holder)) (holder-name holder)))

(defun read-number (holder values)
  (funcall (form-number (holder-form holder)) (read-value values (holder-name holder))))

;;; Expressions

(defun draw-counter-use (chance counters factor)
  (let ((name (choose chance counters)))
    (choose chance
            (list (make-expression :text name
                                   :compute (lambda (values) (read-value values name)))
                  (make-expression :text (write-row "(~A *% ~D)" name factor)
                                   :compute (lambda (values)
                                              (wrap-number (* factor (read-value values name)))))
                  (make-expression :text (write-row "(~A +% ~D)" name factor)
                                   :compute (lambda (values)
                                              (wrap-number
                                               (+ factor (read-value values name)))))))))

(defun draw-reading (parts)
  (let ((holder (choose (parts-chance parts) (parts-holders parts))))
    (make-expression :text (write-reading holder)
                     :compute (lambda (values) (read-number holder values)))))

(defun draw-start (chance factor way)
  "A number that needs no name but the parameter."
  (if (< way 0.6d0)
      (draw-counter-use chance '("given") factor)
      (make-expression :text (write-row "~D" factor) :compute (constantly factor))))

(defun draw-number (parts counters)
  "A list of counters that is :start stands for the start of the function."
  (let* ((chance (parts-chance parts))
         (factor (draw-range chance 1 40))
         (way (draw-fraction chance)))
    (cond ((eq counters :start) (draw-start chance factor way))
          ((and (< way 0.6d0) counters) (draw-counter-use chance counters factor))
          ((< way 0.75d0)
           (make-expression :text (write-row "~D" factor) :compute (constantly factor)))
          ((< way 0.85d0)
           (make-expression :text "total"
                            :compute (lambda (values) (read-value values "total"))))
          (t (draw-reading parts)))))

(defun draw-maybe (chance number)
  (choose chance
          (list (make-expression :text (write-row "Some(~A)" (expression-text number))
                                 :compute (expression-compute number))
                (make-expression :text "Nothing" :compute (constantly nil)))))

(defun draw-kind (chance number)
  (let ((text (expression-text number)))
    (choose chance
            (list (make-expression :text (write-row "Small(wrap(~A, u8))" text)
                                   :compute (lambda (values)
                                              (cons "Small"
                                                    (ldb (byte 8 0) (compute number values)))))
                  (make-expression :text (write-row "Wide(~A)" text)
                                   :compute (lambda (values)
                                              (cons "Wide" (compute number values))))
                  (make-expression :text "Empty" :compute (constantly '("Empty" . 0)))))))

(defun make-pair (left right)
  (make-expression :text (write-row "Pair { left = ~A, right = wrap(~A, u16) }"
                                    (expression-text left) (expression-text right))
                   :compute (lambda (values)
                              (cons (compute left values)
                                    (ldb (byte 16 0) (compute right values))))))

(defun draw-fresh (parts form counters)
  "A value for a name of that form."
  (let ((number (draw-number parts counters))
        (name (form-name form)))
    (cond ((string= name "maybe") (draw-maybe (parts-chance parts) number))
          ((string= name "kind") (draw-kind (parts-chance parts) number))
          ((string= name "pair") (make-pair number (draw-number parts counters)))
          (t number))))

;;; Steps

(defun draw-sum (parts)
  (let ((number (draw-reading parts))
        (factor (choose (parts-chance parts) '(1 3 31))))
    (make-row-piece (write-row "total = (total *% ~D) +% ~A" factor (expression-text number))
                    (lambda (values)
                      (write-value values
                                   "total"
                                   (wrap-number (+ (* factor (read-value values "total"))
                                                   (compute number values))))))))

(defun make-assignment (name expression)
  (make-row-piece (write-row "~A = ~A" name (expression-text expression))
                  (lambda (values)
                    (write-value values name (compute expression values)))))

(defun list-alike (parts holder)
  "The other names of the same form."
  (loop for other in (parts-holders parts)
        when (and (eq (holder-form other) (holder-form holder))
                  (not (eq other holder)))
          collect other))

(defun draw-change (parts counters holder)
  (let ((chance (parts-chance parts))
        (alike (list-alike parts holder)))
    (setf (holder-is-changed holder) t)

    (if (and alike (< (draw-fraction chance) 0.35d0))
        (let ((other (holder-name (choose chance alike))))
          (make-assignment (holder-name holder)
                           (make-expression :text other
                                            :compute (lambda (values)
                                                       (read-value values other)))))
        (make-assignment (holder-name holder)
                         (draw-fresh parts (holder-form holder) counters)))))

(defun draw-single-round (parts counters)
  "A step that is done in one round alone."
  (let* ((counter (choose (parts-chance parts) counters))
         (wanted (draw-below (parts-chance parts) 4))
         (step (draw-step parts counters 2)))
    (make-piece :rows (wrap-rows (write-row "when ~A" counter)
                                 (append (wrap-rows (write-row "~D ->" wanted) (piece-rows step))
                                         '("_ -> none")))
                :action (lambda (values)
                          (when (= (read-value values counter) wanted)
                            (do-piece step values))))))

(defun draw-step (parts counters depth)
  (let ((way (draw-fraction (parts-chance parts))))
    (if (< way 0.32d0)
        (draw-sum parts)
        (let ((holder (choose (parts-chance parts) (parts-holders parts))))
          (cond ((or (< way 0.8d0) (> depth 1)) (draw-change parts counters holder))
                ((< way 0.9d0) (draw-single-round parts counters))
                (t (draw-loop parts counters (1+ depth))))))))

(defun draw-loop (parts counters depth)
  (let* ((chance (parts-chance parts))
         (counter (write-row "at~D" (incf (parts-loop-count parts))))
         (first (choose chance '(0 0 1 5)))
         (last (+ first (choose chance '(1 2 3 5))))
         (body (draw-pieces (choose chance '(1 2 2 3 4))
                            (lambda ()
                              (draw-step parts (append counters (list counter)) depth)))))
    (make-piece :rows (wrap-rows (write-row "for ~A in ~D..~D" counter first last)
                                 (append (piece-rows body)
                                         (list (write-row "_ = ~A" counter))))
                :action (lambda (values)
                          (loop for index from first to last
                                do (write-value values counter index)
                                   (do-piece body values))))))

;;; Functions

(defun list-holders ()
  "Three names for each form."
  (loop for form in *forms*
        append (loop for index from 1 to 3
                     collect (make-holder :name (write-row "~A~D" (form-name form) index)
                                          :form form))))

(defun draw-parts (chance)
  (let* ((count (choose chance '(1 2 3 4)))
         (parts (make-parts :chance chance
                            :holders (choose-some chance (list-holders) count))))
    (dolist (holder (parts-holders parts))
      (setf (holder-start holder) (draw-fresh parts (holder-form holder) :start)))

    parts))

(defun draw-loops (parts)
  (draw-pieces (choose (parts-chance parts) '(1 1 2))
               (lambda () (draw-loop parts '() 0))))

(defun write-start (holder)
  (write-row "~A~A: ~A = ~A"
             (if (holder-is-changed holder) "var " "")
             (holder-name holder)
             (form-type (holder-form holder))
             (expression-text (holder-start holder))))

(defun write-function (number parts loops)
  (append (wrap-rows (write-row "work_~D(given: u32) = u32" number)
                     (append '("var total: u32 = given")
                             (mapcar #'write-start (parts-holders parts))
                             (piece-rows loops)
                             (loop for holder in (parts-holders parts)
                                   collect (write-row "total = (total *% 31) +% ~A"
                                                      (write-reading holder)))
                             '("total")))
          '("")))

(defun make-values (parts given)
  (let ((values (make-hash-table :test 'equal)))
    (write-value values "given" given)
    (write-value values "total" given)

    (dolist (holder (parts-holders parts))
      (write-value values (holder-name holder) (compute (holder-start holder) values)))

    values))

(defun compute-result (parts loops given)
  (let ((values (make-values parts given)))
    (do-piece loops values)

    (loop with total = (read-value values "total")
          for holder in (parts-holders parts)
          do (setf total (wrap-number (+ (* 31 total) (read-number holder values))))
          finally (return total))))

;;; The program

(defparameter *types*
  '("type Kind: choice -> u8 {" "    Small: u8" "    Wide: u32" "    Empty" "}" ""
    "type Pair: record {" "    left: u32" "    right: u16" "}" ""))

(defparameter *readers*
  '(("of_maybe(" "of_maybe(held: Maybe<u32>) = u32 {" "    when held {"
     "        Some(number) -> number" "        Nothing -> 5" "    }" "}" "")
    ("of_kind(" "of_kind(held: Kind) = u32 {" "    when held {" "        Small(number) -> number"
     "        Wide(number) -> number +% 1" "        Empty -> 7" "    }" "}" "")
    ("of_pair(" "of_pair(held: Pair) = u32 {" "    (held.left *% 3) +% held.right" "}" ""))
  "The start of a call, and the function.")

(defparameter *say*
  '("say(change out: Stdout, value: u32) = none {" "    Show::unsigned(out, value)"
    "    Show::words(out, \" \")" "}" ""))

(defun list-needed-readers (rows)
  (loop for (call . function) in *readers*
        when (some (lambda (row) (contains call row)) rows)
          append function))

(defun write-main ()
  (wrap-rows "reactor Main"
             (append '("owns out: Stdout = stdout" "var zero: u32 = 0" "")
                     (wrap-rows "on start"
                                (append (loop for number below *function-count*
                                              append (loop for given in *inputs*
                                                           collect (write-row
                                                                    "say(out, work_~D(zero +% ~D))"
                                                                    number given)))
                                        '("zero = 1" "Linux::exit(0)"))))))

(defun write-program (seed target)
  (declare (ignore target))

  (let* ((chance (make-chance seed))
         (functions (loop repeat *function-count*
                          collect (let ((parts (draw-parts chance)))
                                    (list parts (draw-loops parts)))))
         (rows (loop for (parts loops) in functions
                     for number from 0
                     append (write-function number parts loops))))
    (make-program :text (join-lines (append *types*
                                            (list-needed-readers rows)
                                            *say*
                                            rows
                                            (write-main)))
                  :numbers (loop for (parts loops) in functions
                                 append (loop for given in *inputs*
                                              collect (compute-result parts loops given))))))

(defun main (&key count words)
  (compare-programs #'write-program :count count :targets words))

(run-driver #'main
            :about "Tests what a loop hands to its next round. VES names the compiler."
            :options '(("--count N" :whole 200 "the number of programs for each target"))
            :words "targets such as LinuxArm64, or none for all")
