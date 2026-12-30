;;;; Random loops that keep an index into a view. The same steps are done here, which finds each
;;;; index outside of its view, and no such program may pass the check.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(ves-loader:load-parts "pieces" "program_runs")

(defpackage :indexes-behind-loops
  (:use :cl :ves-base :pieces :program-runs)
  (:export #:write-program #:main))

(in-package :indexes-behind-loops)

(defparameter *lists*
  '((() (4)) ((3) ()) ((3) (1 9 2)) ((1 5 2) (7)) ((3 1 4 1 5 9 2 6) (2 7 1)) ((1 1) (6 6 6 6 6)))
  "What the two views of the function hold in each call.")

(defparameter *known-refusals* '("V0504" "V0413" "V0214"))

;;; The values of a run

(defun read-value (values name)
  (gethash name values))

(defun write-value (values name value)
  (setf (gethash name values) value))

(defun read-item (values view index)
  "An index outside of the view ends the run."
  (let ((items (read-value values view)))
    (if (< index (length items))
        (nth index items)
        (throw 'outside nil))))

;;; Statements

(defun compute-given (values given)
  (cond ((string= given "0") 0)
        ((ends-with " + 1" given) (1+ (read-value values (cut-ending " + 1" given))))
        (t (read-value values given))))

(defun draw-given (chance counters)
  "What a name gets, mostly a counter of a loop around it."
  (let ((next (and counters
                   (< (draw-fraction chance) 0.3d0)
                   (list (format nil "~A + 1" (first (last counters)))))))
    (choose chance (append (loop repeat 4 append counters)
                           '("a" "b" "0")
                           next))))

(defun draw-assignment (chance counters name)
  (let* ((drawn (draw-given chance counters))
         (given (if (string= drawn name) "0" drawn)))
    (make-row-piece (write-row "~A = ~A" name given)
                    (lambda (values)
                      (write-value values name (compute-given values given))))))

(defun draw-use (chance name)
  (let ((view (choose chance '("items" "items" "two"))))
    (make-row-piece (write-row "total = total +% ~A[~A]" view name)
                    (lambda (values)
                      (write-value values
                                   "total"
                                   (wrap-number (+ (read-value values "total")
                                                   (read-item values
                                                              view
                                                              (read-value values name)))))))))

(defun draw-comparison (chance counters depth)
  (let* ((counter (first (last counters)))
         (size (draw-below chance 6))
         (above (draw-statement chance counters (1+ depth)))
         (below (draw-statement chance counters (1+ depth))))
    (add-empty-row (make-choice-piece (write-row "when ~A > ~D" counter size)
                                      `(("true" ,above) ("false" ,below))
                                      (lambda (values)
                                        (if (> (read-value values counter) size) 0 1))))))

(defun draw-statement (chance counters depth)
  (let ((kind (draw-fraction chance))
        (name (choose chance '("a" "b"))))
    (cond ((or (< kind 0.45d0) (null counters)) (draw-assignment chance counters name))
          ((< kind 0.6d0) (draw-use chance name))
          ((or (< kind 0.9d0) (> depth 1)) (draw-comparison chance counters depth))
          (t (draw-loop chance counters (1+ depth))))))

(defun write-loop-head (counter view first by-item)
  (if by-item
      (write-row "for (~A, _) in enumerate(~A)" counter view)
      (write-row "for ~A in ~D..(length(~A) - 1)" counter first view)))

(defun draw-loop (chance counters depth)
  (let* ((counter (write-row "at_~D_~D" depth (draw-below chance 1000000)))
         (first (choose chance '(0 0 1)))
         (view (choose chance '("items" "items" "two")))
         (by-item (and (< (draw-fraction chance) 0.25d0)
                       (zerop first)))
         (body (draw-pieces (draw-range chance 1 4)
                            (lambda ()
                              (draw-statement chance (append counters (list counter)) depth)))))
    (make-piece :rows (append (wrap-rows (write-loop-head counter view first by-item)
                                         (piece-rows body))
                              '(""))
                :action (lambda (values)
                          (loop for index from first below (length (read-value values view))
                                do (write-value values counter index)
                                   (do-piece body values))))))

;;; The program

(defstruct function-parts
  "Guard says whether the function returns 0 for an empty view. Last is the name that it reads at
the end."
  guard
  start
  loops
  last)

(defun draw-function (chance)
  (let ((guard (< (draw-fraction chance) 0.7d0))
        (start (choose chance '(0 0 0 1))))
    (make-function-parts :guard guard
                         :start start
                         :loops (loop repeat (draw-range chance 1 3)
                                      collect (draw-loop chance '() 0))
                         :last (choose chance '("a" "b")))))

(defun write-function (parts)
  (wrap-rows "pick(items: [u32; ..16], two: [u32; ..16]) = u32"
             (append (and (function-parts-guard parts)
                          '("when length(items) {" "    0 -> ret 0" "    _ -> none" "}" ""))
                     (list (write-row "var a: usize = ~D" (function-parts-start parts))
                           "var b: usize = 0"
                           "var total: u32 = 0")
                     (loop for piece in (function-parts-loops parts)
                           append (piece-rows piece))
                     (list (write-row "total +% items[~A] +% wrap(a +% b, u32)"
                                      (function-parts-last parts))))))

(defun make-values (parts items two)
  (let ((values (make-hash-table :test 'equal)))
    (loop for (name value) in `(("items" ,items) ("two" ,two) ("a" ,(function-parts-start parts))
                                ("b" 0) ("total" 0))
          do (write-value values name value))

    values))

(defun compute-result (parts items two)
  "NIL when the function reads outside of a view."
  (if (and (function-parts-guard parts) (null items))
      0
      (let ((values (make-values parts items two)))
        (catch 'outside
          (dolist (piece (function-parts-loops parts))
            (do-piece piece values))

          (wrap-number (+ (read-value values "total")
                          (read-item values "items"
                                     (read-value values (function-parts-last parts)))
                          (read-value values "a")
                          (read-value values "b")))))))

(defun write-list (name number items)
  (cons (write-row "var ~A_~D: Bounded<u32, 16> = Bounded()" name number)
        (loop for item in items
              collect (write-row "Bounded::append(~A_~D, step *% ~D)" name number item))))

(defun write-calls ()
  (loop for (items two) in *lists*
        for number from 0
        append (write-list "one" number items)
        append (write-list "two" number two)
        collect (write-row "Show::unsigned(out, pick(one_~D, two_~D))" number number)))

(defun write-main ()
  (wrap-rows "reactor Main"
             (append '("owns out: Stdout = stdout" "" "var step: u32 = 1" "")
                     (wrap-rows "on start"
                                (append (write-calls)
                                        '("step = 2" "Linux::exit(0)"))))))

(defun write-program (seed target)
  (declare (ignore target))

  (let ((parts (draw-function (make-chance seed))))
    (make-program :text (join-lines (append (write-function parts) '("") (write-main)))
                  :numbers (loop for (items two) in *lists*
                                 collect (compute-result parts items two)))))

;;; The test

(defun judge-seed (seed)
  "Gives :right, :refused or :wrong, and what was wrong. The proof may refuse a good program, and no
program that reads outside of a view may pass."
  (with-work-folder (folder)
    (let* ((program (write-program seed "LinuxX86_64"))
           (refusal (build-program folder (write-settings "LinuxX86_64" "Errors") program)))
      (cond ((and refusal (some (lambda (code) (contains code refusal)) *known-refusals*))
             :refused)
            (refusal (values :wrong refusal))
            ((member nil (program-numbers program))
             (values :wrong "it reads outside of a view, and the compiler lets it pass"))
            (t
             (let ((difference (run-program-on "LinuxX86_64" folder (program-numbers program))))
               (if difference
                   (values :wrong difference)
                   :right)))))))

(defun main (&key count)
  (let* ((verdicts (run-jobs (lambda (seed) (multiple-value-list (judge-seed seed)))
                             (loop for seed below count collect seed)))
         (tally (make-tally)))
    (loop for (verdict reason) in verdicts
          for seed from 0
          do (if (eq verdict :wrong)
                 (count-bad tally (format nil "seed ~D: ~A" seed reason))
                 (count-good tally)))

    (print-line "~D programs give the right numbers, ~D are refused"
                (count :right verdicts :key #'first)
                (count :refused verdicts :key #'first))
    (report-tally tally "programs are right or refused")))

(run-driver #'main
            :about "Tests the proof of indexes that a loop keeps. VES names the compiler."
            :options '(("--count N" :whole 300 "the number of programs")))
