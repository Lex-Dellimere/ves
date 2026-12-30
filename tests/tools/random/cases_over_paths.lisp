;;;; Random programs that set, copy and match cases, compared with the same steps done here.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(ves-loader:load-parts "pieces" "program_runs")

(defpackage :cases-over-paths
  (:use :cl :ves-base :pieces :program-runs)
  (:export #:write-program #:main))

(in-package :cases-over-paths)

(defparameter *function-count* 14)
(defparameter *givens* '(0 3 6 9))

(defstruct state
  "Step is a case and its number, and held a number or NIL."
  (step-name "Stop")
  (step-number 0)
  (held nil)
  (total 0)
  given)

(defun set-step (state name number)
  (setf (state-step-name state) name)
  (setf (state-step-number state) number))

;;; Steps

(defun draw-new-case (chance number)
  (let ((name (choose chance '("Go" "Back"))))
    (if (< (draw-fraction chance) 0.5d0)
        (make-row-piece (write-row "step = ~A(~D)" name number)
                        (lambda (state) (set-step state name number)))
        (make-row-piece (write-row "step = ~A(given)" name)
                        (lambda (state) (set-step state name (state-given state)))))))

(defun find-place (number given)
  "What the search in the program finds."
  (loop for index from 0 to number
        when (= (mod (* 3 index) 7) (mod given 7))
          return index))

(defun make-search (number)
  (make-row-piece (write-row "held = find(0..~D, (at) -> (at * 3) % 7 == given % 7)" number)
                  (lambda (state)
                    (setf (state-held state) (find-place number (state-given state))))))

(defun make-remainder (divisor)
  (make-row-piece (write-row "held = Some(given % ~D)" divisor)
                  (lambda (state)
                    (setf (state-held state) (mod (state-given state) divisor)))))

(defun draw-range-choice (chance depth)
  (let* ((inside (draw-block chance (1+ depth)))
         (outside (draw-block chance (1+ depth)))
         (low (draw-below chance 5))
         (high (+ low (draw-below chance 4))))
    (make-choice-piece "when given"
                       `((,(write-row "~D..~D" low high) ,inside) ("_" ,outside))
                       (lambda (state)
                         (if (<= low (state-given state) high) 0 1)))))

(defun add-held (name)
  (make-row-piece (write-row "total = (total *% 5) +% wrap(~A, u32)" name)
                  (lambda (state)
                    (setf (state-total state)
                          (wrap-number (+ (* 5 (state-total state)) (state-held state)))))))

(defun draw-held-choice (chance depth name)
  (let* ((there (draw-block chance (1+ depth)))
         (missing (draw-block chance (1+ depth))))
    (make-choice-piece "when held"
                       `((,(write-row "Some(~A)" name) ,(join-pieces (list (add-held name) there)))
                         ("Nothing" ,missing))
                       (lambda (state)
                         (if (state-held state) 0 1)))))

(defun draw-repetition (chance depth)
  (let* ((inside (draw-block chance (1+ depth)))
         (last (draw-below chance 4)))
    (make-piece :rows (wrap-rows (write-row "for _ in 0..~D" last) (piece-rows inside))
                :action (lambda (state)
                          (loop repeat (1+ last)
                                do (do-piece inside state))))))

(defun draw-step (chance depth)
  (let* ((name (write-row "v~D" (draw-below chance 1000000)))
         (kind (draw-below chance (if (< depth 3) 9 5)))
         (number (draw-below chance 9)))
    (ecase kind
      (0 (make-row-piece "step = Rest" (lambda (state) (set-step state "Rest" 0))))
      (1 (draw-new-case chance number))
      (2 (make-row-piece "held = Nothing" (lambda (state) (setf (state-held state) nil))))
      (3 (make-remainder (1+ number)))
      (4 (make-search number))
      ((5 6) (draw-range-choice chance depth))
      (7 (draw-held-choice chance depth name))
      (8 (draw-repetition chance depth)))))

(defun needs-gap (piece)
  (is-head-of-block (first (piece-rows piece))))

(defun draw-block (chance depth)
  (draw-pieces (draw-range chance 1 4)
               (lambda () (draw-step chance depth))
               :needs-gap #'needs-gap))

;;; The program

(defparameter *head*
  '("type Step: choice -> u8 {" "    Rest" "    Go: u32" "    Back: u32" "    Stop" "}" ""))

(defparameter *starts*
  '("var step: Step = Stop" "var held: Maybe<usize> = Nothing" "var total: u32 = 0"))

(defparameter *ends*
  '(""
    "when step {"
    "    Rest -> total = total +% 1000"
    "    Go(value) -> total = (total *% 3) +% value"
    "    Back(value) -> total = (total *% 7) +% value"
    "    Stop -> none"
    "}"
    ""
    "when held {"
    "    Some(at) -> (total *% 11) +% wrap(at, u32)"
    "    Nothing -> total"
    "}"))

(defun compute-result (block given)
  (let ((state (make-state :given given)))
    (do-piece block state)

    (let* ((number (state-step-number state))
           (total (state-total state))
           (stepped (cond ((string= (state-step-name state) "Rest") (+ total 1000))
                          ((string= (state-step-name state) "Go") (+ (* 3 total) number))
                          ((string= (state-step-name state) "Back") (+ (* 7 total) number))
                          (t total))))
      (wrap-number (if (state-held state)
                       (+ (* 11 stepped) (state-held state))
                       stepped)))))

(defun write-function (number block)
  (append (wrap-rows (write-row "work_~D(given: u32) = u32" number)
                     (append *starts* (piece-rows block) *ends*))
          '("")))

(defun write-call (number given)
  "Every second number comes from a list, so that the build can't know it."
  (if (oddp given)
      (write-row "Show::unsigned(out, work_~D(~D))" number given)
      (write-row "Show::unsigned(out, work_~D(wrap(length(names), u32) -% ~D))"
                 number (- 10 given))))

(defun write-main (calls)
  (wrap-rows "reactor Main"
             (append '("owns out: Stdout = stdout" "")
                     (wrap-rows "on start"
                                (append '("var names: Bounded<u8, 16> = Bounded()"
                                          "each(1..10, (_) -> Bounded::append(names, 1))")
                                        calls
                                        '("Linux::exit(0)"))))))

(defun write-program (seed target)
  (declare (ignore target))

  (let* ((chance (make-chance seed))
         (blocks (loop repeat *function-count*
                       collect (draw-block chance 0))))
    (make-program
     :text (join-lines (append *head*
                               (loop for block in blocks
                                     for number from 0
                                     append (write-function number block))
                               (write-main (loop for number below *function-count*
                                                 append (loop for given in *givens*
                                                              collect (write-call number given))))))
     :numbers (loop for block in blocks
                    append (loop for given in *givens*
                                 collect (compute-result block given))))))

(defun main (&key count words)
  (compare-programs #'write-program :count count :targets words :proof "Flow"))

(run-driver #'main
            :about "Tests cases that are set on some paths alone. VES names the compiler."
            :options '(("--count N" :whole 24 "the number of programs for each target"))
            :words "targets such as LinuxArm64, or none for all")
