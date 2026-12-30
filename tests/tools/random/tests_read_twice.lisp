;;;; Random programs that test numbers against a few large constants before and behind calls,
;;;; compared with the same steps done here.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base")
(ves-loader:load-parts "pieces" "program_runs")

(defpackage :tests-read-twice
  (:use :cl :ves-base :pieces :program-runs)
  (:export #:write-program #:main))

(in-package :tests-read-twice)

(defparameter *constants* '(351923535 #x12345678 #x0DEADBEE 70001 #x7FFF1234))
(defparameter *largest* #xFFFFFFFF)
(defparameter *function-count* 6)
(defparameter *inputs* 5)

(defparameter *signs*
  '(("<" . <) (">=" . >=) ("==" . =) ("!=" . /=) (">" . >) ("<=" . <=)))

(defstruct test
  "Text is what stands in the program: the comparison, or the name that holds it."
  text
  comparison
  name
  sign
  constant)

(defstruct state
  "Numbers belong to the parameters by name. Told holds what the program has printed, the last
first."
  numbers
  (total 0)
  (told '()))

(defstruct parts
  "What a function works with."
  chance
  names
  constants
  tests)

(defun find-number (state name)
  (cdr (assoc name (state-numbers state) :test #'string=)))

(defun add-number (state factor number)
  (setf (state-total state)
        (wrap-number (+ (* factor (state-total state)) number))))

(defun tell-total (state)
  (push (state-total state) (state-told state)))

(defun holds-test (test state)
  (funcall (cdr (assoc (test-sign test) *signs* :test #'string=))
           (find-number state (test-name test))
           (test-constant test)))

;;; Steps

(defun make-sum (number)
  (make-row-piece (write-row "total = (total *% 31) +% ~D" number)
                  (lambda (state) (add-number state 31 number))))

(defun write-branch (pattern piece is-block)
  (if is-block
      (wrap-rows (write-row "~A ->" pattern) (piece-rows piece))
      (list (write-row "~A -> ~A" pattern (first (piece-rows piece))))))

(defun draw-branch (parts depth)
  (let* ((chance (parts-chance parts))
         (test (choose chance (parts-tests parts)))
         (one (make-sum (draw-range chance 1 99)))
         (two (make-sum (draw-range chance 1 99)))
         (is-block (and (< depth 2)
                        (< (draw-fraction chance) 0.25d0)))
         (inside (if is-block
                     (draw-block parts (1+ depth))
                     one)))
    (make-piece :rows (wrap-rows (write-row "when ~A" (test-text test))
                                 (append (write-branch "true" inside is-block)
                                         (write-branch "false" two nil)))
                :action (lambda (state)
                          (do-piece (if (holds-test test state) inside two) state)))))

(defun draw-mixture (parts)
  (let ((name (choose (parts-chance parts) (parts-names parts)))
        (constant (choose (parts-chance parts) (parts-constants parts))))
    (make-row-piece (write-row "total = total +% (~A ^ ~D)" name constant)
                    (lambda (state)
                      (add-number state 1 (logxor (find-number state name) constant))))))

(defun draw-repetition (parts depth)
  (let ((inside (draw-block parts (1+ depth))))
    (make-piece :rows (wrap-rows "for _ in 0..1" (piece-rows inside))
                :action (lambda (state)
                          (do-piece inside state)
                          (do-piece inside state)))))

(defun draw-step (parts depth)
  (let ((way (draw-fraction (parts-chance parts))))
    (cond ((or (< way 0.6d0)
               (and (> depth 1) (>= way 0.88d0)))
           (draw-branch parts depth))
          ((< way 0.8d0) (make-row-piece "say(out, total)" #'tell-total))
          ((< way 0.88d0) (draw-mixture parts))
          (t (draw-repetition parts depth)))))

(defun draw-block (parts depth)
  (draw-pieces (choose (parts-chance parts) (if (zerop depth) '(2 3 4 5) '(1 2)))
               (lambda () (draw-step parts depth))))

;;; Functions

(defun draw-tests (chance names constants)
  "The comparisons, which stand in the program or have a name there."
  (let* ((drawn (loop repeat (choose chance '(2 3 4))
                      collect (let* ((name (choose chance names))
                                     (sign (choose chance (mapcar #'car *signs*))))
                                (make-test :name name
                                           :sign sign
                                           :constant (choose chance constants)))))
         (is-named (< (draw-fraction chance) 0.4d0)))
    (loop for test in drawn
          for index from 0
          for comparison = (write-row "~A ~A ~D"
                                      (test-name test) (test-sign test) (test-constant test))
          do (setf (test-comparison test) comparison)
             (setf (test-text test)
                   (if is-named (write-row "test~D" index) comparison)))

    drawn))

(defun draw-parts (chance)
  (let* ((names (subseq '("a" "b" "c" "d") 0 (choose chance '(1 2 2 3 4))))
         (constants (loop repeat (choose chance '(1 1 2 3))
                          collect (choose chance *constants*))))
    (make-parts :chance chance
                :names names
                :constants constants
                :tests (draw-tests chance names constants))))

(defun list-named-tests (tests rows)
  "The rows that give names to those comparisons that the function uses by name."
  (loop for test in tests
        for head = (write-row "when ~A " (test-text test))
        when (and (string/= (test-text test) (test-comparison test))
                  (some (lambda (row) (contains head row)) rows))
          collect (write-row "~A = ~A" (test-text test) (test-comparison test))))

(defun write-function (number parts block)
  (append (wrap-rows (write-row "work_~D(change out: Stdout, ~{~A: u32~^, ~}) = none"
                                number (parts-names parts))
                     (append '("var total: u32 = 0")
                             (list-named-tests (parts-tests parts) (piece-rows block))
                             (piece-rows block)
                             (loop for name in (parts-names parts)
                                   collect (write-row "_ = ~A" name))
                             '("say(out, total)")))
          '("")))

(defun compute-told (parts block numbers)
  (let ((state (make-state :numbers (mapcar #'cons (parts-names parts) numbers))))
    (do-piece block state)
    (tell-total state)

    (reverse (state-told state))))

;;; The program

(defun draw-numbers (chance parts)
  "One for each parameter, most of them near a constant."
  (let ((near (choose chance (parts-constants parts))))
    (loop repeat (length (parts-names parts))
          collect (choose chance (list 0 5 (1- near) near (1+ near) *largest*)))))

(defparameter *say*
  '("say(change out: Stdout, value: u32) = none {"
    "    Show::unsigned(out, value)"
    "    Show::words(out, \" \")"
    "}"
    ""))

(defun write-main (calls)
  (wrap-rows "reactor Main"
             (append '("owns out: Stdout = stdout" "var zero: u32 = 0" "")
                     (wrap-rows "on start"
                                (append calls '("zero = 1" "Linux::exit(0)"))))))

(defun write-program (seed target)
  (declare (ignore target))

  (let* ((chance (make-chance seed))
         (functions (loop repeat *function-count*
                          collect (let ((parts (draw-parts chance)))
                                    (list parts (draw-block parts 0)))))
         (calls '())
         (numbers '()))
    (loop for (parts block) in functions
          for number from 0
          do (loop repeat *inputs*
                   do (let ((given (draw-numbers chance parts)))
                        (push (write-row "work_~D(out, ~{zero +% ~D~^, ~})" number given) calls)
                        (push (compute-told parts block given) numbers))))

    (make-program :text (join-lines (append *say*
                                            (loop for (parts block) in functions
                                                  for number from 0
                                                  append (write-function number parts block))
                                            (write-main (reverse calls))))
                  :numbers (apply #'append (reverse numbers)))))

(defun main (&key count words)
  (compare-programs #'write-program :count count :targets words))

(run-driver #'main
            :about "Tests comparisons that a program needs more than once. VES names the compiler."
            :options '(("--count N" :whole 90 "the number of programs for each target"))
            :words "targets such as LinuxArm64, or none for all")
