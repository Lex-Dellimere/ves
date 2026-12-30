;;;; The part native: programs with f32 and f64, on the chip and while the compiler builds them.
(defpackage :float-native
  (:use :cl :ves-base :formats :native-exact :float-bench :float-cases)
  (:export #:check-native))

(in-package :float-native)

(defparameter *operations* "asmdqnzltegwhkxyXYBCDEFuiUIJKL")
(defparameter *checks-of-each* 60)

(defun draw-check-pair (operation index form values wholes chance)
  (let ((one (choose chance values))
        (two (choose chance values)))
    (cond ((is-word-operation operation) (cons (choose chance wholes) 0))
          ((oddp index) (first (draw-pairs form 1 chance)))
          (t (cons one two)))))

(defun write-check (operation pair form)
  "A line that makes the compiler work out a case, or NIL if a program can't take it."
  (destructuring-bind (one . two) pair
    (when (native-takes operation one two form)
      (format nil "check calculate_f~D(~D, 0x~(~X~), 0x~(~X~)) == 0x~(~X~)~%"
              (* 8 (format-size form))
              (char-code operation)
              one
              two
              (native-result operation one two form)))))

(defun list-checks (form wholes chance)
  (loop with values = (hard-values form)
        for operation across *operations*
        append (loop for index below *checks-of-each*
                     for pair = (draw-check-pair operation index form values wholes chance)
                     for line = (write-check operation pair form)
                     when line
                       collect line)))

(defun describe-message (message)
  (format nil "~@[~A ~]~A: ~A" (message-place message) (message-code message)
          (message-words message)))

(defun list-errors (printed)
  (loop for message in (read-messages printed)
        when (string= (message-kind message) "error")
          collect (describe-message message)))

(defun check-build-time (bench)
  "Runs the functions of the program while it is built, through check lines."
  (let* ((chance (start-chance bench 30))
         (wholes (hard-wholes))
         (lines (loop for form in (all-formats)
                      append (list-checks form wholes chance)))
         (folder (copy-program bench "native" "build_time"))
         (source (join-path folder "src" "main.ves")))
    (append-text source (format nil "~%~{~A~^~%~}" lines))

    (let* ((outcome (run-build bench folder))
           (errors (list-errors (outcome-output outcome))))
      (note-result bench
                   "native at build time"
                   (length lines)
                   (max (length errors) (if (has-succeeded outcome) 0 1))
                   errors))))

(defun choose-pairs (operation form pairs near chance)
  "Hard cases and random ones for an operation. PAIRS and NEAR hold those with two floats."
  (let ((count (length near)))
    (cond ((is-word-operation operation)
           (append (pair-alone (hard-wholes))
                   (loop repeat count
                         collect (cons (draw-word chance) 0))))
          ((or (is-step-operation operation) (find operation "nz"))
           (append (pair-alone (hard-values form))
                   near
                   (loop repeat count
                         collect (cons (draw-short-fraction form chance 34 30) 0))))
          ((char= operation #\q)
           (append (pair-alone (hard-values form))
                   near
                   (loop repeat (* 4 count)
                         collect (cons (draw-near-square form chance) 0))))
          (t (append pairs near)))))

(defun judge-pair (operation pair given form)
  "NIL, or a line that says what is wrong."
  (destructuring-bind (one . two) pair
    (let ((wanted (native-result operation one two form)))
      (unless (= given wanted)
        (format nil "0x~(~X~) 0x~(~X~) gives 0x~(~X~), exact is 0x~(~X~)" one two given wanted)))))

(defun check-operation (bench operation form drawn)
  (let* ((pairs (remove-if-not (lambda (pair)
                                 (native-takes operation (car pair) (cdr pair) form))
                               drawn))
         (job (format nil "~A~D" operation (format-size form)))
         (words (read-words (ask-program bench "native" job (write-pairs bench pairs))))
         (wrong-lines (loop for pair in pairs
                            for index from 0
                            for line = (judge-pair operation pair (word-at words index) form)
                            when line
                              collect line)))
    (note-wrong-lines bench
                      (format nil "native ~A on ~A" job (bench-target bench))
                      (length pairs)
                      wrong-lines)))

(defun check-native (bench)
  (check-build-time bench)

  (let ((chance (start-chance bench 29)))
    (dolist (form (all-formats))
      (let ((pairs (list-pairs (hard-values form)))
            (near (draw-pairs form (count-small bench) chance)))
        (loop for operation across *operations*
              do (check-operation bench
                                  operation
                                  form
                                  (choose-pairs operation form pairs near chance)))))))
