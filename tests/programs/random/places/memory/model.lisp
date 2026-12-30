;;;; The World of a program of memory, on which the steps of its functions work as in Ves.

(defpackage :memory-model
  (:use :cl :statement-trees)
  (:export #:*wide* #:*narrow* #:state-names #:state-world #:copy-value #:run-statements #:too-long
           #:plan #:make-plan #:plan-functions #:plan-rounds #:plan-known
           #:plan-function #:make-plan-function #:plan-function-index #:plan-function-held
           #:plan-function-body #:plan-function-back
           #:run-plan))

(in-package :memory-model)

(defparameter *wide* (expt 2 64))

(defparameter *narrow* (expt 2 32))

(defparameter *step-limit* 40000)

(define-condition too-long (error) ()
  (:report "the model takes too many steps"))

(defstruct plan
  "The functions of a program, how often they run, and the number for which the build runs them,
or NIL."
  functions
  rounds
  known)

(defstruct plan-function
  "The held parts of World are pairs of a part and the name of its variable."
  index
  held
  body
  back)

(defstruct state
  "The names hold the variables and loop numbers of the functions."
  (names (make-hash-table :test #'equal))
  world
  (steps 0))

(defun make-record (&rest names-and-values)
  (let ((record (make-hash-table :test #'equal)))
    (loop for (name value) on names-and-values by #'cddr
          do (setf (gethash name record) value))

    record))

(defun copy-value (value)
  "A copy of a number, a list or a record that shares nothing with it."
  (typecase value
    (hash-table (let ((record (make-hash-table :test #'equal)))
                  (maphash (lambda (name part)
                             (setf (gethash name record) (copy-value part)))
                           value)

                  record))
    (vector (map 'vector #'copy-value value))
    (t value)))

(defun build-list (size work)
  "A list of World, with the item that the function gives for each place."
  (coerce (loop for index below size
                collect (funcall work index))
          'vector))

(defun make-inner (seed)
  (make-record "small" (mod seed 256)
               "wide" (* seed 1000003)
               "list" (build-list 4 (lambda (index) (+ seed index)))
               "pair" (vector (* seed 7) (mod (* seed 3) 256))))

(defun make-world (number)
  (make-record
   "ones" (build-list 8 (lambda (index) (mod (* number index) *narrow*)))
   "twos" (build-list 8 (lambda (index) (1+ (* index index))))
   "bytes" (build-list 16 (lambda (index) (mod (+ (* index 17) number) 256)))
   "wides" (build-list 4 (lambda (index) (ash index 40)))
   "left" (make-inner 3)
   "right" (make-inner 9)
   "rows" (build-list 3 (lambda (index) (make-inner (+ index 20))))
   "total" 1
   "count" (mod number *narrow*)))

(defun run-statements (statements state)
  (dolist (statement statements)
    (when (> (incf (state-steps state)) *step-limit*)
      (error 'too-long))

    (funcall (statement-work statement) state)))

(defun run-step-function (step-function state)
  "Takes the held parts into variables, runs the body and puts some of them back."
  (let ((world (state-world state))
        (names (state-names state))
        (held (plan-function-held step-function)))
    (loop for (part . name) in held
          do (setf (gethash name names) (copy-value (gethash part world))))

    (run-statements (arm-statements (plan-function-body step-function)) state)

    (dolist (part (plan-function-back step-function))
      (let ((name (cdr (assoc part held :test #'string=))))
        (setf (gethash part world) (copy-value (gethash name names)))))

    (setf (gethash "count" world) (mod (1+ (gethash "count" world)) *narrow*))))

(defun print-row (numbers stream)
  (dolist (number (coerce numbers 'list))
    (format stream "~d " number))

  (terpri stream))

(defun print-inner (inner stream)
  (print-row (append (list (gethash "small" inner) (gethash "wide" inner))
                     (coerce (gethash "list" inner) 'list)
                     (coerce (gethash "pair" inner) 'list))
             stream))

(defun show-world (world)
  "What show_world of the program prints."
  (with-output-to-string (stream)
    (dolist (name '("ones" "twos" "bytes" "wides"))
      (print-row (gethash name world) stream))

    (print-inner (gethash "left" world) stream)
    (print-inner (gethash "right" world) stream)

    (loop for inner across (gethash "rows" world)
          do (print-inner inner stream))

    (print-row (list (gethash "total" world) (gethash "count" world)) stream)))

(defun run-plan (plan number)
  "The output of the program for this argument. Signals too-long for a run of too many steps."
  (let ((state (make-state :world (make-world number))))
    (loop repeat (plan-rounds plan)
          do (dolist (step-function (plan-functions plan))
               (run-step-function step-function state)))

    (show-world (state-world state))))
