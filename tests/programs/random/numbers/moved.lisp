;;;; Operations and loads that a row knows more about, in loops and behind them, inlined twice.

(defpackage :moved
  (:use :cl :ves-base/seeded-random :numbers-model :routines :moved-operations :moved-rows
        :moved-choices)
  (:import-from :numbers-text #:print-literal)
  (:export #:write-program))

(in-package :moved)

(defstruct step-of-work
  text
  work)

(defun write-body (scope choice total share depths)
  "What gives the next total: a read of the choice with this chance, else rows."
  (let ((source (scope-source scope)))
    (if (and choice (< (draw-fraction source) share))
        (read-choice scope (held-choice-reading choice) total)
        (write-rows scope total (if depths (choose source depths) 1)))))

(defun write-loop-step (scope choice now after number)
  (let ((count (choose (scope-source scope) '(1 2 4 7)))
        (total (format nil "t~d" number)))
    (multiple-value-bind (body work) (write-body scope choice total 0.6d0 '(1 1 2))
      (make-step-of-work
       :text (format nil "    ~a = for _ in 1..~d, reduce ~a: i64 = ~a {~%        ~a~%    }~%"
                     after count total now body)
       :work (lambda (values)
               (setf (gethash total values) (gethash now values))
               (loop repeat count
                     do (setf (gethash total values) (funcall work values)))
               (setf (gethash after values) (gethash total values)))))))

(defun write-single-step (scope choice now after)
  (multiple-value-bind (body work) (write-body scope choice now 0.5d0 nil)
    (make-step-of-work
     :text (format nil "    ~a: i64 = ~a~%" after body)
     :work (lambda (values)
             (setf (gethash after values) (funcall work values))))))

(defun write-steps (scope choice)
  "The steps of a function and the name of the last total."
  (let ((source (scope-source scope))
        (now "start")
        (steps '()))
    (dotimes (number (choose source '(1 2 3)))
      (let ((after (format nil "n~d" number)))
        (push (if (< (draw-fraction source) 0.7d0)
                  (write-loop-step scope choice now after number)
                  (write-single-step scope choice now after))
              steps)
        (setf now after)))

    (values (reverse steps) now)))

(defstruct worker
  "One function with the two around it: the code, the parameters, the samples and the work."
  code
  parameters
  samples
  work)

(defun work-function (parameters choice steps last-name)
  (lambda (arguments)
    (let ((values (make-hash-table :test #'equal)))
      (loop for (name) in parameters
            for argument in arguments
            do (setf (gethash name values) argument))

      (setf (gethash "start" values) 0)

      (when choice
        (destructuring-bind (name . value) (held-choice-first-pick choice)
          (setf (gethash "choice" values) (cons name (funcall value values)))))

      (dolist (step steps)
        (funcall (step-of-work-work step) values))

      (gethash last-name values))))

(defun print-code (name number parameters choice steps last-name)
  (let* ((given (format nil "~{~a~^, ~}"
                        (loop for (parameter . kind) in parameters
                              collect (format nil "~a: ~a" parameter kind))))
         (inner (format nil "~{~a~^, ~}" (mapcar #'car parameters)))
         (is-given (and choice (held-choice-is-given choice)))
         (takes (if is-given (format nil "kind: Mixed~a, ~a" number given) given))
         (gives (if is-given
                    (format nil "~a, ~a" (held-choice-first-shown choice) inner)
                    inner))
         (body (format nil "~a    start: i64 = 0~%~{~a~}"
                       (if choice (held-choice-text choice) "")
                       (mapcar #'step-of-work-text steps))))
    (format nil "~a~a(~a) = i64 {~%~a    ~a~%}~%~%~
                 middle_~a(~a) = i64 -> ~a(~a) +% 1~%~%~
                 outer_~a(~a) = i64 -> middle_~a(~a) +% 1~%~%"
            (if choice (held-choice-head choice) "")
            name takes body last-name
            name given name gives
            name given name inner)))

(defun choose-argument (source near kind)
  (let* ((whole (find-whole-kind kind))
         (low (number-kind-low whole))
         (high (number-kind-high whole))
         (small (draw-inclusive source -300 300))
         (wide (draw-inclusive source low high))
         (drawn (choose source (append near (list 0 1 3 5 low high small wide)))))
    (limit-number drawn low high)))

(defun choose-samples (scope parameters)
  (loop repeat 5
        collect (loop for (nil . kind) in parameters
                      collect (choose-argument (scope-source scope) (scope-near scope) kind))))

(defun choose-parameters (source)
  (loop for index below (choose source '(2 2 3))
        collect (cons (format nil "p~d" index) (choose source *kinds*))))

(defun write-worker (source number)
  (let* ((name (format nil "work_~d" number))
         (parameters (choose-parameters source)))
    (multiple-value-bind (base made) (write-pool source parameters)
      (let* ((near (loop repeat 2
                         collect (draw-inclusive source 0 300)))
             (scope (make-scope :source source :base base :made made :near near))
             (choice (when (< (draw-fraction source) 0.6d0)
                       (write-held-choice scope number parameters))))
        (multiple-value-bind (steps last-name) (write-steps scope choice)
          (make-worker :code (print-code name number parameters choice steps last-name)
                       :parameters parameters
                       :samples (choose-samples scope parameters)
                       :work (work-function parameters choice steps last-name)))))))

(defun print-argument-lists (number worker)
  (format nil "~{~a~}"
          (loop for (nil . kind) in (worker-parameters worker)
                for index from 0
                collect (format nil "list_~d_~d: [~a; ~d] = [~{~d~^, ~}]~%~%"
                                number index kind (length (worker-samples worker))
                                (loop for sample in (worker-samples worker)
                                      collect (nth index sample))))))

(defun print-early (number worker)
  (format nil "early_~d: i64 = middle_work_~d(~{~a~^, ~})~%~%"
          number
          number
          (loop for argument in (first (worker-samples worker))
                for (nil . kind) in (worker-parameters worker)
                collect (print-literal argument (find-whole-kind kind)))))

(defun print-calls (number worker)
  "The lines of the reactor for one function."
  (format nil "        for at in 0..~d {
            Show::number(out, outer_work_~d(~{~a~^, ~}))
        }
        Show::line(out)
        Show::number(out, early_~d)
        Show::line(out)
"
          (1- (length (worker-samples worker)))
          number
          (loop for index below (length (worker-parameters worker))
                collect (format nil "list_~d_~d[at]" number index))
          number))

(defun print-source (workers)
  (format nil "use Show~%~%~{~a~}reactor Main {
    owns out: Stdout = stdout

    on start {
~{~a~}        Linux::exit(0)
    }
}
"
          (loop for worker in workers
                for number from 0
                collect (format nil "~a~a~a"
                                (worker-code worker)
                                (print-argument-lists number worker)
                                (print-early number worker)))
          (loop for worker in workers
                for number from 0
                collect (print-calls number worker))))

(defun list-wanted (workers)
  "The two lines of each function: all samples through two functions, and the first through one."
  (loop for worker in workers
        append (let ((work (worker-work worker))
                     (samples (worker-samples worker)))
                 (list (format nil "~{~d ~}"
                               (loop for sample in samples
                                     collect (cut-bits (+ (funcall work sample) 2) 64 t)))
                       (format nil "~d " (cut-bits (+ (funcall work (first samples)) 1) 64 t))))))

(defun write-program (seed)
  (let* ((source (make-chance seed))
         (workers (loop for number below 4
                        collect (write-worker source number))))
    (make-program :text (print-source workers)
                  :wanted (list-wanted workers)
                  :proof (if (evenp seed) "Flow" "Errors")
                  :most-faults 2
                  :answers-on-output t
                  :shared-files '("build.ves" "show.ves")
                  :exit-code 0)))
