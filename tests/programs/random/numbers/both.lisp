;;;; Random functions over all whole types, worked out by the build and by the program.

(defpackage :both
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :shared-choices)
  (:export #:*targets* #:write-program))

(in-package :both)

(defparameter *targets*
  #("LinuxThumb" "LinuxRISCV32" "LinuxX86_64" "LinuxRISCV64" "LinuxArm64"))

(defparameter *routine-count* 6)

(defparameter *first-given*
  (list 0 1 (find-most "u64") (ash 1 63) 255 65535))

(defparameter *given-count* 12)

(defparameter *list-type*
  (format nil "[u64; ~d]" *given-count*))

(defparameter *held-signs* '("+|" "-|" "*|"))

(defparameter *sum-signs* (append *operator-signs* *held-signs*))

(defparameter *makers*
  '((make-sum . 30)
    (make-shift . 10)
    (make-quotient . 10)
    (make-choice . 10)
    (make-loop . 10)
    (make-cast . 20)))

(defparameter *tell-lines*
  '("for (place, value) in enumerate(values) {"
    "    Log::info(\"{index} {who} {place} {value}\")"
    "}"))

(defstruct writer
  source
  routine
  values)

(defun print-number (number)
  (if (minusp number)
      (format nil "(~d)" number)
      (format nil "~d" number)))

(defun pick-name (writer type)
  "Returns nil when the routine holds no value of the type."
  (let ((names (loop for value across (writer-values writer)
                     when (string= (value-type value) type)
                       collect (value-name value))))
    (when names
      (choose (writer-source writer) names))))

(defun draw-number (writer type)
  (let* ((source (writer-source writer))
         (least (find-least type))
         (most (find-most type))
         (anywhere (draw-range source least (1+ most)))
         (small (draw-range source 0 (1+ (min most 300)))))
    (choose-one-of source 0 1 2 3 7 most (1- most) least anywhere small)))

(defun make-cast (writer type)
  (let* ((source (writer-source writer))
         (given (choose source (writer-values writer))))
    (if (string= (value-type given) type)
        (read-value given)
        (draw-cast source given type))))

(defun work-out-sum (sign one two type)
  (if (member sign *held-signs* :test #'string=)
      (hold-number (apply-operator (substitute #\% #\| sign) one two) type)
      (cut-number (apply-operator sign one two) type)))

(defun make-sum (writer type)
  (let* ((source (writer-source writer))
         (one (pick-name writer type))
         (two (pick-name writer type))
         (number (draw-number writer type))
         (is-value (is-chosen source 0.6d0))
         (sign (choose source *sum-signs*)))
    (make-expression
     :text (format nil "~a ~a ~a" one sign (if is-value two (print-number number)))
     :work (lambda (state)
             (work-out-sum sign
                           (read-name state one)
                           (if is-value (read-name state two) number)
                           type)))))

(defun make-shift (writer type)
  (let* ((source (writer-source writer))
         (one (pick-name writer type))
         (distance (draw-range source 1 (find-width type))))
    (if (is-chosen source 0.4d0)
        (make-expression :text (format nil "~a << ~d" one distance)
                         :work (lambda (state)
                                 (cut-number (ash (read-name state one) distance) type)))
        (make-expression :text (format nil "~a >> ~d" one distance)
                         :work (lambda (state) (ash (read-name state one) (- distance)))))))

(defun make-quotient (writer type)
  (let* ((source (writer-source writer))
         (one (pick-name writer type))
         (divisor (choose-one-of source 1 2 3 7 10 100 127)))
    (if (is-chosen source 0.5d0)
        (make-expression :text (format nil "~a / ~d" one divisor)
                         :work (lambda (state) (values (truncate (read-name state one) divisor))))
        (make-expression :text (format nil "~a % ~d" one divisor)
                         :work (lambda (state) (rem (read-name state one) divisor))))))

(defun make-choice (writer type)
  (let* ((one (pick-name writer type))
         (two (pick-name writer type))
         (other (pick-name writer type)))
    (make-expression
     :text (print-when (format nil "~a < ~a" one two) other one)
     :work (lambda (state)
             (read-name state (if (< (read-name state one) (read-name state two)) other one))))))

(defun reduce-rounds (start rounds factor type)
  (let ((reduced start))
    (loop for index from 1 to rounds
          do (setf reduced (cut-number (+ (cut-number (* reduced factor) type) index) type)))

    reduced))

(defun print-loop (start rounds factor type)
  (format nil "for index in 1..~d, reduce rest: ~a = ~a {~%    rest *% ~a +% wrap(index, ~a)~%}"
          rounds type start (print-number factor) type))

(defun make-loop (writer type)
  (let* ((one (pick-name writer type))
         (rounds (draw-range (writer-source writer) 1 9))
         (factor (draw-number writer type)))
    (make-expression
     :text (print-loop one rounds factor type)
     :work (lambda (state) (reduce-rounds (read-name state one) rounds factor type)))))

(defun add-value (writer)
  (let* ((source (writer-source writer))
         (routine (writer-routine writer))
         (type (choose source *type-names*))
         (maker (choose-weighted source *makers*)))
    ;; This pick takes a draw when a value fits, and the draws after it count on that.
    (unless (pick-name writer type)
      (setf maker 'make-cast))

    (let ((value (make-value :name (format nil "part~d" (count-steps routine)) :type type)))
      (add-step routine value (funcall maker writer type))
      (vector-push-extend value (writer-values writer)))))

(defun print-ending (names)
  (append (loop for name in names
                for index from 0
                collect (format nil "mixed~d: u64 = wrap(~a, u64) *% ~d"
                                index name (1+ (* 2 index))))
          (list (format nil "~{mixed~d~^ ^ ~}"
                        (loop for index below (length names)
                              collect index)))))

(defun work-out-total (names state)
  (let ((total 0))
    (loop for name in names
          for index from 0
          for mixed = (cut-number (* (read-name state name) (1+ (* 2 index))) "u64")
          do (setf total (logxor total mixed)))

    total))

(defun write-routine (source name)
  (let* ((given (make-value :name "given" :type "u64"))
         (routine (make-routine :name name :parameters (list given)))
         (writer (make-writer :source source
                              :routine routine
                              :values (make-growing-vector given))))
    (loop repeat (draw-range source 2 15)
          do (add-value writer))

    (let ((names (map 'list #'value-name (subseq (writer-values writer) 1))))
      (setf (routine-ending routine) (print-ending names))
      (setf (routine-finish routine) (lambda (state) (work-out-total names state))))

    routine))

(defun run-routine (routine numbers)
  "Reads the logged line, as routines exports no way to run one call."
  (let ((line (first (list-results (list (make-call :routine routine :numbers numbers))))))
    (parse-integer line :start (1+ (position #\Space line)))))

(defun print-given (given)
  (format nil "numbers: ~a = [~%~{    ~d,~^~%~}~%]~%~%" *list-type* given))

(defun print-early-list (routine index)
  "The build works this list out."
  (format nil "early~d: ~a = map(numbers, (given) -> ~a(given))~%~%"
          index *list-type* (routine-name routine)))

(defun print-tell-function ()
  (print-block (format nil "tell(index: u32, who: u32, values: ~a) = none" *list-type*)
               *tell-lines*))

(defun print-tell-calls (routine index)
  (list (format nil "tell(~d, 0, early~d)" index index)
        (format nil "tell(~d, 1, map(late, (given) -> ~a(given)))" index (routine-name routine))))

(defun print-reactor-lines (routines)
  (append (list "z = Atomic::read(zero)"
                (format nil "late: ~a = map(numbers, (number) -> number +% z)" *list-type*))
          (loop for routine in routines
                for index from 0
                append (print-tell-calls routine index))))

(defun print-text (routines given)
  (print-program-text (append (list (print-given given))
                              (mapcar #'print-routine routines)
                              (loop for routine in routines
                                    for index from 0
                                    collect (print-early-list routine index))
                              (list (print-tell-function)))
                      (print-reactor-lines routines)))

(defun list-wanted-lines (index results)
  "In a line, 0 stands for the build and 1 for the program."
  (loop for who below 2
        append (loop for result in results
                     for place from 0
                     collect (format nil "~d ~d ~d ~d" index who place result))))

(defun list-wanted (routines given)
  (loop for routine in routines
        for index from 0
        append (list-wanted-lines index
                                  (loop for number in given
                                        collect (run-routine routine (list number))))))

(defun draw-given (source)
  (append *first-given*
          (loop repeat (- *given-count* (length *first-given*))
                collect (draw-bits source 64))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "both ~d" seed)))
         (routines (loop for index below *routine-count*
                         collect (write-routine source (format nil "work~d" index))))
         (given (draw-given source)))
    (make-program :text (print-text routines given)
                  :wanted (list-wanted routines given))))
