;;;; Draws a whole program with loops from a seed, with the calls of its reactor, and its text.

(defpackage :loops-writer
  (:use :cl :ves-base :ves-base/seeded-random :more-random :loops-terms :loops-functions)
  (:export #:drawn #:drawn-writer #:drawn-functions #:drawn-text #:draw-loop-program))

(in-package :loops-writer)

(defparameter *sizes* '(0 1 3 10 31 63 100 250 1000 40000))

(defparameter *lists* '(("few" . 9) ("some" . 57) ("many" . 1300))
  "The lists of the reactor, each with its length.")

(defstruct drawn
  writer
  functions
  text)

(defun draw-given (writer type)
  "What the reactor passes for a parameter: the text and the number that the model gets."
  (let ((source (writer-source writer))
        (top (find-top type)))
    (cond
      (top (let ((number (min top (choose source (if (writer-is-chain writer)
                                                    (nthcdr 5 *sizes*)
                                                    *sizes*)))))
             (values (if (member number (list 0 top))
                         (format nil "~d" number)
                         (format nil "min([wrap(z +% ~d, ~a), ~d])" number type number))
                     number)))
      ((string= type "bool") (values "true" 1))
      ((string= type "u64") (values "9" 9))
      (t (let ((held (choose source (mapcar #'car *lists*))))
           (values held (cdr (assoc held *lists* :test #'string=))))))))

(defun add-call (writer name text)
  (setf (writer-calls writer) (append (writer-calls writer) (list (cons name text)))))

(defun add-reactor-call (writer function)
  "A call of the reactor with numbers that the build knows to be so large at most."
  (loop for parameter in (loop-function-parameters function)
        for (text number) = (multiple-value-list
                             (draw-given writer (parameter-type parameter)))
        collect text into texts
        collect (cons (parameter-name parameter) number) into given
        finally (funcall (loop-function-work function) given)
                (add-call writer
                          (loop-function-name function)
                          (format nil "~{~a~^, ~}" texts))))

(defun add-still-calls (writer function)
  "Two calls that add no rounds, so that the chain keeps the function by itself."
  (dolist (size '(1 2))
    (multiple-value-bind (text work) (small-call function size)
      (add-call writer (loop-function-name function) text)
      (funcall work))))

(defun draw-some (writer counts word draw)
  (loop for index below (draw-count writer counts)
        collect (funcall draw writer (format nil "~a~d" word index))))

(defun draw-functions (writer)
  "All functions, the leaves first, and the calls of the reactor."
  (let* ((is-chain (writer-is-chain writer))
         (leaves (draw-some writer '(2 3 4) "leaf" #'draw-leaf))
         (middles (draw-some writer '(1 2) "middle"
                             (lambda (writer name) (draw-caller writer name leaves))))
         (called (if is-chain middles (append middles leaves)))
         (tops (draw-some writer '(1 2) "top"
                          (lambda (writer name) (draw-caller writer name called))))
         (functions (append leaves middles tops)))
    (dolist (function (if is-chain tops (reverse functions)))
      (loop repeat (draw-count writer '(1 1 2))
            do (add-reactor-call writer function)))

    (when is-chain
      (add-still-calls writer (first tops)))

    functions))

(defun print-function (function)
  (format nil "~a(~{~a~^, ~}) = u32 {~%~{    ~a~%~}}~%"
          (loop-function-name function)
          (loop for parameter in (loop-function-parameters function)
                collect (format nil "~a: ~a"
                                (parameter-name parameter) (parameter-type parameter)))
          (loop-function-lines function)))

(defun print-list-line (name)
  (let ((length (cdr (assoc name *lists* :test #'string=))))
    (format nil "    var ~a: [u32; ~d] = map(0..~d, (at) -> wrap(at, u32))~%"
            name length (1- length))))

(defun print-logged-call (call number)
  (format nil "        before = wrap(Bare::time_now(), u32)
        sum = sum ^ ~a(~a)
        took = wrap(Bare::time_now(), u32) -% before
        Log::info(\"call ~d {took}\")
"
          (car call) (cdr call) number))

(defun print-reactor (calls)
  (let* ((given (format nil "~{~a~^ ~}" (mapcar #'cdr calls)))
         (used (remove-if-not (lambda (name) (has-word name given)) (mapcar #'car *lists*))))
    (format nil "reactor Main {
~{~a~}
    on start {
        z = Atomic::read(zero)
~{        ~a[z & 7] = z~%~}        var sum: u32 = z
        var before: u32 = 0
        var took: u32 = 0
~{~a~}        Log::info(\"sum {sum}\")
        Bare::exit(0)
    }
}
"
            (mapcar #'print-list-line used)
            used
            (loop for call in calls
                  for number from 0
                  collect (print-logged-call call number)))))

(defun print-program (writer functions)
  "The text, with the line of each loop noted in its function."
  (let ((text (format nil "zero: atomic u32 = 0~%~%type Level: u16 ? 20..3000~%~%")))
    (dolist (function functions)
      (setf (loop-function-line function)
            (+ (count #\Newline text) 2 (or (loop-function-loop-place function) 0)))
      (setf text (format nil "~a~a~%" text (print-function function))))

    (concatenate 'string text (print-reactor (writer-calls writer)))))

(defun draw-loop-program (seed)
  (let* ((source (make-chance (format nil "loops ~d" seed)))
         (writer (make-writer :source source :is-chain (is-chosen source 0.5d0)))
         (functions (draw-functions writer)))
    (make-drawn :writer writer
                :functions functions
                :text (print-program writer functions))))
