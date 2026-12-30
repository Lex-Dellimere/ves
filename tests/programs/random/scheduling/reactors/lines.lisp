;;;; The expressions and lines of a reaction, each as its text in Ves and as work on the states.

(defpackage :reactors-lines
  (:use :cl :ves-base :word-model :reactors-parts)
  (:export #:term #:term-text #:term-work #:term-number
           #:make-value-term #:make-state-term #:make-number-term #:make-operator-term
           #:statement #:make-statement #:statement-blocks #:statement-is-dropped
           #:print-statements #:run-statements
           #:pass #:make-pass #:pass-reactor #:pass-state #:pass-value #:pass-clock #:pass-sent
           #:send-number #:reactor-fault
           #:make-set-line #:make-send-line #:make-loop-line #:make-when-line
           #:make-divide-line #:make-index-line))

(in-package :reactors-lines)

(defparameter *row* #(3 1 4 1 5 9 2 6))

(define-condition reactor-fault (error)
  ())

(defstruct term
  "The work gets the states and the value that came in. A written number is also in number."
  text
  work
  number)

(defstruct statement
  "The print gets the blanks before the line, and the work a pass. The blocks are the lists of
lines inside it. A reducer leaves out a dropped line."
  print
  work
  (blocks '())
  is-dropped)

(defstruct pass
  "One run of one reaction, with what it sends, newest first."
  reactor
  state
  value
  clock
  (sent '()))

(defun make-value-term ()
  (make-term :text "value"
             :work (lambda (state value) (declare (ignore state)) value)))

(defun make-state-term (name)
  (make-term :text name
             :work (lambda (state value) (declare (ignore value)) (values (gethash name state)))))

(defun make-number-term (number)
  (make-term :text (format nil "~d" number)
             :work (lambda (state value) (declare (ignore state value)) number)
             :number number))

(defun print-operand (term)
  "A written number alone needs its type."
  (if (term-number term)
      (format nil "(~d as u32)" (term-number term))
      (term-text term)))

(defun work-out-term (term pass)
  (funcall (term-work term) (pass-state pass) (pass-value pass)))

(defun make-operator-term (sign left right)
  (make-term :text (format nil "(~a ~a ~a)"
                           (if (and (term-number left) (term-number right))
                               (print-operand left)
                               (term-text left))
                           sign
                           (term-text right))
             :work (lambda (state value)
                     (cut-number (apply-operator sign
                                                 (funcall (term-work left) state value)
                                                 (funcall (term-work right) state value))
                                 "u32"))))

(defun print-statements (statements pad)
  (format nil "~{~a~}"
          (loop for statement in statements
                unless (statement-is-dropped statement)
                  collect (funcall (statement-print statement) pad))))

(defun run-statements (statements pass)
  (dolist (statement statements)
    (unless (statement-is-dropped statement)
      (funcall (statement-work statement) pass))))

(defun deepen (pad levels)
  (format nil "~a~v@{ ~}" pad (* 4 levels) nil))

(defun send-number (pass port number)
  (push (cons port number) (pass-sent pass)))

(defun print-assignment (name made pad)
  "A field of the pair is assigned by making the whole pair anew."
  (cond
    ((string= name "pair.first")
     (format nil "~apair = Pair { first = ~a, second = pair.second }~%" pad made))
    ((string= name "pair.second")
     (format nil "~apair = Pair { first = pair.first, second = ~a }~%" pad made))
    (t (format nil "~a~a = ~a~%" pad name made))))

(defun make-set-line (name term)
  (make-statement :print (lambda (pad) (print-assignment name (term-text term) pad))
                  :work (lambda (pass)
                          (setf (gethash name (pass-state pass)) (work-out-term term pass)))))

(defun print-send (port term pad)
  (let ((shown (term-text term)))
    (if (is-wide port)
        (format nil "~asend(~a, Parcel { kind = 7, words = [~a *% 3, ~a +% 1, 5] })~%"
                pad port shown shown)
        (format nil "~asend(~a, ~a)~%" pad port shown))))

(defun make-send-line (port term)
  (make-statement
   :print (lambda (pad) (print-send port term pad))
   :work (lambda (pass)
           (let ((number (work-out-term term pass)))
             (send-number pass port (if (is-wide port)
                                        (cut-number (1+ number) "u32")
                                        number))))))

(defun make-loop-line (count body)
  (make-statement
   :blocks (list body)
   :print (lambda (pad)
            (format nil "~afor _ in 1..~d {~%~a~a}~%"
                    pad count (print-statements body (deepen pad 1)) pad))
   :work (lambda (pass)
           (loop repeat count
                 do (run-statements body pass)))))

(defun print-arm (label statements pad)
  (format nil "~a    ~a -> {~%~a~a        none~%~a    }~%"
          pad label (print-statements statements (deepen pad 2)) pad pad))

(defun make-when-line (tested divisor rest yes no)
  (make-statement
   :blocks (list yes no)
   :print (lambda (pad)
            (format nil "~awhen ~a % ~d {~%~a~a~a}~%"
                    pad
                    (print-operand tested)
                    divisor
                    (print-arm (format nil "~d" rest) yes pad)
                    (print-arm "_" no pad)
                    pad))
   :work (lambda (pass)
           (run-statements (if (= (mod (work-out-term tested pass) divisor) rest) yes no) pass))))

(defun make-divide-line (name term divisor)
  (make-statement
   :print (lambda (pad)
            (print-assignment name
                              (format nil "1000 / (~a % ~d)" (print-operand term) divisor)
                              pad))
   :work (lambda (pass)
           (let ((rest (mod (work-out-term term pass) divisor)))
             (when (zerop rest)
               (error 'reactor-fault))

             (setf (gethash name (pass-state pass)) (floor 1000 rest))))))

(defun make-index-line (name term divisor)
  (make-statement
   :print (lambda (pad)
            (print-assignment name
                              (format nil "row[~a % ~d]" (print-operand term) divisor)
                              pad))
   :work (lambda (pass)
           (let ((rest (mod (work-out-term term pass) divisor)))
             (when (>= rest (length *row*))
               (error 'reactor-fault))

             (setf (gethash name (pass-state pass)) (aref *row* rest))))))
