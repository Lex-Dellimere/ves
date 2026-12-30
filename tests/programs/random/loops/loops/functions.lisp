;;;; The functions of random loop programs: the leaves with a loop, and those that call them.

(defpackage :loops-functions
  (:use :cl :ves-base :ves-base/seeded-random :more-random :routines :loops-terms)
  (:export #:loop-function #:loop-function-name #:loop-function-parameters
           #:loop-function-lines #:loop-function-work #:loop-function-loop-place
           #:loop-function-line #:draw-leaf #:draw-caller #:small-call #:has-word))

(in-package :loops-functions)

(defstruct loop-function
  "The work takes the numbers of a call and notes the rounds. The loop place is the index of the
loop among the lines, or NIL, and the line is that of the loop in the whole program."
  name
  parameters
  lines
  work
  loop-place
  (line 0))

(defun note-rounds (writer name rounds)
  (let ((entry (assoc name (writer-most writer) :test #'string=)))
    (if entry
        (setf (cdr entry) (max (cdr entry) rounds))
        (setf (writer-most writer) (append (writer-most writer) (list (cons name rounds))))))

  (incf (writer-rounds writer) rounds))

(defun has-list (parameters)
  (find "list" parameters :key #'parameter-name :test #'string=))

(defun is-word-letter (letter)
  (or (alphanumericp letter) (char= letter #\_)))

(defun has-word (word text)
  "Whether the word stands in the text with no letter of a name on either side."
  (loop for place = (search word text) then (search word text :start2 (1+ place))
        while place
        for end = (+ place (length word))
        thereis (and (or (zerop place) (not (is-word-letter (char text (1- place)))))
                     (or (= end (length text)) (not (is-word-letter (char text end)))))))

(defun close-lines (parameters lines)
  "Reads each parameter that the lines leave out, in front of them."
  (let ((text (join-lines lines)))
    (append (loop for parameter in parameters
                  unless (has-word (parameter-name parameter) text)
                    collect (format nil "_ = ~a" (parameter-name parameter)))
            lines)))

(defun draw-end (writer parameters less)
  "The last number of a range, and how much is taken from it."
  (if (and (has-list parameters) (is-chosen (writer-source writer) 0.6d0))
      (values (make-term :text "length(list)"
                         :work (lambda (given) (cdr (assoc "list" given :test #'string=))))
              (max less 1))
      (values (draw-number writer parameters) less)))

(defun draw-body (source at total after)
  "The rows of a loop, and the round that leaves it early or NIL."
  (let ((value (format nil "~a ^ (~a << 1) ^ wrap(~a, u32) ^ (~a >> 9)" total total at total)))
    (if (is-chosen source 0.25d0)
        (let ((stop (choose source '(0 1 2 5 30 250))))
          (values (list (format nil "~a = ~a" after value)
                        (format nil "when ~a == ~d {" at stop)
                        (format nil "    true -> ret ~a" after)
                        (format nil "    false -> ~a" after)
                        "}")
                  stop))
        (values (list value) nil))))

(defun make-leaf-work (writer name first-term end-term less stop)
  (lambda (given)
    (let* ((low (work-term first-term given))
           (high (- (work-term end-term given) less))
           (leaves (and stop (<= low stop high)))
           (rounds (max 0 (1+ (- (if leaves stop high) low)))))
      (note-rounds writer name rounds))))

(defun print-loop-line (at first-term end-term less total)
  (format nil "for ~a in ~a..(~a~@[ - ~d~]), reduce ~a: u32 = 1 {"
          at (term-text first-term) (term-text end-term) (unless (zerop less) less) total))

(defun draw-leaf (writer name)
  (let* ((source (writer-source writer))
         (parameters (draw-parameters writer))
         (at (take-name writer "at"))
         (total (take-name writer "sum"))
         (after (take-name writer "next")))
    (setf (writer-before writer) '())

    (let* ((first-term (draw-start writer parameters))
           (less (choose source '(0 1 1 1 2 5))))
      (multiple-value-bind (end-term less) (draw-end writer parameters less)
        (multiple-value-bind (body stop) (draw-body source at total after)
          (let* ((head (print-loop-line at first-term end-term less total))
                 (lines (close-lines parameters
                                     (append (reverse (writer-before writer))
                                             (list head)
                                             (mapcar (lambda (row) (format nil "    ~a" row))
                                                     body)
                                             (list "}")))))
            (make-loop-function
             :name name
             :parameters parameters
             :lines lines
             :loop-place (position head lines :test #'string=)
             :work (make-leaf-work writer name first-term end-term less stop))))))))

(defun small-call (called size)
  "A call that adds no rounds, as its numbers and its work. Two of them keep a function by itself."
  (let* ((parameters (loop-function-parameters called))
         (given (loop for parameter in parameters
                      collect (cons (parameter-name parameter) size)))
         (texts (loop for parameter in parameters
                      collect (if (string= (parameter-type parameter) "bool")
                                  "true"
                                  (format nil "~d" size)))))
    (values (format nil "~{~a~^, ~}" texts)
            (lambda () (funcall (loop-function-work called) given)))))

(defun clamp-argument (term type)
  (let ((top (find-top type)))
    (make-term :text (format nil "clamp(~a, ~a)" (term-text term) type)
               :work (lambda (given) (min top (work-term term given))))))

(defun draw-argument (writer parameters type)
  "A term for a parameter of the called function, or NIL where the caller has no list to lend."
  (let ((source (writer-source writer)))
    (cond ((and (find-top type) (is-chosen source 0.2d0) (not (writer-is-chain writer)))
           (fixed (choose source '(0 1 5 20 200))))
          ((find-top type)
           (multiple-value-bind (term own-type) (draw-number writer parameters)
             (if (string= own-type type)
                 term
                 (clamp-argument term type))))
          ((string= type "bool") (make-term :text "true" :work (constantly 1)))
          ((string= type "u64") (fixed 7))
          ((has-list parameters) (named "list")))))

(defun make-call-term (called arguments)
  "The arguments are conses of the name of a parameter and its term."
  (make-term :text (format nil "~a(~{~a~^, ~})"
                           (loop-function-name called)
                           (mapcar (lambda (argument) (term-text (cdr argument))) arguments))
             :work (lambda (given)
                     (funcall (loop-function-work called)
                              (loop for (name . term) in arguments
                                    collect (cons name (work-term term given)))))))

(defun draw-call (writer parameters called)
  "A call out of the body of a function, or NIL."
  (loop with arguments = '()
        for parameter in (loop-function-parameters called)
        for term = (draw-argument writer parameters (parameter-type parameter))
        do (unless term
             (return nil))

           (push (cons (parameter-name parameter) term) arguments)
        finally (return (make-call-term called (reverse arguments)))))

(defun add-term (term)
  (format nil "sum = sum ^ ~a" (term-text term)))

(defun list-chain-uses (one called)
  "The one call, and two that add no rounds. Gives the lines and the works."
  (loop for size in '(1 2)
        for (text work) = (multiple-value-list (small-call called size))
        collect (format nil "sum = sum ^ ~a(~a)" (loop-function-name called) text) into lines
        collect (let ((own-work work))
                  (lambda (given)
                    (declare (ignore given))
                    (funcall own-work)))
          into works
        finally (return (values (cons (add-term one) lines)
                                (cons (term-work one) works)))))

(defun list-choice-uses (parameters one two)
  "One of the two calls, by the lowest bit of a number."
  (let ((bit-name (first (list-numbers parameters))))
    (values (list (format nil "when ~a & 1 {" bit-name)
                  (format nil "    0 -> ~a" (add-term one))
                  (format nil "    _ -> ~a" (add-term two))
                  "}")
            (list (lambda (given)
                    (let ((is-odd (logbitp 0 (cdr (assoc bit-name given :test #'string=)))))
                      (work-term (if is-odd two one) given)))))))

(defun list-uses (writer parameters one two called)
  (cond ((writer-is-chain writer) (list-chain-uses one (first called)))
        ((is-chosen (writer-source writer) 0.65d0)
         (values (list (add-term one) (add-term two))
                 (list (term-work one) (term-work two))))
        (t (list-choice-uses parameters one two))))

(defun draw-caller-part (writer parameters called)
  "The lines and works of one pair of calls, or nothing when one of the two cannot be written."
  (let ((source (writer-source writer)))
    (setf (writer-before writer) '())

    (let* ((one (draw-call writer parameters (choose source called)))
           (two (if (writer-is-chain writer)
                    one
                    (draw-call writer parameters (choose source called)))))
      (when (and one two)
        (let ((before (reverse (writer-before writer))))
          (multiple-value-bind (lines works) (list-uses writer parameters one two called)
            (values (append before lines) works)))))))

(defun draw-caller (writer name called)
  (let ((parameters (draw-parameters writer))
        (lines (list "var sum: u32 = 1"))
        (works '()))
    (loop repeat (draw-count writer '(1 2 3))
          do (multiple-value-bind (new-lines new-works) (draw-caller-part writer parameters called)
               (setf lines (append lines new-lines))
               (setf works (append works new-works))))

    (make-loop-function
     :name name
     :parameters parameters
     :lines (close-lines parameters (append lines (list "sum")))
     :work (lambda (given)
             (dolist (work works)
               (funcall work given))))))
