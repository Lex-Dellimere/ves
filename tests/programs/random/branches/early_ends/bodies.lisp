;;;; Random statements that write variables, wait and end their function early, in rows and loops.

(defpackage :early-ends-bodies
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :early-ends-keepers
        :early-ends-tests :early-ends-wait-conditions)
  (:import-from :loop-steps #:statement #:make-statement #:statement-lines #:list-lines
                #:run-statements)
  (:import-from :ves-base/texts #:join-texts)
  (:export #:draw-body #:draw-ending #:draw-write))

(in-package :early-ends-bodies)

(defparameter *depth-of-a-body* 2)

(defparameter *whole-result* "u64"
  "A function that gives this gives all of its variables in one number.")

(defun mix-variables (writer)
  "Each variable has a factor of its own, so none can hide a wrong one."
  (let ((parts (loop for variable in (writer-variables writer)
                     for factor from 3 by 1000
                     collect (list (make-cast (read-value variable)
                                              (value-type variable)
                                              *whole-result*)
                                   factor))))
    (make-expression
     :text (format nil "~{~a~^ ^ ~}"
                   (loop for (part factor) in parts
                         collect (format nil "(~a *% ~d)" (expression-text part) factor)))
     :work (lambda (state)
             (reduce #'logxor parts
                     :key (lambda (entry)
                            (cut-number (* (work-out (first entry) state) (second entry))
                                        *whole-result*)))))))

(defun draw-ending (writer)
  "What the function gives, in the type of its result."
  (let ((source (writer-source writer))
        (result (writer-result writer)))
    (cond
      ((string= result *whole-result*) (mix-variables writer))
      ((string/= result "bool") (make-cast (draw-number writer 2) "u32" result))
      ((is-chosen source 0.5d0) (choose-one-of source
                                               (make-expression :text "true" :work (constantly t))
                                               (make-expression :text "false"
                                                                :work (constantly nil))))
      (t (draw-test writer 1)))))

(defun draw-write (writer)
  "A variable takes a mix of itself and a number."
  (let* ((source (writer-source writer))
         (variable (choose source (writer-variables writer)))
         (name (value-name variable))
         (type (value-type variable))
         (factor (choose-one-of source 1 3 5 31))
         (number (make-cast (draw-number writer) "u32" type)))
    (make-statement
     :lines (list (format nil "~a = (~a *% ~d) +% ~a" name name factor (expression-text number)))
     :work (lambda (state)
             (setf (gethash name state)
                   (cut-number (+ (* (read-name state name) factor) (work-out number state))
                               type))))))

(defun draw-end-line (writer)
  "Such as _ = test or ret value. The function ends or the next line runs."
  (let* ((test (draw-test writer))
         (word (choose-one-of (writer-source writer) "or" "or" "and"))
         (ending (draw-ending writer))
         (ends-with-truth (string= word "and")))
    (make-statement
     :lines (list (format nil "_ = (~a) ~a ret ~a"
                          (expression-text test) word (expression-text ending)))
     :work (lambda (state)
             (when (eq ends-with-truth (and (work-out test state) t))
               (end-with state (work-out ending state)))))))

(defun make-end-statement (ending)
  (make-statement :lines (list (format nil "ret ~a" (expression-text ending)))
                  :work (lambda (state) (end-with state (work-out ending state)))))

(defun print-row (truth statements)
  "A row of a when, with braces when it holds more than nothing."
  (if statements
      (append (list (format nil "~a -> {" truth))
              (list (indent-lines (list-lines statements) 1))
              (list "}"))
      (list (format nil "~a -> none" truth))))

(defun draw-row (writer depth)
  (let ((source (writer-source writer)))
    (append (draw-statements writer (draw-below source 3) depth)
            (when (is-chosen source 0.4d0)
              (list (make-end-statement (draw-ending writer)))))))

(defun draw-silent-wait (writer)
  (let ((condition (draw-wait-condition writer)))
    (make-statement
     :lines (list (format nil "_ = wait ~a within ~d cycles"
                          (condition-of-wait-text condition) (condition-of-wait-cycles condition)))
     :work (condition-of-wait-look condition))))

(defun draw-wait-with-rows (writer depth)
  (let* ((condition (draw-wait-condition writer))
         (done (draw-row writer (1- depth)))
         (late (draw-row writer (1- depth))))
    (make-statement
     :lines (list (format nil "when wait ~a within ~d cycles {"
                          (condition-of-wait-text condition) (condition-of-wait-cycles condition))
                  (indent-lines (append (print-row "Done(_)" done) (print-row "Late" late)) 1)
                  "}")
     :work (lambda (state)
             (run-statements (if (funcall (condition-of-wait-look condition) state) done late)
                             state)))))

(defun draw-wait (writer depth)
  (if (and (plusp depth) (is-chosen (writer-source writer) 0.4d0))
      (draw-wait-with-rows writer depth)
      (draw-silent-wait writer)))

(defun draw-when (writer depth)
  (let* ((test (draw-test writer))
         (yes (draw-row writer (1- depth)))
         (no (draw-row writer (1- depth))))
    (make-statement
     :lines (list (format nil "when ~a {" (expression-text test))
                  (indent-lines (append (print-row "true" yes) (print-row "false" no)) 1)
                  "}")
     :work (lambda (state)
             (run-statements (if (work-out test state) yes no) state)))))

(defun draw-loop (writer depth)
  "The counter goes into the first statement, so that it is read."
  (let* ((source (writer-source writer))
         (inner (copy-writer writer))
         (place (make-value :name (take-new-name writer "at") :type "usize"))
         (item (make-value :name (take-new-name writer "turn") :type "u32"))
         (last-place (draw-range source 1 5)))
    (setf (writer-values inner) (cons item (writer-values writer)))

    (let ((statements (append (draw-statements inner (choose-one-of source 1 2 3) (1- depth))
                              (list (draw-write inner)))))
      (make-statement
       :lines (list (format nil "for ~a in 0..~d {" (value-name place) last-place)
                    (format nil "    ~a = wrap(~a, u32)" (value-name item) (value-name place))
                    (format nil "    _ = ~a" (value-name item))
                    (indent-lines (list-lines statements) 1)
                    "}")
       :work (lambda (state)
               (loop for number from 0 to last-place
                     do (setf (gethash (value-name item) state) number)
                        (run-statements statements state)))))))

(defun print-giving-row (truth statements expression)
  "A row of a when that gives a value behind its statements."
  (list (format nil "~a -> {" truth)
        (indent-lines (append (list-lines statements) (list (expression-text expression))) 1)
        "}"))

(defun draw-giving-when (writer depth)
  "A variable takes what a when gives, and the rows write variables and may end the function."
  (let* ((source (writer-source writer))
         (variable (choose source (writer-variables writer)))
         (name (value-name variable))
         (type (value-type variable))
         (test (draw-test writer))
         (yes (draw-row writer (1- depth)))
         (no (draw-statements writer 1 (1- depth)))
         (yes-value (make-cast (draw-number writer) "u32" type))
         (no-value (make-cast (draw-number writer) "u32" type)))
    (make-statement
     :lines (list (format nil "~a = when ~a {" name (expression-text test))
                  (indent-lines (append (print-giving-row "true" yes yes-value)
                                        (print-giving-row "false" no no-value))
                                1)
                  "}")
     :work (lambda (state)
             (let ((is-yes (work-out test state)))
               (run-statements (if is-yes yes no) state)
               (setf (gethash name state) (work-out (if is-yes yes-value no-value) state)))))))

(defstruct fold
  "A reduce over places. Its result, the total that it holds and the item are values of type u32."
  result
  held
  item
  place-name
  last-place
  first-value
  statements
  next-value)

(defun print-fold (fold)
  (let ((item-name (value-name (fold-item fold)))
        (result-name (value-name (fold-result fold))))
    (list (format nil "~a = for ~a in 0..~d, reduce ~a: u32 = ~a {"
                  result-name (fold-place-name fold) (fold-last-place fold)
                  (value-name (fold-held fold)) (expression-text (fold-first-value fold)))
          (indent-lines (append (list (format nil "~a = wrap(~a, u32)"
                                              item-name (fold-place-name fold))
                                      (format nil "_ = ~a" item-name))
                                (list-lines (fold-statements fold))
                                (list (expression-text (fold-next-value fold))))
                        1)
          "}"
          (format nil "_ = ~a" result-name))))

(defun run-fold (fold state)
  (let ((held-name (value-name (fold-held fold))))
    (setf (gethash held-name state) (work-out (fold-first-value fold) state))

    (loop for number from 0 to (fold-last-place fold)
          do (setf (gethash (value-name (fold-item fold)) state) number)
             (run-statements (fold-statements fold) state)
             (setf (gethash held-name state) (work-out (fold-next-value fold) state)))

    (setf (gethash (value-name (fold-result fold)) state) (read-name state held-name))))

(defun fill-fold (fold writer depth)
  "The statements of the body, which write variables, and the next total."
  (let ((inner (copy-writer writer))
        (held (fold-held fold)))
    (setf (writer-values inner) (list* held (fold-item fold) (writer-values writer)))
    (setf (fold-statements fold)
          (append (draw-statements inner (choose-one-of (writer-source writer) 1 2) depth)
                  (list (draw-write inner))))
    (setf (fold-next-value fold)
          (mix-numbers "^"
                       (mix-numbers "*%" (read-value held) (make-fixed 5))
                       (draw-number inner)))

    fold))

(defun draw-fold (writer depth)
  "The writer knows the result from there on."
  (let* ((names (loop for word in '("folded" "held" "turn")
                      collect (make-value :name (take-new-name writer word) :type "u32")))
         (fold (make-fold :result (first names)
                          :held (second names)
                          :item (third names)
                          :place-name (take-new-name writer "at")
                          :last-place (draw-range (writer-source writer) 1 5)
                          :first-value (draw-number writer))))
    (fill-fold fold writer (1- depth))
    (push (fold-result fold) (writer-values writer))

    (make-statement :lines (print-fold fold)
                    :work (lambda (state) (run-fold fold state)))))

(defun draw-each (writer depth)
  "Hands a function with rows to each. A ret in it ends the function around the call."
  (let* ((source (writer-source writer))
         (last-place (draw-range source 1 5))
         (chosen-place (draw-below source (1+ last-place)))
         (chosen (draw-row writer (1- depth)))
         (others (append (draw-row writer (1- depth)) (list (draw-write writer))))
         (place-name (take-new-name writer "at")))
    (make-statement
     :lines (list (format nil "each(0..~d, (~a) -> when ~a {" last-place place-name place-name)
                  (indent-lines (append (print-row (format nil "~d" chosen-place) chosen)
                                        (print-row "_" others))
                                1)
                  "})")
     :work (lambda (state)
             (loop for place from 0 to last-place
                   do (run-statements (if (= place chosen-place) chosen others) state))))))

(defun draw-local (writer)
  "Keeps a test under a name. The writer knows the name from there on."
  (let* ((value (make-value :name (take-new-name writer "found") :type "bool"))
         (name (value-name value))
         (test (draw-test writer)))
    (push value (writer-values writer))

    (make-statement :lines (list (format nil "~a = ~a" name (expression-text test))
                                 (format nil "_ = ~a" name))
                    :work (lambda (state)
                            (setf (gethash name state) (work-out test state))))))

(defun find-weights (writer depth)
  "A caller ends less often than the functions that it calls, so that more of it runs."
  (let ((ends (if (string= (writer-result writer) *whole-result*) 15 40))
        (waits (if (writer-has-waits writer) 45 0)))
    (if (plusp depth)
        (list 25 ends 15 18 10 waits 12 10 10)
        (list 40 ends 20 0 0 waits 0 0 0))))

(defun draw-statement (writer depth)
  (let ((kind (first (choose-many (writer-source writer)
                                  '(:write :end :local :when :loop :wait :give :fold :each)
                                  1
                                  (find-weights writer depth)))))
    (ecase kind
      (:write (draw-write writer))
      (:end (draw-end-line writer))
      (:local (draw-local writer))
      (:when (draw-when writer depth))
      (:loop (draw-loop writer depth))
      (:wait (draw-wait writer depth))
      (:give (draw-giving-when writer depth))
      (:fold (draw-fold writer depth))
      (:each (draw-each writer depth)))))

(defun draw-statements (writer count depth)
  "Names that a block makes end with it."
  (let ((inner (copy-writer writer)))
    (loop repeat count
          collect (draw-statement inner depth))))

(defun draw-body (writer count)
  "The statements of a function and what it gives at its end."
  (let ((inner (copy-writer writer)))
    (values (loop repeat count
                  collect (draw-statement inner *depth-of-a-body*))
            (draw-ending inner))))
