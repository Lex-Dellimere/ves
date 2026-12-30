;;;; Loops: walks over a list that they may change, places that a loop keeps, and counted loops.

(defpackage :out-of-range-loops
  (:use :cl :ves-base/seeded-random :more-random :out-of-range-model :out-of-range-writer
        :out-of-range-expressions)
  (:import-from :steps #:make-statement #:statement-lines #:list-lines #:run-statements)
  (:import-from :routines #:make-expression #:expression-text #:work-out)
  (:import-from :out-of-range-checks #:write-check #:write-use)
  (:import-from :out-of-range-growing #:write-growing #:write-copy #:find-other-list)
  (:import-from :out-of-range-guards #:write-after)
  (:export #:write-walk #:write-kept #:write-each #:write-counted))

(in-package :out-of-range-loops)

(defstruct walk
  "A loop over the places of a list, as the statements in its body see it."
  list-name
  counter
  scope
  indent)

(defun make-counter-place (counter)
  (make-expression :text counter
                   :work (lambda (environment) (read-variable environment counter))))

(defun write-read (writer walk)
  "A use of the list of this walk or of one around it, at the place of that walk."
  (destructuring-bind (list-name . counter)
      (choose (writer-source writer) (writer-loops writer))
    (write-use writer list-name (make-counter-place counter) (walk-indent walk))))

(defun write-emptying (indent text name)
  (make-simple-statement indent
                         text
                         (lambda (environment) (write-variable environment name '()))))

(defun write-clearing-by-bit (writer indent name)
  (let* ((bit (choose (writer-source writer) '(1 2 4)))
         (lines (list (margin-line indent "when sum & ~d {" bit)
                      (margin-line indent "    0 -> emptied(~a)" name)
                      (margin-line indent "    _ -> none")
                      (margin-line indent "}"))))
    (make-statement
     :lines lines
     :work (lambda (environment)
             (unless (logtest (read-variable environment "sum") bit)
               (write-variable environment name '()))))))

(defun write-swap (writer indent name other)
  (note-changed writer other)

  (make-simple-statement indent
                         (format nil "swapped(~a, ~a)" name other)
                         (lambda (environment)
                           (let ((items (read-variable environment name)))
                             (write-variable environment name
                                             (read-variable environment other))
                             (write-variable environment other items)))))

(defun write-clearing-in-round (indent name counter)
  (let ((lines (list (margin-line indent "when ~a {" counter)
                     (margin-line indent "    1 -> ~a = Bounded()" name)
                     (margin-line indent "    _ -> none")
                     (margin-line indent "}"))))
    (make-statement
     :lines lines
     :work (lambda (environment)
             (when (= (read-variable environment counter) 1)
               (write-variable environment name '()))))))

(defun write-change (writer walk)
  "A statement that changes a list while a walk may be going over it."
  (let* ((way (draw-fraction (writer-source writer)))
         (name (walk-list-name walk))
         (other (find-other-list name))
         (indent (walk-indent walk)))
    (cond
      ((< way 0.22d0) (write-growing writer (walk-scope walk) indent 3))
      ((< way 0.26d0) (write-emptying indent (format nil "~a = Bounded()" name) name))
      ((< way 0.3d0) (write-copy name indent))
      ((< way 0.45d0) (write-emptying indent (format nil "emptied(~a)" name) name))
      ((< way 0.55d0)
       (note-changed writer other)
       (write-emptying indent (format nil "emptied(~a)" other) other))
      ((< way 0.65d0)
       (write-emptying indent (format nil "_ = exchange(~a, Bounded())" name) name))
      ((< way 0.8d0) (write-clearing-by-bit writer indent name))
      ((< way 0.9d0) (write-swap writer indent name other))
      (t (write-clearing-in-round indent name (walk-counter walk))))))

(defun write-emptying-inside (writer indent name)
  "Perhaps a line that empties one of the lists in a loop over list, or NIL."
  (let ((way (draw-fraction (writer-source writer)))
        (other (find-other-list name)))
    (cond
      ((< way 0.3d0) (write-emptying indent (format nil "    emptied(~a)" name) name))
      ((< way 0.5d0)
       (note-changed writer other)
       (write-emptying indent (format nil "    emptied(~a)" other) other))
      ((< way 0.6d0) (write-emptying indent (format nil "    ~a = Bounded()" name) name)))))

(defun write-list-loop (writer walk)
  "A loop over the list of constants inside of a walk, which uses the place of that walk."
  (let* ((item (format nil "x~d" (take-number writer)))
         (indent (walk-indent walk))
         (name (walk-list-name walk))
         (head (list (margin-line indent "for ~a in list {" item)
                     (margin-line indent "    sum = sum +% ~a" item)))
         (used (write-use writer name (make-counter-place (walk-counter walk)) (1+ indent)))
         (emptying (write-emptying-inside writer indent name))
         (inside (if emptying (list used emptying) (list used))))
    (make-statement
     :lines (append head (list-lines inside) (list (margin-line indent "}")))
     :work (lambda (environment)
             (dolist (value (read-variable environment "list"))
               (add-to-sum environment value)
               (run-statements inside environment))))))

(defun write-nested (writer walk depth)
  (if (is-chosen (writer-source writer) 0.65d0)
      (write-walk writer (walk-scope walk) (walk-indent walk) (1+ depth))
      (write-list-loop writer walk)))

(defun write-walk-body (writer walk depth)
  "The statements of a walk, which the walks inside of it count among those around them."
  (let ((source (writer-source writer))
        (around (writer-loops writer)))
    (setf (writer-loops writer)
          (append around (list (cons (walk-list-name walk) (walk-counter walk)))))

    (let* ((deep (length (writer-loops writer)))
           (steps (append
                   (when (is-chosen source (if (= deep 1) 0.25d0 0.12d0))
                     (list (write-change writer walk)))
                   (loop repeat (choose source '(1 1 2))
                         collect (write-read writer walk))
                   (when (and (< deep 3) (is-chosen source 0.55d0))
                     (list (write-nested writer walk depth)))
                   (when (is-chosen source (if (= deep 1) 0.45d0 0.3d0))
                     (list (write-change writer walk)))
                   (when (is-chosen source 0.35d0)
                     (list (write-read writer walk))))))
      (setf (writer-loops writer) around)

      steps)))

(defun is-word-letter (letter)
  (or (alphanumericp letter) (char= letter #\_)))

(defun mentions-word (text word)
  "Whether the word stands in the text with no letter, digit or underscore next to it."
  (loop for start = (search word text) then (search word text :start2 (1+ start))
        while start
        thereis (let ((end (+ start (length word))))
                  (and (or (zerop start) (not (is-word-letter (char text (1- start)))))
                       (or (= end (length text)) (not (is-word-letter (char text end))))))))

(defun print-walk (walk steps first-place added is-for indent)
  "The lines of a walk. Items are added before it, and a body that doesn't name its counter does."
  (let* ((counter (walk-counter walk))
         (name (walk-list-name walk))
         (head (format nil "~d..(length(~a) - 1)" first-place name))
         (body (list-lines steps))
         (is-named (some (lambda (line) (mentions-word (line-text line) counter)) body)))
    (append
     (loop for place below added
           collect (margin-line indent "add_one(~a, ~d)" name (+ place 7)))
     (if is-for
         (list (margin-line indent "for ~a in ~a {" counter head))
         (list (margin-line indent "each(~a, (~a) -> when ~a {" head counter counter)
               (margin-line indent "    _ -> {")))
     body
     (unless is-named
       (list (margin-line (walk-indent walk) "_ = ~a" counter)))
     (if is-for
         (list (margin-line indent "}"))
         (list (margin-line indent "    }") (margin-line indent "})"))))))

(defun make-walk-work (walk steps first-place added)
  (let ((name (walk-list-name walk)))
    (lambda (environment)
      (change-variable environment name
                       (lambda (items)
                         (let ((longer (append items (loop for place below added
                                                           collect (+ place 7)))))
                           (subseq longer 0 (min 6 (length longer))))))

      (loop for place from first-place below (length (read-variable environment name))
            do (write-variable environment (walk-counter walk) place)
               (run-statements steps environment)))))

(defun write-walk (writer scope indent depth)
  "A loop over the places of a list that its body may shorten, replace or hand on."
  (let* ((source (writer-source writer))
         (list-name (choose source '("la" "lb")))
         (counter (format nil "w~d" (take-number writer)))
         (first-place (choose source '(0 0 1))))
    (note-changed writer list-name)

    (let* ((added (choose source (if (writer-loops writer) '(0 0 2) '(0 2 3 4))))
           (is-for (string= (choose source '("for" "for" "for" "each")) "for"))
           (walk (make-walk :list-name list-name
                            :counter counter
                            :scope (add-bound scope counter 0 5)
                            :indent (+ indent (if is-for 1 2))))
           (steps (write-walk-body writer walk depth)))
      (make-statement
       :lines (print-walk walk steps first-place added is-for indent)
       :work (make-walk-work walk steps first-place added)))))

(defun draw-kept-end (writer list-name)
  "The last place that the loop takes, and whether it is one too far."
  (let* ((is-changing (is-changing writer list-name))
         (end (if is-changing (format nil "length(~a) - 1" list-name) "3"))
         (is-far (< (draw-fraction (writer-source writer)) 0.15d0)))
    (when is-far
      (setf end (if is-changing (format nil "length(~a)" list-name) "4")))

    (values (if (and is-changing (not is-far))
                (format nil "0..(~a)" end)
                (format nil "0..~a" end))
            is-far)))

(defun draw-step-before (writer scope indent depth share)
  "A statement in or behind the loop, or NIL."
  (when (< (draw-fraction (writer-source writer)) share)
    (write-step writer scope indent (1+ depth))))

(defstruct kept
  "A loop that keeps a place in a variable when a test holds, and a use of the list behind it."
  variable
  counter
  list-name
  first-place
  is-kept-first
  is-far)

(defun print-kept-test (kept test offset indent)
  "The when in the loop that keeps the place."
  (list (margin-line indent "when ~a {" (expression-text test))
        (margin-line indent "    true -> ~a = ~a~a"
                     (kept-variable kept) (kept-counter kept) (if (plusp offset) " + 1" ""))
        (margin-line indent "    false -> none")
        (margin-line indent "}")))

(defun make-kept-work (kept test offset before behind after-loop)
  "The statements are those before and behind the test in the loop, and those after the loop."
  (lambda (environment)
    (when (kept-is-kept-first kept)
      (write-variable environment (kept-variable kept) (kept-first-place kept)))

    (loop for place below (+ (length (read-variable environment (kept-list-name kept)))
                             (if (kept-is-far kept) 1 0))
          do (write-variable environment (kept-counter kept) place)
             (run-statements before environment)

             (when (work-out test environment)
               (write-variable environment (kept-variable kept) (+ place offset)))

             (run-statements behind environment))

    (run-statements after-loop environment)))

(defun write-kept-loop (writer scope indent depth kept range)
  (let* ((source (writer-source writer))
         (counter (kept-counter kept))
         (inner (add-bound scope counter 0 8))
         (before (draw-step-before writer inner (1+ indent) depth 0.25d0))
         (test (draw-test writer inner))
         (offset (choose source '(0 0 0 0 1)))
         (behind (draw-step-before writer inner (1+ indent) depth 0.2d0))
         (more (draw-step-before writer scope indent depth 0.25d0))
         (used (write-after writer scope (kept-list-name kept) (kept-variable kept) indent))
         (after-loop (if more (list more used) (list used))))
    (make-statement
     :lines (append
             (when (kept-is-kept-first kept)
               (list (margin-line indent "~a = ~d" (kept-variable kept) (kept-first-place kept))))
             (list (margin-line indent "for ~a in ~a {" counter range))
             (when before (statement-lines before))
             (print-kept-test kept test offset (1+ indent))
             (when behind (statement-lines behind))
             (list (margin-line (1+ indent) "_ = ~a" counter)
                   (margin-line indent "}"))
             (list-lines after-loop))
     :work (make-kept-work kept test offset
                           (if before (list before) '())
                           (if behind (list behind) '())
                           after-loop))))

(defun list-keepers (writer scope)
  "The variables that can hold a place."
  (remove-if-not (lambda (name)
                   (let ((type (find-variable-type writer name)))
                     (and (>= (find-type-high type) 9) (<= (find-type-low type) 0))))
                 (list-variables-in writer scope)))

(defun write-kept-in (writer scope indent depth variable)
  (note-changed writer variable)

  (let* ((source (writer-source writer))
         (dyn (writer-changing-lists writer))
         (list-name (choose source (append dyn (last dyn) '("list"))))
         (counter (format nil "i~d" (take-number writer)))
         (is-kept-first (< (draw-fraction source) 0.6d0))
         (first-place (choose source '(0 0 0 1))))
    (multiple-value-bind (range is-far) (draw-kept-end writer list-name)
      (write-kept-loop writer scope indent depth
                       (make-kept :variable variable
                                  :counter counter
                                  :list-name list-name
                                  :first-place first-place
                                  :is-kept-first is-kept-first
                                  :is-far is-far)
                       range))))

(defun write-kept (writer scope indent depth)
  (let ((keepers (list-keepers writer scope)))
    (if keepers
        (write-kept-in writer scope indent depth (choose (writer-source writer) keepers))
        (write-check writer scope indent))))

(defun write-each-rows (writer inner indent depth most)
  "The row of the items up to the number, and perhaps one of the others."
  (let* ((source (writer-source writer))
         (row (write-block writer inner (+ indent 2) (1+ depth) (choose source '(1 2 3))))
         (other (when (< (draw-fraction source) 0.5d0)
                  (write-block writer inner (+ indent 2) (1+ depth) 1))))
    (values (append (list (margin-line indent "    0..~d -> {" most))
                    (statement-lines row)
                    (list (margin-line indent "    }"))
                    (if other
                        (append (list (margin-line indent "    _ -> {"))
                                (statement-lines other)
                                (list (margin-line indent "    }")))
                        (list (margin-line indent "    _ -> none"))))
            row
            other)))

(defun write-each (writer scope indent depth)
  "An each over a list of the caller or over a range, with rows over its item."
  (let ((source (writer-source writer))
        (item (format nil "x~d" (take-number writer))))
    (setf (writer-is-in-each writer) t)

    (let* ((most (choose source '(1 3 5 8)))
           (is-over-some (< (draw-fraction source) 0.7d0))
           (inner (add-bound scope item 0 #xFFFFFFFF))
           (head (margin-line indent "each(~a, (~a) -> when ~a {"
                              (if is-over-some "some" "0..5") item item)))
      (multiple-value-bind (rows row other) (write-each-rows writer inner indent depth most)
        (setf (writer-is-in-each writer) nil)

        (make-statement
         :lines (append (list head) rows (list (margin-line indent "})")))
         :work (lambda (environment)
                 (dolist (value (if is-over-some
                                    (read-variable environment "some")
                                    '(0 1 2 3 4 5)))
                   (write-variable environment item value)

                   (cond
                     ((<= value most) (run-statement row environment))
                     (other (run-statement other environment))))))))))

(defun make-fixed-range (writer)
  (let* ((source (writer-source writer))
         (low (choose source '(0 0 1)))
         (high (+ low (choose source '(1 3 7 8 9)))))
    (values (format nil "~d..~d" low high)
            (lambda (environment)
              (declare (ignore environment))
              (values low high))
            low
            high)))

(defun make-held-range (writer scope)
  "From 0 to a leaf that is never below zero, held at a small number."
  (let* ((source (writer-source writer))
         (positive (remove-if (lambda (bound) (minusp (bound-low bound))) scope))
         (leaf (draw-leaf writer (or positive scope)))
         (most (choose source '(3 7 8))))
    (when (minusp (operand-low leaf))
      (setf leaf (make-operand :text "sum"
                               :work (lambda (environment) (read-variable environment "sum"))
                               :low 0
                               :high #xFFFFFFFF)))

    (values (format nil "0..min([~a, ~d])" (operand-text leaf) most)
            (lambda (environment)
              (values 0 (min (work-out-operand leaf environment) most)))
            0
            most)))

(defun make-list-range (writer)
  (let ((name (choose (writer-source writer) (writer-changing-lists writer))))
    (values (format nil "0..(length(~a) -| 1)" name)
            (lambda (environment)
              (values 0 (max 0 (1- (length (read-variable environment name))))))
            0
            7)))

(defun draw-loop-range (writer scope)
  "The text of a range, the work of its ends, and the limits of its counter."
  (let ((way (draw-fraction (writer-source writer))))
    (cond
      ((< way 0.5d0) (make-fixed-range writer))
      ((< way 0.75d0) (make-held-range writer scope))
      (t (make-list-range writer)))))

(defun write-counted (writer scope indent depth)
  "A for over a range."
  (let ((counter (format nil "i~d" (take-number writer))))
    (multiple-value-bind (range find-ends low high) (draw-loop-range writer scope)
      (let* ((head (margin-line indent "for ~a in ~a {" counter range))
             (body (write-block writer
                                (add-bound scope counter low high)
                                (1+ indent)
                                (1+ depth)
                                (choose (writer-source writer) '(1 2 3)))))
        (make-statement
         :lines (append (list head)
                        (statement-lines body)
                        (list (margin-line indent "    _ = ~a" counter)
                              (margin-line indent "}")))
         :work (lambda (environment)
                 (multiple-value-bind (first-place last-place) (funcall find-ends environment)
                   (loop for place from first-place to last-place
                         do (write-variable environment counter place)
                            (run-statement body environment)))))))))
