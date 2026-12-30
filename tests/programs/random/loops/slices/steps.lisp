;;;; Statements and loops over the lists that a function gets.

(defpackage :slices-steps
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :slices-places)
  (:import-from :shared-choices #:choose-weighted #:make-namer)
  (:import-from :loop-steps #:statement #:make-statement #:list-lines #:run-statements #:grow-total)
  (:export #:make-writer #:make-scope #:draw-loop #:make-total-statement))

(in-package :slices-steps)

(defparameter *deepest-loop* 2)

(defstruct writer
  "The lists are those that the function gets. A function that keeps the last counter has a name for
it."
  source
  lists
  keeps-last
  (namer (make-namer)))

(defstruct scope
  "The counters and the items that a statement can read. The names of items have types."
  (spans '())
  (items '()))

(defstruct loop-head
  "What stands between for and the brace, what a round adds to the scope, and the rounds."
  text
  span
  items
  rounds)

(defun new-name (writer word)
  (funcall (writer-namer writer) word))

(defun find-list-type (writer list-name)
  (if (string= list-name "out")
      "u32"
      (given-list-type (find list-name (writer-lists writer)
                             :key #'given-list-name
                             :test #'string=))))

(defun list-readable-names (writer)
  (cons "out" (mapcar #'given-list-name (writer-lists writer))))

(defun list-reads (writer scope)
  "One read for each counter and list that go together, as pairs of an expression and its type."
  (loop with source = (writer-source writer)
        for span in (scope-spans scope)
        append (loop for list-name in (list-readable-names writer)
                     for place = (draw-place source span list-name)
                     when place
                       collect (cons (read-item list-name place)
                                     (find-list-type writer list-name)))))

(defun list-raw-values (writer scope)
  "Pairs of an expression and its type."
  (append (list-reads writer scope)
          (loop for (name . type) in (scope-items scope)
                collect (cons (read-named name) type)
                collect (cons (read-named name) type))
          (list (cons (read-named "n") "u32"))))

(defun draw-bytes-value (writer scope)
  "Joined bytes of a list, or NIL."
  (let ((byte-lists (remove "u8" (writer-lists writer) :key #'given-list-type :test-not #'string=)))
    (when (and byte-lists (scope-spans scope))
      (draw-joined-bytes (writer-source writer)
                         (scope-spans scope)
                         (given-list-name (choose (writer-source writer) byte-lists))))))

(defun widen-counter (span)
  (widen (read-named (span-name span)) "u64"))

(defun draw-simple-value (writer scope)
  "A number of 64 bits."
  (let* ((source (writer-source writer))
         (way (draw-fraction source))
         (joined (when (< way 0.25d0)
                   (draw-bytes-value writer scope))))
    (cond
      (joined joined)
      ((and (> way 0.88d0) (scope-spans scope))
       (widen-counter (choose source (scope-spans scope))))
      (t (destructuring-bind (value . type) (choose source (list-raw-values writer scope))
           (widen value type))))))

(defun join-values (sign one two)
  (make-expression :text (format nil "(~a ~a ~a)" (expression-text one) sign (expression-text two))
                   :work (lambda (state)
                           (cut-number (apply-operator sign
                                                       (work-out one state)
                                                       (work-out two state))
                                       "u64"))))

(defun draw-value (writer scope)
  (let ((source (writer-source writer))
        (value (draw-simple-value writer scope)))
    (if (is-chosen source 0.4d0)
        (join-values (choose-one-of source "+%" "-%" "^" "&" "|" "*%")
                     value
                     (draw-simple-value writer scope))
        value)))

(defun draw-compared-number (source type sign)
  "A number for which the comparison may hold and may fail."
  (let ((most (find-most type)))
    (cond
      ((string= sign ">") (choose-one-of source 0 1 7 100 (ash most -1)))
      ((string= sign "==") (choose-one-of source 0 1 7 100 (ash most -1) most))
      (t (choose-one-of source 1 7 100 (ash most -1) most)))))

(defun draw-test (writer scope)
  "A value beside a number that it may well have."
  (let ((source (writer-source writer)))
    (destructuring-bind (value . type) (choose source (list-raw-values writer scope))
      (let* ((sign (choose-one-of source "<" ">" "==" ">="))
             (number (draw-compared-number source type sign)))
        (make-expression :text (format nil "~a ~a ~d" (expression-text value) sign number)
                         :work (lambda (state)
                                 (compare-numbers sign (work-out value state) number)))))))

(defun make-total-statement (value factor)
  (make-statement
   :lines (list (format nil "total = (total *% ~d) +% ~a" factor (expression-text value)))
   :work (lambda (state)
           (let ((number (work-out value state)))
             (grow-total (gethash "total" state) factor number)))))

(defun draw-total (writer scope depth)
  (declare (ignore depth))
  (make-total-statement (draw-value writer scope)
                        (choose-one-of (writer-source writer) 1 3 31)))

(defun draw-write (writer scope depth)
  "A write into the list out, or a sum where no counter is sure to stay inside."
  (let* ((source (writer-source writer))
         (span (when (scope-spans scope)
                 (choose source (scope-spans scope))))
         (place (when span
                  (draw-place source span "out")))
         (value (draw-value writer scope)))
    (if place
        (make-statement
         :lines (list (format nil "out[~a] = wrap(~a, u32)"
                              (expression-text place) (expression-text value)))
         :work (lambda (state)
                 (let ((number (cut-number (work-out value state) "u32")))
                   (setf (aref (read-name state "out") (work-out place state)) number))))
        (draw-total writer scope depth))))

(defun draw-early-end (writer scope depth)
  "The throw is caught around the statements of the function."
  (declare (ignore depth))
  (let ((test (draw-test writer scope))
        (more (draw-below (writer-source writer) 100)))
    (make-statement
     :lines (list (format nil "when ~a {" (expression-text test))
                  (format nil "    true -> ret total +% ~d" more)
                  "    false -> none"
                  "}")
     :work (lambda (state)
             (when (work-out test state)
               (throw :ret (cut-number (+ (read-name state "total") more) "u64")))))))

(defun draw-guarded (writer scope depth)
  (declare (ignore depth))
  (let ((test (draw-test writer scope))
        (guarded (funcall (choose-one-of (writer-source writer) 'draw-total 'draw-write)
                          writer
                          scope
                          *deepest-loop*)))
    (make-statement
     :lines (append (list (format nil "when ~a {" (expression-text test))
                          "    true -> {"
                          (indent-lines (list-lines (list guarded)) 2)
                          "    }"
                          "    false -> none"
                          "}"))
     :work (lambda (state)
             (when (work-out test state)
               (run-statements (list guarded) state))))))

(defparameter *statement-makers*
  '((draw-total . 40) (draw-write . 26) (draw-early-end . 9) (draw-guarded . 12)))

(defun draw-statement (writer scope depth)
  (let ((makers (if (< depth *deepest-loop*)
                    (append *statement-makers* '((draw-loop . 13)))
                    *statement-makers*)))
    (funcall (choose-weighted (writer-source writer) makers) writer scope depth)))

(defun make-number (number)
  (make-expression :text (format nil "~d" number) :work (constantly number)))

(defun draw-start (writer)
  "The first number of a range, which is fixed or hangs on a parameter, and its least."
  (let* ((source (writer-source writer))
         (fixed (choose-one-of source 0 0 1 1 3 5 7))
         (limit (choose-one-of source 2 3 4 8)))
    (if (is-chosen source 0.7d0)
        (values (make-number fixed) fixed)
        (values (make-expression
                 :text (format nil "(wrap(n, usize) % ~d)" limit)
                 :work (lambda (state) (mod (read-name state "n") limit)))
                0))))

(defstruct range-end
  "The last number of a range, the most it can be, and the lists of which it stays so far from the
last item."
  value
  most
  (inside '())
  (slack 0))

(defun make-fixed-end (source)
  (let ((number (choose-one-of source 1 2 2 3 5 5 7 8 11 11)))
    (make-range-end :value (make-number number) :most number)))

(defun make-parameter-end (source)
  "It may lie below the start, and then the range is empty."
  (let ((limit (choose-one-of source 3 6 12)))
    (make-range-end :value (make-expression
                            :text (format nil "(wrap(m, usize) % ~d)" limit)
                            :work (lambda (state) (mod (read-name state "m") limit)))
                    :most (1- limit))))

(defun make-length-end (list-name slack)
  (make-range-end :value (make-expression
                          :text (format nil "(length(~a) - ~d)" list-name (1+ slack))
                          :work (lambda (state)
                                  (- (length (read-name state list-name)) 1 slack)))
                  :most (- *most-length* 1 slack)
                  :inside (list list-name)
                  :slack slack))

(defun make-shorter-end (one two)
  "The end of the shorter list."
  (make-range-end :value (make-expression
                          :text (format nil "(min([length(~a), length(~a)]) - 1)" one two)
                          :work (lambda (state)
                                  (1- (min (length (read-name state one))
                                           (length (read-name state two))))))
                  :most (1- *most-length*)
                  :inside (list one two)))

(defun draw-range-end (writer)
  (let* ((source (writer-source writer))
         (names (mapcar #'given-list-name (writer-lists writer)))
         (way (draw-fraction source)))
    (cond
      ((< way 0.3d0) (make-fixed-end source))
      ((< way 0.45d0) (make-parameter-end source))
      ((and (< way 0.65d0) (rest names))
       (apply #'make-shorter-end (choose-some source names 2)))
      (t (make-length-end (choose source names) (choose-one-of source 0 0 0 1 3))))))

(defun draw-inner-end (scope)
  "The inner loop runs up to the counter of the outer one."
  (let ((outer (first (scope-spans scope))))
    (make-range-end :value (read-named (span-name outer))
                    :most (span-most outer)
                    :inside (span-inside outer)
                    :slack (span-slack outer))))

(defun draw-range-head (writer scope)
  (let* ((source (writer-source writer))
         (name (new-name writer "at"))
         (end (if (and (scope-spans scope) (is-chosen source 0.4d0))
                  (draw-inner-end scope)
                  (draw-range-end writer))))
    (multiple-value-bind (start least) (draw-start writer)
      (make-loop-head
       :text (format nil "~a in ~a..~a"
                     name (expression-text start) (expression-text (range-end-value end)))
       :span (make-span :name name
                        :least least
                        :most (range-end-most end)
                        :inside (range-end-inside end)
                        :slack (range-end-slack end))
       :rounds (lambda (state run-round)
                 (loop for number from (work-out start state)
                         to (work-out (range-end-value end) state)
                       do (setf (gethash name state) number)
                          (funcall run-round)))))))

(defun draw-part (source list-name)
  "The text of a list or of a part of it, the place of its first item, and its length, or NIL for a
length that is not known."
  (if (is-chosen source 0.4d0)
      (values list-name 0 nil)
      (let* ((first-place (choose-one-of source 0 1 3 5))
             (last-place (draw-range source first-place *least-length*)))
        (values (format nil "~a[~d..~d]" list-name first-place last-place)
                first-place
                (1+ (- last-place first-place))))))

(defun draw-item-head (writer scope)
  "A loop over the items of a list or of a part of it, some with their numbers."
  (declare (ignore scope))
  (let* ((source (writer-source writer))
         (given (choose source (writer-lists writer)))
         (list-name (given-list-name given))
         (item (new-name writer "item"))
         (counter (when (is-chosen source 0.5d0)
                    (new-name writer "at"))))
    (multiple-value-bind (text first-place count) (draw-part source list-name)
      (make-loop-head
       :text (if counter
                 (format nil "(~a, ~a) in enumerate(~a)" counter item text)
                 (format nil "~a in ~a" item text))
       :span (when counter
               (make-span :name counter
                          :most (1- (or count *most-length*))
                          :inside (list list-name)
                          :slack first-place))
       :items (list (cons item (given-list-type given)))
       :rounds (lambda (state run-round)
                 (loop with items = (read-name state list-name)
                       for number from 0 below (or count (length items))
                       do (setf (gethash item state) (aref items (+ first-place number)))
                          (when counter
                            (setf (gethash counter state) number))
                          (funcall run-round)))))))

(defun draw-pair-head (writer scope)
  "A loop over parts of two lists side by side, which start at places of their own."
  (declare (ignore scope))
  (let* ((source (writer-source writer))
         (lists (loop repeat 2
                      collect (choose source (writer-lists writer))))
         (items (list (new-name writer "one") (new-name writer "two")))
         (count (draw-range source 1 8))
         (starts (loop repeat 2
                       collect (draw-below source (- *least-length* count)))))
    (make-loop-head
     :text (format nil "(~{~a~^, ~}) in zip(~{~a~^, ~})"
                   items
                   (loop for given in lists
                         for start in starts
                         collect (format nil "~a[~d..~d]"
                                         (given-list-name given) start (+ start count -1))))
     :items (loop for item in items
                  for given in lists
                  collect (cons item (given-list-type given)))
     :rounds (lambda (state run-round)
               (dotimes (number count)
                 (loop for item in items
                       for given in lists
                       for start in starts
                       do (setf (gethash item state)
                                (aref (read-name state (given-list-name given)) (+ start number))))
                 (funcall run-round))))))

(defun widen-scope (scope head)
  (make-scope :spans (if (loop-head-span head)
                         (cons (loop-head-span head) (scope-spans scope))
                         (scope-spans scope))
              :items (append (loop-head-items head) (scope-items scope))))

(defun make-last-statement (span)
  (let ((name (span-name span)))
    (make-statement :lines (list (format nil "last = ~a" name))
                    :work (lambda (state)
                            (setf (gethash "last" state) (read-name state name))))))

(defun list-names-of-round (head)
  (append (when (loop-head-span head)
            (list (span-name (loop-head-span head))))
          (mapcar #'car (loop-head-items head))))

(defun make-plain-loop (writer head body)
  (let ((statements (append body
                            (when (and (writer-keeps-last writer) (loop-head-span head))
                              (list (make-last-statement (loop-head-span head)))))))
    (make-statement
     :lines (list (format nil "for ~a {" (loop-head-text head))
                  (indent-lines (append (list-lines statements)
                                        (loop for name in (list-names-of-round head)
                                              collect (format nil "_ = ~a" name)))
                                1)
                  "}")
     :work (lambda (state)
             (funcall (loop-head-rounds head)
                      state
                      (lambda () (run-statements statements state)))))))

(defun make-folding-loop (writer head inner)
  "The loop hands a sum from round to round, and may keep the old one."
  (let* ((source (writer-source writer))
         (held (new-name writer "held"))
         (made (new-name writer "made"))
         (first-number (draw-below source 9))
         (value (draw-value writer inner))
         (test (when (is-chosen source 0.4d0)
                 (draw-test writer inner)))
         (sum-text (format nil "(~a *% 3) +% ~a" held (expression-text value))))
    (make-statement
     :lines (append (list (format nil "~a = for ~a, reduce ~a: u64 = ~d {"
                                  made (loop-head-text head) held first-number))
                    (loop for name in (list-names-of-round head)
                          collect (format nil "    _ = ~a" name))
                    (if test
                        (list (format nil "    when ~a {" (expression-text test))
                              (format nil "        true -> ~a" held)
                              (format nil "        false -> ~a" sum-text)
                              "    }")
                        (list (format nil "    ~a" sum-text)))
                    (list "}" (format nil "total = total ^ ~a" made)))
     :work (lambda (state)
             (let ((sum first-number))
               (funcall (loop-head-rounds head)
                        state
                        (lambda ()
                          (unless (and test (work-out test state))
                            (grow-total sum 3 (work-out value state)))))
               (setf (gethash "total" state) (logxor (read-name state "total") sum)))))))

(defparameter *head-makers*
  '((draw-range-head . 60) (draw-item-head . 25) (draw-pair-head . 15)))

(defun draw-loop (writer scope depth)
  (let* ((source (writer-source writer))
         (head (funcall (choose-weighted source *head-makers*) writer scope))
         (inner (widen-scope scope head)))
    (if (is-chosen source 0.25d0)
        (make-folding-loop writer head inner)
        (make-plain-loop writer
                         head
                         (loop repeat (choose-one-of source 1 1 2 3)
                               collect (draw-statement writer inner (1+ depth)))))))
