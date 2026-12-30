;;;; Draws the statements of the functions of a program of memory, each with its work on the model.

(defpackage :memory-writer
  (:use :cl :ves-base/seeded-random :more-random :statement-trees :memory-model)
  (:import-from :routines #:make-expression #:expression-text #:work-out)
  (:export #:write-plan))

(in-package :memory-writer)

(defparameter *list-shapes*
  '(("ones" "u32" 8) ("twos" "u32" 8) ("bytes" "u8" 16) ("wides" "u64" 4))
  "The name, the type of an item and the length of each list of World.")

(defparameter *inner-names* '("left" "right"))

(defparameter *type-bits* '(("u8" . 8) ("u16" . 16) ("u32" . 32) ("u64" . 64)))

(defparameter *copied-parts*
  '(("ones" "twos") ("twos" "ones") ("ones" "ones") ("bytes" "bytes") ("rows" "rows")))

(defstruct writer
  "The loops around the statement are pairs of a name and the most it reaches, the outer ones
first. The locals are pairs of a part of World and the name of its variable."
  source
  (loops (make-array 8 :adjustable t :fill-pointer 0))
  (count 0)
  (locals '()))

(defstruct holder
  "Where a part of World lives: the text, and the table of a state that holds it under the key."
  text
  table
  key)

(defstruct place
  "A number that a statement can read and store."
  text
  type
  read
  store)

(defun next-name (writer start)
  (format nil "~a~d" start (incf (writer-count writer))))

(defun find-holder (writer name)
  (let ((local (cdr (assoc name (writer-locals writer) :test #'string=))))
    (if (and local (is-chosen (writer-source writer) 0.7d0))
        (make-holder :text local :table #'state-names :key local)
        (make-holder :text (format nil "world.~a" name) :table #'state-world :key name))))

(defun read-holder (holder state)
  (gethash (holder-key holder) (funcall (holder-table holder) state)))

(defun store-holder (holder state value)
  (setf (gethash (holder-key holder) (funcall (holder-table holder) state)) value))

(defun make-name-read (name)
  (lambda (state) (gethash name (state-names state))))

(defun draw-loop-index (writer count)
  "An index from the number of a loop around the statement."
  (let ((source (writer-source writer)))
    (destructuring-bind (name . most) (choose source (writer-loops writer))
      (if (and (< most count) (is-chosen source 0.7d0))
          (make-expression :text name :work (make-name-read name))
          (make-expression :text (format nil "~a % ~d" name count)
                           :work (lambda (state)
                                   (mod (gethash name (state-names state)) count)))))))

(defun draw-index (writer count)
  "An index into a list of this length."
  (let ((source (writer-source writer)))
    (cond
      ((is-chosen source 0.4d0)
       (let ((fixed (draw-below source count)))
         (make-expression :text (format nil "~d" fixed) :work (constantly fixed))))
      ((and (plusp (length (writer-loops writer))) (is-chosen source 0.6d0))
       (draw-loop-index writer count))
      (t (let ((number (draw-number writer 1)))
           (make-expression :text (format nil "~a % ~d" (expression-text number) count)
                            :work (lambda (state) (mod (work-out number state) count))))))))

(defun make-item-place (text type find-list index)
  (make-place :text text
              :type type
              :read (lambda (state) (aref (funcall find-list state) (work-out index state)))
              :store (lambda (state value)
                       (setf (aref (funcall find-list state) (work-out index state)) value))))

(defun make-field-place (text type find-table key)
  (make-place :text text
              :type type
              :read (lambda (state) (gethash key (funcall find-table state)))
              :store (lambda (state value)
                       (setf (gethash key (funcall find-table state)) value))))

(defun draw-list-place (writer)
  (destructuring-bind (name type count) (choose (writer-source writer) *list-shapes*)
    (let* ((holder (find-holder writer name))
           (index (draw-index writer count)))
      (make-item-place (format nil "~a[~a]" (holder-text holder) (expression-text index))
                       type
                       (lambda (state) (read-holder holder state))
                       index))))

(defun draw-count-place (writer)
  (destructuring-bind (name type) (choose (writer-source writer)
                                          '(("total" "u64") ("count" "u32")))
    (let ((holder (find-holder writer name)))
      (make-field-place (holder-text holder) type (holder-table holder) (holder-key holder)))))

(defun draw-row (writer)
  "One of the records in rows, as an expression whose work gives the record."
  (let* ((holder (find-holder writer "rows"))
         (index (draw-index writer 3)))
    (make-expression :text (format nil "~a[~a]" (holder-text holder) (expression-text index))
                     :work (lambda (state)
                             (aref (read-holder holder state) (work-out index state))))))

(defun draw-inner (writer)
  "An inner record, as an expression whose work gives the record."
  (let ((source (writer-source writer)))
    (if (is-chosen source 0.35d0)
        (draw-row writer)
        (let ((holder (find-holder writer (choose source *inner-names*))))
          (make-expression :text (holder-text holder)
                           :work (lambda (state) (read-holder holder state)))))))

(defun draw-inner-place (writer)
  "A part of an inner record."
  (let* ((source (writer-source writer))
         (inner (draw-inner writer))
         (part (choose source '("small" "wide" "list" "list")))
         (find-record (lambda (state) (work-out inner state))))
    (if (string/= part "list")
        (make-field-place (format nil "~a.~a" (expression-text inner) part)
                          (if (string= part "small") "u8" "u64")
                          find-record
                          part)
        (let ((index (draw-index writer 4)))
          (make-item-place (format nil "~a.list[~a]"
                                   (expression-text inner) (expression-text index))
                           "u16"
                           (lambda (state) (gethash "list" (funcall find-record state)))
                           index)))))

(defun draw-place (writer)
  (let ((roll (draw-fraction (writer-source writer))))
    (cond
      ((< roll 0.55d0) (draw-list-place writer))
      ((< roll 0.70d0) (draw-count-place writer))
      (t (draw-inner-place writer)))))

(defun make-u64 (text work)
  (make-expression :text (format nil "(~a as u64)" text) :work work))

(defun draw-fixed-number (source)
  (let* ((large (draw-below source *wide*))
         (number (choose source (list 0 1 2 3 7 255 1000 large))))
    (make-u64 number (constantly number))))

(defun draw-leaf (writer)
  "A number that holds no operator."
  (let ((source (writer-source writer)))
    (cond
      ((is-chosen source 0.2d0) (draw-fixed-number source))
      ((and (plusp (length (writer-loops writer))) (is-chosen source 0.3d0))
       (let ((name (car (choose source (writer-loops writer)))))
         (make-u64 name (make-name-read name))))
      (t (let ((place (draw-place writer)))
           (make-u64 (place-text place) (place-read place)))))))

(defun find-operator (sign)
  (cond
    ((string= sign "+%") (lambda (one two) (mod (+ one two) *wide*)))
    ((string= sign "-%") (lambda (one two) (mod (- one two) *wide*)))
    ((string= sign "*%") (lambda (one two) (mod (* one two) *wide*)))
    ((string= sign "^") #'logxor)
    ((string= sign "&") #'logand)
    ((string= sign "|") #'logior)
    ((string= sign ">>") (lambda (one two) (ash one (- (mod two 64)))))
    (t (lambda (one two) (floor one (logior two 1))))))

(defun print-operation (sign left right)
  (cond
    ((string= sign ">>") (format nil "(~a >> (~a % 64))" left right))
    ((string= sign "/") (format nil "wrap(~a / (~a | 1), u64)" left right))
    (t (format nil "(~a ~a ~a)" left sign right))))

(defun draw-number (writer &optional (depth 2))
  "A number as u64, with at most this many operators above each other."
  (let* ((source (writer-source writer))
         (roll (draw-fraction source)))
    (if (or (= depth 0) (< roll 0.5d0))
        (draw-leaf writer)
        (let* ((left (draw-number writer (1- depth)))
               (right (draw-number writer (1- depth)))
               (sign (choose source '("+%" "-%" "*%" "^" "&" "|" ">>" "/")))
               (operator (find-operator sign)))
          (make-expression
           :text (print-operation sign (expression-text left) (expression-text right))
           :work (lambda (state)
                   (funcall operator (work-out left state) (work-out right state))))))))

(defun draw-assign (writer)
  (let* ((place (draw-place writer))
         (number (draw-number writer))
         (type (place-type place))
         (limit (ash 1 (cdr (assoc type *type-bits* :test #'string=))))
         (made (if (string= type "u64")
                   (expression-text number)
                   (format nil "wrap(~a, ~a)" (expression-text number) type))))
    (make-statement :text (format nil "~a = ~a" (place-text place) made)
                    :work (lambda (state)
                            (funcall (place-store place)
                                     state
                                     (mod (work-out number state) limit))))))

(defun draw-whole-copy (writer)
  (destructuring-bind (to-part from-part) (choose (writer-source writer) *copied-parts*)
    (let* ((target (find-holder writer to-part))
           (given (find-holder writer from-part)))
      (make-statement
       :text (format nil "~a = ~a" (holder-text target) (holder-text given))
       :work (lambda (state)
               (store-holder target state (copy-value (read-holder given state))))))))

(defun print-swap (name shown left right)
  (format nil "~a = ~a[~a]~%~a[~a] = ~a[~a]~%~a[~a] = ~a"
          name shown left shown left shown right shown right name))

(defun draw-swap (writer)
  "Three statements in a row, where the index of the last two is read again."
  (let* ((holder (find-holder writer "ones"))
         (left (draw-index writer 8))
         (right (draw-index writer 8))
         (name (next-name writer "held")))
    (make-statement
     :text (print-swap name (holder-text holder) (expression-text left) (expression-text right))
     :work (lambda (state)
             (let* ((list (read-holder holder state))
                    (held (aref list (work-out left state)))
                    (value (aref list (work-out right state))))
               (setf (aref list (work-out left state)) value)
               (setf (aref list (work-out right state)) held))))))

(defun draw-inner-target (writer)
  "A place for a whole inner record: its text, and a function that stores one there."
  (let ((source (writer-source writer)))
    (if (is-chosen source 0.4d0)
        (let* ((holder (find-holder writer "rows"))
               (index (draw-index writer 3)))
          (values (format nil "~a[~a]" (holder-text holder) (expression-text index))
                  (lambda (state record)
                    (setf (aref (read-holder holder state) (work-out index state)) record))))
        (let ((holder (find-holder writer (choose source *inner-names*))))
          (values (holder-text holder)
                  (lambda (state record) (store-holder holder state record)))))))

(defun draw-inner-copy (writer)
  (multiple-value-bind (to-text store) (draw-inner-target writer)
    (let ((given (draw-inner writer)))
      (make-statement
       :text (format nil "~a = ~a" to-text (expression-text given))
       :work (lambda (state)
               (funcall store state (copy-value (work-out given state))))))))

(defun draw-copy (writer)
  (let ((roll (draw-fraction (writer-source writer))))
    (cond
      ((< roll 0.45d0) (draw-whole-copy writer))
      ((< roll 0.55d0) (draw-swap writer))
      (t (draw-inner-copy writer)))))

(defun sum-items (items)
  "What sum_of gives."
  (let ((total 0))
    (loop for item across items
          do (setf total (mod (+ (* total 3) item) *wide*)))

    total))

(defun add-to-total (total state number)
  (store-holder total state (mod (+ (read-holder total state) number) *wide*)))

(defun write-rotate (holder number)
  (make-statement
   :text (format nil "rotate(~a, ~a)" (holder-text holder) (expression-text number))
   :work (lambda (state)
           (let* ((by (mod (work-out number state) 8))
                  (list (read-holder holder state))
                  (before (copy-seq list)))
             (dotimes (index 8)
               (setf (aref list index) (aref before (mod (+ index by) 8))))))))

(defun write-trade (writer)
  (let* ((one (find-holder writer "ones"))
         (two (find-holder writer "twos")))
    (make-statement
     :text (format nil "trade(~a, ~a)" (holder-text one) (holder-text two))
     :work (lambda (state)
             (let ((left (read-holder one state))
                   (right (read-holder two state)))
               (store-holder one state right)
               (store-holder two state left))))))

(defun write-sum (total holder)
  (make-statement
   :text (format nil "~a = ~a +% sum_of(~a)"
                 (holder-text total) (holder-text total) (holder-text holder))
   :work (lambda (state)
           (add-to-total total state (sum-items (read-holder holder state))))))

(defun write-own (total holder number)
  (make-statement
   :text (format nil "~a = ~a +% own(~a, ~a)" (holder-text total) (holder-text total)
                 (holder-text holder) (expression-text number))
   :work (lambda (state)
           (let ((held (copy-seq (read-holder holder state))))
             (setf (aref held (mod (work-out number state) 8)) 99)

             (loop for index from 1 below 8
                   for sum = (+ (aref held index) (aref held (1- index)))
                   do (setf (aref held index) (mod sum *narrow*)))

             (add-to-total total state (sum-items held))))))

(defun print-call-and-add (name call total)
  (format nil "~a = ~a~%~a = ~a +% ~a" name call (holder-text total) (holder-text total) name))

(defun halve-first (list limit)
  "What take_first does: halves the first item past the limit and gives its index, or 8."
  (loop for index below 8
        when (> (mod (aref list index) 16) (mod limit 16))
          do (setf (aref list index) (floor (aref list index) 2))
             (return index)
        finally (return 8)))

(defun write-take-first (name total holder number)
  (make-statement
   :text (print-call-and-add name
                             (format nil "take_first(~a, ~a)"
                                     (holder-text holder) (expression-text number))
                             total)
   :work (lambda (state)
           (let* ((limit (work-out number state))
                  (got (halve-first (read-holder holder state) limit)))
             (add-to-total total state got)))))

(defun stir-inner (inner by)
  "What stir does to an inner record. Gives the wide number that it had."
  (let ((before (gethash "wide" inner))
        (pair (gethash "pair" inner)))
    (setf (gethash "wide" inner) (mod (+ (* before 5) by) *wide*))
    (setf (aref (gethash "list" inner) (mod by 4)) (mod before 65536))
    (setf (gethash "pair" inner)
          (vector (mod (+ (aref pair 0) (aref pair 1)) *narrow*) (mod by 256)))

    before))

(defun write-stir (name total inner number)
  (make-statement
   :text (print-call-and-add name
                             (format nil "stir(~a, ~a)"
                                     (expression-text inner) (expression-text number))
                             total)
   :work (lambda (state)
           (let* ((by (work-out number state))
                  (before (stir-inner (work-out inner state) by)))
             (add-to-total total state before)))))

(defun write-total-call (writer way holder number)
  "A call whose result goes into the total."
  (let ((total (find-holder writer "total")))
    (case way
      (:sum (write-sum total holder))
      (:own (write-own total holder number))
      (t (let ((name (next-name writer "got")))
           (if (eq way :first)
               (write-take-first name total holder number)
               (write-stir name total (draw-inner writer) number)))))))

(defun draw-call (writer)
  (let* ((source (writer-source writer))
         (way (choose source '(:rotate :trade :sum :own :stir :first)))
         (number (draw-number writer 1)))
    ;; No call uses this place. Its draws are part of what a seed stands for.
    (draw-place writer)

    (let ((holder (find-holder writer (choose source '("ones" "twos")))))
      (case way
        (:rotate (write-rotate holder number))
        (:trade (write-trade writer))
        (t (write-total-call writer way holder number))))))

(defun draw-loop-end (writer name start most)
  "The head of a loop, and the expression for its last number."
  (if (is-chosen (writer-source writer) 0.3d0)
      (let ((number (draw-number writer 1)))
        (values (format nil "for ~a in ~d..(~a % ~d)"
                        name start (expression-text number) (1+ most))
                (make-expression :text ""
                                 :work (lambda (state)
                                         (mod (work-out number state) (1+ most))))))
      (values (format nil "for ~a in ~d..~d" name start most)
              (make-expression :text "" :work (constantly most)))))

(defun write-loop (head name start end body)
  (make-statement :text head
                  :arms (list body)
                  :work (lambda (state)
                          (loop for round from start to (work-out end state)
                                do (setf (gethash name (state-names state)) round)
                                   (run-statements (arm-statements body) state)))))

(defun draw-loop (writer depth)
  (let* ((source (writer-source writer))
         (name (next-name writer "at"))
         (most (choose source '(1 2 3 7 7 9)))
         (start (choose source '(0 0 1))))
    (multiple-value-bind (head end) (draw-loop-end writer name start most)
      (vector-push-extend (cons name most) (writer-loops writer))

      (let* ((statements (draw-statements writer (draw-inclusive source 1 4) (1- depth)))
             (reading (make-statement :text (format nil "_ = ~a" name) :work (constantly nil))))
        (vector-pop (writer-loops writer))

        (write-loop head name start end
                    (make-arm :statements (cons reading statements)))))))

(defun draw-choose (writer depth)
  (let* ((source (writer-source writer))
         (number (draw-number writer 1))
         (by (choose source '(2 3 4)))
         (remainder (draw-below source by))
         (yes (draw-statements writer (draw-inclusive source 1 3) (1- depth)))
         (no (draw-statements writer (draw-inclusive source 0 2) (1- depth)))
         (yes-arm (make-arm :title (format nil "~d" remainder) :statements yes))
         (no-arm (make-arm :title "_" :statements no)))
    (make-statement :text (format nil "when ~a % ~d" (expression-text number) by)
                    :arms (list yes-arm no-arm)
                    :work (lambda (state)
                            (run-statements
                             (arm-statements (if (= (mod (work-out number state) by) remainder)
                                                 yes-arm
                                                 no-arm))
                             state)))))

(defun draw-statement (writer depth)
  (let ((roll (draw-fraction (writer-source writer))))
    (cond
      ((or (< roll 0.40d0) (and (= depth 0) (< roll 0.70d0))) (draw-assign writer))
      ((< roll 0.55d0) (draw-copy writer))
      ((< roll 0.70d0) (draw-call writer))
      ((< roll 0.88d0) (draw-loop writer depth))
      (t (draw-choose writer depth)))))

(defun draw-statements (writer count depth)
  (loop repeat count
        collect (draw-statement writer depth)))

(defun draw-function (writer index)
  (let* ((source (writer-source writer))
         (parts (append (mapcar #'first *list-shapes*) *inner-names* '("rows" "total" "count")))
         (names (choose-some source parts (draw-inclusive source 0 5))))
    (setf (writer-locals writer)
          (loop for name in names
                collect (cons name (format nil "my_~a" name))))

    (let* ((body (draw-statements writer (draw-inclusive source 3 9) 3))
           (back (loop for name in names
                       when (is-chosen source 0.75d0)
                         collect name))
           (held (writer-locals writer)))
      (setf (writer-locals writer) '())

      (make-plan-function :index index
                          :held held
                          :body (make-arm :statements body)
                          :back back))))

(defun write-plan (seed)
  (let* ((writer (make-writer :source (make-chance seed)))
         (source (writer-source writer))
         (functions (loop for index below (draw-inclusive source 1 3)
                          collect (draw-function writer index)))
         (rounds (draw-inclusive source 1 3)))
    (make-plan :functions functions
               :rounds rounds
               :known (choose source '(nil 0 5 77 4000000007)))))
