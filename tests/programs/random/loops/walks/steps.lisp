;;;; The statements and loops that the body of a function of walks is made of.

(defpackage :walks-steps
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :shared-choices :walks-model
        :walks-numbers)
  (:export #:make-writer #:writer-changed-names #:statement-lines #:run-statements
           #:make-total-statement #:make-loop-statement))

(in-package :walks-steps)

(defparameter *deepest-loop* 2)

(defparameter *common-statement-makers*
  '((make-sum-statement . 40)
    (make-held-assignment . 12)
    (make-test-statement . 10)))

;; The writer holds what is known of a function while its statements are drawn.
(defstruct writer
  source
  list-size
  namer
  held
  side-name
  (changed-names '()))

(defstruct statement
  lines
  work)

(defstruct walk-loop
  (opening-lines '())
  head
  rounds
  reads
  (names '())
  places
  (packs '())
  (first-statements '())
  (last-statements '()))

(defun run-statements (statements state)
  (dolist (statement statements)
    (funcall (statement-work statement) state)))

(defun new-name (writer word)
  (funcall (writer-namer writer) word))

(defun make-total-statement (expression factor)
  (make-statement
   :lines (list (format nil "total = (total *% ~d) +% ~a" factor (expression-text expression)))
   :work (lambda (state)
           (let ((mixed (+ (* (read-name state "total") factor) (work-out expression state))))
             (setf (gethash "total" state) (cut-number mixed "u64"))))))

(defun make-sum-statement (writer scope depth)
  (declare (ignore depth))
  (let* ((source (writer-source writer))
         (type (choose source (cons "u64" *type-names*)))
         (number (make-number source type scope 0))
         (factor (choose-one-of source 1 3 31)))
    (make-total-statement (convert-expression number type "u64") factor)))

(defun make-held-assignment (writer scope depth)
  (declare (ignore depth))
  (let ((source (writer-source writer)))
    (destructuring-bind (name . type) (choose source (writer-held writer))
      (let ((number (make-number source type scope 0)))
        (pushnew name (writer-changed-names writer) :test #'string=)
        (make-statement :lines (list (format nil "~a = ~a" name (expression-text number)))
                        :work (store-work name number))))))

(defun make-item-write (list-name place number)
  (make-statement
   :lines (list (format nil "box.~a[~a] = ~a"
                        list-name (expression-text place) (expression-text number)))
   :work (lambda (state)
           (let ((value (work-out number state))
                 (items (find-list (read-name state "box") list-name)))
             (setf (aref items (work-out place state)) value)))))

(defun make-item-statement (writer scope depth)
  (declare (ignore depth))
  (let* ((source (writer-source writer))
         (place (choose source (scope-places scope))))
    (destructuring-bind (name . type) (choose source *lists*)
      (make-item-write name place (make-number source type scope 0)))))

(defun make-field-write (field-name place number)
  (make-statement
   :lines (list (format nil "box.packs[~a].~a = ~a"
                        (expression-text place) field-name (expression-text number)))
   :work (lambda (state)
           (let* ((value (work-out number state))
                  (pack (find-pack (read-name state "box") (work-out place state))))
             (setf (gethash field-name pack) value)))))

(defun make-field-statement (writer scope depth)
  (declare (ignore depth))
  (let* ((source (writer-source writer))
         (place (choose source (scope-packs scope))))
    (destructuring-bind (name . type) (choose source *fields*)
      (make-field-write name place (make-number source type scope 0)))))

(defun make-leave-statement (condition more)
  "The throw to :ret is caught around the statements of the function."
  (make-statement
   :lines (list (print-when (expression-text condition)
                            (format nil "ret total +% ~d" more)
                            "none"))
   :work (lambda (state)
           (when (work-out condition state)
             (throw :ret (cut-number (+ (read-name state "total") more) "u64"))))))

(defun make-guarded-statement (condition guarded)
  (make-statement
   :lines (list (print-when (expression-text condition)
                            (format nil "{~%~a~%}" (indent-lines (statement-lines guarded) 1))
                            "none"))
   :work (lambda (state)
           (when (work-out condition state)
             (funcall (statement-work guarded) state)))))

(defun make-test-statement (writer scope depth)
  "The statement under the test is never a loop."
  (declare (ignore depth))
  (let* ((source (writer-source writer))
         (type (choose source *type-names*)))
    (multiple-value-bind (one two) (make-number-pair source type scope 2)
      (let ((condition (compare-expressions (choose source *ordering-signs*) one two)))
        (if (is-chosen source 0.5d0)
            (make-leave-statement condition (draw-below source 100))
            (make-guarded-statement condition
                                    (draw-statement writer scope *deepest-loop*)))))))

(defun list-statement-makers (scope depth)
  (append *common-statement-makers*
          (when (scope-places scope)
            '((make-item-statement . 22)))
          (when (scope-packs scope)
            '((make-field-statement . 8)))
          (when (< depth *deepest-loop*)
            '((make-loop-statement . 8)))))

(defun draw-statement (writer scope depth)
  (let ((maker (choose-weighted (writer-source writer) (list-statement-makers scope depth))))
    (funcall maker writer scope (1+ depth))))

(defun make-range-rounds (name low end)
  "The rounds set the name to each number from low to the end, and call run-round for each."
  (lambda (state run-round)
    (loop for number from low to (work-out end state)
          do (setf (gethash name state) number)
             (funcall run-round))))

(defun make-item-rounds (name item list-name size)
  (lambda (state run-round)
    (loop for place below size
          do (setf (gethash name state) place)
             (setf (gethash item state)
                   (aref (find-list (read-name state "box") list-name) place))
             (funcall run-round))))

(defun make-turning-rounds (name start rounds)
  (lambda (state run-round)
    (setf (gethash name state) start)
    (funcall rounds state run-round)))

(defun make-sum-place (name factor more)
  (let ((text (if (= factor 1) name (format nil "~a * ~d" name factor))))
    (unless (zerop more)
      (setf text (format nil "~a ~a ~d" text (if (plusp more) "+" "-") (abs more))))

    (make-expression :text text
                     :work (lambda (state) (+ (* (read-name state name) factor) more)))))

(defun make-beside-place (writer name factor)
  "The place also hangs on a number from outside of the loop."
  (let ((side (writer-side-name writer)))
    (make-expression
     :text (format nil "~a * ~d + ~a" side factor name)
     :work (lambda (state) (+ (* (read-name state side) factor) (read-name state name))))))

(defun make-lowered-place (top place)
  (make-expression :text (format nil "~d - ~a" top (expression-text place))
                   :work (lambda (state) (- top (work-out place state)))))

(defun make-raised-place (place more)
  (make-expression :text (format nil "~a + ~d" (expression-text place) more)
                   :work (lambda (state) (+ (work-out place state) more))))

(defun draw-scaled-places (source name low high most)
  "Returns an empty list when no multiple of the counter fits."
  (let* ((factor (choose-one-of source 1 1 1 2 3 4))
         (room (- most (* high factor))))
    (when (>= room 0)
      (let ((anywhere (draw-range source (- (* low factor)) (1+ room))))
        (list (make-sum-place name factor (choose-one-of source anywhere 0 (min room 1))))))))

(defun draw-more-places (writer name low high)
  (let* ((source (writer-source writer))
         (most (1- (writer-list-size writer)))
         (scaled (draw-scaled-places source name low high most))
         (top (choose-one-of source high (1+ high) most))
         (factor (choose-one-of source 1 2 5 8)))
    (append scaled
            (when (<= (+ high (* 3 factor)) most)
              (list (make-beside-place writer name factor)))
            (when (<= high top most)
              (list (make-lowered-place top (read-named name)))))))

(defun draw-places (writer name low high)
  "The counter runs from low to high, and each place stays inside the list."
  (append (when (< high (writer-list-size writer))
            (list (read-named name)))
          (loop repeat 4
                append (draw-more-places writer name low high))))

(defun draw-far-bounds (source)
  "These bounds stand around and above what a byte holds."
  (let* ((low (choose-one-of source 200 256 257 280))
         (high (+ low (choose-one-of source 0 3 19))))
    (values low high)))

(defun draw-bounds (writer is-inner)
  (let* ((source (writer-source writer))
         (low (choose-one-of source 0 0 0 1 2 5))
         (end (choose source (if is-inner '(1 3 5) '(1 3 6 11 12 19 38 39))))
         (high (max low end)))
    (if (and (> (writer-list-size writer) 256) (not is-inner) (is-chosen source 0.5d0))
        (draw-far-bounds source)
        (values low high))))

(defun draw-end (source high)
  (choose-one-of source
                 (make-written-number high)
                 (make-written-number high)
                 (make-expression
                  :text (format nil "min([wrap(n, usize), ~d])" high)
                  :work (lambda (state) (min (read-name state "n") high)))
                 (make-expression
                  :text (format nil "(wrap(m, usize) % ~d)" (1+ high))
                  :work (lambda (state) (mod (read-name state "m") (1+ high))))))

(defun fold-grid-row (row)
  (let ((held 0))
    (loop for item across row
          do (setf held (cut-number (+ (* held 7) item) "u32")))

    held))

(defun make-row-sum (row name)
  (make-expression
   :text row
   :work (lambda (state)
           (fold-grid-row (find-grid-row (read-name state "box") (read-name state name))))))

(defun make-row-statement (writer name)
  "A loop of its own sums one row of the grid."
  (let* ((row (new-name writer "row"))
         (column (new-name writer "at"))
         (total (make-total-statement (make-row-sum row name) 3))
         (fold-text (format nil "(sum, ~a) -> (sum *% 7) +% box.grid[~a][~a]" column name column))
         (reduced (format nil "~a = reduce(0..~d, 0 as u32, ~a)"
                          row (1- *column-count*) fold-text)))
    (make-statement :lines (cons reduced (statement-lines total))
                    :work (statement-work total))))

(defun make-pack-places (name high)
  (when (< high *pack-count*)
    (list (read-named name) (make-lowered-place high (read-named name)))))

(defun make-plain-loop (writer is-inner)
  "The end of the range is written or comes from outside."
  (let ((source (writer-source writer))
        (name (new-name writer "at")))
    (multiple-value-bind (low high) (draw-bounds writer is-inner)
      (let* ((end (draw-end source high))
             (has-row (and (< high *row-count*) (is-chosen source 0.5d0)))
             (places (draw-places writer name low high)))
        (make-walk-loop
         :head (format nil "for ~a in ~d..~a {" name low (expression-text end))
         :rounds (make-range-rounds name low end)
         :reads (list name)
         :places places
         :packs (make-pack-places name high)
         :first-statements (when has-row
                             (list (make-row-statement writer name))))))))

(defun make-copy-statement (copied type name)
  (make-statement :lines (list (format nil "~a: ~a = ~a" copied type name))
                  :work (store-work copied (read-named name))))

(defun list-signed-places (name less high)
  "The counter runs from minus less to high."
  (list (make-expression
         :text (format nil "wrap(~a + ~d, usize)" name less)
         :work (lambda (state) (+ (read-name state name) less)))
        (make-expression
         :text (format nil "wrap(~d - ~a, usize)" high name)
         :work (lambda (state) (- high (read-name state name))))
        (make-expression
         :text (format nil "wrap((~a + ~d) * 2, usize)" name less)
         :work (lambda (state) (* (+ (read-name state name) less) 2)))))

(defun make-signed-loop (writer is-inner)
  "The range starts below zero."
  (declare (ignore is-inner))
  (let* ((source (writer-source writer))
         (name (new-name writer "at"))
         (copied (new-name writer "copied"))
         (type (choose-one-of source "i32" "i32" "i16" "i8" "i64"))
         (less (choose-one-of source 1 2 5 9))
         (high (choose-one-of source 0 2 6 11)))
    (destructuring-bind (up down twice) (list-signed-places name less high)
      (make-walk-loop
       :head (format nil "for ~a in -~d..~d {" name less high)
       :rounds (make-range-rounds name (- less) (make-written-number high))
       :reads (list name copied)
       :names (list (cons copied type))
       :places (if (< (* 2 (+ high less)) (writer-list-size writer))
                   (list up down twice)
                   (list up down))
       :packs (when (< (+ high less) *pack-count*)
                (list up))
       :first-statements (list (make-copy-statement copied type name))))))

(defun make-item-loop (writer is-inner)
  "The loop reads the items of one list and writes another."
  (declare (ignore is-inner))
  (let* ((source (writer-source writer))
         (name (new-name writer "at"))
         (item (new-name writer "item")))
    (destructuring-bind ((from . from-type) (into . into-type)) (choose-some source *lists* 2)
      (let* ((inner-names (list (cons item from-type)
                                (cons "n" "u32")
                                (cons "m" "u32")
                                (cons "total" "u64")))
             (inner (make-scope :names inner-names :places (list (read-named name))))
             (number (make-number source into-type inner 1)))
        (make-walk-loop
         :head (format nil "for (~a, ~a) in enumerate(box.~a) {" name item from)
         :rounds (make-item-rounds name item from (writer-list-size writer))
         :reads (list name item)
         :names (list (cons item from-type))
         :places (list (read-named name))
         :first-statements (list (make-item-write into (read-named name) number)))))))

(defun make-move-statement (name type distance)
  (make-statement
   :lines (list (format nil "~a = ~a ~a ~d"
                        name name (if (plusp distance) "+%" "-%") (abs distance)))
   :work (lambda (state)
           (setf (gethash name state) (cut-number (+ (read-name state name) distance) type)))))

(defun make-masked-counter (name mask)
  (let ((counter (make-expression :text (format nil "wrap(~a, usize)" name)
                                  :work (lambda (state) (read-name state name)))))
    (make-masked-expression counter mask)))

(defun make-byte-place (name sign amount)
  "The counter is cut to a byte, moved and cut again."
  (let ((change (if (string= sign "+%") #'+ #'-)))
    (make-expression
     :text (format nil "(((wrap(~a, u8) ~a ~d) as u8) as usize)" name sign amount)
     :work (lambda (state) (logand (funcall change (read-name state name) amount) 255)))))

(defun draw-byte-places (source name round-name)
  (let ((amount (choose-one-of source 1 3 100 200)))
    (list (make-byte-place name "+%" amount)
          (make-byte-place round-name "-%" amount))))

(defun take-first (items count)
  (subseq items 0 (min count (length items))))

(defun draw-turning-places (writer name round-name last-round)
  (let* ((source (writer-source writer))
         (most (1- (writer-list-size writer)))
         (mask (choose-one-of source 7 15 31))
         (more (draw-range source 1 (1+ (- most mask))))
         (masked (make-masked-counter name mask))
         (round-places (draw-places writer round-name 0 last-round)))
    (append (list masked
                  (make-raised-place masked more)
                  (make-lowered-place most masked))
            (take-first round-places 2)
            (when (> (writer-list-size writer) 255)
              (draw-byte-places source name round-name)))))

(defun make-turning-loop (writer is-inner)
  "The counter has a type of its own and steps up or down, around the end of that type."
  (let* ((source (writer-source writer))
         (round-name (new-name writer "round"))
         (name (new-name writer "at"))
         (type (choose-one-of source "u8" "u16" "u32" "u32" "u64" "i32"))
         (distance (choose-one-of source 1 1 2 3 4 5 7 8 -1 -1 -2 -3))
         (last-round (choose source (if is-inner '(1 2 4) '(1 3 7 12 20))))
         (start (choose-one-of source 0 1 5 39 (- (find-most type) 2)))
         (move (make-move-statement name type distance))
         (moves-first (is-chosen source 0.3d0))
         (rounds (make-range-rounds round-name 0 (make-written-number last-round))))
    (make-walk-loop
     :opening-lines (list (format nil "var ~a: ~a = ~d" name type start))
     :head (format nil "for ~a in 0..~d {" round-name last-round)
     :rounds (make-turning-rounds name start rounds)
     :reads (list round-name)
     :names (list (cons name type))
     :places (draw-turning-places writer name round-name last-round)
     :packs (list (make-masked-counter name 7))
     :first-statements (when moves-first
                         (list move))
     :last-statements (unless moves-first
                        (list move)))))

(defun list-loop-makers (depth)
  (append '((make-plain-loop . 30) (make-signed-loop . 12) (make-turning-loop . 50))
          (when (zerop depth)
            '((make-item-loop . 8)))))

(defun widen-scope (scope shape)
  "Inner statements also see the names, places and packs of the loop."
  (make-scope :names (append (scope-names scope) (walk-loop-names shape))
              :places (append (walk-loop-places shape) (take-first (scope-places scope) 2))
              :packs (append (walk-loop-packs shape) (take-first (scope-packs scope) 1))))

(defun print-loop (shape body)
  (let ((lines (append (loop for statement in body
                             append (statement-lines statement))
                       (loop for name in (walk-loop-reads shape)
                             collect (format nil "_ = ~a" name)))))
    (append (walk-loop-opening-lines shape)
            (list (walk-loop-head shape)
                  (indent-lines lines 1)
                  "}"))))

(defun make-loop-work (rounds body)
  (lambda (state)
    (funcall rounds state (lambda () (run-statements body state)))))

(defun make-loop-statement (writer scope depth)
  (let* ((source (writer-source writer))
         (maker (choose-weighted source (list-loop-makers depth)))
         (shape (funcall maker writer (plusp depth)))
         (inner (widen-scope scope shape))
         (statement-count (choose source (if (plusp depth) '(1 2) '(1 2 2 3))))
         (body (append (walk-loop-first-statements shape)
                       (loop repeat statement-count
                             collect (draw-statement writer inner depth))
                       (walk-loop-last-statements shape))))
    (make-statement :lines (print-loop shape body)
                    :work (make-loop-work (walk-loop-rounds shape) body))))
