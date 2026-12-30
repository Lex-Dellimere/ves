;;;; Random reads and writes of arrays and records by every road, against a model.

(defpackage :roads
  (:use :cl :ves-base/seeded-random :more-random :routines :roads-world)
  (:export #:write-program))

(in-package :roads)

(defparameter *head* "type Pack: record {
    a: u32
    row: [u32; 3]
}

bump(change n: u32) = none {
    n = n +% 10
}

is_even(change n: u32) = bool {
    n = n +% 1
    (n & 1) == 0
}

raised(change n: u32) = u32 {
    n = n *% 2
    n +% 1
}

add_up(total: u32, change n: u32) = u32 {
    n = n +% total
    total +% 3
}

lift(change pack: Pack) = none {
    pack.a = pack.a +% 7
    bump(pack.row[1])
}

is_odd(n: u32) = bool -> (n & 1) == 1

turn(change row: [u32; 3]) = none {
    row = [row[2], row[0], row[1]]
}

view_up(change part: [u32; ..3]) = none -> each(part, bump)

run(act: () -> none) = none -> act()

twice(act: () -> none) = none {
    for _ in 0..1 {
        act()
    }
}

wrapped(act: () -> none) = none -> twice(() -> act())

show(row: [u32; 3]) = none {
    [a, b, c] = row
    Log::info(\"{a} {b} {c}\")
}

")

(defparameter *parameters* "(
    change one: [u32; 3],
    change two: [u32; 3],
    change packs: [Pack; 2],
    change step: u32,
) = none {
")

(defparameter *main* "reactor Main {
    var one: [u32; 3] = [1, 2, 3]
    var two: [u32; 3] = [4, 5, 6]
    var packs: [Pack; 2] = [Pack { a = 7, row = [1, 2, 3] }, Pack { a = 8, row = [4, 5, 6] }]
    var step: u32 = 0

    on start {
        first(one, two, packs, step)
        second(one, two, packs, step)
        first(one, two, packs, step)
        Linux::exit(0)
    }
}
")

(defstruct writer
  source
  favourite-row
  favourite-index
  (name-count 0))

(defstruct statement
  lines
  work)

(defstruct place
  text
  read
  write)

(defun run-statement (statement world)
  (funcall (statement-work statement) world))

(defun read-place (place world)
  (funcall (place-read place) world))

(defun write-place (place world number)
  (funcall (place-write place) world (cut-word number)))

(defun make-name (writer kind)
  (format nil "~a_~d" kind (incf (writer-name-count writer))))

(defun print-log-line (name)
  (format nil "Log::info(\"{~a}\")" name))

(defun find-pack-place (index)
  (make-place :text (format nil "packs[~d].a" index)
              :read (lambda (world) (pack-amount (find-pack world index)))
              :write (lambda (world number)
                       (setf (pack-amount (find-pack world index)) number))))

(defun find-item-place (row index)
  (make-place :text (format nil "~a[~d]" row index)
              :read (lambda (world) (aref (find-row world row) index))
              :write (lambda (world number)
                       (setf (aref (find-row world row) index) number))))

(defun choose-row (writer)
  (choose (writer-source writer) *row-names*))

(defun choose-row-often (writer)
  "The row that the program uses most, or any row."
  (if (is-chosen (writer-source writer) 0.5d0)
      (writer-favourite-row writer)
      (choose-row writer)))

(defun choose-place (writer)
  (let* ((source (writer-source writer))
         (way (draw-fraction source)))
    (cond
      ((< way 0.2d0) (find-pack-place (draw-below source 2)))
      ((< way 0.6d0) (let ((row (choose-row writer)))
                       (find-item-place row (draw-below source 3))))
      (t (find-item-place (writer-favourite-row writer) (writer-favourite-index writer))))))

(defun write-read (writer)
  (let* ((place (choose-place writer))
         (name (make-name writer "read")))
    (make-statement :lines (list (format nil "~a = ~a" name (place-text place))
                                 (print-log-line name))
                    :work (lambda (world)
                            (add-to-log world (princ-to-string (read-place place world)))))))

(defun write-show (writer)
  (let ((row (choose-row writer)))
    (make-statement :lines (list (format nil "show(~a)" row))
                    :work (lambda (world) (log-row world (find-row world row))))))

(defun call-with-answer (row name call answer)
  "A call of the library whose answer, a number, is logged."
  (make-statement :lines (list (format nil "~a = ~a" name (format nil call row))
                               (print-log-line name))
                  :work (lambda (world)
                          (let ((number (funcall answer (find-row world row))))
                            (add-to-log world (princ-to-string number))))))

(defun call-each (row)
  (make-statement :lines (list (format nil "each(~a, bump)" row))
                  :work (lambda (world) (change-items (find-row world row) #'bump))))

(defun call-map (row name)
  (make-statement :lines (list (format nil "~a: [u32; 3] = map(~a, raised)" name row)
                               (format nil "show(~a)" name))
                  :work (lambda (world)
                          (log-row world (change-items (find-row world row) #'double-item)))))

(defun count-even-items (row)
  (count t (change-items row #'is-even-after)))

(defun write-library-call (writer)
  "A function of the library on a row, with a named function that changes the items."
  (let* ((row (choose-row-often writer))
         (name (make-name writer "got")))
    (ecase (draw-below (writer-source writer) 6)
      (0 (call-each row))
      (1 (call-with-answer row name "any(~a, is_even)"
                           (lambda (items) (if (stop-at-answer items t) 1 0))))
      (2 (call-with-answer row name "all(~a, is_even)"
                           (lambda (items) (if (stop-at-answer items nil) 0 1))))
      (3 (call-with-answer row name "count(~a, is_even)" #'count-even-items))
      (4 (call-map row name))
      (5 (call-with-answer row name "reduce(~a, 5 as u32, add_up)" #'add-up-items)))))

(defparameter *lambda-ways*
  '(("run(() -> bump(~a))" 1)
    ("twice(() -> bump(~a))" 2)
    ("wrapped(() -> bump(~a))" 2)
    ("each(0..1, (_) -> bump(~a))" 2)
    ("twice(() -> each(0..1, (_) -> bump(~a)))" 4)))

(defun write-lambda-call (writer)
  (let ((place (choose-place writer)))
    (destructuring-bind (call times) (choose (writer-source writer) *lambda-ways*)
      (make-statement :lines (list (format nil call (place-text place)))
                      :work (lambda (world)
                              (write-place place
                                           world
                                           (+ (read-place place world) (* 10 times))))))))

(defun change-row (row line change)
  (make-statement :lines (list line)
                  :work (lambda (world) (funcall change (find-row world row)))))

(defun change-by-other-row (row other line change)
  (make-statement :lines (list line)
                  :work (lambda (world)
                          (funcall change (find-row world row) (find-row world other)))))

(defun bump-after-first (row)
  (replace row (map 'vector #'bump (subseq row 1)) :start1 1))

(defun trade-two-rows (writer row other)
  (let ((name (make-name writer "kept")))
    (make-statement :lines (list (format nil "~a = ~a" name row)
                                 (format nil "~a = ~a" row other)
                                 (format nil "~a = ~a" other name))
                    :work (lambda (world)
                            (trade-rows (find-row world row) (find-row world other))))))

(defun write-row-change (writer)
  (let ((source (writer-source writer)))
    (destructuring-bind (row other) (choose-some source *row-names* 2)
      (ecase (draw-below source 6)
        (0 (change-row row (format nil "turn(~a)" row) #'turn-row))
        (1 (change-row row
                       (format nil "view_up(~a)" row)
                       (lambda (items) (change-items items #'bump))))
        (2 (change-row row (format nil "each(~a[1..2], bump)" row) #'bump-after-first))
        (3 (change-by-other-row row other (format nil "~a = ~a" row other) #'copy-row))
        (4 (change-by-other-row row other (format nil "~a = ~a +% ~a" row row other) #'add-row))
        (5 (trade-two-rows writer row other))))))

(defun change-place (place line work-out-number)
  (make-statement :lines (list line)
                  :work (lambda (world)
                          (write-place place world (funcall work-out-number world)))))

(defun write-item-change (writer)
  (let* ((place (choose-place writer))
         (other (choose-place writer))
         (text (place-text place)))
    (ecase (draw-below (writer-source writer) 4)
      (0 (change-place place
                       (format nil "~a = ~a +% 1" text (place-text other))
                       (lambda (world) (1+ (read-place other world)))))
      (1 (change-place place
                       (format nil "bump(~a)" text)
                       (lambda (world) (+ (read-place place world) 10))))
      (2 (change-place place (format nil "_ = exchange(~a, 5)" text) (constantly 5)))
      (3 (make-statement :lines (list "each(packs, lift)") :work #'lift-packs)))))

(defun join-statements (statements)
  "One statement that holds the lines and does the work of all."
  (make-statement :lines (loop for statement in statements
                               append (statement-lines statement))
                  :work (lambda (world)
                          (dolist (statement statements)
                            (run-statement statement world)))))

(defun write-loop-body (writer depth)
  (if (is-chosen (writer-source writer) 0.5d0)
      (let* ((first-read (write-read writer))
             (maker (choose-one-of (writer-source writer) 'write-library-call 'write-lambda-call)))
        (join-statements (list first-read (funcall maker writer))))
      (write-block writer (1+ depth))))

(defun write-loop (writer depth)
  (let* ((before (write-read writer))
         (body (write-loop-body writer depth))
         (times (draw-range (writer-source writer) 2 4)))
    (make-statement :lines (append (statement-lines before)
                                   (list (format nil "for _ in 1..~d {" times)
                                         (indent-lines (statement-lines body) 1)
                                         "}"))
                    :work (lambda (world)
                            (run-statement before world)

                            (loop repeat times
                                  do (run-statement body world))))))

(defun write-rows (writer depth)
  (let* ((even-row (write-block writer (1+ depth)))
         (odd-row (write-block writer (1+ depth))))
    (make-statement :lines (list "step = step +% 1"
                                 "when step & 1 {"
                                 "    0 -> {"
                                 (indent-lines (statement-lines even-row) 2)
                                 "    }"
                                 "    _ -> {"
                                 (indent-lines (statement-lines odd-row) 2)
                                 "    }"
                                 "}")
                    :work (lambda (world)
                            (incf (world-step world))
                            (run-statement (if (evenp (world-step world)) even-row odd-row)
                                           world)))))

(defun write-statement (writer depth)
  (let ((way (draw-below (writer-source writer) 16)))
    (cond
      ((< way 4) (write-read writer))
      ((< way 7) (write-library-call writer))
      ((= way 7) (write-lambda-call writer))
      ((< way 10) (write-row-change writer))
      ((< way 12) (write-item-change writer))
      ((= way 12) (write-show writer))
      ((>= depth 2) (write-read writer))
      ((= way 13) (write-rows writer depth))
      (t (write-loop writer depth)))))

(defun write-block (writer depth)
  (let ((count (draw-range (writer-source writer) 2 (if (zerop depth) 6 4))))
    (join-statements (loop repeat count
                           collect (write-statement writer depth)))))

(defun print-function (name block)
  (let ((lines (append (statement-lines block)
                       (loop for row in *row-names*
                             collect (format nil "show(~a)" row)))))
    (format nil "~a~a~a~%    step = step +% 1~%}~%~%" name *parameters* (indent-lines lines 1))))

(defun list-wanted-lines (blocks)
  "What the program logs when it runs the blocks one after the other."
  (let ((world (make-world)))
    (dolist (block blocks)
      (run-statement block world)

      (dolist (row *row-names*)
        (log-row world (find-row world row)))

      (incf (world-step world)))

    (reverse (world-log world))))

(defun start-writer (seed)
  (let* ((source (make-chance seed))
         (row (choose source *row-names*)))
    (make-writer :source source :favourite-row row :favourite-index (draw-below source 3))))

(defun write-program (seed)
  (let* ((writer (start-writer seed))
         (first-block (write-block writer 0))
         (second-block (write-block writer 0)))
    (make-program :text (concatenate 'string
                                     *head*
                                     (print-function "first" first-block)
                                     (print-function "second" second-block)
                                     *main*)
                  :wanted (list-wanted-lines (list first-block second-block first-block)))))
