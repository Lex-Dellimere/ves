;;;; Programs that prove an index, change a place and use the index. The compiler may refuse one.

(defpackage :stale
  (:use :cl :ves-base/seeded-random :more-random :routines)
  (:import-from :ves-base/texts #:replace-text)
  (:export #:write-program))

(in-package :stale)

(defparameter *huge* "1_099_511_627_776")

(defparameter *head* "table: [u8; 4] = [10, 20, 30, 40]

more: usize = MORE

type Pack: record {
    a: usize
    b: usize
}

type Deep: record {
    pack: Pack
    list: [usize; 3]
}

spin(act: () -> none) = none {
    for _ in 0..1 {
        act()
    }
}

spin_twice(act: () -> none) = none -> spin(act)

spin_wrapped(act: () -> none) = none -> spin_twice(() -> act())

run(act: () -> none) = none -> act()

spoil(change place: usize) = none {
    place = place +% more
}

spoil_deeper(change place: usize) = none -> spin(() -> spoil(place))

spoiled(change place: usize, answer: bool) = bool {
    place = place +% more
    answer
}

counted(change place: usize, total: u8) = u8 {
    place = place +% more
    total +% 1
}

spoil_pack(change pack: Pack) = none {
    pack.a = HUGE
}

spoil_list(change list: [usize; 3]) = none {
    for at in 0..2 {
        list[at] = HUGE
    }
}

spoil_view(change list: [usize; ..3]) = none {
    each(list, spoil)
}

spoil_deep(change deep: Deep) = none {
    spoil_pack(deep.pack)
    spoil_list(deep.list)
}

show(value: u8) = none -> Log::info(\"{value}\")
")

(defparameter *state-of-index* "    var at: usize = 0
")

(defparameter *state-of-others* "    var other: usize = 1
    var pack: Pack = Pack { a = 1, b = 2 }
    var list: [usize; 3] = [1, 2, 3]
    var deep: Deep = Deep { pack = Pack { a = 1, b = 2 }, list = [1, 2, 3] }
    var step: u8 = 0
")

(defparameter *places*
  '("at" "pack.a" "list[1]" "deep.pack.a" "deep.list[1]" "deep.list[2]" "at" "at" "at"))

(defparameter *writes-of-whole-places*
  '(("pack.a" "pack = Pack { a = HUGE, b = 1 }" "spoil_pack(pack)")
    ("list[1]" "list = [HUGE, HUGE, 0]" "spoil_list(list)" "spoil_view(list)" "each(list, spoil)")
    ("deep.pack.a" "spoil_pack(deep.pack)" "spoil_deep(deep)"
     "deep.pack = Pack { a = HUGE, b = 1 }")
    ("deep.list[1]" "spoil_list(deep.list)" "spoil_deep(deep)" "spoil_view(deep.list[0..1])"
     "deep.list = [0, HUGE, 0]")
    ("deep.list[2]" "spoil_view(deep.list[1..2])" "each(deep.list, spoil)")))

;; Each way writes this many times. PLACE stands for the place.
(defparameter *write-ways*
  '((1 "PLACE = PLACE +% more")
    (1 "spoil(PLACE)")
    (2 "spoil_deeper(PLACE)")
    (1 "run(() -> spoil(PLACE))")
    (2 "spin(() -> spoil(PLACE))")
    (2 "spin_twice(() -> spoil(PLACE))")
    (2 "spin_wrapped(() -> spoil(PLACE))")
    (4 "spin_wrapped(() -> spoil_deeper(PLACE))")
    (2 "spin_wrapped(() -> run(() -> spoil(PLACE)))")
    (4 "spin_twice(() -> spoil_deeper(PLACE))")
    (2 "each(0..1, (_) -> spoil(PLACE))")
    (4 "each(0..1, (_) -> spin(() -> spoil(PLACE)))")
    (1 "_ = any(0..1, (_) -> spoiled(PLACE, true))")
    (2 "_ = all(0..1, (_) -> spoiled(PLACE, true))")
    (2 "_ = count(0..1, (_) -> spoiled(PLACE, true))")
    (2 "_ = reduce(0..1, 0 as u8, (total, _) -> counted(PLACE, total))")
    (1 "_ = exchange(PLACE, PLACE +% more)")
    (1 "when wait spoiled(PLACE, true) within 9 cycles {" "    Done(_) -> none"
     "    Late -> none" "}")
    (1 "when spoiled(PLACE, true) {" "    true -> none" "    false -> none" "}")))

(defstruct writer
  source
  is-harmless
  place
  is-local
  (write-count 1))

(defun list-whole-writes (place)
  (loop for line in (rest (assoc place *writes-of-whole-places* :test #'string=))
        collect (list 1 (replace-text line "HUGE" *huge*))))

(defun list-write-ways (writer)
  (let ((whole-writes (unless (writer-is-harmless writer)
                        (list-whole-writes (writer-place writer)))))
    (append *write-ways* whole-writes whole-writes)))

(defun count-writes (writer factor)
  (setf (writer-write-count writer) (* factor (writer-write-count writer))))

(defun write-change (writer)
  "The lines of a write, to a place beside the used one when the program is harmless."
  (let ((place (if (writer-is-harmless writer) "other" (writer-place writer))))
    (destructuring-bind (times . lines) (choose (writer-source writer) (list-write-ways writer))
      (count-writes writer times)

      (loop for line in lines
            collect (replace-text line "PLACE" place)))))

(defun print-use (writer)
  (list (format nil "show(table[~a])" (writer-place writer))))

(defun wrap-in-loop (last-round lines)
  (list (format nil "for _ in 0..~d {" last-round) (indent-lines lines 1) "}"))

(defun wrap-in-row (step lines)
  (list "when step {"
        (format nil "    ~d -> {" step)
        (indent-lines lines 2)
        "    }"
        "    _ -> none"
        "}"))

(defun use-kept-index (writer change)
  (append (list (format nil "kept = ~a" (writer-place writer)))
          change
          (list "show(table[kept])")))

(defun write-loop-with-late-change (change use)
  (list "for _ in 0..1 {"
        (indent-lines (append use (wrap-in-row 1 change)) 1)
        "    step = 1"
        "}"))

(defun write-body (writer)
  "The write and the use, in one of nine positions."
  (let* ((way (draw-below (writer-source writer) 9))
         (change (write-change writer))
         (use (print-use writer)))
    (count-writes writer (case way
                           ((1 3) 2)
                           (4 4)
                           (t 1)))

    (ecase way
      (0 (append change use))
      (1 (wrap-in-loop 1 (append use change)))
      (2 (append use (wrap-in-row 0 change) use))
      (3 (append (wrap-in-loop 1 change) use))
      (4 (wrap-in-loop 1 (append use (wrap-in-loop 1 change))))
      (5 (wrap-in-loop 0 (append change use)))
      (6 (write-loop-with-late-change change use))
      (7 (use-kept-index writer change))
      (8 (append use change (list "step = 3"))))))

(defun prove-by-test (test body &rest first-lines)
  (append (list (format nil "when ~a {" test) "    true -> {")
          first-lines
          (list (indent-lines body 2) "    }" "    false -> none" "}")))

(defun prove-by-range (place body)
  (list (format nil "when ~a {" place)
        "    0..3 -> {"
        (indent-lines body 2)
        "    }"
        "    _ -> none"
        "}"))

(defun prove-index (writer body)
  "The body behind a fact that holds the index in the table."
  (let ((place (writer-place writer)))
    (ecase (draw-below (writer-source writer) 5)
      (0 (prove-by-range place body))
      (1 (prove-by-test (format nil "~a < 4" place) body))
      (2 (cons (format nil "~a = 2" place) body))
      (3 (cons (format nil "~a = min([~a, 3])" place place) body))
      (4 (prove-by-test "other < 4 and step < 9" body (format nil "        ~a = other" place))))))

(defparameter *last-lines*
  '("Log::info(\"other {other}\")" "other = 1" "step = 1" "pack.a = 1" "list[1] = 1"
    "deep.pack.a = 1" "deep.list[1] = 1"))

(defun print-head (is-harmless)
  (let ((more (if is-harmless "1" *huge*)))
    (replace-text (replace-text *head* "HUGE" *huge*) "MORE" more)))

(defun print-text (writer)
  (let* ((is-local (writer-is-local writer))
         (body (prove-index writer (write-body writer)))
         (lines (append (when is-local (list "var at: usize = other & 1"))
                        body
                        *last-lines*
                        (unless is-local (list "at = 1"))
                        (list "Linux::exit(0)"))))
    (format nil "~a~%reactor Main {~%~a~a~%    on start {~%~a~%    }~%}~%"
            (print-head (writer-is-harmless writer))
            (if is-local "" *state-of-index*)
            *state-of-others*
            (indent-lines lines 2))))

(defun judge-lines (lines wanted-sum)
  "Every line but the last is an item of the table, and the last holds the sum of the writes."
  (let ((shown (butlast lines))
        (last-line (first (last lines))))
    (cond
      ((set-difference shown '("10" "20" "30" "40") :test #'string=)
       (format nil "reads ~{~a~^ ~}" shown))
      ((string/= last-line (format nil "other ~d" wanted-sum))
       (format nil "~a in place of ~d" last-line wanted-sum)))))

(defun start-writer (seed)
  (let* ((source (make-chance seed))
         (place (choose source *places*))
         (is-local (and (string= place "at") (is-chosen source 0.3d0))))
    (make-writer :source source
                 :is-harmless (evenp seed)
                 :place place
                 :is-local is-local)))

(defun write-program (seed)
  (let* ((writer (start-writer seed))
         (text (print-text writer))
         (wanted-sum (if (writer-is-harmless writer) (1+ (writer-write-count writer)) 1)))
    (make-program :text text
                  :judge (lambda (lines) (judge-lines lines wanted-sum)))))
