;;;; Random loops whose names pass their values on from round to round, with items from the row or
;;;; the column of a grid, and arms that store or not.

(defpackage :rings
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines)
  (:import-from :loop-steps #:find-grown #:make-statement #:statement-lines #:statement-work
                #:print-logged-call #:print-whole-program)
  (:export #:*targets* #:write-program))

(in-package :rings)

(defparameter *targets*
  #("LinuxArm64" "LinuxRISCV64" "LinuxThumb" "LinuxX86_64" "LinuxRISCV32" "LinuxArm64"
    "LinuxCortexM0"))

(defparameter *function-count* 4)

(defparameter *calls-of-each* 3)

(defparameter *side* 9)

(defparameter *all-names* '("one" "two" "three" "four" "five" "six" "seven" "eight"))

(defparameter *types*
  (format nil "type Spot: usize ? 0..~d~%~%type Grid: [[u16; ~d]; ~d]~%~%~a"
          (1- *side*) *side* *side*
          "climb(depth: u32, value: u64) = u64 {
    when depth {
        0 -> value
        _ -> (climb(depth - 1, value ^ 9) *% 31) +% depth
    }
} $ {
    depth 4
}

"))

(defstruct ring
  "A function with one loop. After the arms one name may be mixed with a large number."
  name
  type
  names
  last
  item
  made
  condition
  arms
  after
  early-end)

(defstruct after
  "The number of the name, the sign and the large number."
  index
  sign
  number)

(defstruct arm
  values
  store)

(defstruct term
  "The text of a value, and a function of the names that works it out."
  text
  work)

(defun work-out-term (term state)
  (funcall (term-work term) state))

(defun name-term (name)
  (make-term :text name
             :work (lambda (state) (read-name state name))))

(defun number-term (number)
  (make-term :text (format nil "~d" number)
             :work (constantly number)))

(defun join-terms (sign one two type)
  (make-term :text (format nil "(~a ~a ~a)" (term-text one) sign (term-text two))
             :work (lambda (state)
                     (cut-number (apply-operator sign
                                                 (work-out-term one state)
                                                 (work-out-term two state))
                                 type))))

(defun divide-terms (one two type)
  "What is left of a division, whose divisor is never 0."
  (make-term :text (format nil "wrap(~a % (~a | 1), ~a)" (term-text one) (term-text two) type)
             :work (lambda (state)
                     (mod (work-out-term one state)
                          (logior (work-out-term two state) 1)))))

(defun divide-by-number (one number type)
  (make-term :text (format nil "wrap(~a % ~d, ~a)" (term-text one) number type)
             :work (lambda (state)
                     (mod (work-out-term one state) number))))

(defun shift-term (one sign count type)
  (make-term :text (format nil "(~a ~a ~a)" (term-text one) sign (term-text count))
             :work (lambda (state)
                     (let ((distance (work-out-term count state)))
                       (cut-number (ash (work-out-term one state)
                                        (if (string= sign "<<") distance (- distance)))
                                   type)))))

(defun low-bits-term (name)
  (make-term :text (format nil "(~a & 7)" name)
             :work (lambda (state) (logand (read-name state name) 7))))

(defun draw-count (source names type)
  "The number of the round, or the low bits of a name. A type of 8 bits takes the low bits."
  (cond ((is-chosen source 0.4d0) (low-bits-term (choose source names)))
        ((string= type "u8") (low-bits-term "at"))
        (t (name-term "at"))))

(defun draw-shift (source names type one)
  (shift-term one
              (if (is-signed type) ">>" (choose-one-of source "<<" ">>"))
              (draw-count source names type)
              type))

(defun draw-rest (source names type one)
  "What is left after a division by a number or by a value over the names."
  (if (is-chosen source 0.25d0)
      (divide-by-number one (draw-inclusive source 1 100) type)
      (divide-terms one (draw-term source names type 1) type)))

(defun draw-right-side (source names type depth)
  (if (is-chosen source 0.25d0)
      (number-term (draw-inclusive source 1 100))
      (draw-term source names type depth)))

(defun draw-term (source names type depth)
  "A calculation over the names, whose left side always holds a name."
  (if (or (zerop depth) (is-chosen source 0.3d0))
      (name-term (choose source names))
      (let ((one (draw-term source names type (1- depth))))
        (cond ((and (not (is-signed type)) (is-chosen source 0.2d0))
               (draw-rest source names type one))
              ((is-chosen source 0.3d0) (draw-shift source names type one))
              (t (join-terms (choose source *operator-signs*)
                             one
                             (draw-right-side source names type (1- depth))
                             type))))))

(defun climb (depth value)
  (if (zerop depth)
      value
      (cut-number (+ (* (climb (1- depth) (logxor value 9)) 31) depth) "u64")))

(defun climb-term (name type)
  "A call that no build puts in place, since the function calls itself."
  (make-term :text (format nil "wrap(climb(2, wrap(~a, u64)), ~a)" name type)
             :work (lambda (state)
                     (cut-number (climb 2 (cut-number (read-name state name) "u64")) type))))

(defun draw-item (source names type)
  (if (is-chosen source 0.25d0)
      (climb-term (choose source names) type)
      (draw-cell source type)))

(defun draw-cell (source type)
  "One item of the grid, whose row or column stays the same for the whole loop."
  (destructuring-bind (row column) (choose-one-of source '("at" "column") '("row" "at")
                                                  '("at" "at") '("row" "column"))
    (make-term :text (format nil "wrap(grid[~a][~a], ~a)" row column type)
               :work (lambda (state)
                       (cut-number (aref (read-name state "grid")
                                         (read-name state row)
                                         (read-name state column))
                                   type)))))

(defun shift-names (names steps)
  "The names in the order in which each hands its value to the one after it."
  (loop for index below (length names)
        collect (elt names (mod (+ index steps) (length names)))))

(defun draw-new-value (source ring known)
  (if (is-chosen source 0.4d0)
      (name-term "made")
      (draw-term source known (ring-type ring) 2)))

(defun draw-values (source ring)
  "Mostly the names passed on by one place, with one or two of them worked out anew."
  (let* ((names (ring-names ring))
         (steps (choose-one-of source 1 1 (1- (length names)) (draw-inclusive source 0 7)))
         (terms (mapcar #'name-term (shift-names names steps)))
         (known (append (list "made" "item") names)))
    (dotimes (count (draw-inclusive source 1 2) terms)
      (setf (elt terms (draw-inclusive source 0 (1- (length names))))
            (draw-new-value source ring known)))))

(defun draw-store (source ring)
  "What an arm stores. A call here stands between a new value and the round that takes it."
  (if (is-chosen source 0.3d0)
      (climb-term (choose source (ring-names ring)) (ring-type ring))
      (draw-term source (cons "made" (ring-names ring)) (ring-type ring) 1)))

(defun draw-arm (source ring)
  (make-arm :values (draw-values source ring)
            :store (when (is-chosen source 0.4d0)
                     (draw-store source ring))))

(defun draw-condition (source ring)
  "The text and the work of a comparison of a name with a name or a number."
  (let ((one (name-term (choose source (ring-names ring))))
        (two (if (is-chosen source 0.5d0)
                 (name-term "item")
                 (number-term (draw-inclusive source 1 100))))
        (sign (choose-one-of source "<" ">" "==" "!=")))
    (make-term :text (format nil "~a ~a ~a" (term-text one) sign (term-text two))
               :work (lambda (state)
                       (compare-numbers sign
                                        (work-out-term one state)
                                        (work-out-term two state))))))

(defun draw-early-end (source ring)
  "A name that ends the loop when it is 0, or NIL."
  (when (is-chosen source 0.3d0)
    (choose source (ring-names ring))))

(defun find-half (type)
  "The smallest power of two that a signed number of this size no longer holds."
  (expt 2 (1- (parse-integer type :start 1))))

(defun draw-after (source ring)
  (when (and (ring-condition ring) (is-chosen source 0.5d0))
    (make-after :index (draw-inclusive source 0 (1- (length (ring-names ring))))
                :sign (choose-one-of source "^" "+%" "-%")
                :number (draw-inclusive source 1 (1- (find-half (ring-type ring)))))))

(defun draw-ring (source name)
  (let* ((type (choose-one-of source "u32" "u32" "u32" "i32" "u64" "u16" "i64" "u8"))
         (names (subseq *all-names* 0 (choose-one-of source 2 2 3 4 (draw-inclusive source 2 8))))
         (ring (make-ring :name name
                          :type type
                          :names names
                          :last (draw-inclusive source 0 (1- *side*))
                          :item (draw-item source names type))))
    (setf (ring-made ring) (draw-term source (cons "item" names) type 2))
    (setf (ring-condition ring) (when (is-chosen source 0.6d0) (draw-condition source ring)))
    (setf (ring-after ring) (draw-after source ring))
    (setf (ring-early-end ring) (draw-early-end source ring))
    (setf (ring-arms ring) (loop repeat (if (ring-condition ring) 2 1)
                                 collect (draw-arm source ring)))

    ring))

;;; The text

(defun print-tuple (texts)
  (format nil "(~{~a~^, ~})" texts))

(defun print-arm (arm)
  (append (when (arm-store arm)
            (list (format nil "notes[at] = ~a" (term-text (arm-store arm)))))
          (list (print-tuple (mapcar #'term-text (arm-values arm))))))

(defun print-after (ring lines)
  "The arms under a name, and behind them the values of the next round."
  (let* ((after (ring-after ring))
         (nexts (loop for name in (ring-names ring)
                      collect (format nil "next_~a" name)))
         (texts (copy-list nexts))
         (index (after-index after)))
    (setf (elt texts index)
          (format nil "(~a ~a ~d)" (elt nexts index) (after-sign after) (after-number after)))

    (append (list (format nil "~a = ~a" (print-tuple nexts) (first lines)))
            (rest lines)
            (list (print-tuple texts)))))

(defun print-end (ring)
  (let ((lines (print-arms ring)))
    (if (ring-after ring)
        (print-after ring lines)
        lines)))

(defun print-arms (ring)
  (let ((arms (mapcar #'print-arm (ring-arms ring))))
    (if (ring-condition ring)
        (list (format nil "when ~a {" (term-text (ring-condition ring)))
              "    true -> {"
              (indent-lines (first arms) 2)
              "    }"
              "    false -> {"
              (indent-lines (second arms) 2)
              "    }"
              "}")
        (first arms))))

(defun print-result (names)
  "One number out of all names and notes."
  (let ((all (reduce (lambda (text name) (format nil "((~a *% 257) +% wrap(~a, u64))" text name))
                     names
                     :initial-value "seed")))
    (list (format nil "for note in notes, reduce all: u64 = ~a {" all)
          "    (all *% 257) +% wrap(note, u64)"
          "}")))

(defun print-round (ring)
  (append (list (format nil "~a = held" (print-tuple (ring-names ring))))
          (when (ring-early-end ring)
            (list (format nil "_ = ~a != 0 or ret seed" (ring-early-end ring))))
          (list (format nil "item = ~a" (term-text (ring-item ring)))
                (format nil "made: ~a = ~a" (ring-type ring) (term-text (ring-made ring))))
          (loop for name in (list* "at" "item" "made" (ring-names ring))
                collect (format nil "_ = ~a" name))
          (print-end ring)))

(defun print-starts (ring)
  (print-tuple (loop for index from 0 below (length (ring-names ring))
                     collect (format nil "wrap(seed >> ~d, ~a)" (* index 3) (ring-type ring)))))

(defun print-ring (ring)
  (let ((type (ring-type ring))
        (names (ring-names ring)))
    (format nil "~a(grid: Grid, row: Spot, column: Spot, seed: u64) = u64 {~%~a~%}~%~%"
            (ring-name ring)
            (indent-lines
             (append (list "_ = grid[row][column]"
                           (format nil "var notes: [~a; ~d] = map(0..~d, (_) -> 0)"
                                   type *side* (1- *side*))
                           (format nil "~a = for at in 0..~d, reduce held: ~a = ~a {"
                                   (print-tuple (loop for name in names
                                                      collect (format nil "last_~a" name)))
                                   (ring-last ring)
                                   (print-tuple (loop repeat (length names) collect type))
                                   (print-starts ring))
                           (indent-lines (print-round ring) 1)
                           "}")
                     (print-result (loop for name in names
                                         collect (format nil "last_~a" name))))
             1))))

;;; The model

(defun make-grid ()
  (let ((grid (make-array (list *side* *side*))))
    (dotimes (row *side* grid)
      (dotimes (column *side*)
        (setf (aref grid row column) (+ (* row 7919) (* column 257) 3))))))

(defun make-start (ring row column seed)
  (let ((state (make-hash-table :test #'equal)))
    (setf (gethash "grid" state) (make-grid))
    (setf (gethash "row" state) row)
    (setf (gethash "column" state) column)

    (loop for name in (ring-names ring)
          for shift from 0 by 3
          do (setf (gethash name state) (cut-number (ash seed (- shift)) (ring-type ring))))

    state))

(defun choose-arm (ring state)
  (if (or (null (ring-condition ring)) (work-out-term (ring-condition ring) state))
      (first (ring-arms ring))
      (second (ring-arms ring))))

(defun work-out-after (ring values)
  (let ((after (ring-after ring)))
    (when after
      (setf (elt values (after-index after))
            (cut-number (apply-operator (after-sign after)
                                        (elt values (after-index after))
                                        (after-number after))
                        (ring-type ring))))

    values))

(defun run-round (ring state notes)
  (setf (gethash "item" state) (work-out-term (ring-item ring) state))
  (setf (gethash "made" state) (work-out-term (ring-made ring) state))

  (let* ((arm (choose-arm ring state))
         (values (work-out-after ring
                                 (loop for term in (arm-values arm)
                                       collect (work-out-term term state)))))
    (when (arm-store arm)
      (setf (aref notes (read-name state "at")) (work-out-term (arm-store arm) state)))

    (loop for name in (ring-names ring)
          for value in values
          do (setf (gethash name state) value))))

(defun has-ended (ring state)
  (and (ring-early-end ring)
       (zerop (read-name state (ring-early-end ring)))))

(defun run-ring (ring row column seed)
  (let ((state (make-start ring row column seed))
        (notes (make-array *side* :initial-element 0)))
    (loop for at from 0 to (ring-last ring)
          do (setf (gethash "at" state) at)

             (when (has-ended ring state)
               (return-from run-ring seed))

             (run-round ring state notes))

    (let ((all (reduce (lambda (total name) (find-grown total 257 (read-name state name)))
                       (ring-names ring)
                       :initial-value seed)))
      (reduce (lambda (total note) (find-grown total 257 note)) notes :initial-value all))))

;;; The calls

(defun draw-calls (source rings)
  (loop for ring in rings
        append (loop repeat *calls-of-each*
                     collect (list ring
                                   (draw-inclusive source 0 (1- *side*))
                                   (draw-inclusive source 0 (1- *side*))
                                   (draw-inclusive source 0 (1- (expt 2 48)))))))

(defun print-grid ()
  (list "z = Atomic::read(zero)"
        (format nil "grid: Grid = map(0..~d, (row) -> map(0..~d, (column) -> ~a))"
                (1- *side*) (1- *side*)
                "wrap(((row *% 7919) +% (column *% 257)) +% wrap(z +% 3, usize), u16)")))

(defun print-calls (calls)
  (append (print-grid)
          (loop for (ring row column seed) in calls
                for index from 0
                append (print-logged-call index
                                          (ring-name ring)
                                          (format nil "grid, clamp(z + ~d, Spot), ~a, ~d"
                                                  row
                                                  (format nil "clamp(z + ~d, Spot)" column)
                                                  seed)))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "rings ~d" seed)))
         (rings (loop for index below *function-count*
                      collect (draw-ring source (format nil "ring~d" index))))
         (calls (draw-calls source rings)))
    (make-program :text (print-whole-program (cons *types* (mapcar #'print-ring rings))
                                             (print-calls calls))
                  :wanted (loop for (ring row column seed) in calls
                                for index from 0
                                collect (format nil "~d ~d" index (run-ring ring row column seed)))
                  :proof "Errors")))
