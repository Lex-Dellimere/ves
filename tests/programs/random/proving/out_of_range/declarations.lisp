;;;; The types, lists and functions that the statements of random functions use.

(defpackage :out-of-range-declarations
  (:use :cl :out-of-range-model)
  (:import-from :ves-base/texts #:join-texts)
  (:export #:print-declarations))

(in-package :out-of-range-declarations)

(defparameter *types-with-rules*
  "type Spot: record {
    a: u32
    b: u8
    c: i32
}

type Level: u8 ? 3..200

type Near: i32 ? -50..50

type Place: u32 ? 0..7

type Even: u16 ? value % 2 == 0

type Span: record {
    low: u32
    high: u32
} ? low <= high

part(x: u32, y: u32) = u32 ? x < y {
    y - x
}

near(x: i32) = i32 ? x > -5 and x <= 60 {
    x + 4
}

pick(list: [u32; ..8], at: u32) = u32 ? at < length(list) {
    list[at]
}

")

;; parts.lisp says what the functions over parts give.
(defparameter *list-functions*
  ;; The tilde at the end of a line joins it with the next one, since Ves has it as one line.
  (format nil "emptied(change list: Bounded<u8, 6>) = none -> Bounded::clear(list)

swapped(change one: Bounded<u8, 6>, change two: Bounded<u8, 6>) = none {
    held = one
    one = two
    two = held
}

total(part: [T; ..8]) = u32 {
    start: u32 = wrap(length(part), u32) *% 1000
    reduce(part, start, (sum, item) -> (sum *% 31) +% wrap(item, u32))
}

peeled(part: [T; ..8]) = u32 {
    when part {
        [first, second, ..rest] -> (total(rest) *% 7) +% ~
(wrap(first, u32) +% (wrap(second, u32) *% 3))
        [only] -> wrap(only, u32) +% 5
        [] -> 9
    }
}

inner(part: [T; ..8]) = u32 {
    when length(part) {
        0..1 -> 4
        _ -> total(part[1..(length(part) - 2)])
    }
}

halves(part: [T; ..8]) = u32 {
    at: usize = length(part) / 2
    (total(part[0..(at - 1)]) *% 3) +% total(part[at..(length(part) - 1)])
}

raise_items(change part: [T; ..8]) = none {
    for at in 0..(length(part) - 1) {
        part[at] = part[at] +% 3
    }
}

"))

(defparameter *promise-and-state*
  "promised(x: u32) = u32 ! 0..99 {
    x % 107
}

table: [u32; 8] = [3, 1, 4, 1, 5, 9, 2, 6]

reset(change s: Spot) = none {
    s.b = 200
    s.c = -1
}

")

(defparameter *list-changes*
  "drop_one(change l: Bounded<u8, 6>) = none {
    when length(l) {
        0 -> none
        _ -> {
            _ = Bounded::take_last(l)
        }
    }
}

add_one(change l: Bounded<u8, 6>, x: u8) = none {
    when length(l) < 6 {
        true -> Bounded::append(l, x)
        false -> none
    }
}
")

;; A type with a rule is raised by a number of the type under it.
(defparameter *base-types* '(("Level" . "u8") ("Near" . "i32") ("Place" . "u32")))

(defun print-raise (type)
  (format nil "raise_~(~a~)(change x: ~a, by: ~a) = none {~%    x = x +% by~%}~%~%"
          type
          type
          (or (cdr (assoc type *base-types* :test #'string=)) type)))

(defun print-declarations ()
  (join-texts (append (list *types-with-rules* *list-functions* *promise-and-state*)
                      (mapcar (lambda (row) (print-raise (first row))) *types*)
                      (list *list-changes*))))
