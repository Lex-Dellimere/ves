;;;; The fixed text before each program and the small functions that claims call.

(defpackage :proofs-texts
  (:use :cl)
  (:import-from :ves-base/texts #:replace-text)
  (:export #:*helpers* #:print-helper #:print-guard-helper #:print-both-helper
           #:print-early-helper #:print-list-helper #:print-copy-helper #:print-record-helper
           #:print-poke-helper))

(in-package :proofs-texts)

(defparameter *helpers* "type Near: usize ? 0..3

type Digit: u8 ? 0..9

type Step: u16 ? 1..16

type Turn: i32 ? -4..7

type Share: u64 ? 0..100

type Trio: record {
    low: u8
    middle: u16
    wide: u64
}

at_near(list: [u8; 4], place: Near) = u8 -> list[place]

gap(low: u64, high: u64) = u64 ? low <= high -> high - low

below(value: u64, limit: u64) = u64 ? value < limit -> limit - value

table_of_four: [u8; 4] = [11, 22, 33, 44]

")

(defparameter *helper-words*
  '(("add" . "$name(change value: $type, by: $type) = none {
    value = value +% by
}

")
    ("act" . "$name(change value: $type, act: ($type) -> $type) = none {
    value = act(value)
}

")
    ("own" . "$name(copy value: $type, by: $type) = $type {
    value = value +% by
    value
}

")
    ("when" . "$name(value: $type, then: ($type) -> $type) = $type {
    when value < 3 {
        true -> none
        false -> ret 0
    }

    then(value + 1)
}

")
    ("each" . "$name(change value: $type, act: ($type) -> $type) = none {
    for _ in 1..3 {
        value = act(value)
    }
}

")
    ("two" . "$name(change one: $type, change two: $type) = none {
    held = one
    one = two
    two = held
}

")
    ("same" . "$name(value: $type) = $type ! result == value -> value

")
    ("less" . "$name(value: $type, limit: $type) = $type ! result <= limit {
    when value < limit {
        true -> value
        false -> limit
    }
}

"))
  "The text of a helper of one number type, with $name and $type to fill in.")

(defun print-helper (word name plain)
  (let ((text (cdr (assoc word *helper-words* :test #'string=))))
    (replace-text (replace-text text "$name" name) "$type" plain)))

(defun print-guard-helper (name plain limit)
  (format nil "~a(value: ~a, act: (~a) -> ~a) = ~a {
    when value < ~d {
        true -> act(value)
        false -> ~d
    }
}

" name plain plain plain plain limit limit))

(defun print-both-helper (name plain)
  (format nil "~a(change one: ~a, copy two: ~a, act: (~a, ~a) -> ~a) = ~a {
    two = act(one, two)
    one = act(two, one)
    two
}

" name plain plain plain plain plain plain))

(defun print-early-helper (name plain)
  (format nil "~a(list: [~a; ..40], good: (~a) -> bool) = ~a {
    for item in list {
        when good(item) {
            true -> ret item
            false -> none
        }
    }

    7
}

" name plain plain plain))

(defun print-list-helper (name plain)
  (format nil "~a(change list: [~a; ..40], act: (~a) -> ~a) = none {
    for index in 0..(length(list) - 1) {
        list[index] = act(list[index])
    }
}

" name plain plain plain))

(defun print-copy-helper (name plain size)
  (format nil "~a(copy list: [~a; ~d], act: (~a) -> ~a) = ~a {
    list[0] = act(list[0])
    list[~d] = act(list[0])
    list[0]
}

" name plain size plain plain plain (1- size)))

(defun print-record-helper (name mode record plain field)
  (format nil "~a(~a held: ~a, act: (~a) -> ~a) = ~a {
    when held.~a < 4 {
        true -> held.~a = act(held.~a)
        false -> none
    }

    held.~a
}

" name mode record plain plain plain field field field field))

(defun print-poke-helper (name plain)
  (format nil "~a(change place: ~a, value: ~a) = ~a {
    place = value
    value
}

" name plain plain plain))
