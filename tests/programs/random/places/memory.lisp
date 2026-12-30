;;;; Lists and records that are copied, changed in loops and lent to calls, against a model.

(defpackage :memory
  (:use :cl :statement-trees :memory-model)
  (:import-from :memory-writer #:write-plan)
  (:export #:write-program #:print-program #:list-wanted #:print-functions))

(in-package :memory)

(defparameter *numbers* '(0 7 3000000019)
  "The arguments with which each program runs.")

(defparameter *fixed-head* "type Inner: record {
    small: u8
    wide: u64
    list: [u16; 4]
    pair: (u32, u8)
}

type World: record {
    ones: [u32; 8]
    twos: [u32; 8]
    bytes: [u8; 16]
    wides: [u64; 4]
    left: Inner
    right: Inner
    rows: [Inner; 3]
    total: u64
    count: u32
}

rotate(change list: [u32; 8], by: u64) = none {
    before = list
    for index in 0..7 {
        list[index] = before[(index +% wrap(by % 8, usize)) % 8]
    }
}

trade(change one: [u32; 8], change two: [u32; 8]) = none {
    held = one
    one = two
    two = held
}

sum_of(list: [u32; ..16]) = u64 {
    var total: u64 = 0
    for item in list {
        total = total *% 3 +% item
    }

    total
}

own(copy list: [u32; 8], by: u64) = u64 {
    list[by % 8] = 99
    for index in 1..7 {
        list[index] = list[index] +% list[index - 1]
    }

    sum_of(list)
}

stir(change inner: Inner, by: u64) = u64 {
    before = inner.wide
    inner.wide = inner.wide *% 5 +% by
    inner.list[by % 4] = wrap(before, u16)
    (first, second) = inner.pair
    inner.pair = (first +% second, wrap(by, u8))
    before
}

take_first(change list: [u32; 8], limit: u64) = u64 {
    for index in 0..7 {
        when list[index] % 16 > limit % 16 {
            true -> {
                list[index] = list[index] / 2
                ret index
            }
            false -> none
        }
    }

    8
}

")

(defparameter *show-functions* "new_inner(number: u32) = Inner {
    Inner {
        small = wrap(number, u8),
        wide = (number as u64) *% 1_000_003,
        list = map(0..3, (at) -> wrap(number +% wrap(at, u32), u16)),
        pair = (number *% 7, wrap(number *% 3, u8)),
    }
}

show_inner(change out: Stdout, inner: Inner) = none {
    Show::unsigned(out, inner.small)
    Show::unsigned(out, inner.wide)
    for item in inner.list {
        Show::unsigned(out, item)
    }

    (first, second) = inner.pair
    Show::unsigned(out, first)
    Show::unsigned(out, second)
    Show::line(out)
}

show_world(change out: Stdout, world: World) = none {
    for item in world.ones {
        Show::unsigned(out, item)
    }

    Show::line(out)
    for item in world.twos {
        Show::unsigned(out, item)
    }

    Show::line(out)
    for item in world.bytes {
        Show::unsigned(out, item)
    }

    Show::line(out)
    for item in world.wides {
        Show::unsigned(out, item)
    }

    Show::line(out)
    show_inner(out, world.left)
    show_inner(out, world.right)
    for item in world.rows {
        show_inner(out, item)
    }

    Show::unsigned(out, world.total)
    Show::unsigned(out, world.count)
    Show::line(out)
}

")

(defun write-program (seed)
  "The plan of the program of a seed."
  (write-plan seed))

(defun print-step-function (step-function stream)
  (let ((held (plan-function-held step-function)))
    (format stream "step~d(change world: World) = none {~%" (plan-function-index step-function))

    (loop for (part . name) in held
          do (format stream "    var ~a = world.~a~%    _ = ~a~%" name part name))

    (dolist (statement (arm-statements (plan-function-body step-function)))
      (print-statement statement 1 stream))

    (dolist (part (plan-function-back step-function))
      (format stream "    world.~a = ~a~%" part (cdr (assoc part held :test #'string=))))

    (format stream "    world.count = world.count +% 1~%}~%~%")))

(defun print-functions (plan stream)
  "The functions that the seed drew."
  (dolist (step-function (plan-functions plan))
    (print-step-function step-function stream)))

(defun print-whole (plan stream)
  "The function that makes World and calls all others, for so many rounds."
  (format stream "whole(n: u32) = World {
    var world: World = World {
        ones = map(0..7, (at) -> n *% wrap(at, u32)),
        twos = map(0..7, (at) -> wrap(at * at + 1, u32)),
        bytes = map(0..15, (at) -> wrap(at * 17 + n, u8)),
        wides = map(0..3, (at) -> (at as u64) << 40),
        left = new_inner(3),
        right = new_inner(9),
        rows = map(0..2, (at) -> new_inner(wrap(at + 20, u32))),
        total = 1,
        count = n,
    }

    for _ in 1..~d {
~{        step~d(world)~%~}    }

    world
}

"
          (plan-rounds plan)
          (mapcar #'plan-function-index (plan-functions plan))))

(defun print-reactor (plan stream)
  (let ((known (plan-known plan)))
    (when known
      (format stream "known: World = whole(~d)~%~%" known))

    (format stream "reactor Main {
    owns out: Stdout = stdout
    owns given: Arguments = arguments

    on start {
        n = wrap(Show::argument(given, 1), u32)
~a        show_world(out, whole(n))
        Linux::exit(0)
    }
}
"
            (if known (format nil "        show_world(out, known)~%") ""))))

(defun print-program (plan)
  (with-output-to-string (stream)
    (write-string *fixed-head* stream)
    (print-functions plan stream)
    (write-string *show-functions* stream)
    (print-whole plan stream)
    (print-reactor plan stream)))

(defun work-out-wanted (plan)
  (let ((known (if (plan-known plan)
                   (run-plan plan (plan-known plan))
                   "")))
    (loop for number in *numbers*
          collect (cons number (concatenate 'string known (run-plan plan number))))))

(defun list-wanted (plan)
  "Each argument with the output that it has to give, or :too-long for a model that takes too
many steps."
  (handler-case (work-out-wanted plan)
    (too-long () :too-long)))
