;;;; The functions that a program of lambdas.lisp may call, as text in Ves and as a model.

(defpackage :lambdas-helpers
  (:use :cl :word-model)
  (:export #:*state-type* #:*helpers* #:count-thirds #:make-pair #:find-rest #:bump-field
           #:move-items))

(in-package :lambdas-helpers)

(defparameter *state-type* "type State: record {
    n: u32
    list: [u32; 4]
    m: u32
}

")

;; A helper stands before the ones that it uses.
(defparameter *helpers*
  (list
   (cons "moved" "moved(change state: State, by: u32) = u32 {
    before = state.n
    state.n = bumped(state.m, by)
    state.list[by & 3] = before
    state.list[(by +% 1) & 3]
}

")
   (cons "bumped" "bumped(change number: u32, by: u32) = u32 {
    number = (number *% 3) +% by
    number
}

")
   (cons "sorted" "sorted(one: u32, two: u32) = (u32, u32) {
    when one > two {
        true -> (two, one)
        false -> (one, two)
    }
}

")
   (cons "pair_of" "pair_of(number: u32, other: u32) = Pair {
    when number & 3 {
        0 -> ret Pair { a = other, b = 7 }
        1 -> none
        _ -> ret Pair { a = number ^ other, b = wrap(other, u16) }
    }

    Pair { a = number +% other, b = wrap(number, u16) }
}

")
   (cons "Pair" "type Pair: record {
    a: u32
    b: u16
}

")
   (cons "part_of" "part_of(number: u32, by: u32) = Maybe<u32> {
    when by {
        0 -> ret Nothing
        _ -> none
    }

    when number % by {
        0 -> Nothing
        rest -> Some(rest)
    }
}

")
   (cons "thirds" "thirds(number: u32, limit: u32) = u32 {
    var left: u32 = number

    for at in 0..12 {
        when left <= limit {
            true -> ret at as u32
            false -> none
        }

        left = left / 3
    }

    left +% 100
}

")
   (cons "apply" "apply(list: [u32; 8], act: (u32) -> u32) = u32 {
    var total: u32 = 0

    for item in list {
        total = (total *% 3) +% act(item)
    }

    total
}

")
   (cons "touch" "touch(change list: [u32; 8], act: (u32) -> u32) = none {
    for at in 0..7 {
        list[at] = act(list[at])
    }
}

")
   (cons "truth" "truth(held: bool) = u32 {
    when held {
        true -> 1
        false -> 0
    }
}

")
   (cons "add_to" "add_to(change sum: u32, item: u32) = none {
    sum = (sum *% 3) +% item
}

")))

(defun count-thirds (number limit)
  (loop for at below 13
        when (<= number limit)
          return at
        do (setf number (floor number 3))
        finally (return (cut-number (+ number 100) "u32"))))

(defun make-pair (number other)
  "The fields a and b of the Pair that pair_of gives."
  (case (logand number 3)
    (0 (values other 7))
    (1 (values (cut-number (+ number other) "u32") (cut-number number "u16")))
    (t (values (logxor number other) (cut-number other "u16")))))

(defun find-rest (number by)
  "The remainder that part_of gives, or 0 where it gives Nothing."
  (if (zerop by)
      0
      (mod number by)))

(defun bump-field (record field by)
  (setf (gethash field record)
        (cut-number (+ (* (gethash field record) 3) by) "u32")))

(defun move-items (record by)
  (let ((before (gethash "n" record))
        (items (gethash "list" record)))
    (setf (gethash "n" record) (bump-field record "m" by))
    (setf (aref items (logand by 3)) before)

    (aref items (logand (1+ by) 3))))
