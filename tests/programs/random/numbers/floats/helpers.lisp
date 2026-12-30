;;;; The text in Ves of the helpers and types that the programs with floats may use.

(defpackage :floats-helpers
  (:use :cl)
  (:export #:add-used-helpers))

(in-package :floats-helpers)

;; A helper stands before the ones that it uses.
(defparameter *helpers*
  '(("raw_reading" . "raw_reading(reading: Reading) = u32 {
    (raw_4(reading.near) *% 7) +% (raw_8(reading.far) ^ reading.number)
}

")
    ("raw_held" . "raw_held(held: Held) = u32 {
    when held {
        Cold(number) -> raw_4(number)
        Far(number) -> raw_8(number) +% 1
        Empty -> 7
    }
}

")
    ("raw_maybe" . "raw_maybe(held: Maybe<f32>) = u32 {
    when held {
        Some(number) -> raw_4(number)
        Nothing -> 11
    }
}

")
    ("raw_4" . "raw_4(number: f32) = u32 {
    bits(number, u32)
}

")
    ("raw_8" . "raw_8(number: f64) = u32 {
    held: u64 = bits(number, u64)
    wrap(held ^ (held >> 32), u32)
}

")
    ("many" . "many(
    first: f32,
    rounds: u32,
    wide: f64,
    limit: f32,
    more: f32,
    whole: i32,
    taken: f64,
    less: f32,
    added: f32,
    last: f32,
    joined: f64
) = f32 {
    var held: f32 = first

    for _ in 0..(rounds & 3) {
        held = when held < limit {
            true -> clamp(held + more, f32)
            false -> clamp(held - less, f32)
        }

        held = clamp(clamp(held * 0.5, f32) + added, f32)
    }

    one: f64 = clamp(wide - taken, f64)
    two: f64 = clamp(one + joined, f64)
    three: f32 = clamp(two, f32)
    four: f32 = clamp(three + last, f32)
    clamp(clamp(held + four, f32) + (whole as f32), f32)
}

")
    ("two_steps" . "two_steps(change near: f32, change far: f64, by: f32) = none {
    held: f64 = near
    near = clamp(far, f32)
    far = clamp(held + by, f64)
}

")
    ("chain" . "chain(one: Near, two: Near, three: Near) = f32 {
    ((one * two) + three) - (two * 0.75)
}

")
    ("Near" . "type Near: f32 ? -100.0..100.0

")
    ("Reading" . "type Reading: record {
    near: f32
    number: u16
    far: f64
}

")
    ("Held" . "type Held: choice -> u8 {
    Cold: f32
    Far: f64
    Empty
}

")))

(defun is-word-letter-at (text place)
  (and (< -1 place (length text))
       (let ((letter (char text place)))
         (or (alphanumericp letter) (char= letter #\_)))))

(defun contains-word (text word)
  (loop for place = (search word text) then (search word text :start2 (1+ place))
        while place
        thereis (not (or (is-word-letter-at text (1- place))
                         (is-word-letter-at text (+ place (length word)))))))

(defun add-used-helpers (text)
  "The text behind each helper that it names, or that such a helper names."
  (loop for (name . helper) in *helpers*
        when (contains-word text name)
          do (setf text (concatenate 'string helper text)))

  text)
