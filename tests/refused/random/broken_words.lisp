;;;; Words, marks, types, numbers and lines that a broken program gets in a wrong place.

(defpackage :broken-words
  (:use :cl)
  (:export #:*words-and-marks* #:*marks* #:*types* #:*numbers* #:*odd-ends* #:*odd-contents*
           #:*item-lines* #:*circle-one* #:*circle-two*))

(in-package :broken-words)

(defparameter *words*
  '("type" "choice" "record" "layout" "journal" "states" "reactor" "interrupt" "connect" "module"
    "use" "extern" "reserve" "unit" "frame" "check" "var" "ghost" "owns" "input" "output" "on"
    "every" "when" "wait" "within" "for" "in" "reduce" "collect" "ret" "none" "never" "true"
    "false" "and" "or" "not" "as" "if" "change" "take" "copy" "ref" "untrusted" "secret" "atomic"
    "dma" "asm" "quote" "of" "per" "start" "half" "full" "at" "byte" "bit" "width" "read" "write"
    "acknowledge" "consume" "after" "big" "little" "length" "checksum" "version" "migrate" "from"
    "touches" "cycles" "public" "vectorized" "unroll" "decreases" "stack" "bytes" "naked"
    "consteval" "region" "priority" "deadline" "gap" "overrun" "align" "linear" "release"
    "zeroed"))

(defparameter *marks*
  '("+" "-" "*" "/" "%" "+%" "-%" "*%" "+|" "-|" "*|" "&" "|" "^" "<<" ">>" "==" "!=" "<" "<="
    ">" ">=" "=" "->" "::" ".." "." "," ":" ";" "?" "!" "$" "@" "~" "_" "(" ")" "[" "]" "{" "}"))

(defparameter *words-and-marks* (append *words* *marks*))

(defparameter *types*
  '("u8" "u16" "u32" "u64" "i8" "i16" "i32" "i64" "usize" "isize" "f32" "f64" "fraction16"
    "fraction32" "fixed32" "bool" "text" "addr" "none" "never" "Stdout" "Region" "Pin" "DMAToken"
    "DMAChannel" "Fault" "Maybe<u8>" "Checked<u8>" "Waited<u8>" "Bounded<u8,4>" "[u8;4]"
    "[u8;..4]" "(u8,u8)" "(u8)->u8" "Clock" "Core" "Stack" "atomic" "u32" "secret" "u32"
    "untrusted" "u32" "fresh<u8,5ms>" "dma[u8;64]" "Pool<u8,4>"))

(defparameter *numbers*
  '("0" "1" "2" "7" "8" "31" "32" "63" "64" "127" "128" "255" "256" "32767" "65535" "65536"
    "2147483647" "2147483648" "4294967295" "4294967296" "9223372036854775807"
    "9223372036854775808" "18446744073709551615" "18446744073709551616"
    "99999999999999999999999999999999999999999999" "0x" "0xFFFF_FFFF_FFFF_FFFF" "1.5" "0.0"
    "1e308" "1e999" "1.0e-400" "5ms" "3KiB" "99999999999s" "0_0" "1__2" "1_" "0.1.2"))

(defun make-text (&rest codes)
  (map 'string #'code-char codes))

(defparameter *odd-ends*
  (list "" (make-text 13) (make-text 0) " " (make-text 9) (make-text #xEF #xBB #xBF)))

(defparameter *odd-contents*
  (list "" (make-text 10) " " (make-string 5000 :initial-element #\Newline) "}" "{" "\"" "\"\"\""
        "@" "module" "@doc" (make-text 0)))

;; The first argument is the number of the item, the second that of the next one.
(defparameter *item-lines*
  '("value~0@*~d: u8 = ~0@*~d~%"
    "work~0@*~d() = u32 -> missing~0@*~d~%"
    "work~0@*~d(value: u8) = u8 -> value + ~0@*~d~%"
    "type Kind~0@*~d: record {~%    value: Kind~0@*~d~%}~%"
    "check ~0@*~d == 1~%"
    "use Part~0@*~d~%"
    "}~%"
    "type Case~0@*~d: choice -> u8 {~%    One~0@*~d~%}~%"
    "next~0@*~d: u32 = next~0@*~d~%"
    "next~0@*~d: u32 = next~1@*~d / 2~%"
    "call~0@*~d(value: u32) = u32 -> call~1@*~d(value) / 2~%"
    "type Link~0@*~d: record {~%    value: Link~1@*~d~%}~%"
    "type Row~0@*~d: [Row~1@*~d; 2]~%"
    "type Same~0@*~d: Same~1@*~d~%"
    "frame frame~0@*~d~%"
    "unit unit~0@*~d~%"
    "reactor Loop~0@*~d {
    output out: u8
    input given: u8

    on input given(value) {
        send(out, value)
    }
}

connect Loop~0@*~d.out -> Loop~1@*~d.given
"))

(defparameter *circle-one* "module One {
    use Two

    first: u32 = Two::second $ {
        public
    }
}
")

(defparameter *circle-two* "module Two {
    use One

    second: u32 = One::first $ {
        public
    }
}
")
