;;;; The text of a program whose reactors send records to each other.

(defpackage :interrupts-record-programs
  (:use :cl :interrupts-boards :interrupts-links)
  (:export #:print-record-program))

(in-package :interrupts-record-programs)

(defparameter *shared-part* "beats: atomic u32 = 0

ended: atomic u32 = 0

type Rounds: u32 ? 0..10_000_000

spin(seed: u32, rounds: Rounds) = u32 {
    for at in 1..rounds, reduce mixed: u32 = seed {
        (mixed *% 31) ^ (mixed >> 7) ^ at
    }
}

finish(
    link: u32,
    count: u32,
    torn: u32,
    unordered: u32,
    before_gap: u32,
    noise: u32,
    others: u32,
) = none {
    Log::info(\"link {link} {count} {torn} {unordered} {before_gap} {noise}\")
    is_last = Atomic::read_and_add(ended, 1) == others

    when is_last {
        true -> {
            seen = Atomic::read(beats)
            Log::info(\"beats {seen}\")
            Bare::exit(0)
        }
        false -> none
    }
}
")

(defun print-comparison (field)
  (let ((name (field-name field)))
    (if (field-last-place field)
        (format nil "all(0..~d, (at) -> parcel.~a[at] == wanted.~a[at])"
                (field-last-place field) name name)
        (format nil "parcel.~a == wanted.~a" name name))))

(defun print-record (link)
  (let ((name (link-name link))
        (fields (link-fields link)))
    (format nil "type Parcel~a: record {
    number: u32
~{    ~a: ~a~%~}}

make_~(~a~)(number: u32) = Parcel~a {
    Parcel~a {
        number = number,
~{        ~a = ~a,~%~}    }
}

is_whole_~(~a~)(parcel: Parcel~a, number: u32) = bool {
    wanted = make_~(~a~)(number)
~{    _ = ~a or ret false~%~}
    true
}
"
            name
            (loop for field in fields
                  append (list (field-name field) (field-type-name field)))
            name name name
            (loop for field in fields
                  append (list (field-name field) (field-value field)))
            name name name
            (mapcar #'print-comparison fields))))

(defun print-sender (link)
  "After its quiet rounds it sends now and then, since a full input may drop a record."
  (let ((send-lines (list "number = number +% 1"
                          (format nil "send(parcels, make_~(~a~)(number))" (link-name link)))))
    (format nil "reactor Sender~a {
    var number: u32 = 0
    var rounds: u32 = 0
    output parcels: Parcel~a

    on every ~dus {
        rounds = rounds +% 1
        Atomic::add(beats, 1)
        when rounds {
            1..~d -> {
~{                ~a~%~}            }
            ~d..~d -> none
            _ -> when rounds & 63 {
                0 -> {
~{                    ~a~%~}                }
                _ -> none
            }
        }
    } $ {
        priority ~d
    }
}
"
            (link-name link) (link-name link) (link-period link) *rounds-with-values*
            (loop repeat (link-burst link)
                  append send-lines)
            (1+ *rounds-with-values*)
            (+ *rounds-with-values* (link-quiet-rounds link))
            send-lines
            (link-sender-level link))))

(defparameter *order-lines* "        when number > last {
            true -> none
            false -> unordered = unordered +% 1
        }

        when number != last +% 1 and before_gap == 0 {
            true -> before_gap = count
            false -> none
        }

        count = count +% 1
        last = number
")

(defparameter *check-control*
  "        when is_whole_~(~a~)(parcel, number) and parcel.number == number {
            true -> none
            false -> torn = torn +% 1
        }
")

(defun print-reading (link)
  "The check of the record stands before the work of the reader or behind it. The number is read
first, so a record that changes under its reader no longer fits it."
  (let ((check (format nil *check-control* (link-name link)))
        (work (format nil "        noise = spin(noise, ~d)~%" (link-work-rounds link))))
    (if (link-checks-late link)
        (concatenate 'string work check)
        (concatenate 'string check work))))

(defparameter *reader-control* "reactor Reader~a {
    var count: u32 = 0
    var torn: u32 = 0
    var unordered: u32 = 0
    var last: u32 = 0
    var before_gap: u32 = 0
    var noise: u32 = 1
    var is_done: bool = false
    input parcels: Parcel~a

    on input parcels(parcel) {
        number = parcel.number

~a
~a
        when number >= ~d and not is_done {
            true -> {
                is_done = true
                finish(~d, count, torn, unordered, before_gap, noise, ~d)
            }
            false -> none
        }
    } $ {
        priority ~d
        overrun ~a
    }
}

connect Sender~a.parcels -> Reader~a.parcels
")

(defun print-reader (link link-count)
  (let ((name (link-name link)))
    (format nil *reader-control*
            name name (print-reading link) *order-lines* (count-sent link)
            (link-number link) (1- link-count)
            (link-reader-level link) (link-overrun link) name name)))

(defun find-longest-run (links)
  "The microseconds until the last record of all is sent."
  (loop for link in links
        maximize (* (link-period link) (+ *rounds-with-values* (link-quiet-rounds link)))))

(defun print-edge (board links)
  "Its interrupt lets the levels above it interrupt the others. Its timer ends a run that hangs."
  (format nil "reactor Edge {
~a    var rounds: u32 = 0

    on start {
        ~a
    }

    on interrupt ~a {
        rounds = rounds +% 1
    } $ {
        priority 5
    }

    on every ~dus {
        Log::info(\"too late\")
        Bare::exit(1)
    }
}
"
          (board-owned board) (board-raising board) (board-line board)
          (* 4 (find-longest-run links))))

(defun print-record-program (board links)
  (format nil "~a~a~%~{~a~%~}~a"
          (board-before board)
          *shared-part*
          (loop for link in links
                collect (print-record link)
                collect (print-sender link)
                collect (print-reader link (length links)))
          (print-edge board links)))
