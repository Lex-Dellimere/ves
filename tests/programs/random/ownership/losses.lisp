;;;; Random reactors that hold ports over checks that fail. The compiler may refuse one.

(defpackage :losses
  (:use :cl :ves-base/seeded-random :more-random :routines)
  (:import-from :ves-base/texts #:replace-text #:split-words)
  (:export #:write-program))

(in-package :losses)

(defparameter *round-count* 12)

(defparameter *most-faults* 1000)

(defparameter *head* "open_ports: atomic u32 = 0

type Port: record {
    number: u32
} $ {
    linear
    release shut
}

type Turns: u32 $ {
    kept
}

var room: Maybe<Port> = Nothing

open(number: u32) = Port {
    Atomic::add(open_ports, 1)
    Port { number = number }
}

shut(take port: Port) = none {
    Port { number } = port
    Atomic::add(open_ports, 0xFFFF_FFFF)
    Log::info(\"shut {number}\")
}

part(by: u32) = u32 {
    got: u32 = 100 / by
    got
}

look(port: Port, by: u32) = u32 -> part(by) +% port.number

shut_late(take port: Port, by: u32) = none {
    got = part(by)
    Log::info(\"late {got}\")
    shut(port)
}

shut_early(take port: Port, by: u32) = none {
    shut(port)
    got = part(by)
    Log::info(\"early {got}\")
}

swap_port(change slot: Maybe<Port>, take port: Port) = none {
    when exchange(slot, Some(port)) {
        Some(old) -> shut(old)
        Nothing -> none
    }
}

then_check(act: () -> none, by: u32) = none {
    act()
    got = part(by)
    Log::info(\"then {got}\")
}

is_full(slot: Maybe<Port>) = u32 -> when slot {
    Some(port) -> 1 +% (port.number *% 0)
    Nothing -> 0
}

reactor Main {
    owns wall: Maybe<Port> = room
    output out: Port
    var slot: Maybe<Port> = Nothing
    var turn: Turns = 0
    var step: u32 = 1
    var count: u32 = 0

    on every 1ms {
        turn = turn +% 1
        step = step | (turn & 2)
        now = Atomic::read(open_ports)
        in_slot = is_full(slot)
        in_wall = is_full(wall)
        Log::info(\"round {turn} open {now} held {in_slot} {in_wall}\")
        when turn {
            ROUNDS -> Linux::exit(0)
            _ -> none
        }

LINES
    }
}
")

(defparameter *reader* "
reactor Two {
    input into: Port
    var seen: u32 = 0
    var mine: Maybe<Port> = Nothing

    on input into(next) {
        seen = seen +% 1
LINES
        in_mine = is_full(mine)
        Log::info(\"two holds {in_mine}\")
    }
}

connect Main.out -> Two.into
")

(defstruct writer
  source
  (name-count 0)
  (open-ports '()))

(defun make-name (writer kind)
  (format nil "~a_~d" kind (incf (writer-name-count writer))))

(defun choose-divisor (writer)
  (choose-one-of (writer-source writer) "(turn & 1)" "(turn & 3)" "(turn & 3)" "step" "2" "3"))

(defun choose-slot (writer)
  (choose-one-of (writer-source writer) "slot" "slot" "wall"))

(defun is-rare (writer)
  (is-chosen (writer-source writer) 0.08d0))

(defun write-exchange (writer port)
  (let* ((slot (choose-slot writer))
         (old (make-name writer "old")))
    (list (format nil "when exchange(~a, Some(~a)) {" slot port)
          (format nil "    Some(~a) -> shut(~a)" old old)
          "    Nothing -> none"
          "}")))

(defun close-in-rows (writer port)
  (let ((other (choose-one-of (writer-source writer) "send(out, ~a)" "swap_port(slot, ~a)")))
    (list "when turn & 1 {"
          (format nil "    0 -> shut(~a)" port)
          (format nil "    _ -> ~a" (format nil other port))
          "}")))

(defun close-port (writer port)
  "Lines that end a port, some of them beside a check that may fail."
  (let ((way (draw-below (writer-source writer) 8)))
    (cond
      ((and (= way 0) (is-rare writer))
       (list (format nil "shut_late(~a, ~a)" port (choose-divisor writer))))
      ((= way 1)
       (list (format nil "shut_early(~a, ~a)" port (choose-divisor writer))))
      ((= way 2)
       (list (format nil "send(out, ~a)" port)))
      ((= way 3)
       (list (format nil "swap_port(~a, ~a)" (choose-slot writer) port)))
      ((= way 4)
       (write-exchange writer port))
      ((and (= way 5) (is-chosen (writer-source writer) 0.3d0))
       (list (format nil "then_check(() -> shut(~a), ~a)" port (choose-divisor writer))))
      ((= way 6)
       (close-in-rows writer port))
      (t (list (format nil "shut(~a)" port))))))

(defun show-number (name expression)
  (list (format nil "~a = ~a" name expression)
        (format nil "Log::info(\"got {~a}\")" name)))

(defun write-check (writer)
  (let ((name (make-name writer "got")))
    (show-number name (format nil "part(~a)" (choose-divisor writer)))))

(defun look-at-port (writer)
  (let* ((name (make-name writer "got"))
         (port (choose (writer-source writer) (writer-open-ports writer))))
    (show-number name (format nil "look(~a, ~a)" port (choose-divisor writer)))))

(defun empty-slot (writer)
  (let* ((old (make-name writer "old"))
         (filling (choose-one-of (writer-source writer) "Nothing" "Nothing" "Some(open(7))"))
         (ends (close-port writer old)))
    (list (format nil "when exchange(~a, ~a) {" (choose-slot writer) filling)
          (format nil "    Some(~a) -> {" old)
          (indent-lines ends 2)
          "    }"
          "    Nothing -> none"
          "}")))

(defun write-inner-block (writer depth)
  "A block that sees none of the ports outside it."
  (let ((outer-ports (writer-open-ports writer)))
    (setf (writer-open-ports writer) '())

    (let ((lines (write-block writer (1+ depth))))
      (setf (writer-open-ports writer) outer-ports)

      lines)))

(defun write-rows (writer depth)
  (let* ((first-lines (write-inner-block writer depth))
         (second-lines (write-inner-block writer depth)))
    (list (format nil "when turn & ~d {" (choose-one-of (writer-source writer) 1 3))
          "    0 -> {"
          (indent-lines first-lines 2)
          "    }"
          "    _ -> {"
          (indent-lines second-lines 2)
          "    }"
          "}")))

(defun write-loop (writer depth)
  (list "for _ in 1..2 {" (indent-lines (write-inner-block writer depth) 1) "}"))

(defun open-port (writer)
  (let ((port (make-name writer "port")))
    (setf (writer-open-ports writer) (append (writer-open-ports writer) (list port)))

    (list (format nil "~a = open(turn)" port))))

(defun close-open-port (writer port)
  (setf (writer-open-ports writer)
        (remove port (writer-open-ports writer) :test #'string=))
  (close-port writer port))

(defun close-some-port (writer)
  (close-open-port writer (choose (writer-source writer) (writer-open-ports writer))))

(defun write-statement (writer depth)
  (let ((way (draw-below (writer-source writer) 14))
        (has-ports (consp (writer-open-ports writer)))
        (may-nest (< depth 2)))
    (cond
      ((< way 4) (open-port writer))
      ((and (< way 7) has-ports) (close-some-port writer))
      ((and (<= 7 way 8) (or (not has-ports) (is-rare writer))) (write-check writer))
      ((and (= way 9) has-ports (is-rare writer)) (look-at-port writer))
      ((= way 10) (empty-slot writer))
      ((and (= way 11) may-nest) (write-rows writer depth))
      ((and (= way 12) may-nest) (write-loop writer depth))
      (t (list "count = count +% 1")))))

(defun close-all-ports (writer)
  (loop while (writer-open-ports writer)
        append (close-open-port writer (first (last (writer-open-ports writer))))))

(defun write-block (writer depth)
  (let* ((count (draw-range (writer-source writer) 1 (if (zerop depth) 5 3)))
         (lines (loop repeat count
                      append (write-statement writer depth)))
         (ends (close-all-ports writer)))
    (append lines ends)))

(defun choose-reader-line (writer)
  (choose-one-of (writer-source writer)
                 "shut(next)"
                 "swap_port(mine, next)"
                 "shut_early(next, seen & 1)"))

(defun print-text (main-lines reader-line)
  (let ((main (replace-text *head* "LINES" (indent-lines main-lines 2)))
        (reader (replace-text *reader* "LINES" (indent-lines (list reader-line) 2))))
    (concatenate 'string
                 (replace-text main "ROUNDS" (princ-to-string *round-count*))
                 reader)))

(defun starts-with (text start)
  (let ((place (mismatch start text)))
    (or (null place) (= place (length start)))))

(defun read-last-number (line)
  (parse-integer (first (last (split-words line)))))

(defun has-lost-port (line held-in-two)
  "Whether the open ports of a round differ from what the slots hold."
  (destructuring-bind (open in-slot in-wall)
      (loop for place in '(3 5 6)
            collect (parse-integer (nth place (split-words line))))
    (/= open (+ in-slot in-wall held-in-two))))

(defun judge-lines (lines)
  (let ((held-in-two 0))
    (dolist (line lines)
      (cond
        ((starts-with line "two holds")
         (setf held-in-two (read-last-number line)))
        ((and (starts-with line "round ") (has-lost-port line held-in-two))
         (return (format nil "~a, and ~d in Two" line held-in-two)))))))

(defun write-program (seed)
  (let* ((writer (make-writer :source (make-chance seed)))
         (first-lines (write-block writer 0))
         (second-lines (write-block writer 0)))
    (make-program :text (print-text (append first-lines second-lines) (choose-reader-line writer))
                  :proof "Flow"
                  :most-faults *most-faults*
                  :judge #'judge-lines)))
