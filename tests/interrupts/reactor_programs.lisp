;;;; Programs that count how often two reactions of one reactor overlap.

(defpackage :interrupts-reactor-programs
  (:use :cl :interrupts-boards :interrupts-reactors)
  (:export #:print-reactor-program))

(in-package :interrupts-reactor-programs)

(defparameter *shared-part* "type Rounds: u32 ? 0..10_000_000

spin(seed: u32, rounds: Rounds) = u32 {
    for at in 1..rounds, reduce mixed: u32 = seed {
        (mixed *% 31) ^ (mixed >> 7) ^ at
    }
}
")

(defparameter *raises-at-once* 150)

(defun lower-name (reactor)
  (string-downcase (reactor-name reactor)))

(defun print-counters (reactor)
  (let ((name (lower-name reactor)))
    (format nil "entered_~a: atomic u32 = 0

overlaps_~a: atomic u32 = 0

lost_~a: atomic u32 = 0
"
            name name name)))

(defun print-reaction (reactor trigger level work-rounds)
  "The state and the shared count go up together, so they differ once a turn is lost."
  (let ((name (lower-name reactor)))
    (format nil "
    on ~a {
        turn = Atomic::read_and_add(entered_~a, 1)
        before = turns
        noise = spin(noise, ~d)
        turns = before +% 1

        when Atomic::read(entered_~a) == turn +% 1 {
            true -> none
            false -> Atomic::add(overlaps_~a, 1)
        }

        when before == turn {
            true -> none
            false -> Atomic::add(lost_~a, 1)
        }
    } $ {
        priority ~d
    }
"
            trigger name work-rounds name name name level)))

(defun print-timer (reactor reaction)
  (print-reaction reactor
                  (format nil "every ~dus" (reaction-period reaction))
                  (reaction-level reaction)
                  (reaction-work-rounds reaction)))

(defun print-reactor (board reactor)
  "The interrupt line of the board belongs to the first reactor."
  (format nil "reactor Shared~a {
    var turns: u32 = 0
    var noise: u32 = 1
~@[~a~]~{~a~}}
"
          (reactor-name reactor)
          (when (reactor-has-line reactor)
            (print-reaction reactor (format nil "interrupt ~a" (board-line board)) *line-level* 0))
          (loop for reaction in (reactor-reactions reactor)
                collect (print-timer reactor reaction))))

(defun print-report (reactor)
  (let ((name (lower-name reactor)))
    (format nil "        turns_~a = Atomic::read(entered_~a)
        both_~a = Atomic::read(overlaps_~a)
        gone_~a = Atomic::read(lost_~a)
        Log::info(\"shared {turns_~a} {both_~a} {gone_~a}\")
"
            name name name name name name name name name)))

(defun print-edge (board reactors raise-period microseconds)
  "It raises the line after pauses of ever other lengths, so that timers meet each instruction of
the reaction to it. A timer ends the run."
  (format nil "reactor Edge {
~a    var noise: u32 = 1

    on every ~dus {
        noise = for _ in 1..~d, reduce mixed: u32 = noise {
            ~a
            spin(mixed +% 1, mixed & 31)
        }
    } $ {
        overrun drop
    }

    on every ~dus {
~{~a~}        Bare::exit(0)
    }
}
"
          (board-owned board) raise-period *raises-at-once* (board-raising board) microseconds
          (mapcar #'print-report reactors)))

(defun print-reactor-program (board reactors raise-period microseconds)
  "The program ends after that time."
  (format nil "~a~a~%~{~a~%~}~a"
          (board-before board)
          *shared-part*
          (loop for reactor in reactors
                collect (print-counters reactor)
                collect (print-reactor board reactor))
          (print-edge board reactors raise-period microseconds)))
