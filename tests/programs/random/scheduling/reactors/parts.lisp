;;;; The reactors of a program, their reactions and the wires between their ports.

(defpackage :reactors-parts
  (:use :cl)
  (:import-from :ves-base/texts #:starts-with #:contains)
  (:export #:reactor #:make-reactor #:reactor-name #:reactor-states #:reactor-has-ghost
           #:reactor-inputs #:reactor-outputs #:reactor-reactions
           #:reaction #:make-reaction #:reaction-reactor #:reaction-trigger #:reaction-detail
           #:reaction-lines #:reaction-priority #:reaction-overrun
           #:wire #:make-wire #:wire-source #:wire-port #:wire-target #:wire-input
           #:network #:make-network #:network-order #:network-wires #:network-log
           #:network-value-count
           #:is-wide #:is-kept #:list-state-names #:find-state-value))

(in-package :reactors-parts)

(defstruct reactor
  name
  ;; Pairs of each state's name and first value, in the order of their declarations.
  (states '())
  has-ghost
  (inputs '())
  (outputs '())
  (reactions '()))

(defstruct reaction
  "The trigger is :start, :every or :input, and the detail the period or the name of the input."
  reactor
  trigger
  detail
  (lines '())
  priority
  overrun)

(defstruct wire
  source
  port
  target
  input)

(defstruct network
  "The reactors in the order of the source. The log prints so many values and ends the program."
  order
  wires
  log
  value-count)

(defun is-wide (port)
  "A wide port carries a record around the number."
  (contains "wide" port))

(defun is-kept (name)
  "A kept state stays as its last assignment left it when the reaction faults."
  (or (string= name "count")
      (starts-with "pair" name)))

(defun list-state-names (reactor)
  (mapcar #'car (reactor-states reactor)))

(defun find-state-value (reactor name)
  (cdr (assoc name (reactor-states reactor) :test #'string=)))
