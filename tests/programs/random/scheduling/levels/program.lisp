;;;; The parts of a random program with interrupts: its reactors, reactions and their lines.

(defpackage :levels-program
  (:use :cl)
  (:export #:*word* #:*most-asked* #:*deepest-climb*
           #:plan #:make-plan #:plan-reactors #:plan-raws #:plan-links #:plan-lines #:plan-rounds
           #:reactor #:make-reactor #:reactor-name #:reactor-states #:reactor-reactions
           #:reactor-outputs #:reactor-inputs #:add-reaction
           #:reaction #:make-reaction #:reaction-owner #:reaction-trigger #:reaction-detail
           #:reaction-lines #:reaction-level #:reaction-overrun #:reaction-raised
           #:link #:make-link #:link-source #:link-output #:link-target #:link-input
           #:set-line #:set-line-p #:make-set-line #:set-line-name #:set-line-value
           #:send-line #:send-line-p #:make-send-line #:send-line-port #:send-line-value
           #:send-line-times #:send-line-leaves #:send-line-divisor
           #:leave-line #:leave-line-p #:make-leave-line #:leave-line-value
           #:leave-line-divisor #:leave-line-remainder
           #:pend-line #:pend-line-p #:make-pend-line #:pend-line-line
           #:share-line #:share-line-p #:make-share-line #:share-line-value
           #:divide-line #:divide-line-p #:make-divide-line #:divide-line-name
           #:divide-line-value #:divide-line-divisor
           #:climb-line #:climb-line-p #:make-climb-line #:climb-line-value
           #:climb-line-divisor
           #:say-line #:say-line-p #:make-say-line #:say-line-value
           #:when-line #:when-line-p #:make-when-line #:when-line-value #:when-line-divisor
           #:when-line-remainder #:when-line-yes #:when-line-no
           #:list-reactions #:find-reactor #:list-sends #:list-ports-of-any-size))

(in-package :levels-program)

(defparameter *word* (ash 1 32))

(defparameter *most-asked* 150
  "A program sets at most so many lines pending.")

(defparameter *deepest-climb* 6
  "The depth that the recursive function of the program may reach.")

(defstruct plan
  "A random program before its text. The lines are the interrupts that it asks for."
  reactors
  raws
  links
  lines
  rounds)

(defstruct reactor
  "The states are conses of a name and a first value, in the order of their declarations."
  name
  states
  (reactions '())
  (outputs '())
  (inputs '()))

(defstruct (reaction (:print-object print-reaction-briefly))
  "What runs on a start, a timer, an interrupt or an input. A raw one stands outside reactors.
The model marks a raised input, which runs at its level too."
  owner
  trigger
  detail
  (lines '())
  level
  overrun
  raised)

;; The owner holds its reactions, so a print of all fields would not end.
(defun print-reaction-briefly (reaction stream)
  (format stream "#<~(~a~) ~a>" (reaction-trigger reaction) (reaction-detail reaction)))

(defstruct link
  source
  output
  target
  input)

(defstruct set-line
  name
  value)

(defstruct send-line
  "The leaves is the round in which the reaction may end, or NIL."
  port
  value
  times
  leaves
  divisor)

(defstruct leave-line
  value
  divisor
  remainder)

(defstruct pend-line
  line)

(defstruct share-line
  value)

(defstruct divide-line
  name
  value
  divisor)

(defstruct climb-line
  value
  divisor)

(defstruct say-line
  value)

(defstruct when-line
  value
  divisor
  remainder
  yes
  no)

(defun add-reaction (reactor reaction)
  (setf (reactor-reactions reactor) (append (reactor-reactions reactor) (list reaction))))

(defun list-reactions (plan)
  "The reactions of all reactors, without the raw ones."
  (loop for reactor in (plan-reactors plan)
        append (reactor-reactions reactor)))

(defun find-reactor (plan name)
  (find name (plan-reactors plan) :key #'reactor-name :test #'string=))

(defun list-sends (lines port)
  "The lines that send to the port, also those in the rows of a when."
  (loop for line in lines
        if (and (send-line-p line) (string= (send-line-port line) port))
          collect line
        else if (when-line-p line)
          append (list-sends (when-line-yes line) port)
          and append (list-sends (when-line-no line) port)))

(defun sends-again (reactor port)
  (some (lambda (reaction)
          (and (member (reaction-trigger reaction) '(:start :input))
               (list-sends (reaction-lines reaction) port)))
        (reactor-reactions reactor)))

(defun list-ports-of-any-size (plan)
  "The inputs that on start or another input reaction sends to, each as a cons of its reactor and
its name. How often those run depends on faults and other rings, and the compiler chooses a larger
ring for them."
  (loop for link in (plan-links plan)
        when (sends-again (find-reactor plan (link-source link)) (link-output link))
          collect (cons (link-target link) (link-input link))))
