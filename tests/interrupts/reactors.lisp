;;;; Reactors whose reactions stand at several levels, each with a period and work of its own.

(defpackage :interrupts-reactors
  (:use :cl :ves-base/seeded-random :interrupts-boards :interrupts-budget)
  (:export #:reaction-level #:reaction-period #:reaction-work-rounds
           #:reactor-name #:reactor-has-line #:reactor-reactions #:*line-level*
           #:draw-reactors #:draw-raise-period #:count-turns #:list-timers))

(in-package :interrupts-reactors)

(defparameter *urgent-levels* '(0 1 2 3 4)
  "They interrupt the reaction to the line of the board.")

(defparameter *line-level* 5)

(defparameter *instructions-of-a-round* 8
  "About so many take one round of spin.")

(defparameter *shares-of-work* '(1/50 1/20 1/10)
  "The part of its period for which a reaction works.")

(defstruct reaction
  "The period is in microseconds."
  level
  period
  work-rounds)

(defstruct reactor
  name
  ;; Whether it also reacts to the interrupt line of the board.
  has-line
  reactions)

(defun draw-reaction (source clock level)
  "The odd microseconds let the reactions meet at ever other places."
  (let ((period (+ (* (clock-period clock) (draw-inclusive source 4 12))
                   (draw-below source 7)))
        (share (choose source *shares-of-work*)))
    (make-reaction :level level
                   :period period
                   :work-rounds (floor (count-instructions clock (* share period))
                                       *instructions-of-a-round*))))

(defun draw-levels (source clock)
  "At least two, so that a reaction can interrupt a second one that has interrupted the line."
  (choose-some source
               *urgent-levels*
               (draw-inclusive source 2 (1- (board-timer-levels (clock-board clock))))))

(defun draw-reactors (source clock)
  (let ((levels (draw-levels source clock)))
    (loop for index below (draw-inclusive source 1 2)
          collect (make-reactor
                   :name (format nil "~c" (code-char (+ (char-code #\A) index)))
                   :has-line (zerop index)
                   :reactions (loop for level in levels
                                    collect (draw-reaction source clock level))))))

(defun draw-raise-period (source clock)
  (* (clock-period clock) (draw-inclusive source 20 40)))

(defun count-turns (reactor microseconds)
  "So many turns do its timers take in that time."
  (loop for reaction in (reactor-reactions reactor)
        sum (floor microseconds (reaction-period reaction))))

(defun list-timers (reactors)
  "The timers of all reactions. The one that raises the line drops its late beats and runs below
all others, so it takes only what these leave."
  (loop for reactor in reactors
        append (loop for reaction in (reactor-reactions reactor)
                     collect (make-timer :work (* (reaction-work-rounds reaction)
                                                  *instructions-of-a-round*)
                                         :period (reaction-period reaction)))))
