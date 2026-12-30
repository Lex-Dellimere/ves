;;;; Random nets of reactors, their reactions and the values that they send in one instant.

(defpackage :ports-net
  (:use :cl :ves-base/seeded-random :more-random)
  (:export #:net #:net-size #:net-reactions #:net-joins
           #:reaction #:reaction-owner #:reaction-port #:reaction-period #:reaction-priority
           #:reaction-place #:reaction-outputs #:reaction-mask #:reaction-leaving
           #:output #:output-name #:output-times #:output-gap #:output-readers
           #:leaving #:leaving-rest #:leaving-index #:leaving-round #:leaving-is-first
           #:join #:join-sender #:join-output #:join-reader
           #:name-reaction #:ends-program #:draw-net))

(in-package :ports-net)

(defparameter *most-values* 60)

(defstruct reaction
  "Without a port it is a timer. The mask says for which totals it fails."
  owner
  port
  period
  priority
  (place 0)
  (outputs '())
  (mask 0)
  leaving
  (most-values 1))

(defstruct output
  "Its loop runs so many times. With a gap it sends nothing in some rounds."
  name
  times
  gap
  (readers '()))

(defstruct leaving
  "A ret for the totals with a certain rest. The index is that of the output whose loop holds it, in
the round given, or stands behind it without a round. The index -1 stands before every output."
  rest
  index
  round
  is-first)

(defstruct join
  sender
  output
  reader)

(defstruct net
  size
  reactions
  (joins '()))

(defun name-reaction (reaction)
  (format nil "R~d.~a" (reaction-owner reaction) (or (reaction-port reaction) "timer")))

(defun ends-program (reaction)
  "The timer of the first reactor counts the rounds of the program."
  (and (zerop (reaction-owner reaction)) (null (reaction-port reaction))))

(defun draw-timer (source owner)
  "The first reactor always has a timer of 1 ms."
  (cond
    ((zerop owner) (make-reaction :owner owner :period 1))
    ((is-chosen source 0.4d0)
     (make-reaction :owner owner :period (choose-one-of source 1 1 2)))))

(defun draw-reactions-of (source owner)
  (let* ((timer (draw-timer source owner))
         (inputs (loop for number below (draw-range source (if (zerop owner) 0 1) 4)
                       collect (make-reaction :owner owner :port (format nil "in~d" number))))
         (reactions (shuffle source (if timer (cons timer inputs) inputs))))
    (loop for reaction in reactions
          for place from 0
          do (setf (reaction-place reaction) place))

    reactions))

(defun draw-priorities-and-masks (source reactions)
  (let* ((has-priorities (is-chosen source 0.6d0))
         (has-faults (is-chosen source 0.6d0)))
    (dolist (reaction reactions)
      (when has-priorities
        (setf (reaction-priority reaction) (draw-below source 4)))

      (when has-faults
        (setf (reaction-mask reaction) (choose-one-of source 0 0 3 7))))))

(defun count-outputs (reactions owner)
  (loop for reaction in reactions
        when (= (reaction-owner reaction) owner)
          sum (length (reaction-outputs reaction))))

(defun draw-new-output (source reactions sender)
  (let* ((drawn-times (choose-one-of source 1 1 2 3 9))
         (is-small (<= (* (reaction-most-values sender) drawn-times) *most-values*))
         (number (count-outputs reactions (reaction-owner sender))))
    (make-output :name (format nil "out~d" number)
                 :times (if is-small drawn-times 1)
                 :gap (choose-one-of source 0 0 2 3))))

(defun draw-output (source reactions sender)
  "An output that the sender has already, or a new one."
  (if (and (reaction-outputs sender) (is-chosen source 0.3d0))
      (choose source (reaction-outputs sender))
      (let ((output (draw-new-output source reactions sender)))
        (setf (reaction-outputs sender) (append (reaction-outputs sender) (list output)))

        output)))

(defun connect-reader (source reactions sender reader)
  (let ((output (draw-output source reactions sender)))
    (setf (output-readers output) (append (output-readers output) (list reader)))
    (setf (reaction-most-values reader) (* (reaction-most-values sender) (output-times output)))

    (make-join :sender sender :output output :reader reader)))

(defun draw-joins (source reactions)
  "Each input reads from a reaction that stands before it in a drawn order."
  (let ((senders (remove-if #'reaction-port reactions))
        (readers (shuffle source (remove-if-not #'reaction-port reactions))))
    (loop for reader in readers
          collect (connect-reader source reactions (choose source senders) reader)
          do (setf senders (append senders (list reader))))))

(defun draw-leaving (source reaction)
  (let* ((outputs (reaction-outputs reaction))
         (index (draw-range source -1 (length outputs)))
         (round (when (and (>= index 0) (is-chosen source 0.6d0))
                  (draw-range source 1 (1+ (output-times (nth index outputs))))))
         (is-first (and round (is-chosen source 0.5d0))))
    (make-leaving :rest (draw-below source 5) :index index :round round :is-first is-first)))

(defun draw-leavings (source reactions)
  (dolist (reaction reactions)
    (unless (or (is-chosen source 0.6d0) (ends-program reaction))
      (setf (reaction-leaving reaction) (draw-leaving source reaction)))))

(defun draw-net (source)
  (let* ((size (draw-range source 2 7))
         (reactions (loop for owner below size
                          append (draw-reactions-of source owner))))
    (draw-priorities-and-masks source reactions)

    (let ((joins (draw-joins source reactions)))
      (draw-leavings source reactions)

      (make-net :size size :reactions reactions :joins joins))))
