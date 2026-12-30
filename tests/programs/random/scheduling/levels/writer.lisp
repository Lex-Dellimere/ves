;;;; Draws a random program with interrupts at several levels from a seed.

(defpackage :levels-writer
  (:use :cl :ves-base/seeded-random :more-random :levels-program)
  (:export #:draw-plan))

(in-package :levels-writer)

(defparameter *most-sent* 14
  "A port whose reactions send more in all may get more places than a ring has.")

(defparameter *signs* '("+%" "-%" "*%" "^"))

(defun list-state-names (reactor)
  (mapcar #'car (reactor-states reactor)))

(defun draw-states (source)
  (let ((states (loop for name in (subseq (list "one" "two") 0 (draw-inclusive source 1 2))
                      collect (cons name (draw-below source 100)))))
    (when (is-chosen source 0.5d0)
      (setf states (append states (list (cons "count" (draw-below source 100))))))

    (when (is-chosen source 0.4d0)
      (setf states (append states (loop for place below 3
                                        collect (cons (format nil "list[~d]" place)
                                                      (draw-below source 100))))))

    states))

(defun draw-reactors (source)
  (loop for index below (draw-inclusive source 1 3)
        collect (make-reactor :name (format nil "Part~d" index) :states (draw-states source))))

(defun draw-level (source seed most-levels)
  "A level from 0 to 14. A core with fewer levels draws from so many of them, which the seed
picks."
  (let ((level (draw-inclusive source 0 14)))
    (if (= most-levels 15)
        level
        (let ((own-levels (choose-some (make-chance seed)
                                       (loop for number below 15
                                             collect number)
                                       most-levels)))
          (nth (mod level most-levels) own-levels)))))

(defun give-out-lines (source lines reactors next-level)
  "Each line gets an interrupt, in a reactor or outside of them. Gives those outside."
  (loop for line in (reverse lines)
        for level = (funcall next-level)
        for overrun = (choose source (list nil nil "latest" "drop" "fault"))
        if (is-chosen source 0.2d0)
          collect (make-reaction :trigger :raw :detail line :level level
                                 :overrun (if (equal overrun "fault") nil overrun))
        else
          do (let ((owner (choose source reactors)))
               (add-reaction owner (make-reaction :owner owner :trigger :interrupt :detail line
                                                  :level level :overrun overrun)))))

(defun add-clock-reactions (source reactors)
  "Some reactors get an on start, and most of them a timer."
  (dolist (reactor reactors)
    (when (is-chosen source 0.4d0)
      (push (make-reaction :owner reactor :trigger :start) (reactor-reactions reactor)))

    (when (or (is-chosen source 0.7d0) (eq reactor (first reactors)))
      (add-reaction reactor (make-reaction :owner reactor
                                           :trigger :every
                                           :detail (choose source '(1 2 3)))))))

(defun add-link (source sender receiver next-level)
  "Connects an output of one reactor with an input of another, which gets a reaction."
  (let ((output (format nil "to_~(~a~)" (reactor-name receiver)))
        (input (format nil "from_~(~a~)" (reactor-name sender))))
    (setf (reactor-outputs sender) (append (reactor-outputs sender) (list output)))
    (setf (reactor-inputs receiver) (append (reactor-inputs receiver) (list input)))

    (let* ((overrun (choose source '("latest" "drop" "fault")))
           (level (choose source (list nil nil (funcall next-level)))))
      (add-reaction receiver (make-reaction :owner receiver :trigger :input :detail input
                                            :level level :overrun overrun)))

    (make-link :source (reactor-name sender)
               :output output
               :target (reactor-name receiver)
               :input input)))

(defun draw-links (source reactors next-level)
  (loop for sender in reactors
        for index from 0
        append (loop for receiver in reactors
                     when (and (not (eq sender receiver))
                               (is-chosen source 0.5d0)
                               (< index (position receiver reactors)))
                       collect (add-link source sender receiver next-level))))

(defun draw-leaf (source reactor has-value)
  (cond
    ((and has-value (is-chosen source 0.5d0)) (list :value))
    ((and reactor (is-chosen source 0.7d0))
     (list :state (choose source (list-state-names reactor))))
    (t (let ((wide (draw-below source *word*)))
         (list :number (choose source (list 1 2 3 7 255 wide)))))))

(defun draw-expression (source reactor has-value &optional (depth 2))
  (if (or (zerop depth) (is-chosen source 0.4d0))
      (draw-leaf source reactor has-value)
      (let* ((sign (choose source *signs*))
             (left (draw-expression source reactor has-value (1- depth)))
             (right (draw-expression source reactor has-value (1- depth))))
        (list :do sign left right))))

(defun draw-send (source reactor given)
  (let* ((times (choose source '(1 1 1 3 9 14)))
         (port (choose source (reactor-outputs reactor))))
    (if (and (> times 1) (is-chosen source 0.6d0))
        (let* ((leaves (draw-inclusive source 1 (1+ times)))
               (divisor (choose source '(2 3))))
          (make-send-line :port port :value given :times times :leaves leaves :divisor divisor))
        (make-send-line :port port :value given :times times))))

(defun draw-divide (source reactor given)
  (let* ((changed (choose source (list-state-names reactor)))
         (changing (list :do "+%" (list :state changed) given))
         (target (choose source (list-state-names reactor))))
    (make-divide-line :name target :value changing :divisor (choose source '(3 9)))))

(defun draw-when (source plan reaction given)
  (let* ((divisor (choose source '(2 3)))
         (remainder (draw-below source divisor))
         (yes (draw-lines source plan reaction (draw-inclusive source 1 2) 0))
         (no (draw-lines source plan reaction (draw-inclusive source 0 1) 0)))
    (make-when-line :value given :divisor divisor :remainder remainder :yes yes :no no)))

(defun draw-leave (source given)
  (let ((divisor (choose source '(2 3 5))))
    (make-leave-line :value given :divisor divisor :remainder (draw-below source divisor))))

(defun draw-line (source plan reaction depth)
  "One line of a reaction. Outside a reactor there is no state, and nothing to send."
  (let* ((reactor (reaction-owner reaction))
         (roll (draw-fraction source))
         (given (draw-expression source reactor (eq (reaction-trigger reaction) :input))))
    (cond
      ((< roll 0.36d0) (make-pend-line :line (choose source (plan-lines plan))))
      ((< roll 0.44d0) (make-share-line :value given))
      ((null reactor) (make-say-line :value given))
      ((< roll 0.60d0) (make-set-line :name (choose source (list-state-names reactor))
                                      :value given))
      ((and (< roll 0.68d0) (reactor-outputs reactor)) (draw-send source reactor given))
      ((< roll 0.74d0) (draw-divide source reactor given))
      ((< roll 0.82d0) (make-climb-line :value given :divisor (1+ *deepest-climb*)))
      ((and (< roll 0.92d0) (plusp depth)) (draw-when source plan reaction given))
      ((< roll 0.95d0) (draw-leave source given))
      (t (make-say-line :value given)))))

(defun draw-lines (source plan reaction count depth)
  (loop repeat count
        collect (draw-line source plan reaction depth)))

(defun make-mark-line (reactor)
  "The first line of each reaction counts in a state, so that each run shows."
  (let ((name (find-if-not (lambda (state) (string= state "count")) (list-state-names reactor))))
    (make-set-line :name name :value (list :do "+%" (list :state name) (list :number 1)))))

(defun fill-reactions (source plan)
  (dolist (reactor (plan-reactors plan))
    (dolist (reaction (reactor-reactions reactor))
      (let* ((count (draw-inclusive source 2 7))
             (lines (draw-lines source plan reaction count 1)))
        (setf (reaction-lines reaction) (cons (make-mark-line reactor) lines)))))

  (dolist (reaction (plan-raws plan))
    (setf (reaction-lines reaction)
          (draw-lines source plan reaction (draw-inclusive source 1 3) 0))))

(defun is-single (line)
  (= (send-line-times line) 1))

(defun find-longest (sends)
  "The first of the lines that send the most."
  (reduce (lambda (longest line)
            (if (> (send-line-times line) (send-line-times longest)) line longest))
          sends))

(defun shorten-sends (sends)
  "Makes the longest line send once, until the lines of a port fit."
  (loop while (> (reduce #'+ sends :key #'send-line-times) *most-sent*)
        do (let ((longest (find-longest sends)))
             (setf (send-line-times longest) 1)
             (setf (send-line-leaves longest) nil)

             (when (every #'is-single sends)
               (return)))))

(defun keep-rings-small (plan)
  (dolist (reactor (plan-reactors plan))
    (dolist (port (reactor-outputs reactor))
      (shorten-sends (loop for reaction in (reactor-reactions reactor)
                           append (list-sends (reaction-lines reaction) port))))))

(defun drop-faults (lines)
  (let ((kept (remove-if (lambda (line) (or (divide-line-p line) (climb-line-p line))) lines)))
    (dolist (line kept kept)
      (when (when-line-p line)
        (setf (when-line-yes line) (drop-faults (when-line-yes line)))
        (setf (when-line-no line) (drop-faults (when-line-no line)))))))

(defun make-plain-interrupt (reaction)
  (setf (reaction-level reaction) (max (reaction-level reaction) 1))

  (when (equal (reaction-overrun reaction) "fault")
    (setf (reaction-overrun reaction) nil))

  (setf (reaction-lines reaction) (drop-faults (reaction-lines reaction))))

(defun make-plain (plan)
  "Takes out what asks for the full clock: faults in interrupts, interrupts of priority 0,
inputs above an interrupt, and overrun fault on an interrupt."
  (dolist (reaction (plan-raws plan))
    (setf (reaction-level reaction) (max (reaction-level reaction) 1)))

  (dolist (reaction (list-reactions plan))
    (case (reaction-trigger reaction)
      (:input (setf (reaction-level reaction) nil))
      (:interrupt (make-plain-interrupt reaction)))))

(defun draw-any-plan (seed names most-levels)
  (let* ((source (make-chance seed))
         (next-level (lambda () (draw-level source seed most-levels)))
         (lines (choose-some source names (draw-inclusive source 2 8)))
         (reactors (draw-reactors source))
         (raws (give-out-lines source lines reactors next-level)))
    (add-clock-reactions source reactors)

    (let* ((links (draw-links source reactors next-level))
           (plan (make-plan :reactors reactors
                            :raws raws
                            :links links
                            :lines lines
                            :rounds (draw-inclusive source 3 9))))
      (fill-reactions source plan)
      (keep-rings-small plan)

      plan)))

(defun draw-plan (seed board-lines &key plain (most-levels 15))
  "The program of a seed for a board with these interrupt lines, conses of name and number, and
with so many levels."
  (let ((plan (draw-any-plan seed (mapcar #'car board-lines) most-levels)))
    (when plain
      (make-plain plan))

    plan))
