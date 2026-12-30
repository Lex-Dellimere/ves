;;;; Programs of timers alone, which get the clock that counts steps, and what their sums must hold.

(defpackage :deadlines-plain
  (:use :cl :ves-base :ves-base/json)
  (:import-from :deadlines-text #:number-with #:*cycles*)
  (:export #:draw-plain-program #:plain-program-periods #:print-plain-program
           #:recount-plain))

(in-package :deadlines-plain)

(defstruct plain-program
  "The periods of the timers, of which the first is the step, and the rounds of busy work of each."
  periods
  works)

(defun draw-plain-program (seed)
  (let* ((chance (make-chance seed))
         (base (choose chance '(200 400 1000)))
         (others (choose-some chance '(2 3 5 8 20) (draw-inclusive chance 0 2)))
         (periods (cons base
                        (loop for turns in others
                              collect (* base turns)))))
    (make-plain-program :periods periods
                        :works (loop repeat (length periods)
                                     collect (choose chance '(0 3 30 150 700))))))

(defun print-busy (rounds)
  (if (zerop rounds)
      ""
      (format nil "        for _ in 1..~d {
            total = (total *% 5) +% 1
        }

"
              rounds)))

(defun print-turn (base period seconds)
  "The count of the steps after which the run ends."
  (if (= period base)
      (format nil "        turn = turn +% 1
        when turn {
            ~d -> finish()
            _ -> none
        }

"
              (floor (* (max seconds 1) 1000000) period))
      ""))

(defun print-reaction (stream period work base seconds limit)
  (format stream "~%    on every ~a {~%" (number-with period))
  (format stream "~a~a" (print-busy work) (print-turn base period seconds))
  (format stream "        late: u32 = ~d -% count.left
        when late > Atomic::read(most_~d) {
            true -> Atomic::write(most_~d, late)
            false -> none
        }
"
          (1- (* base *cycles*)) period period)
  (format stream "    } $ {~%        deadline ~dus~%    }~%" limit))

(defun print-globals (stream periods)
  (format stream "type Count: layout {
    left: u32 at byte 0 read
} states {
    Any ? true
}

core_count: Count at 0xE000_E018

")

  (dolist (period periods)
    (format stream "most_~d: atomic u32 = 0~%" period))

  (format stream "~%finish() = never {~%")

  (dolist (period periods)
    (format stream "    high~d = Atomic::read(most_~d)~%" period period)
    (format stream "    Log::info(\"t~d {high~d}\")~%" period period))

  (format stream "    Bare::exit(0)~%}~%~%"))

(defun print-plain-program (program seconds &optional limits)
  "The limits are conses of a period and its deadline."
  (let ((periods (plain-program-periods program)))
    (with-output-to-string (stream)
      (print-globals stream periods)
      (format stream "reactor Main {
    owns count: Count = core_count
    var total: u32 = 7
    var turn: u32 = 0
")

      (loop for period in periods
            for work in (plain-program-works program)
            do (print-reaction stream
                               period
                               work
                               (first periods)
                               seconds
                               (or (cdr (assoc period limits)) 1000000)))

      (format stream "}~%"))))

(defun list-expected-runs (periods trigger window)
  "A cons of each part of a sum and the least runs that it has to have."
  (let ((base (* (first periods) *cycles*)))
    (append (loop for period in periods
                  collect (cons (format nil "Main on every ~a" (number-with period))
                                (1+ (floor trigger (* period *cycles*)))))
            (list (cons "a round of the schedule that moves the time on"
                        (1+ (floor trigger base)))
                  (cons "the interrupt of the clock" (1+ (floor window base)))))))

(defun recount-deadline (periods deadline)
  (let ((runs (make-hash-table :test #'equal))
        (window 0))
    (loop for part across (find-json deadline "parts")
          do (setf (gethash (find-json part "what") runs) (find-json part "runs"))
             (incf window (* (find-json part "runs") (find-json part "cycles"))))

    (loop for (what . least) in (list-expected-runs periods
                                                    (find-json deadline "before_trigger")
                                                    window)
          when (< (gethash what runs 0) least)
            collect (format nil "~a: ~a ~d times, not ~d"
                            (find-json deadline "name") what (gethash what runs 0) least))))

(defun recount-plain (periods report)
  "The parts of each sum that count less than they have to."
  (loop for deadline across (find-json report "deadlines")
        append (recount-deadline periods deadline)))
