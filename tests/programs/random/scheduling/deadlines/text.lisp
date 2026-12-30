;;;; The text in Ves of the programs with deadlines.

(defpackage :deadlines-text
  (:use :cl :ves-base :deadlines-writer)
  (:export #:settings #:make-settings #:copy-settings #:settings-places #:settings-dues
           #:settings-limits #:settings-rounds #:print-timed-program #:number-with #:mark-of-timer
           #:mark-of-line #:mark-of-input #:list-marks #:*cycles*))

(in-package :deadlines-text)

(defstruct (settings (:conc-name settings-))
  "What changes from one build of a program to the next. The places are addresses whose times the
program prints at its end, the dues say when each timer is due first, as conses of its period and
that time, and the limits are conses of a mark and its deadline."
  (places '())
  (dues '())
  (limits '())
  (rounds 20))

(defparameter *cycles* 16
  "Cycles of the clock in a microsecond.")

(defparameter *pad* "        ")

(defun number-with (value)
  "A time of so many microseconds, in the largest unit that holds it whole."
  (cond
    ((zerop (mod value 1000000)) (format nil "~ds" (floor value 1000000)))
    ((zerop (mod value 1000)) (format nil "~dms" (floor value 1000)))
    (t (format nil "~dus" value))))

(defun mark-of-timer (timer)
  (format nil "t~d" (timer-period timer)))

(defun mark-of-line (line)
  (format nil "l~a" (line-name line)))

(defun mark-of-input (input)
  (format nil "i~a" (input-name input)))

(defun list-marks (program)
  "A mark for each deadline, in the order of the reactions."
  (loop for part in (timed-program-parts program)
        append (append (mapcar #'mark-of-timer (part-timers part))
                       (mapcar #'mark-of-line (part-lines part))
                       (mapcar #'mark-of-input (part-inputs part)))))

(defun print-busy (rounds)
  (if (zerop rounds)
      ""
      (format nil "~afor _ in 1..~d {~%~a    total = (total *% 5) +% 1~%~a}~%~%"
              *pad* rounds *pad* *pad*)))

(defun print-note (place since &optional period)
  "Keeps the longest time from since to the end of the reaction."
  (format nil "~aended: u32 = wrap(Bare::time_now(), u32)
~alate: u32 = (ended -% ~a)~@[ % ~d~]
~awhen late > Atomic::read(most_~a) {
~a    true -> Atomic::write(most_~a, late)
~a    false -> none
~a}
"
          *pad*
          *pad* since (when period (* period 1000))
          *pad* place
          *pad* place
          *pad*
          *pad*))

(defun print-claims (entries pad)
  (format nil " $ {~%~{~a~}~a}~%"
          (loop for entry in entries
                when entry
                  collect (format nil "~a    ~a~%" pad entry))
          pad))

(defun print-deadline (settings mark)
  (format nil "deadline ~dus"
          (or (cdr (assoc mark (settings-limits settings) :test #'string=)) 1000000)))

(defun print-start-timer (line)
  (let ((name (format nil "~a_owned" (line-name line)))
        (last-count (max (truncate (/ (* (line-gap line) (line-sender line) 1000) 10.5d0)) 400)))
    (format nil "        ~a.divider = 0
        ~a.last_count = ~d
        ~a.renew = true
        ~a.interrupts.elapsed = true
        ~a.control.enable = true
"
            name name last-count name name name)))

(defun print-owned-timer (line)
  (format nil "    owns ~a_owned: Timer = ~a~%" (line-name line) (line-name line)))

(defun print-sends (part)
  (format nil "~{~a~}"
          (loop for output in (part-outputs part)
                for name = (output-name output)
                collect (format nil "~asent~a: u32 = wrap(Bare::time_now(), u32)
~afor _ in 1..~d {
~a    send(to~a, sent~a)
~a}

"
                                *pad* name
                                *pad* (output-count output)
                                *pad* name name
                                *pad*))))

(defun print-timer-reaction (stream settings timer sends)
  (let* ((mark (mark-of-timer timer))
         (since (format nil "Atomic::read(due_~a)" mark))
         (level (when (timer-level timer)
                  (format nil "priority ~d" (timer-level timer))))
         (overrun (when (timer-overrun timer)
                    (format nil "overrun ~a" (timer-overrun timer)))))
    (format stream "~%    on every ~a {~%" (number-with (timer-period timer)))
    (format stream "~a~a" (print-busy (timer-work timer)) sends)

    (if (timer-overrun timer)
        (write-string (print-note mark since (timer-period timer)) stream)
        (progn
          (write-string (print-note mark since) stream)
          (format stream "~aAtomic::write(due_~a, Atomic::read(due_~a) +% ~d)~%"
                  *pad* mark mark (* (timer-period timer) 1000))))

    (format stream "    }~a"
            (print-claims (list level overrun (print-deadline settings mark)) "    "))))

(defun print-line-reaction (stream settings line sends)
  (let ((mark (mark-of-line line))
        (name (line-name line)))
    (format stream "~%    on interrupt ~a {~%" name)

    (when (line-is-asked line)
      (format stream "~aasked: u32 = Atomic::read(asked_~a)~%" *pad* name))

    (format stream "~a~a" (print-busy (line-work line)) sends)

    (when (line-is-asked line)
      (write-string (print-note mark "asked") stream))

    (format stream "~anone~%    }" *pad*)
    (write-string (print-claims (list (format nil "priority ~d" (line-level line))
                                      (format nil "gap ~a" (number-with (line-gap line)))
                                      (when (line-overrun line)
                                        (format nil "overrun ~a" (line-overrun line)))
                                      (print-deadline settings mark))
                                "    ")
                  stream)))

(defun print-input-reaction (stream settings input)
  (let ((mark (mark-of-input input))
        (level (when (input-level input)
                 (format nil "priority ~d" (input-level input)))))
    (format stream "~%    on input from~a(sent) {~%~a"
            (input-name input) (print-busy (input-work input)))
    (write-string (print-note mark "sent") stream)
    (format stream "    }~a"
            (print-claims (list level
                                (format nil "overrun ~a" (input-overrun input))
                                (print-deadline settings mark))
                          "    "))))

(defun print-part-head (stream part index)
  (let ((own (remove-if-not #'line-sender (part-lines part))))
    (format stream "reactor Part~d {~%    var total: u32 = ~d~%" index (+ index 7))
    (format stream "~{~a~}" (mapcar #'print-owned-timer own))

    (dolist (timer (part-timers part))
      (format stream "    var runs~d: u32 = 0~%" (timer-period timer)))

    (dolist (input (part-inputs part))
      (format stream "    input from~a: u32~%" (input-name input)))

    (dolist (output (part-outputs part))
      (format stream "    output to~a: u32~%" (output-name output)))

    (when own
      (format stream "~%    on start {~%~{~a~}    }~%" (mapcar #'print-start-timer own)))))

(defun print-part (stream settings part index)
  (let ((sends (print-sends part)))
    (print-part-head stream part index)

    (dolist (timer (part-timers part))
      (print-timer-reaction stream settings timer sends))

    (dolist (line (part-lines part))
      (print-line-reaction stream settings line sends))

    (dolist (input (part-inputs part))
      (print-input-reaction stream settings input))

    (format stream "}~%~%")))

(defun print-request (stream other)
  "What a raw interrupt does to ask for another one."
  (let ((name (line-name other))
        (number (cdr (assoc (line-name other) *asked-lines* :test #'string=))))
    (format stream "    when Pending::is_set(~d) {
        true -> none
        false -> {
            Atomic::write(asked_~a, wrap(Bare::time_now(), u32))
            Pending::set(~d)
        }
    }
"
            number name number)))

(defun print-raw-interrupt (stream line asked)
  (format stream "interrupt ~a {~%    Atomic::add(shared, 1)~%" (line-name line))

  (dolist (other asked)
    (print-request stream other))

  (format stream "}~a~%"
          (print-claims (list (format nil "priority ~d" (line-level line))
                              (format nil "gap ~a" (number-with (line-gap line)))
                              (when (line-overrun line)
                                (format nil "overrun ~a" (line-overrun line))))
                        "")))

(defun print-globals (stream program settings)
  (format stream "shared: atomic u32 = 0~%")

  (dolist (mark (list-marks program))
    (format stream "most_~a: atomic u32 = 0~%" mark))

  (dolist (line (timed-program-lines program))
    (when (line-is-asked line)
      (format stream "asked_~a: atomic u32 = 0~%" (line-name line))))

  (dolist (timer (timed-program-timers program))
    (let ((due (or (cdr (assoc (timer-period timer) (settings-dues settings))) 0)))
      (format stream "due_t~d: atomic u32 = ~d~%" (timer-period timer) (mod due (ash 1 32)))))

  (loop for place in (settings-places settings)
        for index from 0
        do (format stream "low_place~d: addr = 0x~(~8,'0x~)~%" index place)
           (format stream "high_place~d: addr = 0x~(~8,'0x~)~%" index (+ place 4))))

(defun print-ending (stream program settings)
  "The function that prints the times and the longest wait of each mark."
  (format stream "finish(memory: Region) = never {~%")

  (dotimes (index (length (settings-places settings)))
    (format stream "    low~d: untrusted u32 = Memory::read(memory, low_place~d)~%" index index)
    (format stream "    high~d: untrusted u32 = Memory::read(memory, high_place~d)~%" index index)
    (format stream "    shown~d = validate(low~d)~%" index index)
    (format stream "    other~d = validate(high~d)~%" index index)
    (format stream "    Log::info(\"place~d {shown~d} {other~d}\")~%" index index index))

  (dolist (mark (list-marks program))
    (format stream "    given_~a = Atomic::read(most_~a)~%" mark mark)
    (format stream "    Log::info(\"~a {given_~a}\")~%" mark mark))

  (format stream "    Bare::exit(0)~%}~%~%"))

(defun print-keeper (stream program settings)
  "The reactor that starts the raw timers and ends the run."
  (let ((raw-lines (remove-if-not (lambda (line) (and (line-is-raw line) (line-sender line)))
                                  (timed-program-lines program))))
    (format stream "reactor Keeper {
    owns memory: Region = sram
    var rounds: u32 = 0
")
    (format stream "~{~a~}" (mapcar #'print-owned-timer raw-lines))

    (when raw-lines
      (format stream "~%    on start {~%~{~a~}    }~%" (mapcar #'print-start-timer raw-lines)))

    (format stream "
    on every 50ms {
        rounds = rounds +% 1
        when rounds {
            ~d -> finish(memory)
            _ -> none
        }
    }
}

"
            (settings-rounds settings))))

(defun print-timed-program (program &optional (settings (make-settings)))
  (with-output-to-string (stream)
    (print-globals stream program settings)
    (terpri stream)
    (print-ending stream program settings)

    (loop for part in (timed-program-parts program)
          for index from 0
          do (print-part stream settings part index))

    (let ((asked (remove-if-not #'line-is-asked (timed-program-lines program))))
      (dolist (line (timed-program-lines program))
        (when (line-is-raw line)
          (print-raw-interrupt stream line asked))))

    (print-keeper stream program settings)

    (dolist (name (timed-program-links program))
      (format stream "connect Part~c.to~a -> Part~c.from~a~%"
              (char name 0) name (char name 1) name))))
