;;;; Random reactors that send several values in one instant, against the order of section 17.

(defpackage :ports
  (:use :cl :ves-base/seeded-random :routines :ports-net)
  (:export #:write-program))

(in-package :ports)

(defparameter *round-count* 8)

(defparameter *most-faults* 1000)

(defparameter *head* "type Turns: u32 $ {
    kept
}

part(by: u32) = none {
    got: u32 = 100 / by
    when got {
        200 -> Log::info(\"never\")
        _ -> none
    }
}
")

(defun print-leaving (leaving)
  (list "when total % 5 {" (format nil "    ~d -> ret" (leaving-rest leaving)) "    _ -> none" "}"))

(defun print-send (output)
  (let ((send (format nil "send(~a, total +% wrap(at, u32))" (output-name output))))
    (if (zerop (output-gap output))
        (list send)
        (list (format nil "when (total +% wrap(at, u32)) % ~d {" (output-gap output))
              "    0 -> none"
              (format nil "    _ -> ~a" send)
              "}"))))

(defun print-leaving-in-round (leaving)
  (list "when at {"
        (format nil "    ~d -> {" (leaving-round leaving))
        (indent-lines (print-leaving leaving) 2)
        "    }"
        "    _ -> none"
        "}"))

(defun print-round (output leaving)
  "What one round of the loop of an output does."
  (let ((send (print-send output)))
    (cond
      ((or (null leaving) (null (leaving-round leaving))) send)
      ((leaving-is-first leaving) (append (print-leaving-in-round leaving) send))
      (t (append send (print-leaving-in-round leaving))))))

(defun find-leaving (reaction index)
  (let ((leaving (reaction-leaving reaction)))
    (when (and leaving (= (leaving-index leaving) index))
      leaving)))

(defun print-output (reaction output index)
  "The loop that sends, with the ret that stands in it or behind it."
  (let ((leaving (find-leaving reaction index)))
    (append (list (format nil "for at in 1..~d {" (output-times output))
                  (indent-lines (print-round output leaving) 1)
                  "}")
            (when (and leaving (null (leaving-round leaving)))
              (print-leaving leaving)))))

(defun print-first-lines (reaction)
  (append (when (ends-program reaction)
            (list "turn = turn +% 1"))
          (list (if (reaction-port reaction)
                    "total = total *% 3 +% next"
                    "total = total +% 1")
                (format nil "Log::info(\"~a {total}\")" (name-reaction reaction)))
          (when (ends-program reaction)
            (list "when turn {"
                  (format nil "    ~d -> Linux::exit(0)" *round-count*)
                  "    _ -> none"
                  "}"))))

(defun print-body (reaction)
  (let ((early-leaving (find-leaving reaction -1)))
    (append (print-first-lines reaction)
            (when early-leaving
              (print-leaving early-leaving))
            (loop for output in (reaction-outputs reaction)
                  for index from 0
                  append (print-output reaction output index))
            (unless (zerop (reaction-mask reaction))
              (list (format nil "part(total & ~d)" (reaction-mask reaction)))))))

(defun print-reaction (reaction)
  (let ((head (if (reaction-port reaction)
                  (format nil "on input ~a(next)" (reaction-port reaction))
                  (format nil "on every ~dms" (reaction-period reaction))))
        (tail (if (reaction-priority reaction)
                  (format nil "} $ {~%    priority ~d~%}" (reaction-priority reaction))
                  "}")))
    (indent-lines (list (format nil "~%~a {" head) (indent-lines (print-body reaction) 1) tail)
                  1)))

(defun print-reactor (net owner)
  (let* ((reactions (remove owner (net-reactions net) :key #'reaction-owner :test-not #'=))
         (outputs (loop for reaction in reactions
                        append (reaction-outputs reaction)))
         (lines (append (loop for output in outputs
                              collect (format nil "    output ~a: u32" (output-name output)))
                        (loop for reaction in reactions
                              when (reaction-port reaction)
                                collect (format nil "    input ~a: u32" (reaction-port reaction)))
                        (list "    var total: u32 = 1")
                        (when (zerop owner)
                          (list "    var turn: Turns = 0"))
                        (mapcar #'print-reaction reactions))))
    (format nil "reactor R~d {~%~a~%}~%" owner (join-lines lines))))

(defun print-join (join)
  (format nil "connect R~d.~a -> R~d.~a~%"
          (reaction-owner (join-sender join))
          (output-name (join-output join))
          (reaction-owner (join-reader join))
          (reaction-port (join-reader join))))

(defun print-net (net)
  (let ((reactors (loop for owner below (net-size net)
                        collect (print-reactor net owner))))
    (format nil "~a~%~{~a~}"
            (join-lines (cons *head* reactors))
            (mapcar #'print-join (net-joins net)))))

(defstruct model
  "The totals of the reactors, the values that wait at each input and the lines of the log."
  net
  totals
  waiting
  (log '()))

(defun start-model (net)
  (let ((waiting (make-hash-table)))
    (dolist (reaction (net-reactions net))
      (when (reaction-port reaction)
        (setf (gethash reaction waiting) '())))

    (make-model :net net
                :totals (make-array (net-size net) :initial-element 1)
                :waiting waiting)))

(defun comes-before (one other)
  "Whether one of two ready reactions runs first."
  (flet ((list-order (reaction)
           (list (or (reaction-priority reaction) 0)
                 (reaction-owner reaction)
                 (reaction-place reaction))))
    (loop for one-number in (list-order one)
          for other-number in (list-order other)
          unless (= one-number other-number)
            return (< one-number other-number))))

(defun find-next-reaction (model due)
  "The first of the timers that are due and of the inputs with a value, or nothing."
  (let ((ready (append due
                       (loop for reaction in (net-reactions (model-net model))
                             when (gethash reaction (model-waiting model))
                               collect reaction))))
    (first (sort ready #'comes-before))))

(defun cut-word (number)
  (ldb (byte 32 0) number))

(defun work-out-total (model reaction)
  (let ((before (aref (model-totals model) (reaction-owner reaction))))
    (cut-word (if (reaction-port reaction)
                  (+ (* before 3) (pop (gethash reaction (model-waiting model))))
                  (1+ before)))))

(defun leaves-at (reaction total index round is-first)
  (let ((leaving (find-leaving reaction index)))
    (and leaving
         (eql (leaving-round leaving) round)
         (eq (leaving-is-first leaving) is-first)
         (= (mod total 5) (leaving-rest leaving)))))

(defun is-sent (output value)
  (or (zerop (output-gap output))
      (plusp (mod value (output-gap output)))))

(defun list-sends (reaction total)
  "The outputs with the values that a reaction sends, and whether it leaves by ret."
  (when (leaves-at reaction total -1 nil nil)
    (return-from list-sends (values '() t)))

  (let ((sends '()))
    (loop for output in (reaction-outputs reaction)
          for index from 0
          do (loop for round from 1 to (output-times output)
                   for value = (cut-word (+ total round))
                   do (when (leaves-at reaction total index round t)
                        (return-from list-sends (values (reverse sends) t)))

                      (when (is-sent output value)
                        (push (cons output value) sends))

                      (when (leaves-at reaction total index round nil)
                        (return-from list-sends (values (reverse sends) t))))

             (when (leaves-at reaction total index nil nil)
               (return-from list-sends (values (reverse sends) t))))

    (values (reverse sends) nil)))

(defun deliver (model sends)
  (loop for (output . value) in sends
        do (dolist (reader (output-readers output))
             (setf (gethash reader (model-waiting model))
                   (append (gethash reader (model-waiting model)) (list value))))))

(defun fails (reaction total)
  (and (plusp (reaction-mask reaction))
       (zerop (logand total (reaction-mask reaction)))))

(defun run-reaction (model reaction)
  "A fault takes back the total and what was sent."
  (let ((total (work-out-total model reaction)))
    (push (format nil "~a ~d" (name-reaction reaction) total) (model-log model))

    (multiple-value-bind (sends has-left) (list-sends reaction total)
      (cond
        ((and (not has-left) (fails reaction total))
         (push "fault" (model-log model)))
        (t (setf (aref (model-totals model) (reaction-owner reaction)) total)
           (deliver model sends))))))

(defun list-due-timers (net instant)
  (loop for reaction in (net-reactions net)
        when (and (null (reaction-port reaction))
                  (zerop (mod instant (reaction-period reaction))))
          collect reaction))

(defun run-instant (model instant)
  "Runs all reactions of one instant. True when the program ends in it."
  (loop with due = (list-due-timers (model-net model) instant)
        for reaction = (find-next-reaction model due)
        while reaction
        do (when (and (ends-program reaction) (= instant *round-count*))
             (push (format nil "~a ~d" (name-reaction reaction) (work-out-total model reaction))
                   (model-log model))
             (return t))

           (setf due (remove reaction due))
           (run-reaction model reaction)))

(defun list-wanted-lines (net)
  (let ((model (start-model net)))
    (loop for instant from 1
          until (run-instant model instant))

    (reverse (model-log model))))

(defun write-program (seed)
  (let ((net (draw-net (make-chance seed))))
    (make-program :text (print-net net)
                  :wanted (list-wanted-lines net)
                  :proof "Flow"
                  :most-faults *most-faults*)))
