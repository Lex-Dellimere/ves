;;;; Random reactions that change numbers, records and a list, and leave by ret or by a fault.

(defpackage :reactions
  (:use :cl :ves-base/seeded-random :more-random :routines :sends-body)
  (:import-from :steps #:make-statement #:statement-lines)
  (:export #:*targets* #:write-program))

(in-package :reactions)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxRISCV32" "LinuxRISCV64"))

(defparameter *most-faults* 1000)

(defparameter *port-names* '("one" "two" "three" "four"))

(defparameter *record-names* '("pair" "other"))

(defparameter *item-count* 4)

(defparameter *first-state*
  '(("sum" . 1) ("more" . 2)
    ("pair.left" . 5) ("pair.right" . 6) ("other.left" . 7) ("other.right" . 8)
    ("row[0]" . 9) ("row[1]" . 10) ("row[2]" . 11) ("row[3]" . 12)))

(defparameter *pair-type* "type Pair: record {
    left: u32
    right: u32
}

")

(defparameter *folded* "folded(pair: Pair, other: Pair, row: [u32; 4]) = u32 {
    var whole: u32 = 0

    for value in [pair.left, pair.right, other.left, other.right] {
        whole = (whole *% 31) +% value
    }

    reduce(row, whole, (total, value) -> (total *% 31) +% value)
}

")

(defun name-field (record field)
  (format nil "~a.~a" record field))

(defun name-item (index)
  (format nil "row[~d]" index))

(defun write-set-place (writer place)
  (let* ((source (writer-source writer))
         (name (car (choose source *first-state*)))
         (number (draw-number source (place-names place))))
    (make-statement :lines (list (format nil "~a = ~a" name (expression-text number)))
                    :work (lambda (state) (write-number state name (work-out number state))))))

(defun run-shape (body lent number)
  "What a call of shape gives, and what the number that it borrows holds after it."
  (let ((state (make-run-state)))
    (write-number state "sum" lent)
    (write-number state "given" number)

    (let* ((has-left (eq (run-body body state) :left))
           (sum (read-number state "sum")))
      (values (if has-left (logxor sum number) (cut-word (+ sum number)))
              sum))))

(defun write-shape-call (writer place shape)
  (destructuring-bind (lent target)
      (choose-some (writer-source writer) '("sum" "more") 2)
    ;; The call lends one number, so the other argument may not read it.
    (let* ((names (remove lent (place-names place) :test #'string=))
           (number (draw-number (writer-source writer) names)))
      (make-statement
       :lines (list (format nil "~a = shape(~a, ~a)" target lent (expression-text number)))
       :work (lambda (state)
               (multiple-value-bind (result after)
                   (run-shape shape (read-number state lent) (work-out number state))
                 (write-number state target result)
                 (write-number state lent after)))))))

(defun write-record-copy (writer place)
  (declare (ignore place))

  (destructuring-bind (target origin)
      (choose-some (writer-source writer) *record-names* 2)
    (make-statement
     :lines (list (format nil "~a = ~a" target origin))
     :work (lambda (state)
             (dolist (field '("left" "right"))
               (write-number state
                             (name-field target field)
                             (read-number state (name-field origin field))))))))

(defun write-record (writer place)
  (let* ((source (writer-source writer))
         (target (choose source *record-names*))
         (left (draw-number source (place-names place)))
         (right (draw-number source (place-names place))))
    (make-statement
     :lines (list (format nil "~a = Pair { left = ~a, right = ~a }"
                          target (expression-text left) (expression-text right)))
     :work (lambda (state)
             (let ((left-number (work-out left state))
                   (right-number (work-out right state)))
               (write-number state (name-field target "left") left-number)
               (write-number state (name-field target "right") right-number))))))

(defun check-index (index)
  (when (>= index *item-count*)
    (end-run :faulted))

  index)

(defun draw-item (source names size)
  "A place of the list by a number, as its text and as the work that finds it. Outside faults."
  (let ((number (draw-number source names)))
    (make-expression
     :text (format nil "row[(~a) % ~d]" (expression-text number) size)
     :work (lambda (state) (check-index (mod (work-out number state) size))))))

(defun copy-item (state origin target)
  (let ((number (cut-word (+ (read-number state (name-item (work-out origin state))) 7))))
    (write-number state (name-item (work-out target state)) number)))

(defun write-set-item (writer place may-fault)
  "Fills one place of the list from another. Some programs may name one outside of it."
  (let* ((source (writer-source writer))
         (size (+ *item-count* (if may-fault (choose-one-of source 0 1) 0)))
         (target (draw-item source (place-names place) size))
         (origin (draw-item source (place-names place) *item-count*)))
    (make-statement
     :lines (list (format nil "~a = ~a +% 7" (expression-text target) (expression-text origin)))
     :work (lambda (state) (copy-item state origin target)))))

(defun turn-items (state times)
  "Each place takes the next one, times the factor."
  (let ((items (loop for i below *item-count*
                     collect (read-number state (name-item i)))))
    (loop for i below *item-count*
          for item = (nth (mod (1+ i) *item-count*) items)
          do (write-number state (name-item i) (cut-word (* item times))))))

(defun write-list-turn (writer place)
  (declare (ignore place))

  (let ((times (choose-one-of (writer-source writer) 1 3 31 77)))
    (make-statement
     :lines (list (format nil "row = map(0..3, (place) -> row[(place + 1) % 4] *% ~d)" times))
     :work (lambda (state) (turn-items state times)))))

(defun list-change-makers (shape may-fault)
  "The makers of the statements that change the state, each with its weight."
  (list (cons #'write-set-place 10)
        (cons (lambda (writer place) (write-shape-call writer place shape)) 10)
        (cons #'write-record-copy 5)
        (cons #'write-record 5)
        (cons (lambda (writer place) (write-set-item writer place may-fault)) 14)
        (cons #'write-list-turn 5)))

(defun write-shape-body (source)
  (write-body source (make-rules :leaving "ret (sum ^ given)") '("sum" "given")))

(defun write-bodies (source may-fault)
  "The body of shape and that of the reaction."
  (let* ((shape (write-shape-body source))
         (rules (make-rules :ports (loop for port in *port-names*
                                         collect (cons port "u32"))
                            :may-fault may-fault
                            :most-sent *most-sent*
                            :other-makers (list-change-makers shape may-fault)))
         (names (append (mapcar #'car *first-state*) (list "turn_now"))))
    (values shape
            (write-body source rules names '(4 6 8 11)))))

(defun print-shape (body)
  (format nil "shape(change sum: u32, given: u32) = u32 {~%~a~%}~%~%"
          (indent-lines (append (statement-lines body) (list "sum +% given")) 1)))

(defun print-source (body)
  (format nil "reactor Source {~%~a~%}~%~%"
          (indent-lines
           (append (loop for port in *port-names*
                         collect (format nil "output ~a: u32" port))
                   (list "" "var turn: Turns = 0" "var sum: u32 = 1" "var more: u32 = 2"
                         "var pair: Pair = Pair { left = 5, right = 6 }"
                         "var other: Pair = Pair { left = 7, right = 8 }"
                         "var row: [u32; 4] = [9, 10, 11, 12]"
                         "" "on every 1ms {" "    turn = turn +% 1" "    turn_now = turn"
                         "    held = folded(pair, other, row)"
                         "    Log::info(\"state {sum} {more} {held}\")"
                         "" "    when turn_now {"
                         (format nil "        ~d -> Linux::exit(0)" *turn-count*)
                         "        _ -> none" "    }" ""
                         (indent-lines (statement-lines body) 1)
                         "}"))
           1)))

(defun print-sink ()
  (format nil "reactor Sink {~%~a~%}~%~%"
          (indent-lines
           (append (loop for port in *port-names*
                         collect (format nil "input ~a: u32" port))
                   (loop for port in *port-names*
                         append (list ""
                                      (format nil "on input ~a(value) {" port)
                                      (format nil "    Log::info(\"~a {value}\")" port)
                                      "}")))
           1)))

(defun print-connections ()
  (format nil "~{~a~}"
          (loop for port in *port-names*
                collect (format nil "connect Source.~a -> Sink.~a~%" port port))))

(defun print-text (shape body)
  (let* ((reactors (concatenate 'string (print-source body) (print-sink) (print-connections)))
         (shape-text (if (search "shape(" reactors) (print-shape shape) "")))
    (concatenate 'string
                 (print-helpers (concatenate 'string shape-text reactors))
                 *pair-type*
                 *folded*
                 shape-text
                 reactors)))

(defun print-state (numbers)
  "The line that tells the whole state, with the records and the list folded into one number."
  (let ((held 0))
    (loop for (nil . number) in (cddr numbers)
          do (setf held (cut-word (+ (* held 31) number))))

    (format nil "state ~d ~d ~d" (cdr (first numbers)) (cdr (second numbers)) held)))

(defun list-received (sent)
  "The lines of the sink, which takes all values of a port before those of the next."
  (loop for port in *port-names*
        append (loop for (name . number) in sent
                     when (string= name port)
                       collect (format nil "~a ~d" port number))))

(defun react (body numbers turn)
  "Runs one round. Gives the numbers after it and the lines that it adds to the log."
  (let ((state (make-run-state)))
    (loop for (name . number) in numbers
          do (write-number state name number))

    (write-number state "turn_now" turn)

    (if (eq (run-body body state) :faulted)
        (values numbers (list "fault"))
        (values (loop for (name) in numbers
                      collect (cons name (read-number state name)))
                (list-received (reverse (run-state-sent state)))))))

(defun list-wanted-lines (body)
  (let ((numbers *first-state*))
    (loop for turn from 1 to *turn-count*
          collect (print-state numbers)
          when (< turn *turn-count*)
            append (multiple-value-bind (after lines) (react body numbers turn)
                     (setf numbers after)
                     lines))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "reactions ~d" seed)))
         (proof (choose-one-of source "Flow" "Flow" "Flow" "Errors"))
         (may-fault (and (string= proof "Flow") (is-chosen source 0.85d0))))
    (multiple-value-bind (shape body) (write-bodies source may-fault)
      (make-program :text (print-text shape body)
                    :wanted (list-wanted-lines body)
                    :proof proof
                    :most-faults *most-faults*
                    :target (aref *targets* (mod seed (length *targets*)))))))
