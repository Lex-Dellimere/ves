;;;; Random reactors that fault in the middle of what they do, against a model of section 12.

(defpackage :faults
  (:use :cl :ves-base/seeded-random :more-random :routines)
  (:import-from :ves-base/texts #:replace-text)
  (:export #:write-program))

(in-package :faults)

(defparameter *round-count* 9)

(defparameter *most-faults* 1000)

(defparameter *head* "type Pack: record {
    a: u32
    b: u32
    c: [u32; 3]
}

type Steady: record {
    a: u32
    b: u32
} $ {
    kept
}

type Turns: u32 $ {
    kept
}

var room: u32 = 5

var hall: [u32; 3] = [1, 2, 3]

pulses: atomic u32 = 0

part(by: u32) = u32 {
    got: u32 = 100 / by
    got
}

move(change one: u32, change two: u32, by: u32) = u32 {
    one = one +% 1
    got = part(by)
    two = two +% got
    one ^ two
}

refill(change pack: Pack, by: u32) = none {
    pack.a = pack.a +% 7
    pack.c[1] = by
    pack.b = part(by)
    pack.c[2] = pack.c[2] +% 1
}

show(pack: Pack) = none {
    [x, y, z] = pack.c
    Log::info(\"pack {pack.a} {pack.b} {x} {y} {z}\")
}

reactor Main {
    owns owned: u32 = room
    owns wall: [u32; 3] = hall
    output out: u32
    var one: u32 = 1
    var two: u32 = 2
    var list: [u32; 3] = [3, 4, 5]
    var pack: Pack = Pack { a = 6, b = 7, c = [8, 9, 10] }
    var count: Turns = 0
    var pair: Steady = Steady { a = 1, b = 1 }
    var turn: Turns = 0
")

(defparameter *start* "
    on start {
LINES
    }
")

(defparameter *turn* "
    on every 1ms {
        turn = turn +% 1
        now = Atomic::read(pulses)
        Log::info(\"{turn} {one} {two} {count} {owned} {pair.a} {pair.b} {now}\")
        [l0, l1, l2] = list
        [w0, w1, w2] = wall
        Log::info(\"list {l0} {l1} {l2} {w0} {w1} {w2}\")
        show(pack)
        when turn {
            ROUNDS -> Linux::exit(0)
            _ -> none
        }

LINES
    }
}

reactor Two {
    input into: u32
    var total: u32 = 0

    on input into(next) {
        total = total +% next
        Log::info(\"got {next} {total}\")
    }
}

connect Main.out -> Two.into
")

;; A fault takes back the numbers of the first list and leaves those of the second.
(defparameter *plain-numbers*
  '(("one" . 1) ("two" . 2)
    ("list[0]" . 3) ("list[1]" . 4) ("list[2]" . 5)
    ("pack.a" . 6) ("pack.b" . 7)
    ("pack.c[0]" . 8) ("pack.c[1]" . 9) ("pack.c[2]" . 10)))

(defparameter *lasting-numbers*
  '(("count" . 0) ("pair.a" . 1) ("pair.b" . 1) ("owned" . 5)
    ("wall[0]" . 1) ("wall[1]" . 2) ("wall[2]" . 3)
    ("pulses" . 0) ("turn" . 0)))

(defparameter *logged-lines*
  '(("" "turn" "one" "two" "count" "owned" "pair.a" "pair.b" "pulses")
    ("list " "list[0]" "list[1]" "list[2]" "wall[0]" "wall[1]" "wall[2]")
    ("pack " "pack.a" "pack.b" "pack.c[0]" "pack.c[1]" "pack.c[2]")))

(defstruct world
  "The numbers of the reactor by their names, and what it sent and logged, the newest first."
  (numbers (make-hash-table :test #'equal))
  (sent '())
  (log '()))

(defstruct writer
  source
  (name-count 0)
  (may-fault t))

(defstruct statement
  lines
  work)

(defun cut-word (number)
  (ldb (byte 32 0) number))

(defun read-number (world name)
  (gethash name (world-numbers world)))

(defun write-number (world name number)
  (setf (gethash name (world-numbers world)) (cut-word number)))

(defun add-to-number (world name more)
  (write-number world name (+ (read-number world name) more)))

(defun start-world ()
  (let ((world (make-world)))
    (loop for (name . number) in (append *plain-numbers* *lasting-numbers*)
          do (write-number world name number))

    world))

(defun divide-by (divisor)
  "What part gives. A zero divisor is a fault, which ends the reaction."
  (if (zerop divisor)
      (throw 'fault :fault)
      (floor 100 divisor)))

(defun run-statement (statement world)
  (funcall (statement-work statement) world))

(defun choose-name (writer &key is-plain)
  "The name of a number that a program may change."
  (let* ((source (writer-source writer))
         (index (draw-below source 3))
         (field (choose-one-of source "pack.a" "pack.b"))
         (plain-names (list "one"
                            "two"
                            (format nil "list[~d]" index)
                            (format nil "pack.c[~d]" index)
                            field))
         (lasting-names (list "owned" (format nil "wall[~d]" index) "count")))
    (choose source (if is-plain plain-names (append plain-names lasting-names)))))

(defun make-fixed (number)
  (make-expression :text (format nil "(~d as u32)" number) :work (constantly number)))

(defun make-read (name)
  (make-expression :text name :work (lambda (world) (read-number world name))))

(defun join-two-expressions (sign one two)
  (make-expression
   :text (format nil "(~a ~a ~a)" (expression-text one) sign (expression-text two))
   :work (lambda (world)
           (let ((first-number (work-out one world))
                 (second-number (work-out two world)))
             (cut-word (cond
                         ((string= sign "+%") (+ first-number second-number))
                         ((string= sign "*%") (* first-number second-number))
                         (t (logxor first-number second-number))))))))

(defun draw-operation (writer depth)
  (let* ((one (draw-expression writer (1+ depth)))
         (two (draw-expression writer (1+ depth))))
    (join-two-expressions (choose-one-of (writer-source writer) "+%" "*%" "^") one two)))

(defun draw-choice (writer depth)
  (let* ((asked (draw-expression writer (1+ depth)))
         (given (draw-expression writer (1+ depth)))
         (row (draw-below (writer-source writer) 3)))
    (make-expression
     :text (format nil "(when ~a & 3 {~%    ~d -> ~a~%    _ -> turn~%})"
                   (expression-text asked) row (expression-text given))
     :work (lambda (world)
             (if (= (logand (work-out asked world) 3) row)
                 (work-out given world)
                 (read-number world "turn"))))))

(defun mask-expression (expression mask)
  (make-expression :text (format nil "~a & ~d" (expression-text expression) mask)
                   :work (lambda (world) (logand (work-out expression world) mask))))

(defun draw-part (writer depth)
  "A call of part, which faults when its argument is zero."
  (let* ((expression (draw-expression writer (1+ depth)))
         (mask (choose-one-of (writer-source writer) 1 1 3 3 7))
         (divisor (mask-expression expression mask)))
    (make-expression :text (format nil "part(~a)" (expression-text divisor))
                     :work (lambda (world) (divide-by (work-out divisor world))))))

(defun draw-expression (writer &optional (depth 0))
  (let* ((source (writer-source writer))
         (way (draw-below source (if (< depth 3) 10 4))))
    (cond
      ((= way 0) (make-fixed (draw-below source 6)))
      ((< way 3) (make-read (choose-name writer)))
      ((= way 3) (make-read "turn"))
      ((< way 7) (draw-operation writer depth))
      ((= way 7) (draw-choice writer depth))
      ((writer-may-fault writer) (draw-part writer depth))
      (t (draw-expression writer 3)))))

(defun draw-expressions (writer count)
  (loop repeat count
        collect (draw-expression writer 1)))

(defun set-names (names expressions line)
  "Gives the names their new numbers once all of them are worked out."
  (make-statement :lines (list line)
                  :work (lambda (world)
                          (loop for number in (loop for expression in expressions
                                                    collect (work-out expression world))
                                for name in names
                                do (write-number world name number)))))

(defun set-one-name (writer)
  (let* ((name (choose-name writer))
         (expression (draw-expression writer)))
    (set-names (list name)
               (list expression)
               (format nil "~a = ~a" name (expression-text expression)))))

(defun set-list (writer)
  (let ((expressions (draw-expressions writer 3)))
    (set-names '("list[0]" "list[1]" "list[2]")
               expressions
               (format nil "list = [~{~a~^, ~}]" (mapcar #'expression-text expressions)))))

(defun set-pack (writer)
  (let ((expressions (draw-expressions writer 5)))
    (set-names '("pack.a" "pack.b" "pack.c[0]" "pack.c[1]" "pack.c[2]")
               expressions
               (format nil "pack = Pack { a = ~a, b = ~a, c = [~a, ~a, ~a] }"
                       (expression-text (nth 0 expressions))
                       (expression-text (nth 1 expressions))
                       (expression-text (nth 2 expressions))
                       (expression-text (nth 3 expressions))
                       (expression-text (nth 4 expressions))))))

(defun set-pair (writer)
  (let ((expressions (draw-expressions writer 2)))
    (set-names '("pair.a" "pair.b")
               expressions
               (format nil "pair = Steady { a = ~{~a~^, b = ~} }"
                       (mapcar #'expression-text expressions)))))

(defun send-number (writer)
  (let ((expression (draw-expression writer 1)))
    (make-statement :lines (list (format nil "send(out, ~a)" (expression-text expression)))
                    :work (lambda (world)
                            (push (work-out expression world) (world-sent world))))))

(defun say-number (writer)
  (let* ((expression (draw-expression writer 1))
         (name (format nil "said_~d" (incf (writer-name-count writer)))))
    (make-statement :lines (list (format nil "~a = ~a" name (expression-text expression))
                                 (format nil "Log::info(\"say {~a}\")" name))
                    :work (lambda (world)
                            (let ((number (work-out expression world)))
                              (push (format nil "say ~d" number) (world-log world)))))))

(defun add-pulses (writer)
  (let ((more (draw-range (writer-source writer) 1 9)))
    (make-statement :lines (list (format nil "Atomic::add(pulses, ~d)" more))
                    :work (lambda (world) (add-to-number world "pulses" more)))))

(defun draw-divisor (writer)
  "An argument for a function that faults half way when it is zero."
  (let ((expression (draw-expression writer 2)))
    (mask-expression expression (choose-one-of (writer-source writer) 1 3 7))))

(defun call-move (writer)
  (destructuring-bind (one two)
      (choose-some (writer-source writer) '("one" "two" "list[0]" "list[2]") 2)
    (let* ((divisor (draw-divisor writer))
           (target (choose-name writer :is-plain t)))
      (make-statement
       :lines (list (format nil "~a = move(~a, ~a, ~a)" target one two (expression-text divisor)))
       :work (lambda (world)
               (let ((number (work-out divisor world)))
                 (add-to-number world one 1)
                 (add-to-number world two (divide-by number))
                 (write-number world
                               target
                               (logxor (read-number world one) (read-number world two)))))))))

(defun call-refill (writer)
  (let ((divisor (draw-divisor writer)))
    (make-statement
     :lines (list (format nil "refill(pack, ~a)" (expression-text divisor)))
     :work (lambda (world)
             (let ((number (work-out divisor world)))
               (add-to-number world "pack.a" 7)
               (write-number world "pack.c[1]" number)
               (write-number world "pack.b" (divide-by number))
               (add-to-number world "pack.c[2]" 1))))))

(defun write-rows (writer depth)
  (let* ((asked (draw-expression writer 1))
         (row (draw-below (writer-source writer) 4))
         (first-block (write-block writer (1+ depth)))
         (second-block (write-block writer (1+ depth))))
    (make-statement :lines (list (format nil "when ~a & 3 {" (expression-text asked))
                                 (format nil "    ~d -> {" row)
                                 (indent-lines (statement-lines first-block) 2)
                                 "    }"
                                 "    _ -> {"
                                 (indent-lines (statement-lines second-block) 2)
                                 "    }"
                                 "}")
                    :work (lambda (world)
                            (let ((is-first (= (logand (work-out asked world) 3) row)))
                              (run-statement (if is-first first-block second-block) world))))))

(defun write-loop (writer depth)
  (let* ((block (write-block writer (1+ depth)))
         (times (draw-range (writer-source writer) 2 4)))
    (make-statement :lines (list (format nil "for _ in 1..~d {" times)
                                 "    one = one +% 1"
                                 (indent-lines (statement-lines block) 1)
                                 "}")
                    :work (lambda (world)
                            (loop repeat times
                                  do (add-to-number world "one" 1)
                                     (run-statement block world))))))

(defun write-plain-statement (writer way)
  (case way
    (4 (set-list writer))
    (5 (set-pack writer))
    (6 (set-pair writer))
    (7 (send-number writer))
    (8 (say-number writer))
    (t (add-pulses writer))))

(defun write-statement (writer depth)
  (let ((way (draw-below (writer-source writer) 15))
        (may-fault (writer-may-fault writer))
        (may-nest (< depth 2)))
    (cond
      ((< way 4) (set-one-name writer))
      ((and (= way 10) may-fault) (call-move writer))
      ((and (= way 11) may-fault) (call-refill writer))
      ((and (= way 12) may-nest) (write-rows writer depth))
      ((and (= way 13) may-nest) (write-loop writer depth))
      (t (write-plain-statement writer way)))))

(defun join-statements (statements)
  "One statement that holds the lines and does the work of all."
  (make-statement :lines (loop for statement in statements
                               append (statement-lines statement))
                  :work (lambda (world)
                          (dolist (statement statements)
                            (run-statement statement world)))))

(defun write-block (writer depth)
  (let ((count (draw-range (writer-source writer) 1 (if (zerop depth) 5 3))))
    (join-statements (loop repeat count
                           collect (write-statement writer depth)))))

(defun log-numbers (world)
  (loop for (start . names) in *logged-lines*
        for numbers = (loop for name in names
                            collect (read-number world name))
        do (push (format nil "~a~{~d~^ ~}" start numbers) (world-log world))))

(defun copy-plain-numbers (world)
  (loop for (name) in *plain-numbers*
        collect (cons name (read-number world name))))

(defun take-back (world plain-numbers)
  (loop for (name . number) in plain-numbers
        do (write-number world name number))

  (setf (world-sent world) '()))

(defun react (world work start)
  "Runs one reaction. After a fault its changes and sends are gone, and on start runs."
  (let ((plain-numbers (copy-plain-numbers world)))
    (setf (world-sent world) '())

    (when (eq (catch 'fault (funcall work world) :done) :fault)
      (take-back world plain-numbers)
      (push "fault" (world-log world))
      (run-statement start world))))

(defun receive-sent (world total)
  "Logs what the second reactor gets, and gives its new total."
  (dolist (number (reverse (world-sent world)))
    (setf total (cut-word (+ total number)))
    (push (format nil "got ~d ~d" number total) (world-log world)))

  total)

(defun list-wanted-lines (start turn)
  (let ((world (start-world))
        (total 0))
    (react world (statement-work start) start)
    (setf total (receive-sent world total))

    (loop for round from 1 below *round-count*
          do (react world
                    (lambda (world)
                      (add-to-number world "turn" 1)
                      (log-numbers world)
                      (run-statement turn world))
                    start)
             (setf total (receive-sent world total)))

    (add-to-number world "turn" 1)
    (log-numbers world)

    (reverse (world-log world))))

(defun print-block (block)
  (indent-lines (statement-lines block) 2))

(defun print-text (start turn)
  (let ((start-text (replace-text *start* "LINES" (print-block start)))
        (turn-text (replace-text *turn* "LINES" (print-block turn))))
    (concatenate 'string
                 *head*
                 start-text
                 (replace-text turn-text "ROUNDS" (princ-to-string *round-count*)))))

(defun write-start-block (writer)
  "The reaction on start runs after each fault, so it holds no fault of its own."
  (setf (writer-may-fault writer) nil)

  (let ((start (write-block writer 0)))
    (setf (writer-may-fault writer) t)

    start))

(defun write-program (seed)
  (let* ((writer (make-writer :source (make-chance seed)))
         (start (write-start-block writer))
         (first-half (write-block writer 0))
         (second-half (write-block writer 0))
         (turn (join-statements (list first-half second-half))))
    (make-program :text (print-text start turn)
                  :wanted (list-wanted-lines start turn)
                  :proof "Flow"
                  :most-faults *most-faults*)))
