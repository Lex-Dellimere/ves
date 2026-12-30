;;;; Judges the rounds and times of ves report for a loop program, by the report and by a run.

(defpackage :loops-judging
  (:use :cl :ves-base :boards :reports :loops-terms :loops-functions :loops-writer)
  (:export #:judge-loop-program))

(in-package :loops-judging)

(defparameter *most-rounds-of-a-run* 400000)

(defparameter *instructions-around-a-call* 80)

(defparameter *nanoseconds-of-an-instruction* 84
  "An instruction takes 8 ns of the 168 MHz that QEMU counts, and the program takes them for 16.")

(defun list-loop-rounds (function shown)
  "What the report says for the lines from the loop of the function to its end."
  (let ((first-line (loop-function-line function))
        (size (- (length (loop-function-lines function)) (loop-function-loop-place function))))
    (loop for line from first-line below (+ first-line size)
          append (loop for (shown-line . rounds) in shown
                       when (eql shown-line line)
                         collect rounds))))

(defun judge-rounds (drawn report)
  "The loops that the report gives too few rounds, and how many it gives exactly."
  (let ((shown (list-shown-loops report))
        (most-rounds (writer-most (drawn-writer drawn)))
        (low '())
        (exact 0))
    (dolist (function (drawn-functions drawn))
      (let* ((entry (assoc (loop-function-name function) most-rounds :test #'string=))
             (found (when (and entry (loop-function-loop-place function))
                      (list-loop-rounds function shown))))
        (when (and found (every #'integerp found))
          (let ((most (cdr entry))
                (largest (reduce #'max found)))
            (when (= largest most)
              (incf exact))

            (when (< largest most)
              (push (format nil "line ~d runs ~d rounds, and the report says ~d"
                            (loop-function-line function) most largest)
                    low))))))

    (values (reverse low) exact)))

(defun read-number (line start)
  "The number that begins at the place, and the place behind it, or nothing."
  (let ((end (or (position-if-not #'digit-char-p line :start start) (length line))))
    (when (> end start)
      (values (parse-integer line :start start :end end) end))))

(defun read-time (line place)
  "A cons of the number of a call and its time, from what stands behind the word call."
  (multiple-value-bind (number end) (read-number line place)
    (when (and number (< end (length line)) (char= (char line end) #\Space))
      (let ((time (read-number line (1+ end))))
        (when time
          (cons number time))))))

(defun list-times (lines)
  (let ((times (make-hash-table)))
    (dolist (line lines times)
      (loop for place = (search "call " line) then (search "call " line :start2 (1+ place))
            while place
            do (let ((entry (read-time line (+ place 5))))
                 (when entry
                   (setf (gethash (car entry) times) (cdr entry))))))))

(defun judge-call (call number times report)
  "What is wrong with the time of one call, or NIL."
  (destructuring-bind (name . given) call
    (let* ((time (or (gethash number times) (error "no time for the call ~d" number)))
           (steps (floor time *nanoseconds-of-an-instruction*))
           (figure (find-function-cycles report name)))
      (when (and (integerp figure) (> (- steps *instructions-around-a-call*) figure))
        (format nil "~a(~a) takes ~d instructions, and its figure is ~d"
                name given steps figure)))))

(defun judge-times (calls folder report)
  "The program runs on the board. A call with more instructions than its cycles is a fault."
  (multiple-value-bind (printed code) (run-on-board (find-board "FeatherF405") folder)
    (let ((times (list-times printed)))
      (if (and (eql code 0) (= (hash-table-count times) (length calls)))
          (loop for call in calls
                for number from 0
                for complaint = (judge-call call number times report)
                when complaint
                  collect complaint)
          (list (format nil "the run ended with ~a: ~{~a~^ / ~}" code (last printed 2)))))))

(defun judge-figures (compiler folder drawn still)
  (let* ((writer (drawn-writer drawn))
         (report (read-report compiler folder)))
    (multiple-value-bind (low exact) (judge-rounds drawn report)
      (let ((wrong (if (or still (> (writer-rounds writer) *most-rounds-of-a-run*))
                       low
                       (append low (judge-times (writer-calls writer) folder report))))
            (note (cons exact (length (writer-most writer)))))
        (if wrong
            (values :wrong
                    (format nil "~{~a~^; ~}" (subseq wrong 0 (min 3 (length wrong))))
                    note)
            (values :right "" note))))))

(defun judge-refusal (message loop-count)
  (let ((found (find-error message))
        (note (cons 0 loop-count)))
    (if found
        (values :refused (message-code found) note)
        (values :broken (format nil "the compiler: ~a" (cut-text message 300)) note))))

(defun judge-loop-program (compiler folder seed still)
  "The verdict on the program of a seed, with the exact and all of its loops."
  (let* ((drawn (draw-loop-program seed))
         (message (build-on-board compiler folder (find-board "FeatherF405") (drawn-text drawn))))
    (if message
        (judge-refusal message (length (writer-most (drawn-writer drawn))))
        (judge-figures compiler folder drawn still))))
