;;;; Random loops around more values than the processor has registers, against a model.

(defpackage :crowded
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :steps)
  (:export #:*targets* #:write-program))

(in-package :crowded)

(defparameter *targets*
  #("LinuxThumb" "LinuxThumb" "LinuxThumb" "LinuxThumb"
    "LinuxRISCV32" "LinuxRISCV64" "LinuxArm64"))

(defparameter *routine-count* 3)

(defparameter *calls-of-each* 4)

(defparameter *deepest* 3)

(defparameter *most-rounds* 7)

(defparameter *large-numbers*
  '(#x01000193 #x9E3779B9 #x00FF00FF #x7F4A7C15 #xC2B2AE35 #x0001FFFF 40503 257 3))

(defparameter *samples*
  (list 0 1 (find-most "u64") #xFFFFFFFF #x80000000 #x7FFFFFFF (ash 1 63) (1- (ash 1 63))
        #xFFFFFFFF00000001))

(defstruct writer
  source
  parameters
  variables
  (counter-count 0))

(defun make-large-number (writer type)
  (make-fixed (cut-number (choose (writer-source writer) *large-numbers*) type)))

(defun make-operand (writer type names)
  (let ((source (writer-source writer)))
    (if (is-chosen source 0.35d0)
        (make-large-number writer type)
        (cast-value (choose source names) type))))

(defun print-shifted (expression distance)
  (if (zerop distance)
      (expression-text expression)
      (format nil "(~a >> ~d)" (expression-text expression) distance)))

(defun make-sum (writer type names)
  (let* ((source (writer-source writer))
         (one (cast-value (choose source names) type))
         (two (make-operand writer type names))
         (sign (choose source *operator-signs*))
         (distance (choose-one-of source 0 0 1 7 13)))
    (make-expression
     :text (format nil "~a ~a ~a" (print-shifted one distance) sign (expression-text two))
     :work (lambda (state)
             (calculate sign
                        (ash (work-out one state) (- distance))
                        (work-out two state)
                        type)))))

(defun store-result (name expression)
  (lambda (state)
    (setf (gethash name state) (work-out expression state))))

(defun join-change (goal sign amount)
  (let ((old (read-value goal))
        (type (value-type goal)))
    (make-expression
     :text (format nil "~a ~a (~a)" (expression-text old) sign (expression-text amount))
     :work (lambda (state)
             (calculate sign (work-out old state) (work-out amount state) type)))))

(defun make-change (writer names)
  "A sum that takes the old value in, so that every round counts."
  (let* ((source (writer-source writer))
         (goal (choose source (writer-variables writer)))
         (amount (make-sum writer (value-type goal) names))
         (sign (choose-one-of source "+%" "-%" "^" "*%"))
         (expression (join-change goal sign amount))
         (name (value-name goal)))
    (make-statement :lines (list (format nil "~a = ~a" name (expression-text expression)))
                    :work (store-result name expression))))

(defun declare-variable (writer variable)
  (let* ((name (value-name variable))
         (type (value-type variable))
         (sum (make-sum writer type (writer-parameters writer))))
    (make-statement :lines (list (format nil "var ~a: ~a = ~a" name type (expression-text sum)))
                    :work (store-result name sum))))

(defun make-test (writer names)
  (let* ((source (writer-source writer))
         (value (choose source names))
         (two (make-operand writer (value-type value) names))
         (sign (choose-one-of source "<" "<=" ">"))
         (one (read-value value)))
    (make-expression
     :text (format nil "((~a ^ 5) ~a (~a))" (expression-text one) sign (expression-text two))
     :work (lambda (state)
             (compare-numbers sign (logxor (work-out one state) 5) (work-out two state))))))

(defun make-counter (writer)
  (let ((name (format nil "i~d" (writer-counter-count writer))))
    (incf (writer-counter-count writer))

    (make-value :name name :type "u32")))

(defun is-u32 (value)
  (string= (value-type value) "u32"))

(defun choose-end (writer)
  "A variable of 32 bits that bounds a loop, or nil when the routine has none."
  (choose (writer-source writer)
          (or (remove-if-not #'is-u32 (writer-variables writer))
              (list nil))))

(defun mask-value (value mask)
  (let ((expression (read-value value)))
    (make-expression :text (format nil "~a & ~d" (expression-text expression) mask)
                     :work (lambda (state) (logand (work-out expression state) mask)))))

(defun make-most-rounds (writer end)
  (let ((rounds (choose-one-of (writer-source writer) 1 3 *most-rounds*)))
    (if end
        (mask-value end rounds)
        (make-fixed rounds))))

(defun make-for-statement (counter least most body)
  (make-statement
   :lines (list (format nil "for ~a in ~d..(~a) {"
                        (value-name counter) least (expression-text most))
                (indent-lines (list-lines body) 1)
                "}")
   :work (lambda (state)
           (loop for round-number from least to (work-out most state)
                 do (setf (gethash (value-name counter) state) round-number)
                    (run-statements body state)))))

(defun make-loop (writer depth counters)
  (let* ((counter (make-counter writer))
         (end (choose-end writer))
         (most (make-most-rounds writer end))
         (first-change (make-change writer (list counter)))
         (later-statements (make-statements writer (1+ depth) (append counters (list counter))))
         (least (if end (choose-one-of (writer-source writer) 0 1 1 2) 0)))
    (make-for-statement counter least most (cons first-change later-statements))))

(defun make-when-statement (test yes no)
  (make-statement
   :lines (list (format nil "when ~a {" (expression-text test))
                "    true -> {"
                (indent-lines (list-lines yes) 2)
                "    }"
                "    false -> {"
                (indent-lines (list-lines no) 2)
                "    }"
                "}")
   :work (lambda (state)
           (run-statements (if (work-out test state) yes no) state))))

(defun make-choice (writer depth counters names)
  (let* ((test (make-test writer names))
         (yes (make-statements writer (1+ depth) counters))
         (no (make-statements writer (1+ depth) counters)))
    (make-when-statement test yes no)))

(defun make-nested-statement (writer depth counters names)
  (if (is-chosen (writer-source writer) 0.6d0)
      (make-loop writer depth counters)
      (make-choice writer depth counters names)))

(defun make-statements (writer depth counters)
  (let* ((source (writer-source writer))
         (names (append (writer-parameters writer) (writer-variables writer) counters))
         (changes (loop repeat (choose-one-of source 1 2 4)
                        collect (make-change writer names))))
    (append changes
            (loop repeat (if (< depth *deepest*) (choose-one-of source 1 2 3) 0)
                  append (list (make-nested-statement writer depth counters names)
                               (make-change writer names))))))

(defun choose-values (source prefix counts types)
  (loop for index below (choose source counts)
        collect (make-value :name (format nil "~a~d" prefix index)
                            :type (choose source types))))

(defun print-total (variables)
  "The lines at the end of a routine, which let each variable count."
  (append (list "var all: u64 = 0")
          (loop for variable in variables
                collect (format nil "all = (all *% 31) ^ ~a"
                                (expression-text (cast-value variable "u64"))))
          (list "all")))

(defun work-out-total (variables state)
  (let ((total 0))
    (dolist (variable variables)
      (setf total (logxor (cut-number (* total 31) "u64")
                          (work-out (cast-value variable "u64") state))))

    total))

(defun write-routine (source name)
  (let* ((parameters (choose-values source "p" '(2 3 4) '("u32" "u32" "u64" "i32")))
         (variables (choose-values source "v" '(6 9 12 16) '("u32" "u32" "u32" "u64" "i32")))
         (writer (make-writer :source source :parameters parameters :variables variables))
         (starts (loop for variable in variables
                       collect (declare-variable writer variable)))
         (statements (append starts (make-statements writer 0 '())))
         (routine (make-routine :name name :parameters parameters)))
    (dolist (line (list-lines statements))
      (add-line routine line))

    (setf (routine-ending routine) (print-total variables))
    (setf (routine-finish routine)
          (lambda (state)
            (run-statements statements state)
            (work-out-total variables state)))

    routine))

(defun choose-number (source)
  (let* ((narrow (draw-bits source 32))
         (wide (draw-bits source 64)))
    (choose source (append *samples* (list narrow wide)))))

(defun choose-calls (source routines)
  (loop for routine in routines
        append (loop repeat *calls-of-each*
                     collect (make-call :routine routine
                                        :numbers (loop for nil in (routine-parameters routine)
                                                       collect (choose-number source))))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "crowded ~d" seed)))
         (routines (loop for index below *routine-count*
                         collect (write-routine source (format nil "turn~d" index))))
         (calls (choose-calls source routines)))
    (make-program :text (format nil "zero: atomic u32 = 0~%~%~{~a~}~a"
                                (mapcar #'print-routine routines)
                                (print-main calls))
                  :wanted (list-results calls))))
