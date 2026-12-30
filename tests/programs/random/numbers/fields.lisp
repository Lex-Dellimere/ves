;;;; Random functions whose shifts, masks and joins nearly fit one machine instruction.

(defpackage :fields
  (:use :cl :word-model :fields-nodes)
  (:import-from :routines #:make-program)
  (:import-from :fields-maker #:draw-function)
  (:import-from :fields-model #:work-out-fold)
  (:export #:*targets* #:write-program))

(in-package :fields)

(defparameter *targets* #("LinuxX86_64"))

(defparameter *batch-size* 60)

(defparameter *shapes* #("plain" "long" "ranges" "secret"))

(defun print-number (value)
  "A number below zero stands as a difference from 0."
  (if (minusp value)
      (format nil "(0 - ~d)" (- value))
      (format nil "~d" value)))

(defun find-range-name (ranges type low high)
  "The name of the type for a range, which the program declares once."
  (let* ((key (list type low high))
         (place (or (position key ranges :test #'equal)
                    (vector-push-extend key ranges))))
    (format nil "Range~d" place)))

(defun print-range (type parts ranges)
  (destructuring-bind (low high inner) parts
    (let ((range-name (find-range-name ranges type low high)))
      (format nil "wrap(clamp(~a, ~a), ~a)" (print-node inner ranges) range-name type))))

(defun print-turn (type parts ranges)
  (destructuring-bind (value by first-sign second-sign) parts
    (let* ((shown-value (print-node value ranges))
           (shown-by (print-node by ranges)))
      (format nil "((~a ~a ~a) | (~a ~a (~d - ~a)))"
              shown-value
              first-sign
              shown-by
              shown-value
              second-sign
              (find-width type)
              shown-by))))

(defun print-operation (type parts ranges)
  "A result of +%, -% or *% goes into a wider type only through as (V0507)."
  (destructuring-bind (sign left right) parts
    (let ((text (format nil "(~a ~a ~a)"
                        (print-node left ranges)
                        sign
                        (print-node right ranges))))
      (if (and (member sign '("+%" "-%" "*%") :test #'string=) (< (find-width type) 64))
          (format nil "(~a as ~a)" text type)
          text))))

(defun print-node (node ranges)
  (let ((type (node-type node))
        (parts (node-parts node)))
    (flet ((show (part)
             (print-node part ranges)))
      (case (node-form node)
        (:name (find-node-name node))
        (:number (print-number (find-number node)))
        (:wrap (format nil "wrap(~a, ~a)" (show (first parts)) type))
        (:clamp (format nil "clamp(~a, ~a)" (show (first parts)) type))
        ((:exact :divide)
         (destructuring-bind (sign left right) parts
           (format nil "wrap(~a ~a ~a, ~a)" (show left) sign (show right) type)))
        (:test (destructuring-bind (sign left right) parts
                 (format nil "(~a ~a ~a)" (show left) sign (show right))))
        (:extreme (destructuring-bind (word left right) parts
                    (format nil "~a([~a, ~a])" word (show left) (show right))))
        (:range (print-range type parts ranges))
        (:turn (print-turn type parts ranges))
        (:operation (print-operation type parts ranges))))))

(defun print-with-word (word texts)
  (if (rest texts)
      (format nil "(~a~{ ~a ~a~})"
              (first texts)
              (loop for text in (rest texts)
                    append (list word text)))
      (first texts)))

(defun print-joined (join texts)
  (join-parts join
              texts
              (lambda (some-texts)
                (print-with-word "and" some-texts))
              (lambda (some-texts)
                (print-with-word "or" some-texts))))

(defun print-choice (parts ranges)
  (destructuring-bind (join tests yes no) parts
    (let ((test (print-joined join (loop for one in tests
                                         collect (print-node one ranges))))
          (shown-yes (print-node yes ranges))
          (shown-no (print-node no ranges)))
      (format nil "when ~a {~%        true -> ~a~%        false -> ~a~%    }~%~%"
              test
              shown-yes
              shown-no))))

(defun print-step (assignment ranges)
  (let* ((target (assignment-target assignment))
         (value (assignment-value assignment))
         (head (format nil "    ~a: ~a = " (find-node-name target) (node-type target))))
    (if (eq (node-form value) :choose)
        (format nil "~a~a" head (print-choice (node-parts value) ranges))
        (format nil "~a~a~%" head (print-node value ranges)))))

(defun print-parameter (parameter)
  (format nil "~a: ~a" (find-node-name parameter) (node-type parameter)))

(defun print-unused (parameters used)
  (loop for parameter in parameters
        for name = (find-node-name parameter)
        unless (member name used :test #'string=)
          collect (format nil "    _ = ~a~%" name)))

(defun print-total-line (returned)
  (let* ((name (find-node-name (returned-node returned)))
         (narrow (returned-narrow returned))
         (value (if narrow (format nil "wrap(~a, ~a)" name narrow) name)))
    (format nil "    total = (total *% 31) +% wrap(~a, u64)~%" value)))

(defun print-ending (shape)
  (if (string= shape "secret")
      (format nil "~{~a~%~}"
              '("    hidden: secret u64 = wrap(p0, u64) ^ 5"
                "    total ^ declassify(hidden)"))
      (format nil "    total~%")))

(defun print-function (name function shape ranges)
  (let* ((parameters (random-function-parameters function))
         (steps (random-function-steps function))
         (results (random-function-results function))
         (used (list-used-names steps results)))
    (format nil "~a(~{~a~^, ~}) = u64 {~%~{~a~}~{~a~}    var total: u64 = 0~%~{~a~}~a}~%~%"
            name
            (mapcar #'print-parameter parameters)
            (loop for assignment in steps
                  collect (print-step assignment ranges))
            (print-unused parameters used)
            (mapcar #'print-total-line results)
            (print-ending shape))))

(defun print-argument (parameter order texts)
  (let* ((place (nth (mod order 3) texts))
         (moved (if (> order 2) (format nil "(~a + ~d)" place order) place)))
    (format nil "wrap(samples[~a % 32] ^ zero, ~a)" moved (node-type parameter))))

(defun print-call (index function row)
  (format nil "function~d(~{~a~^, ~})"
          index
          (loop for parameter in (random-function-parameters function)
                for order from 0
                collect (print-argument parameter order (place-row-texts row)))))

(defun print-fold-loop (index call)
  (format nil "        for i in 0..31 {~%            fold~d = (fold~d *% ~d) +% ~a~%        }~%~%"
          index
          index
          *factor*
          call))

(defun print-folds (index function)
  "The lines of the reactor that log one number for one function."
  (format nil "        var fold~d: u64 = 7~%~{~a~}~{~a~%~}"
          index
          (loop for row in *place-rows*
                collect (print-fold-loop index (print-call index function row)))
          (list (format nil "        Show::unsigned(out, fold~d)" index)
                "        Show::line(out)")))

(defun print-reactor (functions)
  (format nil "~{~a~%~}~{~a~}        Linux::exit(0)~%    }~%}~%"
          '("reactor Main {"
            "    owns out: Stdout = stdout"
            "    owns given: Arguments = arguments"
            ""
            "    on start {"
            "        zero = Show::argument(given, 1)")
          (loop for function in functions
                for index from 0
                collect (print-folds index function))))

(defun print-range-types (ranges)
  (loop for (type low high) across ranges
        for index from 0
        collect (format nil "type Range~d: ~a ? ~d..~d~%~%" index type low high)))

(defun print-program (functions shape)
  (let* ((ranges (make-array 8 :adjustable t :fill-pointer 0))
         (bodies (loop for function in functions
                       for index from 0
                       for name = (format nil "function~d" index)
                       collect (print-function name function shape ranges))))
    (format nil "use Show~%~%~{~a~}samples: [u64; 32] = [~{~d~^, ~}]~%~%~{~a~}~a"
            (print-range-types ranges)
            (coerce *samples* 'list)
            bodies
            (print-reactor functions))))

(defun write-program (seed)
  "Seed n holds the 60 functions from 60n on, and the shapes take turns from seed to seed."
  (let* ((first-seed (* seed *batch-size*))
         (shape (aref *shapes* (mod seed (length *shapes*))))
         (functions (loop for offset below *batch-size*
                          collect (draw-function (+ first-seed offset) shape))))
    (make-program :text (print-program functions shape)
                  ;; Show::unsigned of show.ves writes a space behind each number.
                  :wanted (loop for function in functions
                                collect (format nil "~d " (work-out-fold function shape)))
                  :proof "Flow"
                  :most-faults 2
                  :arguments '(0)
                  :answers-on-output t
                  :shared-files '("build.ves" "show.ves"))))
