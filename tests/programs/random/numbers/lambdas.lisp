;;;; Random calls of map, reduce, count, find, keep, any, all, each and others, against a model.

(defpackage :lambdas
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :steps
        :lambdas-helpers :lambdas-statements)
  (:export #:*targets* #:write-program))

(in-package :lambdas)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxRISCV32" "LinuxRISCV64"))

(defparameter *function-count* 5)

(defparameter *arguments* '((0 . 5) (3 . 0) (1000 . 77)))

(defparameter *items* (list 0 1 2 3 7 8 100 255 65536 (find-most "u32")))

(defparameter *first-list* '(4 5 6 7))

(defstruct lambda-function
  name
  first-lists
  changed
  rounds
  statements)

(defun draw-items (source)
  (coerce (loop repeat 8
                collect (choose source *items*))
          'vector))

(defun draw-list-reads (draft)
  "A statement for each list that map made, so that it counts."
  (loop for name in (draft-lists draft)
        unless (member name (draft-first-lists draft) :test #'string=)
          collect (read-list draft name)))

(defun draw-function (source name)
  (let* ((left (draw-items source))
         (right (draw-items source))
         (rounds (if (is-chosen source 0.4d0) (choose-one-of source 2 3 4) 0))
         (draft (make-draft :source source
                            :first-lists (list "left" "right")
                            :lists (list "left" "right")))
         (names (append (list "n" "q" "sum") (when (plusp rounds) (list "turn"))))
         (statements (loop repeat (choose-one-of source 2 3 4 5)
                           collect (draw-statement draft names))))
    (make-lambda-function :name name
                          :first-lists (list (cons "left" left) (cons "right" right))
                          :rounds rounds
                          :statements (append statements (draw-list-reads draft))
                          :changed (draft-changed draft))))

(defun print-first-list (name items changed)
  (format nil "~a~a: [u32; 8] = [~{~d~^, ~}]"
          (if (member name changed :test #'string=) "var " "")
          name
          (coerce items 'list)))

(defun print-loop (rounds body)
  (list (format nil "for at in 0..~d {" (1- rounds))
        (indent-lines (append (list "turn: u32 = at") body (list "_ = turn")) 1)
        "}"))

(defun print-head (function)
  (append (list "var sum: u32 = n"
                (format nil "var state: State = State { n = n, m = q, list = [~{~d~^, ~}] }"
                        *first-list*))
          (loop for (name . items) in (lambda-function-first-lists function)
                collect (print-first-list name items (lambda-function-changed function)))))

(defun print-tail (function)
  (append (loop for (name) in (lambda-function-first-lists function)
                collect (format nil "sum = reduce(~a, sum, (total, item) -> ~a)"
                                name
                                "(total *% 31) +% item"))
          (list "state.n = state.n ^ (state.m *% 5)"
                "sum = (sum *% 31) +% state.n"
                "sum = reduce(state.list, sum, (total, item) -> (total *% 7) +% item)"
                "_ = q"
                "sum")))

(defun print-function (function)
  (let* ((body (list-lines (lambda-function-statements function)))
         (rounds (lambda-function-rounds function))
         (lines (append (print-head function)
                        (if (plusp rounds) (print-loop rounds body) body)
                        (print-tail function))))
    (format nil "~a(n: u32, q: u32) = u32 {~%~a~%}~%~%"
            (lambda-function-name function)
            (indent-lines lines 1))))

(defun make-record (number other)
  (let ((record (make-hash-table :test #'equal)))
    (setf (gethash "n" record) number)
    (setf (gethash "m" record) other)
    (setf (gethash "list" record) (coerce *first-list* 'vector))

    record))

(defun make-given (function number other record)
  "The names of a function at its start."
  (let ((given (make-hash-table :test #'equal)))
    (setf (gethash "n" given) number)
    (setf (gethash "q" given) other)
    (setf (gethash "sum" given) number)
    (setf (gethash "state" given) record)

    (loop for (name . items) in (lambda-function-first-lists function)
          do (setf (gethash name given) (copy-seq items)))

    given))

(defun add-up-record (total record)
  (let ((result (+ (* total 31)
                   (logxor (gethash "n" record)
                           (cut-number (* (gethash "m" record) 5) "u32")))))
    (loop for item across (gethash "list" record)
          do (setf result (+ (* result 7) item)))

    (cut-number result "u32")))

(defun work-out-function (function number other)
  (let* ((record (make-record number other))
         (given (make-given function number other record)))
    (dotimes (turn (max 1 (lambda-function-rounds function)))
      (setf (gethash "turn" given) turn)
      (run-statements (lambda-function-statements function) given))

    (loop for (name) in (lambda-function-first-lists function)
          do (loop for item across (gethash name given)
                   do (fold-into-sum given 31 item)))

    (add-up-record (gethash "sum" given) record)))

(defun is-word-letter (letter)
  (or (alphanumericp letter)
      (char= letter #\_)))

(defun stands-alone (text start end)
  (and (or (= start 0) (not (is-word-letter (char text (1- start)))))
       (or (= end (length text)) (not (is-word-letter (char text end))))))

(defun contains-word (text word)
  (loop for start = (search word text) then (search word text :start2 (1+ start))
        while start
        thereis (stands-alone text start (+ start (length word)))))

(defun add-helpers (text)
  "The text with each helper that it names set before it."
  (loop for (name . helper) in *helpers*
        when (contains-word text name)
          do (setf text (concatenate 'string helper text)))

  text)

(defun print-calls (function)
  (let ((name (lambda-function-name function)))
    (loop for (number . other) in *arguments*
          for made = (format nil "~a_~d" name number)
          append (list (format nil "~a = ~a(z +% ~d, z +% ~d)" made name number other)
                       (format nil "Log::info(\"~a {~a}\")" made made)))))

(defun print-start (functions)
  (print-reactor (cons "z = Atomic::read(zero)"
                       (loop for function in functions
                             append (print-calls function)))))

(defun list-wanted-lines (functions)
  (loop for function in functions
        append (loop for (number . other) in *arguments*
                     collect (format nil "~a_~d ~d"
                                     (lambda-function-name function)
                                     number
                                     (work-out-function function number other)))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "lambdas ~d" seed)))
         (proof (choose-one-of source "Flow" "Errors"))
         (functions (loop for index below *function-count*
                          collect (draw-function source (format nil "function~d" index))))
         (bodies (format nil "~{~a~}" (mapcar #'print-function functions))))
    (make-program :text (format nil "zero: atomic u32 = 0~%~%~a~a~a"
                                *state-type*
                                (add-helpers bodies)
                                (print-start functions))
                  :wanted (list-wanted-lines functions)
                  :proof proof)))
