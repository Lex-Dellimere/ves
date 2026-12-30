;;;; Random loops over one list at two places whose distance nobody knows, with fewer rounds than a
;;;; block of lanes holds, or a few more.

;; The type of the base allows many rounds. Only the loop itself, a when or an early end says that
;; few are left.

(defpackage :few-rounds
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines)
  (:import-from :loop-steps #:find-grown #:make-statement #:statement-lines #:run-statements
                #:print-logged-call #:print-whole-program)
  (:export #:*targets* #:write-program))

(in-package :few-rounds)

(defparameter *targets*
  #("LinuxX86_64" "LinuxArm64" "LinuxX86_64" "LinuxArm64" "LinuxThumb" "LinuxRISCV32"
    "LinuxRISCV64"))

(defparameter *function-count* 3)

(defparameter *calls-of-each* 5)

(defparameter *most-base* 99)

(defparameter *list-length* 320
  "Room for the base, the round and a fixed distance, each up to 99.")

(defparameter *types* (format nil "type Base: usize ? 0..~d~%~%" *most-base*))

(defstruct walker
  "A function with one loop. The rounds run from the base to the last one, or from 0 to the base."
  name
  item-type
  last
  form
  statements)

(defstruct place
  "The text of an index, and a function of the base and the round that works it out."
  text
  work)

(defun draw-place (source)
  (let ((more (draw-inclusive source 0 40)))
    (if (is-chosen source 0.5d0)
        (make-place :text (format nil "at + ~d" more)
                    :work (lambda (base at) (declare (ignore base)) (+ at more)))
        (make-place :text (format nil "(base + at) + ~d" more)
                    :work (lambda (base at) (+ base at more))))))

(defun find-place (place state)
  (funcall (place-work place) (read-name state "base") (read-name state "at")))

(defun draw-round-value (source type)
  "A number of the round, and the function that gives it."
  (let ((factor (draw-inclusive source 1 99))
        (mask (draw-inclusive source 0 127)))
    (values (format nil "wrap((wrap(at, u32) *% ~d) ^ ~d, ~a)" factor mask type)
            (lambda (state)
              (cut-number (logxor (* (read-name state "at") factor) mask) type)))))

(defun draw-moved-value (source type)
  "An item from another place of the same list, with something added."
  (let ((place (draw-place source))
        (more (draw-inclusive source 0 99)))
    (values (format nil "kept[~a] +% ~d" (place-text place) more)
            (lambda (state)
              (cut-number (+ (aref (read-name state "kept") (find-place place state)) more)
                          type)))))

(defun draw-store (source type)
  (let ((target (draw-place source)))
    (multiple-value-bind (text work) (if (is-chosen source 0.65d0)
                                         (draw-round-value source type)
                                         (draw-moved-value source type))
      (make-statement
       :lines (list (format nil "kept[~a] = ~a" (place-text target) text))
       :work (lambda (state)
               (let ((item (funcall work state)))
                 (setf (aref (read-name state "kept") (find-place target state)) item)))))))

(defun draw-walker (source name)
  (let ((type (choose-one-of source "u8" "i8" "u16" "i16" "u32" "i32" "u64" "i64")))
    (make-walker :name name
                 :item-type type
                 :last (choose-one-of source
                                      (draw-inclusive source 0 8)
                                      (draw-inclusive source 0 40)
                                      (draw-inclusive source 0 (1- *most-base*)))
                 :form (choose-one-of source :from-base :from-base :in-when :early-end)
                 :statements (loop repeat (draw-inclusive source 1 3)
                                   collect (draw-store source type)))))

(defun print-loop (walker)
  "Only here the build learns how many rounds there are."
  (let ((last (walker-last walker))
        (body (indent-lines (loop for statement in (walker-statements walker)
                                  append (statement-lines statement))
                            1)))
    (ecase (walker-form walker)
      (:from-base (list (format nil "for at in base..~d {" last) body "}"))
      (:in-when (list (format nil "when base <= ~d {" last)
                      "    true -> for at in 0..base {"
                      (indent-lines (list body) 1)
                      "    }"
                      "    false -> none"
                      "}"))
      (:early-end (list (format nil "_ = base <= ~d or ret 0" last)
                        "for at in 0..base {" body "}")))))

(defun print-walker (walker)
  (let ((type (walker-item-type walker)))
    (format nil "~a(base: Base, seed: u64) = u64 {~%~a~%}~%~%"
            (walker-name walker)
            (indent-lines
             (append (list (format nil "var kept: [~a; ~d] = map(0..~d, (at) -> wrap(at, ~a))"
                                   type *list-length* (1- *list-length*) type))
                     (print-loop walker)
                     (list "for item in kept, reduce all: u64 = seed {"
                           "    (all *% 257) +% wrap(item, u64)"
                           "}"))
             1))))

;;; The model

(defun make-items (type)
  (let ((items (make-array *list-length*)))
    (dotimes (index *list-length* items)
      (setf (aref items index) (cut-number index type)))))

(defun list-rounds (walker base)
  "The first and the last round, or NIL when the function ends early."
  (let ((last (walker-last walker)))
    (ecase (walker-form walker)
      (:from-base (cons base last))
      (:in-when (if (<= base last) (cons 0 base) (cons 1 0)))
      (:early-end (when (<= base last) (cons 0 base))))))

(defun run-walker (walker base seed)
  (let ((state (make-hash-table :test #'equal))
        (rounds (list-rounds walker base)))
    (setf (gethash "kept" state) (make-items (walker-item-type walker)))
    (setf (gethash "base" state) base)

    (if rounds
        (loop for at from (car rounds) to (cdr rounds)
              do (setf (gethash "at" state) at)
                 (run-statements (walker-statements walker) state)
              finally (return (reduce (lambda (all item) (find-grown all 257 item))
                                      (read-name state "kept")
                                      :initial-value seed)))
        0)))

;;; The calls

(defun draw-base (source walker)
  "Mostly one that leaves a few rounds."
  (let ((last (walker-last walker)))
    (min *most-base*
         (if (is-chosen source 0.85d0)
             (draw-inclusive source 0 last)
             (draw-inclusive source last *most-base*)))))

(defun draw-calls (source walkers)
  (loop for walker in walkers
        append (loop repeat *calls-of-each*
                     collect (list walker
                                   (draw-base source walker)
                                   (draw-inclusive source 0 100000)))))

(defun print-calls (calls)
  (cons "z = Atomic::read(zero)"
        (loop for (walker base seed) in calls
              for index from 0
              append (print-logged-call index
                                        (walker-name walker)
                                        (format nil "clamp(z + ~d, Base), ~d" base seed)))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "few rounds ~d" seed)))
         (walkers (loop for index below *function-count*
                        collect (draw-walker source (format nil "walk~d" index))))
         (calls (draw-calls source walkers)))
    (make-program :text (print-whole-program (cons *types* (mapcar #'print-walker walkers))
                                             (print-calls calls))
                  :wanted (loop for (walker base seed) in calls
                                for index from 0
                                collect (format nil "~d ~d" index (run-walker walker base seed)))
                  :proof "Errors")))
