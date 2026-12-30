;;;; Random loops that hold their places inside a list with clamp, min and max.

;; The limits are drawn near the end of the loop, so that they act in no round, in the last or in
;; some.

(defpackage :held-limits
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :held-limits-places)
  (:import-from :loop-steps #:find-grown #:choose-proof #:print-logged-call #:print-whole-program)
  (:export #:*targets* #:write-program))

(in-package :held-limits)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxRISCV32" "LinuxArm64" "LinuxRISCV64" "LinuxX86_64"
    "LinuxCortexM0" "LinuxThumb"))

(defparameter *function-count* 4)

(defparameter *calls-of-each* 5)

(defstruct walker
  "A function with one loop. Turns is how often an outer loop runs it, or NIL without one."
  name
  item-type
  start
  end
  turns
  statements)

(defstruct statement
  "Lines of the loop, and what they do to the state of a round."
  lines
  work)

(defun draw-value (source place type)
  "What a round stores: something of the round, or an item of a list."
  (let ((factor (draw-inclusive source 1 99))
        (mask (draw-inclusive source 0 127)))
    (if (is-chosen source 0.5d0)
        (make-place :text (format nil "wrap((wrap(at, u32) *% ~d) ^ ~d, ~a)" factor mask type)
                    :work (lambda (state)
                            (cut-number (logxor (* (read-name state "at") factor) mask) type)))
        (let ((list-name (choose-one-of source "source" "source" "kept")))
          (make-place :text (format nil "~a[~a]" list-name (place-text place))
                      :work (lambda (state)
                              (aref (read-name state list-name)
                                    (work-out-place place state))))))))

(defun draw-store (source type)
  (let* ((target (draw-place source))
         (value (draw-value source (draw-place source) type)))
    (make-statement
     :lines (list (format nil "kept[~a] = ~a" (place-text target) (place-text value)))
     :work (lambda (state)
             (let ((item (work-out-place value state)))
               (setf (aref (read-name state "kept") (work-out-place target state)) item))))))

(defun add-to-total (state number)
  (setf (gethash "total" state)
        (find-grown (read-name state "total") 31 number)))

(defun draw-addition (source index)
  "The place itself, or the item that stands there, goes into the total."
  (let* ((name (format nil "place~d" index))
         (place (draw-place source))
         (list-name (choose-one-of source nil "source" "kept"))
         (added (if list-name
                    (format nil "wrap(~a[~a], u64)" list-name name)
                    (format nil "wrap(~a, u64)" name))))
    (make-statement
     :lines (list (format nil "~a = ~a" name (place-text place))
                  (format nil "sum = (sum *% 31) +% ~a" added))
     :work (lambda (state)
             (let ((number (work-out-place place state)))
               (add-to-total state (if list-name
                                       (aref (read-name state list-name) number)
                                       number)))))))

(defun draw-statement (source type index)
  (if (is-chosen source 0.6d0)
      (draw-store source type)
      (draw-addition source index)))

(defun draw-walker (source name)
  (let ((type (choose-one-of source "u8" "u8" "u16" "u32")))
    (make-walker :name name
                 :item-type type
                 :start (draw-start source)
                 :end (draw-end source)
                 :turns (when (is-chosen source 0.4d0)
                          (draw-inclusive source 1 4))
                 :statements (loop for index below (draw-inclusive source 1 3)
                                   collect (draw-statement source type index)))))

;;; The text

(defun needs-sum (walker)
  (some (lambda (statement) (> (length (statement-lines statement)) 1))
        (walker-statements walker)))

(defun print-loop (walker)
  (let* ((lines (loop for statement in (walker-statements walker)
                      append (statement-lines statement)))
         (span (format nil "for at in ~a..~a"
                       (place-text (walker-start walker)) (place-text (walker-end walker)))))
    (if (needs-sum walker)
        (append (list (format nil "total = ~a, reduce so_far: u64 = total {" span)
                      "    var sum: u64 = so_far")
                (mapcar (lambda (line) (indent-lines (list line) 1)) lines)
                (list "    sum" "}"))
        (append (list (format nil "~a {" span))
                (mapcar (lambda (line) (indent-lines (list line) 1)) lines)
                (list "}")))))

(defun print-turns (walker)
  "The loop, once or in each turn of an outer one."
  (let ((lines (print-loop walker))
        (turns (walker-turns walker)))
    (if turns
        (append (list (format nil "for turn in 0..~d {" (1- turns))
                      "    _ = turn")
                (mapcar (lambda (line) (indent-lines (list line) 1)) lines)
                (list "}"))
        (append (list "turn: usize = 0" "_ = turn") lines))))

(defun print-walker (walker)
  (let ((type (walker-item-type walker)))
    (format nil "~a(source: [~a; ~d], base: Place, limit: Place, count: Count, seed: u32) = u64 ~
                 {~%~a~%}~%~%"
            (walker-name walker)
            type
            *list-length*
            (indent-lines
             (append (list "_ = source[0]" "_ = base" "_ = limit" "_ = count"
                           (format nil "var kept: [~a; ~d] = map(0..~d, (at) -> wrap(at, ~a))"
                                   type *list-length* (1- *list-length*) type)
                           "var total: u64 = seed")
                     (print-turns walker)
                     (list "for item in kept, reduce all: u64 = total {"
                           "    (all *% 257) +% item"
                           "}"))
             1))))

;;; The model

(defun make-first-items (walker)
  (let ((items (make-array *list-length*)))
    (dotimes (index *list-length* items)
      (setf (aref items index) (cut-number index (walker-item-type walker))))))

(defun make-source-items (walker)
  (let ((items (make-array *list-length*)))
    (dotimes (index *list-length* items)
      (setf (aref items index)
            (cut-number (+ (* index 7919) 13) (walker-item-type walker))))))

(defun run-turn (walker state)
  (loop for at from (work-out-place (walker-start walker) state)
          to (work-out-place (walker-end walker) state)
        do (setf (gethash "at" state) at)
           (dolist (statement (walker-statements walker))
             (funcall (statement-work statement) state))))

(defun run-walker (walker arguments)
  (let ((state (make-hash-table :test #'equal)))
    (loop for name in '("base" "limit" "count" "total")
          for number in arguments
          do (setf (gethash name state) number))

    (setf (gethash "source" state) (make-source-items walker))
    (setf (gethash "kept" state) (make-first-items walker))

    (dotimes (turn (or (walker-turns walker) 1))
      (setf (gethash "turn" state) turn)
      (run-turn walker state))

    (reduce (lambda (all item) (find-grown all 257 item))
            (read-name state "kept")
            :initial-value (read-name state "total"))))

;;; The calls

(defun draw-near (source number)
  "A place close to the number, so that a limit acts in the last round or just behind it."
  (if (is-chosen source 0.7d0)
      (hold-in-list (+ number (draw-inclusive source -2 2)))
      (draw-inclusive source 0 (1- *list-length*))))

(defun draw-arguments (source)
  "The base, the limit, the count and the seed."
  (let* ((count (draw-inclusive source 0 *most-count*))
         (base (draw-near source (- (1- *list-length*) count))))
    (list base
          (draw-near source (+ base count))
          count
          (draw-inclusive source 0 100000))))

(defun print-arguments (walker arguments is-open)
  "With an open number the build does not know the arguments."
  (let ((more (if is-open " +% z" "")))
    (destructuring-bind (base limit count seed) arguments
      (format nil "source_~a, clamp(~d~a, Place), clamp(~d~a, Place), clamp(~d~a, Count), ~d~a"
              (walker-item-type walker) base more limit more count more seed more))))

(defun print-sources ()
  (loop for type in '("u8" "u16" "u32")
        collect (format nil "source_~a: [~a; ~d] = map(0..~d, (at) -> wrap(at * 7919 + 13 + z, ~a))"
                        type type *list-length* (1- *list-length*) type)
        collect (format nil "_ = source_~a[0]" type)))

(defun draw-calls (source walkers)
  (loop for walker in walkers
        append (loop repeat *calls-of-each*
                     collect (list walker (draw-arguments source) (is-chosen source 0.8d0)))))

(defun print-calls (calls)
  (append (list "z = Atomic::read(zero)")
          (print-sources)
          (loop for (walker arguments is-open) in calls
                for index from 0
                append (print-logged-call index
                                          (walker-name walker)
                                          (print-arguments walker arguments is-open)))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "held limits ~d" seed)))
         (proof (choose-proof source))
         (walkers (loop for index below *function-count*
                        collect (draw-walker source (format nil "walk~d" index))))
         (calls (draw-calls source walkers))
         (types (format nil "type Place: usize ? 0..~d~%~%type Count: usize ? 0..~d~%~%"
                        (1- *list-length*) *most-count*)))
    (make-program :text (print-whole-program (cons types (mapcar #'print-walker walkers))
                                             (print-calls calls))
                  :wanted (loop for (walker arguments) in calls
                                for index from 0
                                collect (format nil "~d ~d" index (run-walker walker arguments)))
                  :proof proof)))
