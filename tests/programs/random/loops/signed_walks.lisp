;;;; Random loops whose counter starts at or below zero, rises or falls by more than one, and picks
;;;; items at places that rise or fall with it.

;; Only loops from -1 or above count up to zero, so most start there.

(defpackage :signed-walks
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines)
  (:import-from :loop-steps #:find-grown #:print-logged-call #:print-whole-program)
  (:export #:*targets* #:write-program))

(in-package :signed-walks)

(defparameter *targets*
  #("LinuxX86_64" "LinuxArm64" "LinuxX86_64" "LinuxArm64" "LinuxThumb" "LinuxRISCV32"
    "LinuxRISCV64"))

(defparameter *function-count* 3)

(defparameter *calls-of-each* 4)

(defparameter *list-length* 540
  "Room for 99 values of a counter times 5, and a slack of 40.")

(defstruct walker
  "A function with one loop. The counter goes from its start to the end, by the step."
  name
  item-type
  counter-type
  is-widened
  form
  lowest
  highest
  end
  step
  actions)

(defstruct place
  "The item at the counter times the factor, plus what is added."
  factor
  added)

(defstruct action
  "Adds the item at one place to the total, and may store the total at another place first."
  read-place
  stored-place)

(defun draw-place (source factor lowest highest)
  "A place that stays inside of the list for each counter from the lowest to the highest."
  (let ((least (min (* lowest factor) (* highest factor))))
    (make-place :factor factor
                :added (- (draw-inclusive source 0 40) least))))

(defun draw-action (source factor lowest highest)
  (make-action :read-place (draw-place source factor lowest highest)
               :stored-place (when (is-chosen source 0.25d0)
                               (draw-place source factor lowest highest))))

(defun draw-factor (source)
  (let ((factor (draw-inclusive source 1 5)))
    (if (is-chosen source 0.8d0) factor (- factor))))

(defun draw-actions (source lowest highest)
  "Mostly one direction for all places, since most loops with two are left as they are."
  (let ((factor (draw-factor source))
        (is-mixed (is-chosen source 0.1d0)))
    (loop repeat (choose-one-of source 1 1 2 3)
          for own-factor = (if is-mixed (draw-factor source) factor)
          collect (draw-action source own-factor lowest highest))))

(defun draw-walker (source name)
  (let* ((lowest (choose-one-of source -1 -1 -1 0 (- (draw-inclusive source 1 40))))
         (highest (draw-inclusive source 0 40))
         (form (choose-one-of source :range :range :fixed-range :fixed-range
                              :fixed-range :up-to-given
                              :rising :falling :rising-to :falling-to))
         (step (if (member form '(:rising :falling)) (draw-inclusive source 1 9) 1))
         (counter-type (choose-one-of source "i8" "i16" "i32" "i32" "i64")))
    (make-walker :name name
                 :item-type (choose-one-of source "u8" "i8" "u16" "i16" "u32" "i32" "u64" "i64")
                 :counter-type counter-type
                 :is-widened (or (member counter-type '("i8" "i16") :test #'string=)
                                 (is-chosen source 0.3d0))
                 :form form
                 :lowest lowest
                 :highest highest
                 :end (draw-inclusive source lowest highest)
                 :step step
                 :actions (draw-actions source (- lowest step) (+ highest step)))))

;;; The text

(defun print-place (place counter)
  (let ((factor (place-factor place))
        (added (place-added place)))
    (if (minusp factor)
        (format nil "wrap(~d - ~a * ~d, usize)" added counter (- factor))
        (format nil "wrap(~a * ~d ~:[+~;-~] ~d, usize)"
                counter factor (minusp added) (abs added)))))

(defun print-action (action type counter)
  (let ((stored (action-stored-place action)))
    (append (when stored
              (list (format nil "kept[~a] = wrap(total, ~a)" (print-place stored counter) type)))
            (list (format nil "total = (total *% 31) +% wrap(kept[~a], u64)"
                          (print-place (action-read-place action) counter))))))

(defun print-actions (walker)
  (let ((counter (if (walker-is-widened walker) "wide" "at")))
    (append (when (walker-is-widened walker)
              (list "wide: i32 = wrap(at, i32)"))
            (loop for action in (walker-actions walker)
                  append (print-action action (walker-item-type walker) counter)))))

(defun print-stepping-loop (walker comparison sign)
  (append (list "var at: At = first"
                "for _ in 0..90 {"
                (format nil "    _ = at ~a ~d or ret total" comparison (walker-end walker)))
          (list (indent-lines (print-actions walker) 1)
                (format nil "    at = at ~a ~d" sign (walker-step walker))
                "}")))

(defun print-range-loop (start end walker)
  (list (format nil "for at in ~a..~a {" start end)
        (indent-lines (print-actions walker) 1)
        "}"))

(defun print-loop (walker)
  (ecase (walker-form walker)
    (:range (print-range-loop "first" (walker-end walker) walker))
    (:fixed-range (print-range-loop (walker-lowest walker) (walker-end walker) walker))
    (:up-to-given (print-range-loop (walker-lowest walker) "first" walker))
    (:rising (print-stepping-loop walker "<=" "+"))
    (:falling (print-stepping-loop walker ">=" "-"))
    (:rising-to (print-stepping-loop walker "!=" "+"))
    (:falling-to (print-stepping-loop walker "!=" "-"))))

(defun counter-type-name (walker)
  (format nil "At~a" (subseq (walker-name walker) 4)))

(defun replace-type-name (walker lines)
  (loop for line in lines
        collect (if (string= line "var at: At = first")
                    (format nil "var at: ~a = first" (counter-type-name walker))
                    line)))

(defun find-least-counter (walker)
  "The end itself when the loop falls to it, since only that proves the step before it."
  (case (walker-form walker)
    (:falling-to (walker-end walker))
    (:falling (- (walker-lowest walker) (walker-step walker)))
    (t (walker-lowest walker))))

(defun find-most-counter (walker)
  (case (walker-form walker)
    (:rising-to (walker-end walker))
    (:rising (+ (walker-highest walker) (walker-step walker)))
    (t (walker-highest walker))))

(defun print-walker (walker)
  (let ((type (walker-item-type walker)))
    (format nil "type ~a: ~a ? ~d..~d~%~%~a(first: ~a, seed: u64) = u64 {~%~a~%}~%~%"
            (counter-type-name walker)
            (walker-counter-type walker)
            (find-least-counter walker)
            (find-most-counter walker)
            (walker-name walker)
            (counter-type-name walker)
            (indent-lines
             (append (list (format nil "var kept: [~a; ~d] = map(0..~d, (at) -> wrap(at *% 7, ~a))"
                                   type *list-length* (1- *list-length*) type)
                           "var total: u64 = seed")
                     (replace-type-name walker (print-loop walker))
                     (list "total"))
             1))))

;;; The model

(defun find-index (place at)
  (+ (* at (place-factor place)) (place-added place)))

(defun run-action (action type kept at total)
  "The total behind the action."
  (let ((stored (action-stored-place action)))
    (when stored
      (setf (aref kept (find-index stored at)) (cut-number total type)))

    (find-grown total 31 (aref kept (find-index (action-read-place action) at)))))

(defun list-counters (walker first)
  (let ((end (walker-end walker))
        (step (walker-step walker)))
    (ecase (walker-form walker)
      (:fixed-range (loop for at from (walker-lowest walker) to end collect at))
      (:up-to-given (loop for at from (walker-lowest walker) to first collect at))
      ((:range :rising) (loop for at from first to end by step collect at))
      (:falling (loop for at from first downto end by step collect at))
      (:rising-to (loop for at from first below end by step collect at))
      (:falling-to (loop for at from first above end by step collect at)))))

(defun make-items (type)
  (let ((items (make-array *list-length*)))
    (dotimes (index *list-length* items)
      (setf (aref items index) (cut-number (* index 7) type)))))

(defun run-walker (walker first seed)
  (let* ((type (walker-item-type walker))
         (kept (make-items type))
         (total seed))
    (dolist (at (list-counters walker first) total)
      (dolist (action (walker-actions walker))
        (setf total (run-action action type kept at total))))))

;;; The calls

(defun draw-start (source walker)
  "A loop that ends at one value only starts on the side from which it meets that value."
  (let ((end (walker-end walker))
        (lowest (walker-lowest walker))
        (highest (walker-highest walker)))
    (case (walker-form walker)
      (:rising-to (draw-inclusive source lowest end))
      (:falling-to (draw-inclusive source end highest))
      (t (draw-inclusive source lowest highest)))))

(defun draw-calls (source walkers)
  (loop for walker in walkers
        append (loop repeat *calls-of-each*
                     collect (list walker
                                   (draw-start source walker)
                                   (draw-inclusive source 0 100000)))))

(defun print-start (walker first)
  "The start as a number that only the run knows."
  (format nil "clamp(wrap(z, i32) ~:[+|~;-|~] ~d, ~a)"
          (minusp first)
          (abs first)
          (counter-type-name walker)))

(defun print-calls (calls)
  (cons "z = Atomic::read(zero)"
        (loop for (walker first seed) in calls
              for index from 0
              append (print-logged-call index
                                        (walker-name walker)
                                        (format nil "~a, ~d" (print-start walker first) seed)))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "signed walks ~d" seed)))
         (walkers (loop for index below *function-count*
                        collect (draw-walker source (format nil "walk~d" index))))
         (calls (draw-calls source walkers)))
    (make-program :text (print-whole-program (mapcar #'print-walker walkers) (print-calls calls))
                  :wanted (loop for (walker first seed) in calls
                                for index from 0
                                collect (format nil "~d ~d" index (run-walker walker first seed)))
                  :proof "Flow")))
