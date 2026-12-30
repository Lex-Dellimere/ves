;;;; Random loops of a few rounds that look up items of tables with what they have read.

;; Most have 9 to 16 rounds, where the build writes each round out when the number of the round
;; settles most of its work.

(defpackage :look-ups
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :look-up-places)
  (:import-from :loop-steps #:statement #:make-statement #:list-lines #:run-statements
                #:find-grown #:choose-proof #:print-logged-call #:print-whole-program)
  (:export #:*targets* #:write-program))

(in-package :look-ups)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxRISCV32" "LinuxArm64" "LinuxRISCV64" "LinuxCortexM0"))

(defparameter *function-count* 4)

(defparameter *calls-of-each* 3)

(defstruct finder
  "A function with one loop. Turns is how often an outer loop runs it."
  name
  item-type
  start
  end
  turns
  statements)

;;; The steps of a round

(defun draw-store (source tables type)
  (let ((place (draw-place source))
        (value (draw-look-up source tables)))
    (make-statement
     :lines (list (format nil "kept[~a] = wrap(~a, ~a)"
                          (expression-text place) (expression-text value) type))
     :work (lambda (state)
             (let ((item (cut-number (work-out value state) type)))
               (setf (aref (read-name state "kept") (work-out place state)) item))))))

(defun add-to-sum (state number)
  (setf (gethash "sum" state)
        (find-grown (read-name state "sum") 31 number)))

(defun draw-addition (source tables)
  (let ((value (draw-look-up source tables)))
    (make-statement
     :lines (list (format nil "sum = (sum *% 31) +% wrap(~a, u64)" (expression-text value)))
     :work (lambda (state)
             (add-to-sum state (work-out value state))))))

(defun draw-chosen-addition (source tables)
  "One of two items, by the number of the round."
  (let ((one (draw-look-up source tables))
        (two (draw-look-up source tables))
        (every-count (draw-inclusive source 2 5)))
    (make-statement
     :lines (list "sum = when at {"
                  (format nil "    0..~d -> sum +% wrap(~a, u64)"
                          every-count (expression-text one))
                  (format nil "    _ -> (sum *% 5) +% wrap(~a, u64)" (expression-text two))
                  "}")
     :work (lambda (state)
             (setf (gethash "sum" state)
                   (if (<= (read-name state "at") every-count)
                       (find-grown (read-name state "sum") 1 (work-out one state))
                       (find-grown (read-name state "sum") 5 (work-out two state))))))))

(defun draw-statement (source tables type)
  (ecase (draw-below source 5)
    ((0 1) (draw-store source tables type))
    ((2 3) (draw-addition source tables))
    (4 (draw-chosen-addition source tables))))

(defun draw-round-count (source)
  (if (is-chosen source 0.75d0)
      (draw-inclusive source 9 16)
      (draw-inclusive source 1 18)))

(defun draw-finder (source tables name)
  (let* ((type (choose-one-of source "u8" "u8" "u16" "u32"))
         (rounds (draw-round-count source))
         (start (draw-inclusive source 0 (min 3 (- *last-round* rounds)))))
    (make-finder :name name
                 :item-type type
                 :start start
                 :end (+ start rounds -1)
                 :turns (choose-one-of source 1 1 2 3)
                 :statements (loop repeat (choose-one-of source 1 1 2)
                                   collect (draw-statement source tables type)))))

;;; The text

(defun print-loop (finder)
  (append (list (format nil "total = for at in ~d..~d, reduce so_far: u64 = total {"
                        (finder-start finder) (finder-end finder))
                "    _ = at"
                "    var sum: u64 = so_far")
          (mapcar (lambda (line) (indent-lines (list line) 1))
                  (list-lines (finder-statements finder)))
          (list "    sum" "}")))

(defun print-finder (finder)
  (let ((type (finder-item-type finder)))
    (format nil "~a(source: [~a; ~d], seed: u32) = u64 {~%~a~%}~%~%"
            (finder-name finder)
            type
            *list-length*
            (indent-lines
             (append (list "_ = source[0]"
                           (format nil "var kept: [~a; ~d] = map(0..~d, (at) -> wrap(at, ~a))"
                                   type *list-length* (1- *list-length*) type)
                           "var total: u64 = seed"
                           (format nil "for turn in 0..~d {" (1- (finder-turns finder)))
                           "    _ = turn")
                     (mapcar (lambda (line) (indent-lines (list line) 1)) (print-loop finder))
                     (list "}"
                           "for item in kept, reduce all: u64 = total {"
                           "    (all *% 257) +% item"
                           "}"))
             1))))

;;; The model

(defun make-items (type find-item)
  (let ((items (make-array *list-length*)))
    (dotimes (index *list-length* items)
      (setf (aref items index) (cut-number (funcall find-item index) type)))))

(defun make-source-items (type seed)
  (make-items type (lambda (index) (+ (* index 7919) seed))))

(defun run-loop (finder state)
  (setf (gethash "sum" state) (read-name state "total"))

  (loop for at from (finder-start finder) to (finder-end finder)
        do (setf (gethash "at" state) at)
           (run-statements (finder-statements finder) state))

  (setf (gethash "total" state) (read-name state "sum")))

(defun run-finder (finder seed)
  (let ((state (make-hash-table :test #'equal))
        (type (finder-item-type finder)))
    (setf (gethash "total" state) seed)
    (setf (gethash "source" state) (make-source-items type seed))
    (setf (gethash "kept" state) (make-items type #'identity))

    (dotimes (turn (finder-turns finder))
      (setf (gethash "turn" state) turn)
      (run-loop finder state))

    (reduce (lambda (all item) (find-grown all 257 item))
            (read-name state "kept")
            :initial-value (read-name state "total"))))

;;; The calls

(defun draw-calls (source finders)
  (loop for finder in finders
        append (loop repeat *calls-of-each*
                     collect (list finder (draw-inclusive source 0 100000)))))

(defun print-call (finder seed index)
  (let ((type (finder-item-type finder))
        (last (1- *list-length*)))
    (cons (format nil "source~d: [~a; ~d] = map(0..~d, (at) -> wrap(at * 7919 + ~d + z, ~a))"
                  index type *list-length* last seed type)
          (print-logged-call index
                             (finder-name finder)
                             (format nil "source~d, ~d +% z" index seed)))))

(defun print-calls (calls tables)
  (append (list "z = Atomic::read(zero)")
          (loop for table in tables
                collect (format nil "_ = ~a[z % ~d]"
                                (table-name table) (length (table-items table))))
          (loop for (finder seed) in calls
                for index from 0
                append (print-call finder seed index))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "look ups ~d" seed)))
         (proof (choose-proof source))
         (tables (loop for index below 2
                       collect (draw-table source (format nil "table~d" index))))
         (finders (loop for index below *function-count*
                        collect (draw-finder source tables (format nil "find~d" index))))
         (calls (draw-calls source finders)))
    (make-program :text (print-whole-program (append (mapcar #'print-table tables)
                                                     (mapcar #'print-finder finders))
                                             (print-calls calls tables))
                  :wanted (loop for (finder number) in calls
                                for index from 0
                                collect (format nil "~d ~d" index (run-finder finder number)))
                  :proof proof)))
