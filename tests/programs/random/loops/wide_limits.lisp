;;;; Random loops with limits around numbers of all widths, up to the ends of their types, beside
;;;; floats, stores, joined bits and items that may lie behind a list.

(defpackage :wide-limits
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :wide-limits-values
        :wide-limits-rounds)
  (:import-from :loop-steps #:choose-proof #:list-lines #:run-statements #:print-whole-program)
  (:export #:*targets* #:write-program))

(in-package :wide-limits)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxRISCV32" "LinuxArm64" "LinuxRISCV64" "LinuxX86_64"
    "LinuxCortexM0" "LinuxThumb"))

(defparameter *function-count* 3)

(defparameter *types* "type Place: usize ? 0..39

type Count: usize ? 0..60

type Start: usize ? 0..9

type Shift: u32 ? 0..31

")

(defstruct span
  "The ends of a loop: the text of each, and a function of the state that gives both."
  first-text
  last-text
  work)

(defstruct walker
  "A function with one loop. Turns is how often an outer loop runs it, or NIL without one."
  index
  setting
  span
  turns
  statements)

(defun walker-name (walker)
  (format nil "walk~d" (walker-index walker)))

(defun draw-setting (source is-open)
  "An open place is a number of 32 bits at most, since a cut of 64 bits hangs on the processor."
  (let* ((type (if is-open
                   (choose-one-of source "u8" "i8" "u16" "i16" "u32" "i32")
                   (choose source *type-names*)))
         (ends (sort (list (draw-end-of-held source type) (draw-end-of-held source type)) #'<))
         (counter (draw-counter source type)))
    (make-setting :type type
                  :sum-type (choose-one-of source "u64" "u32")
                  :held-least (first ends)
                  :held-most (1+ (second ends))
                  :counter counter
                  :origin (if (and (string/= counter "usize") (is-chosen source 0.3d0))
                              (- (find-most counter) *most-rounds*)
                              0)
                  :is-secret (is-chosen source 0.25d0))))

(defun draw-counter (source type)
  "A number without a sign takes no counter that may be below 0."
  (if (is-signed type)
      (choose-one-of source "usize" "u64" "u8" "i64" "i32" "i16")
      (choose-one-of source "usize" "usize" "u64" "u32" "u16")))

(defun draw-end-of-held (source type)
  (choose-one-of source
                 (find-least type)
                 (draw-inclusive source 0 100)
                 (draw-range source (find-least type) (find-most type))
                 (1- (find-most type))))

(defun draw-span (source setting)
  (let ((counter (setting-counter setting))
        (origin (setting-origin setting)))
    (cond ((plusp origin) (draw-top-span source counter origin))
          ((and (is-signed counter) (is-chosen source 0.6d0)) (draw-span-below-zero source counter))
          (t (draw-plain-span source counter)))))

(defun draw-top-span (source counter origin)
  "With the largest count it ends at the largest number of its type."
  (let ((first (draw-inclusive source 0 *most-rounds*))
        (is-open (is-chosen source 0.5d0))
        (reaches-top (is-chosen source 0.5d0)))
    (make-span :first-text (if is-open
                               (format nil "~d + (start as ~a)" origin counter)
                               (format nil "~d" (+ origin first)))
               :last-text (if reaches-top
                              (format nil "~d" (+ origin *most-rounds*))
                              (format nil "~d + (count as ~a)" origin counter))
               :work (lambda (state)
                       (values (+ origin (if is-open (read-name state "start") first))
                               (+ origin (if reaches-top
                                             *most-rounds*
                                             (read-name state "count"))))))))

(defun draw-span-below-zero (source counter)
  (let ((first (- (draw-inclusive source 1 *least-rounds*)))
        (less (draw-inclusive source 0 5)))
    (make-span :first-text (format nil "~d" first)
               :last-text (format nil "(count as ~a) - ~d" counter less)
               :work (lambda (state) (values first (- (read-name state "count") less))))))

(defun draw-plain-span (source counter)
  (let ((first (draw-inclusive source 0 4))
        (last (max 9 (draw-inclusive source 0 *most-rounds*)))
        (less (draw-inclusive source 1 3)))
    (flet ((count-of (state) (read-name state "count"))
           (start-of (state) (read-name state "start"))
           (as-counter (text) (format nil "~a as ~a" text counter)))
      (ecase (draw-below source 5)
        ((0 1) (make-span :first-text (format nil "~d" first)
                          :last-text (as-counter "count")
                          :work (lambda (state) (values first (count-of state)))))
        (2 (make-span :first-text (as-counter "start")
                      :last-text (as-counter "count")
                      :work (lambda (state) (values (start-of state) (count-of state)))))
        (3 (make-span :first-text "0"
                      :last-text (as-counter (format nil "(count -| ~d)" less))
                      :work (lambda (state) (values 0 (max 0 (- (count-of state) less))))))
        (4 (make-span :first-text (as-counter "start")
                      :last-text (format nil "~d" last)
                      :work (lambda (state) (values (start-of state) last))))))))

(defun draw-walker (source index is-open)
  (let ((setting (draw-setting source is-open)))
    (make-walker :index index
                 :setting setting
                 :span (draw-span source setting)
                 :turns (when (is-chosen source 0.4d0)
                          (draw-inclusive source 1 4))
                 :statements (append
                              (when is-open
                                (list (draw-open-statement setting 0)))
                              (loop for number from 1 to (draw-inclusive source 1 3)
                                    collect (draw-statement source setting number))))))

;;; The text

(defun print-loop (walker)
  (list (format nil "first_at: ~a = ~a"
                (setting-counter (walker-setting walker))
                (span-first-text (walker-span walker)))
        (format nil "last_at: ~a = ~a"
                (setting-counter (walker-setting walker))
                (span-last-text (walker-span walker)))
        "for at in first_at..last_at {"
        (indent-lines (list-lines (walker-statements walker)) 1)
        "}"))

(defun print-turns (walker)
  (let ((turns (walker-turns walker)))
    (if turns
        (list (format nil "for turn in 0..~d {" (1- turns))
              "    _ = turn"
              (indent-lines (print-loop walker) 1)
              "}")
        (append (list "turn: usize = 0" "_ = turn") (print-loop walker)))))

(defun print-own-types (walker)
  (let* ((setting (walker-setting walker))
         (type (setting-type setting)))
    (format nil "type Base~d: ~a ? ~d..~d~%~%type Held~d: ~a ? ~d..~d~%~%"
            (walker-index walker) type (least-base type) (most-base type)
            (walker-index walker) type (setting-held-least setting) (setting-held-most setting))))

(defun print-head (walker)
  (let* ((setting (walker-setting walker))
         (type (setting-type setting)))
    (format nil "~a(
~:{    ~a: ~a,
~}    base: Base~d,
    limit: ~a,
    floor: ~a,
    count: Count,
    start: Start,
    by: Shift,
    mask: u32,
    seed: ~a,
) = ~a {"
            (walker-name walker)
            (loop for (name . item-type) in *lists*
                  collect (list name (mark-secret setting (format nil "[~a; 40]" item-type))))
            (walker-index walker) type type
            (mark-secret setting (setting-sum-type setting))
            (mark-secret setting "u64"))))

(defun print-ending (setting)
  (let ((type (mark-secret setting "u64")))
    (format nil "ended: ~a = for item in kept, reduce all: ~a = wrap(sum, u64) +% bits(level, u32) {
    (all *% 257) +% item
}

ended +% wrap(seen, u64)"
            type type)))

(defun print-walker (walker)
  (let ((setting (walker-setting walker)))
    (ves-base/texts:replace-text
     (format nil "~a~a~%~a~%}~%~%"
             (print-own-types walker)
             (print-head walker)
             (indent-lines
              (append (loop for (name) in *lists*
                            collect (format nil "_ = ~a[0]" name))
                      (loop for name in '("base" "limit" "floor" "count" "start" "by" "mask")
                            collect (format nil "_ = ~a" name))
                      (list (format nil "var kept: ~a = map(0..39, (at) -> wrap(at, u32))"
                                    (mark-secret setting "[u32; 40]"))
                            (format nil "var sum: ~a = seed"
                                    (mark-secret setting (setting-sum-type setting)))
                            (format nil "var seen: ~a = limit" (setting-type setting))
                            "var level: f32 = 0.0")
                      (print-turns walker)
                      (list (print-ending setting)))
              1))
     "HELD"
     (format nil "Held~d" (walker-index walker)))))

;;; The model

(defun make-list-items (name)
  (destructuring-bind (factor more) (find-factors name)
    (let ((items (make-array *list-length*)))
      (dotimes (index *list-length* items)
        (setf (aref items index)
              (cut-number (+ (* index factor) more) (list-type name)))))))

(defun find-factors (name)
  (rest (assoc name
               '(("words" #x9E3779B1 7) ("shorts" 40503 11) ("bytes" 167 3) ("signs" 201 77)
                 ("longs" #x9E3779B97F4A7C15 5))
               :test #'string=)))

(defun make-state (arguments)
  (let ((state (make-hash-table :test #'equal))
        (kept (make-array *list-length*)))
    (loop for (name . number) in arguments
          do (setf (gethash name state) number))

    (loop for (name) in *lists*
          do (setf (gethash name state) (make-list-items name)))

    (dotimes (index *list-length*)
      (setf (aref kept index) index))

    (setf (gethash "kept" state) kept)
    (setf (gethash "seen" state) (gethash "limit" state))
    (setf (gethash "level" state) 0)

    state))

(defun find-float-bits (number)
  (sb-kernel:single-float-bits (coerce number 'single-float)))

(defun find-result (state)
  (let ((all (+ (read-name state "sum") (find-float-bits (read-name state "level")))))
    (loop for item across (read-name state "kept")
          do (setf all (cut-number (+ (* all 257) item) "u64")))

    (cut-number (+ all (read-name state "seen")) "u64")))

(defun run-walker (walker arguments)
  "What the function gives, or :fault."
  (let ((state (make-state arguments)))
    (catch :fault
      (dotimes (turn (or (walker-turns walker) 1))
        (setf (gethash "turn" state) turn)

        (multiple-value-bind (first last) (funcall (span-work (walker-span walker)) state)
          (loop for at from first to last
                do (setf (gethash "at" state) at)
                   (run-statements (walker-statements walker) state))))

      (find-result state))))

;;; The calls

(defun draw-base (source type count)
  "Near the place where an index leaves the list, at an end of the type, or anywhere."
  (let ((start (if (is-signed type) 0 (least-base type))))
    (hold-between (choose-one-of source
                                 (+ start (- 39 count) (draw-inclusive source -2 2))
                                 (+ start (- 39 count) (draw-inclusive source -2 2))
                                 (least-base type)
                                 (most-base type)
                                 (draw-range source (least-base type) (most-base type)))
                  (least-base type)
                  (most-base type))))

(defun draw-limit (source type base count)
  "Close to the first number of the loop or to the last one, at an end of the type, or anywhere."
  (let ((near (draw-inclusive source -3 3)))
    (hold-between (choose-one-of source
                                 (+ base count near)
                                 (+ base count near)
                                 (+ base near)
                                 (- base count near)
                                 (+ (find-least type) (abs near))
                                 (- (find-most type) (abs near))
                                 (draw-range source (find-least type) (find-most type)))
                  (find-least type)
                  (find-most type))))

(defun draw-arguments (source walker)
  (let* ((setting (walker-setting walker))
         (type (setting-type setting))
         (count (choose-one-of source
                               (draw-inclusive source 0 3)
                               *most-rounds*
                               (draw-inclusive source 0 *most-rounds*)
                               (draw-inclusive source 0 *most-rounds*)))
         (base (draw-base source type count)))
    (list (cons "base" base)
          (cons "limit" (draw-limit source type base count))
          (cons "floor" (draw-limit source type base count))
          (cons "count" count)
          (cons "start" (draw-inclusive source 0 9))
          (cons "by" (choose-one-of source 0 31 (draw-inclusive source 0 31)))
          (cons "mask" (choose-one-of source 0 #xFFFFFFFF (draw-below source #x100000000)))
          (cons "sum" (draw-inclusive source 0 100000)))))

(defun print-argument (walker name number is-open)
  "With an open number the build does not know the argument."
  (let* ((type (setting-type (walker-setting walker)))
         (goal (cond ((string= name "base") (format nil "Base~d" (walker-index walker)))
                     ((string= name "count") "Count")
                     ((string= name "start") "Start")
                     ((string= name "by") "Shift")))
         (own-type (cond ((member name '("base" "limit" "floor") :test #'string=) type)
                         ((member name '("count" "start") :test #'string=) "usize")
                         ((string= name "sum") (setting-sum-type (walker-setting walker)))
                         (t "u32")))
         (whole (if is-open
                    (format nil "(wrap(z, ~a) +% (~d))" own-type number)
                    (format nil "(~d)" number))))
    (if (and goal is-open)
        (format nil "clamp(~a, ~a)" whole goal)
        whole)))

(defun print-arguments (walker arguments is-open)
  (format nil "~{~a~^, ~}"
          (append (mapcar #'car *lists*)
                  (loop for (name . number) in arguments
                        collect (print-argument walker name number is-open)))))

(defun print-lists ()
  (loop for (name . type) in *lists*
        for (factor more) = (find-factors name)
        collect (format nil "~a: [~a; 40] = map(0..39, (at) -> wrap(wrap(at, u64) *% ~d +% ~d +% ~
                             wrap(z, u64), ~a))"
                        name type factor more type)))

(defun draw-calls (source walkers)
  "Each a list of the walker, its arguments, whether they are open, and what it gives. Of the calls
that fault only one is left, as the last. A function with one call is folded into its caller."
  (let* ((calls (loop for walker in walkers
                      append (loop repeat (choose-one-of source 1 1 3 4)
                                   for arguments = (draw-arguments source walker)
                                   collect (list walker arguments (is-chosen source 0.85d0)
                                                 (run-walker walker arguments)))))
         (faulting (remove :fault calls :key #'fourth :test-not #'eq)))
    (append (remove :fault calls :key #'fourth)
            (when faulting
              (list (first faulting))))))

(defun print-walker-call (index walker arguments is-open)
  (let ((call (format nil "~a(~a)"
                      (walker-name walker) (print-arguments walker arguments is-open))))
    (list (if (setting-is-secret (walker-setting walker))
              (format nil "made~d = declassify(~a)" index call)
              (format nil "made~d = ~a" index call))
          (format nil "Log::info(\"~d {made~d}\")" index index))))

(defun print-calls (calls)
  (append (list "z = Atomic::read(zero)")
          (print-lists)
          (loop for (walker arguments is-open) in calls
                for index from 0
                append (print-walker-call index walker arguments is-open))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "wide limits ~d" seed)))
         (has-open (is-chosen source 0.5d0))
         (walkers (loop for index below *function-count*
                        collect (draw-walker source index (and has-open (zerop index)))))
         (calls (draw-calls source walkers)))
    (make-program :text (print-whole-program (cons *types* (mapcar #'print-walker walkers))
                                             (print-calls calls))
                  :wanted (loop for (nil nil nil result) in calls
                                for index from 0
                                collect (if (eq result :fault)
                                            "fault"
                                            (format nil "~d ~d" index result)))
                  :proof (if has-open "Flow" (choose-proof source)))))
