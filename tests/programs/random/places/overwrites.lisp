;;;; Random blocks that write the same places again and again, against a model.

(defpackage :overwrites
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :steps :overwrites-board)
  (:export #:*targets* #:write-program))

(in-package :overwrites)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxX86_64" "LinuxArm64"
    "LinuxX86_64" "LinuxRISCV32" "LinuxX86_64" "LinuxRISCV64"))

(defparameter *function-count* 4)

(defparameter *calls-of-each* 4)

(defparameter *deepest* 2)

(defparameter *samples* '(0 1 2 3 5 8 255 256 #xFFFFFFFF #x80000000 #x01010101))

(defparameter *names*
  (list (make-value :name "left" :type "u32")
        (make-value :name "right" :type "u32")
        (make-value :name "total" :type "u64")))

(defparameter *makers*
  '((make-write . 50) (make-spot-write . 14) (make-spot-copy . 8) (make-list-fill . 4)
    (make-mark-call . 5) (make-weigh-call . 8) (make-double-write . 10) (make-total-sum . 16)
    (make-early-return . 4)))

;; These hold statements, so they take the depth and stop at *deepest*.
(defparameter *nesting-makers*
  '((make-choice . 5) (make-loop . 4)))

(defstruct writer
  source
  (name-count 0))

(defstruct place
  text
  type
  fetch
  store)

(defstruct board-function
  name
  statements)

(defstruct board-call
  callee
  left
  right)

(defun fetch (place state)
  (funcall (place-fetch place) state))

(defun store (place content state)
  (funcall (place-store place) content state))

(defun read-place (place)
  (make-expression :text (place-text place)
                   :work (lambda (state) (fetch place state))))

(defun find-board (state)
  (read-name state "board"))

(defun make-board-one-place ()
  (make-place :text "board.one"
              :type "Spot"
              :fetch (lambda (state) (board-one (find-board state)))
              :store (lambda (spot state) (setf (board-one (find-board state)) spot))))

(defun make-spot-place (index)
  (flet ((find-spots (state)
           (board-spots (find-board state))))
    (make-place :text (format nil "board.spots[~a]" (expression-text index))
                :type "Spot"
                :fetch (lambda (state) (aref (find-spots state) (work-out index state)))
                :store (lambda (spot state)
                         (setf (aref (find-spots state) (work-out index state)) spot)))))

(defun make-field-place (spot field)
  (let ((offset (field-position field)))
    (make-place :text (format nil "~a.~a" (place-text spot) (field-name field))
                :type (field-type field)
                :fetch (lambda (state) (aref (fetch spot state) offset))
                :store (lambda (number state) (setf (aref (fetch spot state) offset) number)))))

(defun make-item-place (kind index)
  (let ((name (board-list-name kind)))
    (flet ((find-list (state)
             (find-items (find-board state) name)))
      (make-place :text (format nil "board.~a[~a]" name (expression-text index))
                  :type (board-list-type kind)
                  :fetch (lambda (state) (aref (find-list state) (work-out index state)))
                  :store (lambda (number state)
                           (setf (aref (find-list state) (work-out index state)) number))))))

(defun make-hanging-index (writer size)
  (let* ((source (writer-source writer))
         (name (choose-one-of source "left" "right"))
         (more (choose-one-of source 0 0 1))
         (word (if (zerop more)
                   (format nil "wrap(~a, usize)" name)
                   (format nil "wrap(~a +% ~d, usize)" name more))))
    (make-expression :text (format nil "(~a & ~d)" word (1- size))
                     :work (lambda (state) (logand (+ (read-name state name) more) (1- size))))))

(defun make-index (writer size)
  (let ((source (writer-source writer)))
    (if (is-chosen source 0.45d0)
        (make-fixed (draw-below source size))
        (make-hanging-index writer size))))

(defun choose-spot (writer)
  (if (is-chosen (writer-source writer) 0.35d0)
      (make-board-one-place)
      (make-spot-place (make-index writer *spot-count*))))

(defun choose-field (writer spot)
  (make-field-place spot (choose (writer-source writer) *fields*)))

(defun choose-list-item (writer)
  (let* ((kind (choose (writer-source writer) *lists*))
         (index (make-index writer (board-list-size kind))))
    (make-item-place kind index)))

(defun choose-place (writer)
  (if (is-chosen (writer-source writer) 0.6d0)
      (choose-field writer (choose-spot writer))
      (choose-list-item writer)))

(defun make-joined-number (writer type depth)
  (let* ((one (make-number writer type (1+ depth)))
         (two (make-number writer type (1+ depth)))
         (sign (choose (writer-source writer) *operator-signs*)))
    (make-expression
     :text (format nil "((~a ~a ~a) as ~a)" (expression-text one) sign (expression-text two) type)
     :work (lambda (state)
             (calculate sign (work-out one state) (work-out two state) type)))))

(defun load-number (writer type)
  (let ((place (choose-place writer)))
    (cast-expression (read-place place) (place-type place) type)))

(defun make-constant-number (writer type)
  (let ((number (choose-one-of (writer-source writer) 0 1 7 100)))
    (make-expression :text (format nil "(~d as ~a)" number type)
                     :work (constantly number))))

(defun make-number (writer type depth)
  (let ((way (draw-fraction (writer-source writer))))
    (cond ((and (< way 0.3d0) (< depth 2)) (make-joined-number writer type depth))
          ((< way 0.55d0) (load-number writer type))
          ((< way 0.7d0) (make-constant-number writer type))
          (t (cast-value (choose (writer-source writer) *names*) type)))))

(defun make-assignment (place number)
  (make-statement
   :lines (list (format nil "~a = ~a" (place-text place) (expression-text number)))
   :work (lambda (state) (store place (work-out number state) state))))

(defun make-write (writer)
  (let* ((place (choose-place writer))
         (number (make-number writer (place-type place) 0)))
    (make-assignment place number)))

(defun print-field-number (field number)
  (format nil "    ~a = ~a," (field-name field) (expression-text number)))

(defun work-out-record (numbers state)
  (map 'vector (lambda (number) (work-out number state)) numbers))

(defun make-spot-write (writer)
  "A whole record out of numbers, over what its fields had."
  (let* ((place (choose-spot writer))
         (numbers (loop for field in *fields*
                        collect (make-number writer (field-type field) 1))))
    (make-statement
     :lines (append (list (format nil "~a = Spot {" (place-text place)))
                    (mapcar #'print-field-number *fields* numbers)
                    (list "}"))
     :work (lambda (state) (store place (work-out-record numbers state) state)))))

(defun make-copy-statement (place origin)
  (make-statement
   :lines (list (format nil "~a = ~a" (place-text place) (place-text origin)))
   :work (lambda (state) (store place (copy-seq (fetch origin state)) state))))

(defun make-spot-copy (writer)
  (let* ((place (choose-spot writer))
         (origin (choose-spot writer)))
    (make-copy-statement place origin)))

(defun make-list-fill (writer)
  (let* ((kind (choose (writer-source writer) *lists*))
         (number (make-number writer (board-list-type kind) 1))
         (name (board-list-name kind))
         (size (board-list-size kind))
         (held (format nil "item~d" (incf (writer-name-count writer)))))
    (make-statement
     :lines (list (format nil "~a = ~a" held (expression-text number))
                  (format nil "board.~a = map(0..~d, (_) -> ~a)" name (1- size) held))
     :work (lambda (state)
             (setf (find-items (find-board state) name)
                   (make-array size :initial-element (work-out number state)))))))

(defun make-mark-call (writer)
  (let* ((place (choose-spot writer))
         (name (choose-one-of (writer-source writer) "left" "right")))
    (make-statement
     :lines (list (format nil "mark(~a, ~a)" (place-text place) name))
     :work (lambda (state) (mark-spot (fetch place state) (read-name state name))))))

(defun add-to-total (state factor number)
  (setf (gethash "total" state)
        (cut-number (+ (* (read-name state "total") factor) number) "u64")))

(defun weigh-spot (writer place)
  "A call that stays one, for its loop and its many callers. It reads what was written."
  (let ((name (choose-one-of (writer-source writer) "left" "right")))
    (make-statement
     :lines (list (format nil "total = (total *% 5) +% weigh(~a, board.words, ~a)"
                          (place-text place) name))
     :work (lambda (state)
             (add-to-total state
                           5
                           (work-out-weight (fetch place state)
                                            (find-items (find-board state) "words")
                                            (read-name state name)))))))

(defun make-weigh-call (writer)
  (weigh-spot writer (choose-spot writer)))

(defun make-total-sum (writer)
  (let ((number (make-number writer "u64" 0)))
    (make-statement
     :lines (list (format nil "total = (total *% 3) +% ~a" (expression-text number)))
     :work (lambda (state) (add-to-total state 3 (work-out number state))))))

(defun make-early-return (writer)
  (let ((mask (choose-one-of (writer-source writer) 1 2 4)))
    (make-statement
     :lines (list (format nil "when (total & ~d) != 0 {" mask)
                  "    true -> ret total"
                  "    false -> none"
                  "}")
     :work (lambda (state)
             (when (logtest mask (read-name state "total"))
               (throw 'left-early (read-name state "total")))))))

(defun list-between-statements (writer spot)
  "One statement of each kind that may stand between two writes. All of them draw."
  (list (make-copy-statement (choose-spot writer) spot)
        (weigh-spot writer spot)
        (make-early-return writer)
        (make-total-sum writer)))

(defun make-double-write (writer)
  "One place written twice, with a reader of the whole record between."
  (let* ((spot (choose-spot writer))
         (place (choose-field writer spot))
         (type (place-type place))
         (between (choose (writer-source writer) (list-between-statements writer spot)))
         (first-write (make-assignment place (make-number writer type 0)))
         (second-write (make-assignment place (make-number writer type 0)))
         (statements (list first-write between second-write)))
    (make-statement :lines (list-lines statements)
                    :work (lambda (state) (run-statements statements state)))))

(defun print-row (head statements)
  (list (format nil "    ~a -> {" head)
        (indent-lines (list-lines statements) 2)
        "        none"
        "    }"))

(defun make-choice (writer depth)
  (let* ((source (writer-source writer))
         (name (choose-one-of source "left" "right"))
         (mask (choose-one-of source 1 2 4))
         (clear-side (choose-steps writer depth (choose-one-of source 1 2 4)))
         (set-side (choose-steps writer depth (choose-one-of source 1 2 4))))
    (make-statement
     :lines (append (list (format nil "when ~a & ~d {" name mask))
                    (print-row "0" clear-side)
                    (print-row "_" set-side)
                    (list "}"))
     :work (lambda (state)
             (run-statements (if (logtest mask (read-name state name)) set-side clear-side)
                             state)))))

(defun make-loop (writer depth)
  (let* ((source (writer-source writer))
         (rounds (choose-one-of source 1 2 4))
         (statements (choose-steps writer depth (choose-one-of source 1 2 3))))
    (make-statement
     :lines (list (format nil "for _ in 0..~d {" rounds)
                  (indent-lines (list-lines statements) 1)
                  "}")
     :work (lambda (state)
             (loop repeat (1+ rounds)
                   do (run-statements statements state))))))

(defun list-makers (depth)
  (if (< depth *deepest*)
      (append *makers* *nesting-makers*)
      *makers*))

(defun choose-step (writer depth)
  (let ((maker (choose-weighted (writer-source writer) (list-makers depth))))
    (if (assoc maker *nesting-makers*)
        (funcall maker writer (1+ depth))
        (funcall maker writer))))

(defun choose-steps (writer depth count)
  (loop repeat count
        collect (choose-step writer depth)))

(defun choose-function (source name)
  (let ((writer (make-writer :source source)))
    (make-board-function :name name
                         :statements (choose-steps writer 0 (choose-one-of source 8 16 30)))))

(defun print-function (callee)
  (let ((lines (append (list "var total: u64 = left")
                       (list-lines (board-function-statements callee))
                       (list "total = total +% right" "board.one.second = 1" "total"))))
    (format nil "~a(change board: Board, left: u32, right: u32) = u64 {~%~a~%}~%~%"
            (board-function-name callee)
            (indent-lines lines 1))))

(defun make-state (board left right)
  (let ((state (make-hash-table :test #'equal)))
    (setf (gethash "board" state) board)
    (setf (gethash "left" state) left)
    (setf (gethash "right" state) right)
    (setf (gethash "total" state) left)

    state))

(defun run-call (call board)
  "What the call gives, which is the total so far when it leaves by ret."
  (let ((state (make-state board (board-call-left call) (board-call-right call))))
    (catch 'left-early
      (run-statements (board-function-statements (board-call-callee call)) state)
      (setf (read-field (board-one board) "second") 1)

      (cut-number (+ (read-name state "total") (board-call-right call)) "u64"))))

(defun choose-call (source callee)
  (let* ((left (choose source *samples*))
         (right (choose source *samples*)))
    (make-board-call :callee callee :left left :right right)))

(defun choose-calls (source functions)
  (loop for callee in functions
        append (loop repeat *calls-of-each*
                     collect (choose-call source callee))))

(defun print-board-call (call index)
  (list (format nil "made~d = ~a(board, z +% ~d, z +% ~d)"
                index
                (board-function-name (board-call-callee call))
                (board-call-left call)
                (board-call-right call))
        (format nil "Log::info(\"~d {made~d}\")" index index)
        (format nil "seen~d = digest(board)" index)
        (format nil "Log::info(\"board {seen~d}\")" index)))

(defun print-start (calls)
  (print-reactor (append (list "z = Atomic::read(zero)")
                         (print-board-lines)
                         (loop for call in calls
                               for index from 0
                               append (print-board-call call index)))))

(defun print-program (functions calls)
  (format nil "zero: atomic u32 = 0~%~%~a~a~a~{~a~}~a"
          (print-types)
          (print-board-functions)
          (print-spot-maker)
          (mapcar #'print-function functions)
          (print-start calls)))

(defun list-wanted-lines (calls)
  "The calls write to one board, one after the other."
  (let ((board (fill-board)))
    (loop for call in calls
          for index from 0
          append (list (format nil "~d ~d" index (run-call call board))
                       (format nil "board ~d" (work-out-digest board))))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "overwrites ~d" seed)))
         (proof (choose-one-of source "Errors" "Errors" "Flow"))
         (functions (loop for index below *function-count*
                          collect (choose-function source (format nil "write~d" index))))
         (calls (choose-calls source functions)))
    (make-program :text (print-program functions calls)
                  :wanted (list-wanted-lines calls)
                  :proof proof)))
