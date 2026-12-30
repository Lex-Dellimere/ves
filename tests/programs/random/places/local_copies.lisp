;;;; Random copies of records and lists inside one function, in loops and branches, against a model.

(defpackage :local-copies
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :steps
        :local-copies-places :local-copies-helpers)
  (:export #:*targets* #:write-program))

(in-package :local-copies)

(defparameter *targets*
  #("LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxRISCV32" "LinuxRISCV64"))

(defparameter *function-count* 4)

(defparameter *calls-of-each* 3)

(defparameter *deepest-block* 3)

(defparameter *kinds* '(:pack :pack :row :pair :pair :pairs))

(defstruct writer
  "Without lends-own, calls get only parameters, so that the function's own places stay its own."
  source
  layout
  lends-own
  (name-count 0))

(defstruct scope
  "What a statement can name, and how many blocks stand around it."
  things
  counters
  (depth 0))

(defun make-name (writer start)
  (format nil "~a~d" start (incf (writer-name-count writer))))

(defun enter-block (scope &key counter)
  (make-scope :things (scope-things scope)
              :counters (if counter
                            (cons counter (scope-counters scope))
                            (scope-counters scope))
              :depth (1+ (scope-depth scope))))

(defun add-thing (scope thing)
  "The things that the statements behind this one can name too."
  (push thing (scope-things scope)))

(defun list-changing-things (scope)
  (remove-if-not #'thing-changes (scope-things scope)))

(defun list-parts-of-kind (writer scope things kind)
  (remove kind
          (loop for thing in things
                append (draw-parts (writer-source writer)
                                   (writer-layout writer)
                                   (scope-counters scope)
                                   thing))
          :key #'part-kind
          :test-not #'eq))

(defun prefer-own-things (writer things)
  "Most of the time only the things of the function's own, when there are some."
  (let ((own-things (remove-if-not #'thing-is-own things)))
    (if (and own-things (is-chosen (writer-source writer) 0.8d0))
        own-things
        things)))

(defun draw-part (writer scope things kind)
  (choose (writer-source writer)
          (or (list-parts-of-kind writer scope (prefer-own-things writer things) kind)
              (list-parts-of-kind writer scope things kind))))

(defun draw-lent-pack (writer scope things)
  "A pack that a call gets through its address."
  (let ((lent-things (if (writer-lends-own writer)
                         things
                         (remove-if #'thing-is-own things))))
    (choose (writer-source writer) (list-parts-of-kind writer scope lent-things :pack))))

(defun draw-any-cell (writer scope things)
  (let ((source (writer-source writer)))
    (draw-cell source
               (writer-layout writer)
               (scope-counters scope)
               (choose source (prefer-own-things writer things)))))

(defun draw-leaf (writer scope)
  "A number of the type u32."
  (let ((source (writer-source writer)))
    (case (draw-below source 6)
      (0 (make-expression :text "turn" :work (lambda (state) (read-name state "turn"))))
      (1 (make-expression :text "wrap(total, u32)"
                          :work (lambda (state)
                                  (cut-number (read-name state "total") "u32"))))
      (t (let ((cell (draw-any-cell writer scope (scope-things scope))))
           (make-expression :text (format nil "wrap(~a, u32)" (cell-text cell))
                            :work (lambda (state)
                                    (cut-number (read-cell state cell) "u32"))))))))

(defun draw-number (writer scope)
  (let* ((source (writer-source writer))
         (one (draw-leaf writer scope))
         (sign (choose-one-of source "+%" "^" "*%" "-%"))
         (two (if (is-chosen source 0.5d0)
                  (make-fixed (1+ (draw-below source 65535)))
                  (draw-leaf writer scope))))
    (make-expression :text (format nil "(~a ~a ~a)"
                                   (expression-text one) sign (expression-text two))
                     :work (lambda (state)
                             (calculate sign (work-out one state) (work-out two state) "u32")))))

(defun mix-in (state number)
  "What the program does with total for each number that it reads."
  (setf (gethash "total" state)
        (cut-number (+ (* 31 (read-name state "total")) number) "u64")))

(defun make-read-of (cell)
  (make-statement
   :lines (list (format nil "total = (total *% 31) +% wrap(~a, u64)" (cell-text cell)))
   :work (lambda (state) (mix-in state (read-cell state cell)))))

(defun make-read (writer scope)
  (make-read-of (draw-any-cell writer scope (scope-things scope))))

(defun make-write-of (writer scope thing)
  (let ((cell (draw-any-cell writer scope (list thing)))
        (number (draw-number writer scope)))
    (make-statement
     :lines (list (format nil "~a = wrap(~a, ~a)"
                          (cell-text cell) (expression-text number) (cell-type cell)))
     :work (lambda (state) (write-cell state cell (work-out number state))))))

(defun make-write (writer scope)
  (make-write-of writer scope (choose (writer-source writer) (list-changing-things scope))))

(defun make-copy (writer scope)
  "A copy of a whole thing or of a part, between any two that have the same type."
  (let* ((kind (choose (writer-source writer) *kinds*))
         (to (draw-part writer scope (list-changing-things scope) kind))
         (from (draw-part writer scope (scope-things scope) kind)))
    (make-statement
     :lines (list (format nil "~a = ~a" (part-text to) (part-text from)))
     :work (lambda (state) (write-part state to (read-part state from))))))

(defun join-statements (statements)
  (make-statement :lines (list-lines statements)
                  :work (lambda (state) (run-statements statements state))))

(defun declare-copy (writer scope thing)
  "A new name that holds a copy. The statements behind it can name it."
  (let ((from (draw-part writer scope (scope-things scope) (thing-kind thing)))
        (name (thing-name thing)))
    (add-thing scope thing)

    (make-statement
     :lines (list (if (thing-changes thing)
                      (format nil "var ~a: ~a = ~a"
                              name
                              (find-type-text (writer-layout writer) (thing-kind thing))
                              (part-text from))
                      (format nil "~a = ~a" name (part-text from))))
     :work (lambda (state)
             (setf (gethash name state) (read-part state from))))))

(defun make-kept-copy (writer scope)
  "A copy that nothing changes, which is what the compiler reads at its source."
  (let* ((kind (choose (writer-source writer) *kinds*))
         (thing (make-thing :name (make-name writer "kept") :kind kind :is-own t))
         (declaration (declare-copy writer scope thing))
         (cell (draw-any-cell writer scope (list thing))))
    (join-statements (list declaration (make-read-of cell)))))

(defun make-changed-copy (writer scope)
  (let* ((kind (choose (writer-source writer) *kinds*))
         (thing (make-thing :name (make-name writer "held")
                            :kind kind
                            :changes t
                            :is-own t))
         (declaration (declare-copy writer scope thing))
         (change (make-write-of writer scope thing))
         (cell (draw-any-cell writer scope (list thing))))
    (join-statements (list declaration change (make-read-of cell)))))

(defun draw-mark (writer scope)
  (let ((number (draw-number writer scope)))
    (make-expression :text (format nil "wrap(~a, u8)" (expression-text number))
                     :work (lambda (state)
                             (list (cut-number (work-out number state) "u8"))))))

(defun draw-field-value (writer scope field)
  "The expression for a field of a new pack. Its work gives the numbers of the field."
  (if (string= field "mark")
      (draw-mark writer scope)
      (let ((part (draw-part writer scope (scope-things scope) (find-field-kind field))))
        (make-expression :text (part-text part)
                         :work (lambda (state) (read-part state part))))))

(defun print-pack-of-parts (name field-values)
  (append (list (format nil "var ~a: Pack = Pack {" name))
          (loop for (field . value) in field-values
                collect (format nil "    ~a = ~a," field (expression-text value)))
          (list "}")))

(defun declare-pack-of-parts (writer scope thing)
  "A record made of parts of others, so that one copy fills only a part of it."
  (let* ((layout (writer-layout writer))
         (name (thing-name thing))
         (field-values (loop for field in (list-field-names layout)
                             collect (cons field (draw-field-value writer scope field)))))
    (add-thing scope thing)

    (make-statement
     :lines (print-pack-of-parts name field-values)
     :work (lambda (state)
             (setf (gethash name state)
                   (collect-fields layout
                                   (lambda (field)
                                     (work-out (cdr (assoc field field-values :test #'string=))
                                               state))))))))

(defun make-copy-of (writer scope things thing)
  "The whole thing goes into another one of its kind, or into a part."
  (let ((to (draw-part writer scope things (thing-kind thing)))
        (from (make-whole-part (writer-layout writer) thing)))
    (make-statement
     :lines (list (format nil "~a = ~a" (part-text to) (part-text from)))
     :work (lambda (state) (write-part state to (read-part state from))))))

(defun make-built-pack (writer scope)
  (let* ((targets (list-changing-things scope))
         (thing (make-thing :name (make-name writer "built") :kind :pack :changes t :is-own t))
         (declaration (declare-pack-of-parts writer scope thing))
         (copy (make-copy-of writer scope targets thing))
         (change (make-write-of writer scope thing)))
    (join-statements (list declaration copy change))))

(defun make-digest-call (writer scope)
  "A call that reads a whole pack through its address."
  (let ((part (draw-lent-pack writer scope (scope-things scope))))
    (make-statement
     :lines (list (format nil "total = total ^ digest(~a)" (part-text part)))
     :work (lambda (state)
             (setf (gethash "total" state)
                   (logxor (read-name state "total")
                           (work-out-digest (read-part state part))))))))

(defun make-stir-call (writer scope)
  "A call that changes a pack through its address."
  (let ((part (draw-lent-pack writer scope (list-changing-things scope)))
        (number (draw-number writer scope))
        (layout (writer-layout writer)))
    (make-statement
     :lines (list (format nil "stir(~a, ~a)" (part-text part) (expression-text number)))
     :work (lambda (state)
             (write-part state part
                         (stir-numbers layout
                                       (read-part state part)
                                       (work-out number state)))))))

(defun draw-last-round (source)
  (if (is-chosen source 0.7d0)
      (make-fixed (choose-one-of source 1 2 3 3 7))
      (make-expression :text "(turn & 3)"
                       :work (lambda (state) (logand 3 (read-name state "turn"))))))

(defun make-loop (writer scope)
  (let* ((source (writer-source writer))
         (name (make-name writer "at"))
         (last-round (draw-last-round source))
         (statements (draw-statements writer
                                      (enter-block scope :counter name)
                                      (choose-one-of source 2 3 4))))
    (make-statement
     :lines (list (format nil "for ~a in 0..~a {" name (expression-text last-round))
                  (indent-lines (append (list (format nil "_ = ~a" name))
                                        (list-lines statements))
                                1)
                  "}")
     :work (lambda (state)
             (loop for index from 0 to (work-out last-round state)
                   do (setf (gethash name state) index)
                      (run-statements statements state))))))

(defun draw-test (writer scope)
  "True for some of the numbers that a place or the parameter holds."
  (let* ((source (writer-source writer))
         (number (draw-leaf writer scope))
         (mask (choose-one-of source 1 2 3 4)))
    (make-expression :text (format nil "(~a & ~d) == 0" (expression-text number) mask)
                     :work (lambda (state)
                             (zerop (logand mask (work-out number state)))))))

(defun print-way (word statements)
  (list (format nil "    ~a -> {" word)
        (indent-lines (list-lines statements) 2)
        "    }"))

(defun make-branch (writer scope)
  (let* ((source (writer-source writer))
         (test (draw-test writer scope))
         (first-way (draw-statements writer (enter-block scope) (choose-one-of source 1 2 3)))
         (second-way (draw-statements writer (enter-block scope) (choose-one-of source 1 2))))
    (make-statement
     :lines (append (list (format nil "when ~a {" (expression-text test)))
                    (print-way "true" first-way)
                    (print-way "false" second-way)
                    (list "}"))
     :work (lambda (state)
             (run-statements (if (work-out test state) first-way second-way) state)))))

(defun make-early-end (writer scope)
  "Leaves the function in the middle for some numbers."
  (declare (ignore scope))
  (let ((rest (draw-below (writer-source writer) 32)))
    (make-statement
     :lines (list (format nil "_ = (total & 31) != ~d or ret total" rest))
     :work (lambda (state)
             (when (= rest (logand 31 (read-name state "total")))
               (throw 'function-end nil))))))

(defparameter *makers*
  '((make-copy . 24) (make-kept-copy . 20) (make-changed-copy . 10) (make-write . 16)
    (make-built-pack . 8) (make-read . 14) (make-digest-call . 7) (make-stir-call . 7)
    (make-early-end . 3)))

(defparameter *block-makers* '((make-loop . 16) (make-branch . 12)))

(defun draw-statement (writer scope)
  (let ((makers (if (< (scope-depth scope) *deepest-block*)
                    (append *makers* *block-makers*)
                    *makers*)))
    (funcall (choose-weighted (writer-source writer) makers) writer scope)))

(defun draw-statements (writer scope count)
  (loop repeat count
        collect (draw-statement writer scope)))

(defun print-function (statements index)
  (format nil "work~d(change one: Pack, change two: Pack, given: Pack, turn: u32) = u64 {
~a
}

"
          index
          (indent-lines (append (list "var total: u64 = 7" "_ = turn")
                                (list-lines statements)
                                (list "total"))
                        1)))

(defun make-first-scope ()
  (make-scope :things (list (make-thing :name "one" :kind :pack :changes t)
                            (make-thing :name "two" :kind :pack :changes t)
                            (make-thing :name "given" :kind :pack))
              :counters '()))

(defparameter *own-things* '(("near" . :pack) ("far" . :pack) ("line" . :row)))

(defun declare-own-things (writer scope)
  "Places of the function's own, which its statements copy between."
  (loop for (name . kind) in *own-things*
        collect (declare-copy writer
                              scope
                              (make-thing :name name :kind kind :changes t :is-own t))))

(defun make-last-reads (writer scope)
  (loop for thing in (remove-if-not #'thing-is-own (scope-things scope))
        collect (make-read-of (draw-any-cell writer scope (list thing)))))

(defun draw-function (source layout)
  (let* ((writer (make-writer :source source
                              :layout layout
                              :lends-own (is-chosen source 0.5d0)))
         (scope (make-first-scope))
         (declarations (declare-own-things writer scope))
         (statements (draw-statements writer scope (choose-one-of source 6 9 12))))
    (append declarations statements (make-last-reads writer scope))))

(defstruct work-call
  index
  turn)

(defun draw-calls (source)
  (loop for index below *function-count*
        append (loop repeat *calls-of-each*
                     collect (make-work-call :index index :turn (draw-below source 65536)))))

(defparameter *packs* '(("one" . 11) ("two" . 50021) ("given" . 777)))

(defun print-call (call number)
  (list (format nil "made~d = work~d(one, two, given, wrap(z +% ~d, u32))"
                number (work-call-index call) (work-call-turn call))
        (format nil "Log::info(\"~d {made~d}\")" number number)))

(defun print-start (layout calls)
  (print-reactor (append (list "z: u64 = Atomic::read(zero)")
                         (loop for (name . start) in *packs*
                               append (print-pack layout name start))
                         (loop for call in calls
                               for number from 0
                               append (print-call call number))
                         (list "first = digest(one)"
                               "second = digest(two)"
                               "third = digest(given)"
                               "Log::info(\"packs {first} {second} {third}\")"))))

(defun print-text (layout functions calls)
  (format nil "zero: atomic u32 = 0~%~%~a~a~{~a~}~a"
          (print-types layout)
          (print-helpers layout)
          (loop for statements in functions
                for index from 0
                collect (print-function statements index))
          (print-start layout calls)))

(defun run-function (statements packs turn)
  "What the function gives. The packs of the program change with it."
  (let ((state (make-hash-table :test #'equal)))
    (loop for (name . numbers) in packs
          do (setf (gethash name state) numbers))
    (setf (gethash "turn" state) turn)
    (setf (gethash "total" state) 7)

    (catch 'function-end
      (run-statements statements state))

    (read-name state "total")))

(defun list-wanted-lines (layout functions calls)
  (let* ((packs (loop for (name . start) in *packs*
                      collect (cons name (fill-pack layout start))))
         (lines (loop for call in calls
                      for number from 0
                      for statements = (nth (work-call-index call) functions)
                      for made = (run-function statements packs (work-call-turn call))
                      collect (format nil "~d ~d" number made))))
    (append lines
            (list (format nil "packs~{ ~d~}"
                          (loop for (nil . numbers) in packs
                                collect (work-out-digest numbers)))))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "local copies ~d" seed)))
         (layout (draw-layout source))
         (functions (loop repeat *function-count*
                          collect (draw-function source layout)))
         (calls (draw-calls source)))
    (make-program :text (print-text layout functions calls)
                  :wanted (list-wanted-lines layout functions calls))))
