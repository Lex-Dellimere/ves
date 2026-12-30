;;;; Draws programs that move handles around and end every one of them, as the rules ask.

(defpackage :linear-writer
  (:use :cl :ves-base/seeded-random :more-random :statement-trees)
  (:export #:writer-source #:writer-functions #:play-name #:play-takes #:play-body
           #:next-name #:draw-condition #:make-line #:make-fork #:make-loop #:write-handles))

(in-package :linear-writer)

(defparameter *conditions*
  '("flag" "n > 3" "n % 2 == 0" "n == 1" "not flag" "n < 4 and flag"))

(defparameter *uses*
  '(:pass :box :tuple :maybe :list :apply :look :choose :again :slot :store :push :kept :kept
    :round :lease :lease :lease)
  "What can happen to a handle. A use that stands twice comes twice as often.")

(defstruct writer
  source
  (count 0)
  (functions '()))

(defstruct play
  "A function of the program, which takes handles and ends them."
  name
  takes
  body)

(defstruct scope
  "What a block knows while it is written: the handles that it has to end, the arrays of slots that
it can use and those that it has to empty."
  owned
  slots
  (own-slots '())
  depth
  is-whole)

(defun next-name (writer start)
  (format nil "~a_~d" start (incf (writer-count writer))))

(defun draw-condition (writer)
  (choose (writer-source writer) *conditions*))

(defun make-line (control &rest arguments)
  (make-statement :text (apply #'format nil control arguments)))

(defun make-fork (head &rest titles-and-statements)
  (make-statement :text head
                  :arms (loop for (title statements) on titles-and-statements by #'cddr
                              collect (make-arm :title title :statements statements))))

(defun make-loop (head statements)
  (make-statement :text head :arms (list (make-arm :statements statements))))

(defun make-finish (name)
  (make-line "finish(out, ~a)" name))

(defun make-new-handle (name)
  (make-line "~a = make(out, world)" name))

(defun add-owned (scope &rest names)
  (setf (scope-owned scope) (append (scope-owned scope) names)))

(defun insert-owned (scope place name)
  (let ((owned (scope-owned scope)))
    (setf (scope-owned scope) (append (subseq owned 0 place) (list name) (nthcdr place owned)))))

(defun take-owned (scope place)
  "Removes the handle at the place from those of the scope and gives its name."
  (let* ((owned (scope-owned scope))
         (name (nth place owned)))
    (setf (scope-owned scope) (append (subseq owned 0 place) (nthcdr (1+ place) owned)))

    name))

(defun take-any-owned (writer scope)
  (take-owned scope (draw-below (writer-source writer) (length (scope-owned scope)))))

(defun draw-slot-index (writer)
  (choose (writer-source writer) '("0" "1" "2" "n % 3" "(n +% 1) % 3")))

(defun draw-empty (writer slot)
  "Ends what a slot holds, if it holds anything."
  (if (is-chosen (writer-source writer) 0.6d0)
      (list (make-line "empty_slot(out, ~a)" slot))
      (let ((inner (next-name writer "inner")))
        (list (make-fork (format nil "when ~a" slot)
                         "Empty" '()
                         (format nil "Held(~a)" inner) (list (make-finish inner)))))))

(defun draw-put (writer slots name)
  "Puts a handle into one of the arrays and ends what was there."
  (let* ((old (next-name writer "old"))
         (slot (choose (writer-source writer) slots))
         (index (draw-slot-index writer))
         (line (make-line "~a = put(~a[~a], ~a)" old slot index name)))
    (cons line (draw-empty writer old))))

(defun draw-end (writer name slots)
  (let* ((source (writer-source writer))
         (roll (draw-fraction source)))
    (cond
      ((and (>= roll 0.6d0) slots)
       (let* ((old (next-name writer "old"))
              (slot (choose source slots))
              (index (draw-slot-index writer)))
         (list (make-line "~a = put(~a[~a], ~a)" old slot index name)
               (make-line "empty_slot(out, ~a)" old))))
      ((< roll 0.15d0)
       (let ((other (next-name writer "moved")))
         (list (make-line "~a = pass(~a)" other name) (make-finish other))))
      (t (list (make-finish name))))))

(defun draw-block (writer owned count depth slots &optional is-whole)
  "Statements that end with nothing of owned left, and with nothing new left."
  (let* ((scope (make-scope :owned (copy-list owned)
                            :slots (copy-list slots)
                            :depth depth
                            :is-whole is-whole))
         (statements (loop repeat count
                           append (draw-act writer scope)))
         (ends (loop for name in (shuffle (writer-source writer) (scope-owned scope))
                     append (draw-end writer name (scope-slots scope))))
         (emptied (loop for name in (scope-own-slots scope)
                        collect (make-line "empty_all(out, ~a)" name))))
    (append statements ends emptied)))

(defun draw-new-handle (writer scope)
  (let ((name (next-name writer "handle")))
    (add-owned scope name)

    (let ((start (if (is-chosen (writer-source writer) 0.4d0) "var " "")))
      (list (make-line "~a~a = make(out, world)" start name)))))

(defun draw-slot-part (writer scope)
  "What one slot of a new array holds."
  (if (and (scope-owned scope) (is-chosen (writer-source writer) 0.4d0))
      (format nil "Held(~a)" (take-any-owned writer scope))
      "Empty"))

(defun draw-slot-array (writer scope)
  (let* ((name (next-name writer "slots"))
         (parts (loop repeat 3
                      collect (draw-slot-part writer scope))))
    (setf (scope-slots scope) (append (scope-slots scope) (list name)))
    (setf (scope-own-slots scope) (append (scope-own-slots scope) (list name)))

    (list (make-line "var ~a: [Slot; 3] = [~{~a~^, ~}]" name parts))))

(defun draw-take-out (writer scope)
  (let* ((old (next-name writer "old"))
         (slot (choose (writer-source writer) (scope-slots scope)))
         (index (draw-slot-index writer))
         (line (make-line "~a = take_out(~a[~a])" old slot index)))
    (cons line (draw-empty writer old))))

(defun draw-branch (writer scope)
  "Both ways end the same handles."
  (let* ((source (writer-source writer))
         (size (draw-inclusive source 0 (length (scope-owned scope))))
         (mixed (shuffle source (scope-owned scope)))
         (gone (subseq mixed 0 size)))
    (setf (scope-owned scope) (nthcdr size mixed))

    (let* ((condition (draw-condition writer))
           (depth (1+ (scope-depth scope)))
           (slots (scope-slots scope))
           (yes (draw-block writer gone (draw-inclusive source 0 2) depth slots))
           (no (draw-block writer gone (draw-inclusive source 0 2) depth slots)))
      (list (make-fork (format nil "when ~a" condition) "true" yes "false" no)))))

(defun draw-for (writer scope)
  (let* ((source (writer-source writer))
         (item (next-name writer "at"))
         (many (choose source '("2" "(n % 4)" "3")))
         (inner (draw-block writer
                            '()
                            (draw-inclusive source 1 3)
                            (1+ (scope-depth scope))
                            (scope-slots scope))))
    (list (make-loop (format nil "for ~a in 1..~a" item many)
                     (cons (make-line "_ = ~a" item) inner)))))

(defun write-leave (writer scope)
  "A way out of the function, which ends all that the function holds."
  (let ((condition (draw-condition writer))
        (ending (append (mapcar #'make-finish (scope-owned scope))
                        (loop for name in (scope-own-slots scope)
                              collect (make-line "empty_all(out, ~a)" name))
                        (list (make-line "ret")))))
    (list (make-fork (format nil "when ~a" condition) "true" ending "false" '()))))

(defun use-pass (writer scope name made)
  (add-owned scope made)

  (list (if (is-chosen (writer-source writer) 0.4d0)
            (make-line "~a = ~a" made name)
            (make-line "~a = pass(~a)" made name))))

(defun use-box (writer scope name made)
  (let ((box (next-name writer "box")))
    ;; The number of the tag is taken, though no line holds its name.
    (next-name writer "tag")
    (add-owned scope made)

    (list (make-line "~a = Box { handle = ~a, tag = 1 }" box name)
          (make-fork (format nil "when ~a" box)
                     "Box { handle, tag }" (list (make-line "_ = tag") (make-finish "handle")))
          (make-new-handle made))))

(defun use-tuple (writer scope name made)
  (let* ((pair (next-name writer "pair"))
         (other (next-name writer "handle"))
         (first-name (next-name writer "first")))
    (add-owned scope made first-name)

    (list (make-new-handle other)
          (make-line "~a = (~a, ~a)" pair name other)
          (make-line "(~a, ~a) = ~a" made first-name pair))))

(defun use-maybe (writer name)
  (let* ((holder (next-name writer "maybe"))
         (inner (next-name writer "inner")))
    (list (make-line "~a: Maybe<Handle> = Some(~a)" holder name)
          (make-fork (format nil "when ~a" holder)
                     (format nil "Some(~a)" inner) (list (make-finish inner))
                     "Nothing" '()))))

(defun use-list (writer scope name made)
  (let* ((listed (next-name writer "list"))
         (other (next-name writer "handle"))
         (first-name (next-name writer "first")))
    (add-owned scope made first-name)

    (append (list (make-new-handle other)
                  (make-line "var ~a: [Handle; 2] = [~a, ~a]" listed name other))
            (when (is-chosen (writer-source writer) 0.6d0)
              (list (make-line "trade(~a[0], ~a[1])" listed listed)))
            (list (make-line "[~a, ~a] = ~a" made first-name listed)))))

(defun use-apply (writer scope name made)
  (let ((given (next-name writer "each")))
    (add-owned scope made)

    (let ((body (choose (writer-source writer)
                        (list (format nil "pass(~a)" given)
                              given
                              (format nil "exchange(world.kept[0], ~a)" given)
                              (format nil "apply(~a, (inner) -> pass(inner))" given)))))
      (list (make-line "~a = apply(~a, (~a) -> ~a)" made name given body)))))

(defun use-again (scope name made)
  (add-owned scope made)

  (list (make-line "var ~a = pass(~a)" made name)
        (make-finish made)
        (make-new-handle made)))

(defun use-slot (writer name)
  (let* ((source (writer-source writer))
         (slot (next-name writer "slot"))
         (start (list (make-line "var ~a: Slot = Held(~a)" slot name)))
         (middle (when (is-chosen source 0.5d0)
                   (let* ((old (next-name writer "old"))
                          (other (next-name writer "handle")))
                     (append (list (make-new-handle other)
                                   (make-line "~a = put(~a, ~a)" old slot other))
                             (draw-empty writer old))))))
    (append start middle (draw-empty writer slot))))

(defun use-choose (writer scope name made)
  (add-owned scope made)

  (let* ((other (next-name writer "handle"))
         (condition (draw-condition writer)))
    (list (make-new-handle other)
          (make-fork (format nil "~a = when ~a" made condition)
                     "true" (list (make-finish other) (make-line "~a" name))
                     "false" (list (make-finish name) (make-line "~a" other))))))

(defun use-store (writer name)
  (cons (make-line "store(out, world, ~a)" name)
        (when (is-chosen (writer-source writer) 0.5d0)
          (list (make-line "draw(out, world)")))))

(defun use-push (name)
  (list (make-fork "when length(world.list) < 6"
                   "true" (list (make-line "Bounded::append(world.list, ~a)" name))
                   "false" (list (make-finish name)))
        (make-fork "when length(world.list)"
                   "0" '()
                   "_" (list (make-line "finish(out, Bounded::take_last(world.list))")))))

(defun use-kept (writer scope name made)
  (add-owned scope made)

  (let ((place (choose (writer-source writer) '("0" "1" "n % 2"))))
    (list (make-line "~a = exchange(world.kept[~a], ~a)" made place name))))

(defun use-round (writer scope name)
  (add-owned scope name)

  (let* ((counter (next-name writer "at"))
         (other (next-name writer "old")))
    (list (make-loop
           (format nil "for ~a in 0..1" counter)
           (list (make-line "~a = exchange(world.kept[~a], make(out, world))" other counter)
                 (make-finish other))))))

(defun write-lent-twice (writer name depth slots)
  "A second lease on the handle, for the way that does not take the first."
  (let* ((second-name (next-name writer "lease"))
         (start (make-line "~a = begin(out, ~a)" second-name name))
         (inner (draw-block writer '() 1 (1+ depth) slots)))
    (append (list start)
            inner
            (list (make-line "_ = ~a.handle.lent" second-name)))))

(defun draw-lease (writer scope name made)
  "A lease on a handle, which its release gives back to the name of the handle."
  (let* ((source (writer-source writer))
         (lease (next-name writer "lease"))
         (start (make-line "~a = begin(out, ~a)" lease name))
         (depth (scope-depth scope))
         (way (choose source (if (< depth 3) '(:given :branch :both :loop) '(:given)))))
    (if (eq way :given)
        (progn
          (add-owned scope made)

          (list start (make-line "~a = end_lease(~a)" made lease)))
        (progn
          (add-owned scope name)

          (draw-lease-block writer way start lease name depth (scope-slots scope))))))

(defun draw-lease-block (writer way start lease name depth slots)
  "A lease that ends with its block, in a loop or in a branch."
  (let* ((source (writer-source writer))
         (look (make-line "Show::truth(out, ~a.handle.number > 1000)" lease))
         (further (draw-block writer '() (draw-inclusive source 0 2) (1+ depth) slots))
         (inner (list* start look further)))
    (if (eq way :loop)
        (let ((many (choose source '("1" "2" "(n % 3)"))))
          (list (make-loop (format nil "for _ in 1..~a" many) inner)))
        (let* ((other (when (eq way :both)
                        (write-lent-twice writer name depth slots)))
               (condition (draw-condition writer)))
          (list (make-fork (format nil "when ~a" condition) "true" inner "false" other))))))

(defun draw-use (writer scope)
  "Takes one of the handles and does something with it."
  (let* ((source (writer-source writer))
         (place (draw-below source (length (scope-owned scope))))
         (name (take-owned scope place))
         (way (choose source *uses*))
         (made (next-name writer "moved")))
    (ecase way
      (:pass (use-pass writer scope name made))
      (:box (use-box writer scope name made))
      (:tuple (use-tuple writer scope name made))
      (:maybe (use-maybe writer name))
      (:list (use-list writer scope name made))
      (:apply (use-apply writer scope name made))
      (:look (insert-owned scope place name)
             (list (make-line "Show::truth(out, look(~a) > 1000)" name)))
      (:choose (use-choose writer scope name made))
      (:again (use-again scope name made))
      (:slot (use-slot writer name))
      (:store (use-store writer name))
      (:push (use-push name))
      (:kept (use-kept writer scope name made))
      (:round (use-round writer scope name))
      (:lease (draw-lease writer scope name made)))))

(defun draw-act (writer scope)
  "The statements of one step of a block, which may be none."
  (let ((roll (draw-fraction (writer-source writer)))
        (owned (scope-owned scope))
        (slots (scope-slots scope))
        (depth (scope-depth scope)))
    (cond
      ((or (< roll 0.25d0) (and (null owned) (< roll 0.5d0))) (draw-new-handle writer scope))
      ((and (< roll 0.33d0) (< (length (scope-own-slots scope)) 2)) (draw-slot-array writer scope))
      ((and (< roll 0.40d0) slots) (draw-take-out writer scope))
      ((and (< roll 0.46d0) slots owned)
       (draw-put writer slots (take-any-owned writer scope)))
      ((and (< roll 0.62d0) (< depth 3)) (draw-branch writer scope))
      ((and (< roll 0.70d0) (< depth 2)) (draw-for writer scope))
      ((and (< roll 0.75d0) (scope-is-whole scope) (= depth 0)) (write-leave writer scope))
      (owned (draw-use writer scope))
      (t '()))))

(defun draw-play (writer)
  (let* ((source (writer-source writer))
         (name (next-name writer "play"))
         (takes (loop repeat (draw-inclusive source 0 2)
                      collect (next-name writer "given")))
         (statements (draw-block writer takes (draw-inclusive source 3 9) 0 '() t)))
    (make-play :name name
               :takes takes
               :body (make-arm :statements statements))))

(defun write-handles (seed)
  "A writer with the functions of the seed, whose draws go on from there."
  (let ((writer (make-writer :source (make-chance seed))))
    (setf (writer-functions writer)
          (loop repeat (draw-inclusive (writer-source writer) 1 3)
                collect (draw-play writer)))

    writer))
