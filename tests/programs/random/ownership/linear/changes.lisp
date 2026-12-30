;;;; Random changes to a program that moves handles, which may make it break the rules.

(defpackage :linear-changes
  (:use :cl :ves-base/seeded-random :statement-trees :linear-writer)
  (:import-from :ves-base/texts #:replace-text #:ends-with)
  (:export #:change-program))

(in-package :linear-changes)

(defparameter *ways-of-change*
  '(:drop :drop :double :later :earlier :branch :loop :name :name :copy-out :other-block :plain
    :extra :extra))

(defparameter *handle-starts* '("handle" "moved" "given" "old" "first" "inner" "lease")
  "How the names of handles and leases start.")

(defparameter *any-starts*
  (append *handle-starts* '("slot" "slots" "maybe" "box" "list" "pair")))

(defparameter *extra-lines*
  '("Bounded::clear(world.list)" "Bounded::shorten(world.list, 0)" "world.list = Bounded()"
    "world.kept[0] = world.kept[1]" "world.kept[1] = make(out, world)" "{made} = world.kept[0]"
    "{made} = world.kept" "{made} = world.kept[0..1]"
    "{made}: Maybe<Handle> = Some(world.kept[0])" "finish(out, world.kept[n % 2])"
    "trade(world.kept[0], world.kept[1])" "trade(world.kept[0], world.kept[0])"
    "each(world.kept, (one) -> finish(out, one))" "{made} = map(world.kept, (one) -> one)"
    "{made} = filter(world.kept, (one) -> one.number > 3)" "{made} = reversed(world.kept)"
    "{made} = make(out, world)" "_ = make(out, world)" "make(out, world)"
    "{made} = [make(out, world), make(out, world)]" "{made} = (make(out, world), 3)" "ret"
    "_ = {one}" "finish(out, {one})" "{made} = ({one}, {two})" "{made} = [{one}, {two}]"
    "{made} = Box { handle = {one}, tag = 2 }" "each(1..2, (_) -> finish(out, {one}))"
    "finish(out, apply({one}, (given) -> {two}))" "finish(out, apply({one}, (given) -> given))"
    "finish(out, apply({one}, (_) -> {two}))" "{made} = map(0..1, (_) -> {one})"
    "{made} = map(0..1, (_) -> pass({one}))" "_ = any(0..2, (_) -> look(pass({one})) > 3)"
    "finish(out, reduce(0..2, {one}, (total, _) -> {two}))" "{made} = begin(out, {one})"
    "var {made} = begin(out, {one})" "{one} = begin(out, {two})" "{one} = make(out, world)"
    "{one} = make(out, world)" "{made} = begin_one(out, {one}, {two})"
    "{made} = begin_one(out, make(out, world), {one})" "finish(out, end_lease({one}))"
    "finish(out, end_lease(begin(out, {one})))")
  "Lines that try to copy or lose a handle.")

(defun is-word-letter (letter)
  (or (alphanumericp letter) (char= letter #\_)))

(defun find-name-end (text place starts)
  "The end of a name such as moved_3 that starts at the place, or NIL."
  (loop for start in starts
        for mark = (+ place (length start))
        when (and (< (1+ mark) (length text))
                  (string= start text :start2 place :end2 mark)
                  (char= (char text mark) #\_)
                  (digit-char-p (char text (1+ mark))))
          return (or (position-if-not #'digit-char-p text :start (1+ mark))
                     (length text))))

(defun find-names (text starts)
  "All names of these starts, in their order, each as often as it stands there."
  (let ((place 0)
        (names '()))
    (loop while (< place (length text))
          do (let ((end (and (or (= place 0) (not (is-word-letter (char text (1- place)))))
                             (find-name-end text place starts))))
               (if end
                   (progn
                     (push (subseq text place end) names)
                     (setf place end))
                   (incf place))))

    (nreverse names)))

(defun is-whole-word (text place end)
  (and (or (= place 0) (not (is-word-letter (char text (1- place)))))
       (or (= end (length text)) (not (is-word-letter (char text end))))))

(defun replace-first-word (text old new)
  (loop for place = (search old text) then (search old text :start2 (1+ place))
        while place
        when (is-whole-word text place (+ place (length old)))
          return (concatenate 'string
                              (subseq text 0 place)
                              new
                              (subseq text (+ place (length old))))
        finally (return text)))

(defun list-sorted-names (body starts)
  "The names of these starts in the printed body, each once."
  (let ((text (with-output-to-string (stream)
                (print-arm-body (arm-statements body) 0 stream))))
    (sort (remove-duplicates (find-names text starts) :test #'string=) #'string<)))

(defun unwrap-take-out (text)
  "A take_out of a slot becomes the slot itself."
  (let ((place (search "take_out(" text)))
    (if (and place (ends-with ")" text))
        (concatenate 'string
                     (subseq text 0 place)
                     (subseq text (+ place (length "take_out(")) (1- (length text))))
        text)))

(defun unwrap-exchange (text)
  "An exchange with a kept handle becomes the kept handle itself."
  (let* ((place (search "exchange(world.kept[" text))
         (close (and place
                     (search "], " text :start2 (+ place (length "exchange(world.kept["))))))
    (if (and close (ends-with ")" text) (< (+ close 3) (length text)))
        (concatenate 'string
                     (subseq text 0 place)
                     (subseq text (+ place (length "exchange(")) (1+ close)))
        text)))

(defun unwrap-passes (text)
  "Each pass(name) becomes the name."
  (let ((start 0))
    (with-output-to-string (stream)
      (loop for place = (search "pass(" text :start2 start)
            for close = (and place (position #\) text :start (+ place (length "pass("))))
            while close
            do (write-string text stream :start start :end place)
               (write-string text stream :start (+ place (length "pass(")) :end close)
               (setf start (1+ close)))

      (write-string text stream :start start))))

(defun insert-statement (arm place statement)
  (let ((statements (arm-statements arm)))
    (setf (arm-statements arm)
          (append (subseq statements 0 place) (list statement) (nthcdr place statements)))))

(defun remove-statement (arm place)
  (let ((statements (arm-statements arm)))
    (setf (arm-statements arm)
          (append (subseq statements 0 place) (nthcdr (1+ place) statements)))))

(defun replace-statement (arm place statement)
  (remove-statement arm place)
  (insert-statement arm place statement))

(defun list-begun (arms)
  "Each statement that begins a lease, as a pair of its arm and its place."
  (loop for arm in arms
        append (loop for statement in (arm-statements arm)
                     for place from 0
                     when (search " = begin(out, " (statement-text statement))
                       collect (cons arm place))))

(defun find-lent-name (text)
  "What stands behind begin(out, in the line, without the last character."
  (let* ((start (+ (search "begin(out, " text) (length "begin(out, ")))
         (end (or (search "begin(out, " text :start2 start) (length text))))
    (subseq text start (1- end))))

(defun change-lease (arm place chooser)
  "Gives a lent name a new handle, or begins the lease with two handles."
  (let* ((statement (nth place (arm-statements arm)))
         (name (find-lent-name (statement-text statement)))
         (fresh "make(out, world)")
         (way (choose chooser '(:refill :refill :after :before)))
         (begun (format nil "begin(out, ~a)" name)))
    (case way
      (:refill
       (insert-statement arm
                         (draw-inclusive chooser (1+ place) (length (arm-statements arm)))
                         (make-line "~a = ~a" name fresh)))
      (t (setf (statement-text statement)
               (replace-text (statement-text statement)
                             begun
                             (if (eq way :after)
                                 (format nil "begin_one(out, ~a, ~a)" name fresh)
                                 (format nil "begin_one(out, ~a, ~a)" fresh name))))))))

(defun rename-one (chooser body statement)
  "Puts another name of the function in place of one of the statement."
  (let ((names (list-sorted-names body *any-starts*))
        (used (find-names (statement-text statement) *any-starts*)))
    (when (and names used)
      (let* ((old (choose chooser used))
             (new (choose chooser names)))
        (setf (statement-text statement)
              (replace-first-word (statement-text statement) old new))))))

(defun copy-out (chooser statement)
  "Reads what the statement would take."
  (let* ((text (unwrap-exchange (unwrap-take-out (statement-text statement))))
         (read (choose chooser '("world.list[0]" "world.kept[0]"))))
    (setf (statement-text statement)
          (replace-text text "Bounded::take_last(world.list)" read))))

(defun fill-extra-line (template made one two)
  (replace-text (replace-text (replace-text template "{made}" made) "{one}" one) "{two}" two))

(defun add-extra-line (writer chooser body arm)
  (let* ((made (next-name writer "extra"))
         (names (or (list-sorted-names body *handle-starts*) '("handle")))
         (one (choose chooser names))
         (two (choose chooser names))
         (place (draw-inclusive chooser 0 (length (arm-statements arm))))
         (template (choose chooser *extra-lines*)))
    (insert-statement arm place (make-line "~a" (fill-extra-line template made one two)))))

(defun move-to-other-block (chooser body arm place)
  (let ((statement (nth place (arm-statements arm))))
    (remove-statement arm place)

    (let ((target (choose chooser (list-arms body))))
      (setf (arm-statements target) (append (arm-statements target) (list statement))))))

(defun move-statement (chooser arm place way)
  "Doubles the statement, or moves it to a later or an earlier place of its block."
  (let ((statement (nth place (arm-statements arm))))
    (unless (eq way :double)
      (remove-statement arm place))

    (insert-statement arm
                      (case way
                        (:double (draw-inclusive chooser (1+ place) (length (arm-statements arm))))
                        (:later (draw-inclusive chooser place (length (arm-statements arm))))
                        (t (draw-inclusive chooser 0 place)))
                      (if (eq way :double)
                          (copy-whole-statement statement)
                          statement))))

(defun wrap-statement (writer chooser arm place way)
  "Puts the statement in a branch or in a loop."
  (let ((statement (nth place (arm-statements arm))))
    (replace-statement
     arm
     place
     (if (eq way :branch)
         (make-fork (format nil "when ~a" (draw-condition writer))
                    "true" (list statement)
                    "false" '())
         (make-loop (format nil "for _ in 1..~a" (choose chooser '("1" "2" "(n % 3)")))
                    (list statement))))))

(defun make-change (way writer chooser body arm place)
  (let ((statement (nth place (arm-statements arm))))
    (ecase way
      (:drop (remove-statement arm place))
      ((:double :later :earlier) (move-statement chooser arm place way))
      ((:branch :loop) (wrap-statement writer chooser arm place way))
      (:other-block (move-to-other-block chooser body arm place))
      (:name (rename-one chooser body statement))
      (:copy-out (copy-out chooser statement))
      (:extra (add-extra-line writer chooser body arm))
      (:plain (setf (statement-text statement) (unwrap-passes (statement-text statement)))))))

(defun change-program (writer chooser)
  "Makes one random change to a function of the program."
  (let* ((body (play-body (choose chooser (writer-functions writer))))
         (arms (remove-if-not #'arm-statements (list-arms body))))
    (when arms
      (let* ((arm (choose chooser arms))
             (place (draw-below chooser (length (arm-statements arm))))
             (way (choose chooser *ways-of-change*))
             (begun (list-begun arms)))
        (if (and begun (< (draw-fraction chooser) 0.3d0))
            (destructuring-bind (lent-arm . lent-place) (choose chooser begun)
              (change-lease lent-arm lent-place chooser))
            (make-change way writer chooser body arm place))))))
