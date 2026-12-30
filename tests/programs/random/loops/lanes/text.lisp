;;;; The text in Ves of the loops and programs for the vector lanes.

(defpackage :lanes-text
  (:use :cl :ves-base :word-model :lanes-nodes)
  (:export #:print-loop #:print-lane-program))

(in-package :lanes-text)

(defun name-list (kind)
  (format nil "list_~a" kind))

(defun print-index (start distance)
  (let ((away (- distance start)))
    (cond
      ((zerop away) "i")
      ((plusp away) (format nil "i + ~d" away))
      (t (format nil "i - ~d" (- away))))))

(defun print-number (value)
  (if (>= value 0)
      (format nil "~d" value)
      (format nil "(0 - ~d)" (- value))))

(defun print-operator (one word two kind)
  "A result of +%, -% or *% goes into a wider type only through as (V0507)."
  (let ((text (format nil "(~a ~a ~a)" one word two)))
    (if (and (member word '("+%" "-%" "*%") :test #'string=)
             (< (find-width kind) 64))
        (format nil "(~a as ~a)" text kind)
        text)))

(defun print-operation (word kind shown)
  (destructuring-bind (one &optional two three four) shown
    (cond
      ((string= word "wrap") (format nil "wrap(~a, ~a)" one kind))
      ((string= word "clamp") (format nil "clamp(~a, ~a)" one kind))
      ((string= word "moved by") (format nil "(~a ~a (wrap(~a, u8) & ~a))" one two three four))
      ((string= word "product") (format nil "wrap(~a * ~a, ~a)" one two kind))
      ((or (string= word "min") (string= word "max")) (format nil "~a([~a, ~a])" word one two))
      ((string= word "test") (format nil "~a ~a ~a" two one three))
      (t (print-operator one word two kind)))))

(defun print-node (node start)
  (let ((word (node-word node))
        (kind (node-kind node))
        (parts (node-parts node)))
    (cond
      ((string= word "name") (first parts))
      ((string= word "number") (print-number (first parts)))
      ((string= word "item")
       (format nil "~a[~a]" (name-list kind) (print-index start (first parts))))
      ((string= word "counter") (format nil "wrap(i, ~a)" kind))
      (t (print-operation word
                          kind
                          (loop for part in parts
                                collect (if (node-p part)
                                            (print-node part start)
                                            part)))))))

(defun print-when (name test new indent)
  (format nil "~a~a = when ~a {~%~a    true -> ~a~%~a    false -> ~a~%~a}~%~%"
          indent name test indent new indent name indent))

(defun name-of (name-node)
  (first (node-parts name-node)))

(defun list-given (index loop-made)
  "The parameters of the function of a loop."
  (let ((dots (if (lane-loop-part-from loop-made) ".." ""))
        (store (lane-loop-store loop-made))
        (moved (lane-loop-moved loop-made)))
    (append (loop for kind in (list-loop-lists loop-made)
                  collect (format nil "~a: [~a; ~a~d]" (name-list kind) kind dots *list-size*))
            (when store
              (list (format nil "change made: [~a; ~d]" (store-kind store) *list-size*)))
            (when moved
              (list (format nil "change held: [~a; ~d]" (move-kind moved) *list-size*)))
            (list (format nil "x: ~a" (lane-loop-x-kind loop-made)))
            (when (lane-loop-is-given loop-made)
              (list (format nil "rounds: Rounds~d" index))))))

(defun print-signature (stream index loop-made)
  (when (lane-loop-is-given loop-made)
    (format stream "type Rounds~d: usize ? 1..~d~%~%" index (count-most-rounds loop-made)))

  (format stream "loop~d(~%~{    ~a,~%~}) = u64 {~%" index (list-given index loop-made))

  (unless (member "x" (loop for node in (list-loop-nodes loop-made)
                            append (list-read-names node))
                  :test #'string=)
    (format stream "    _ = x~%")))

(defun print-declarations (stream loop-made)
  (dolist (total (lane-loop-totals loop-made))
    (let ((name (total-name total)))
      (format stream "    var ~a: ~a = ~a~%"
              (name-of name)
              (node-kind name)
              (print-node (total-first total) (lane-loop-start loop-made)))))

  (dotimes (index (lane-loop-kept loop-made))
    (format stream "    kept~d: u64 = Atomic::read(hidden) + ~d~%" index (1+ index))))

(defun is-counting-loop (loop-made)
  "Whether the loop needs a name for its counter."
  (let ((inside (append (mapcar #'local-made (lane-loop-locals loop-made))
                        (loop for total in (lane-loop-totals loop-made)
                              when (total-test total)
                                collect (total-test total)
                              collect (total-new total)))))
    (or (lane-loop-store loop-made)
        (lane-loop-moved loop-made)
        (some #'reads-counter inside))))

(defun print-head-of-rounds (stream loop-made)
  (let* ((start (lane-loop-start loop-made))
         (end (if (lane-loop-is-given loop-made)
                  (format nil "(~d + rounds - 1)" start)
                  (format nil "~d" (+ start (count-most-rounds loop-made) -1)))))
    (format stream "    for ~a in ~d..~a {~%"
            (if (is-counting-loop loop-made) "i" "_")
            start
            end)))

(defun print-steps (stream loop-made)
  (let ((start (lane-loop-start loop-made)))
    (dolist (local (lane-loop-locals loop-made))
      (let ((name (local-name local)))
        (format stream "        ~a: ~a = ~a~%"
                (name-of name)
                (node-kind name)
                (print-node (local-made local) start))))

    (dolist (total (lane-loop-totals loop-made))
      (let ((name (name-of (total-name total)))
            (new (print-node (total-new total) start)))
        (if (total-test total)
            (write-string (print-when name (print-node (total-test total) start) new "        ")
                          stream)
            (format stream "        ~a = ~a~%" name new))))))

(defun print-writes (stream loop-made)
  (let ((start (lane-loop-start loop-made))
        (store (lane-loop-store loop-made))
        (moved (lane-loop-moved loop-made)))
    (when store
      (format stream "        made[~a] = ~a~%"
              (print-index start (store-distance store))
              (print-node (store-made store) start)))

    (when moved
      (format stream "        old: ~a = held[~a]~%"
              (move-kind moved)
              (print-index start (move-before moved)))
      (format stream "        held[~a] = ~a~%"
              (print-index start (move-after moved))
              (print-node (move-made moved) start)))))

(defun print-search (stream search)
  (let* ((some-items (format nil "~a[~d..~d]"
                             (name-list (search-kind search))
                             (search-first search)
                             (search-last search)))
         (found (format nil "~a(~a, (item) -> item ~a ~a)"
                        (search-word search)
                        some-items
                        (search-mark search)
                        (print-number (search-value search))))
         (counted (if (string= (search-word search) "count")
                      found
                      (format nil "bits(~a, u8)" found))))
    (format stream "    result = (result *% ~d) +% wrap(~a, u64)~%" *factor* counted)))

(defun print-result (stream loop-made)
  "What follows the rounds: one number of all that the loop made."
  (format stream "    }~%~%    var result: u64 = 7~%")

  (dolist (total (lane-loop-totals loop-made))
    (format stream "    result = (result *% ~d) +% wrap(~a, u64)~%"
            *factor* (name-of (total-name total))))

  (loop for name in '("made" "held")
        for place in (list (lane-loop-store loop-made) (lane-loop-moved loop-made))
        when place
          do (format stream "    result = reduce(~a, result, ~
                             (sum, item) -> (sum *% 31) +% wrap(item, u64))~%"
                     name))

  (dotimes (index (lane-loop-kept loop-made))
    (format stream "    result = (result *% 31) +% kept~d~%" index))

  (when (lane-loop-search loop-made)
    (print-search stream (lane-loop-search loop-made)))

  (format stream "    result~%}~%~%"))

(defun print-loop (index loop-made)
  (with-output-to-string (stream)
    (print-signature stream index loop-made)
    (print-declarations stream loop-made)
    (print-head-of-rounds stream loop-made)
    (print-steps stream loop-made)
    (print-writes stream loop-made)
    (print-result stream loop-made)))

(defun print-fill (kind fill)
  "The function that fills the lists of one type."
  (let ((value (cond
                 ((string= fill "any bits") "mixed")
                 ((string= fill "small") "mixed & 3")
                 (t (format nil "edges_~a[wrap(mixed >> 40, usize) & 3]" kind)))))
    (format nil "~@[~a~]filled_~a(seed: u64) = [~a; ~d] {
    for i in 0..~d, collect {
        first: u64 = (seed +% wrap(i, u64)) *% ~d
        mixed: u64 = first ^ (first >> 29)
        wrap(~a, ~a)
    }
}

"
            (when (string= fill "ends")
              (format nil "edges_~a: [u64; 4] = [~{~d~^, ~}]~%~%" kind (list-edge-values kind)))
            kind kind *list-size* (1- *list-size*) *step* value kind)))

(defun list-program-lists (program)
  "The types of the lists that loops read, and the types of those that they change."
  (let* ((loops (lane-program-loops program))
         (read-kinds (loop for loop-made in loops
                           append (list-loop-lists loop-made)))
         (changed (loop for loop-made in loops
                        when (lane-loop-store loop-made)
                          collect (store-kind (lane-loop-store loop-made))
                        when (lane-loop-moved loop-made)
                          collect (move-kind (lane-loop-moved loop-made)))))
    (flet ((tidy-kinds (kinds)
             (sort (remove-duplicates kinds :test #'string=) #'string<)))
      (values (tidy-kinds read-kinds) (tidy-kinds (append read-kinds changed))))))

(defun list-call-arguments (stream loop-made call-number seed rounds)
  "Writes the lists that a call changes, and gives what the call is given."
  (let ((part-from (lane-loop-part-from loop-made))
        (store (lane-loop-store loop-made))
        (moved (lane-loop-moved loop-made))
        (given (mapcar #'name-list (list-loop-lists loop-made))))
    (when part-from
      (setf given (loop for one in given
                        collect (format nil "~a[~d..~d]" one part-from (1- *list-size*)))))

    (when store
      (format stream "        var made~d = filled_~a(zero +% ~d)~%"
              call-number (store-kind store) seed))

    (when moved
      (format stream "        var held~d = filled_~a(zero +% ~d)~%"
              call-number (move-kind moved) (+ seed 5)))

    (append given
            (when store
              (list (format nil "made~d" call-number)))
            (when moved
              (list (format nil "held~d" call-number)))
            (list (format nil "wrap(zero +% ~d, ~a)"
                          (find-given-x seed)
                          (lane-loop-x-kind loop-made)))
            (when (lane-loop-is-given loop-made)
              (list (format nil "~d" rounds))))))

(defun print-calls (stream program is-board)
  (let ((call-number 0))
    (loop for loop-made in (lane-program-loops program)
          for index from 0
          do (loop for (rounds . seed) in (list-calls loop-made)
                   do (let ((given (list-call-arguments stream loop-made call-number seed rounds)))
                        (format stream "        shown~d = loop~d(~{~a~^, ~})~%"
                                call-number index given)

                        (if is-board
                            (format stream "        Log::info(\"{shown~d}\")~%" call-number)
                            (format stream "        Show::unsigned(out, shown~d)~%" call-number))

                        (incf call-number))))))

(defun print-reactor (stream program read-kinds is-board)
  (format stream "reactor Main {~%")

  (unless is-board
    (format stream "    owns out: Stdout = stdout~%    owns given: Arguments = arguments~%"))

  (format stream "~%    on start {~%        zero = ~a~%"
          (if is-board "wrap(Atomic::read(hidden), u64)" "Show::argument(given, 1)"))

  (dolist (kind read-kinds)
    (format stream "        ~a = filled_~a(zero +% 1)~%" (name-list kind) kind))

  (print-calls stream program is-board)

  (format stream "        ~a::exit(0)~%    }~%}~%" (if is-board "Bare" "Linux")))

(defun print-lane-program (program is-board)
  (multiple-value-bind (read-kinds all-kinds) (list-program-lists program)
    (with-output-to-string (stream)
      (unless is-board
        (format stream "use Show~%~%"))

      (format stream "hidden: atomic u32 = 0~%~%")

      (dolist (kind all-kinds)
        (write-string (print-fill kind (find-fill (lane-program-fills program) kind)) stream))

      (loop for loop-made in (lane-program-loops program)
            for index from 0
            do (write-string (print-loop index loop-made) stream))

      (print-reactor stream program read-kinds is-board))))
