;;;; Random programs with linear values in the names of one function. The compiler may refuse one.

(defpackage :owners
  (:use :cl :ves-base/seeded-random :more-random :routines)
  (:export #:*helpers* #:write-program))

(in-package :owners)

(defparameter *helpers* "type Ticket: record {
    number: u32
} $ {
    linear
}

type Pair: record {
    one: Ticket
    two: Ticket
} $ {
    linear
}

make(number: u32) = Ticket {
    Log::info(\"made {number}\")
    Ticket { number = number }
}

drop(take ticket: Ticket) = none {
    Ticket { number } = ticket
    Log::info(\"dropped {number}\")
}

pass(take ticket: Ticket) = Ticket -> ticket

newer(take old: Ticket, take next: Ticket) = Ticket {
    drop(old)
    next
}

both(take one: Ticket, take two: Ticket) = none {
    drop(one)
    drop(two)
}

split(take pair: Pair) = none {
    Pair { one, two } = pair
    both(one, two)
}

spend(take ticket: Ticket) = bool {
    drop(ticket)
    true
}

look(ticket: Ticket) = u32 -> ticket.number

keep(flag: bool) = none -> Log::info(\"flag {flag}\")

empty(take held: Maybe<Ticket>) = none {
    when held {
        Some(ticket) -> drop(ticket)
        Nothing -> none
    }
}

put(change list: Bounded<Ticket, 4>, take ticket: Ticket) = none {
    when length(list) < 4 {
        true -> Bounded::append(list, ticket)
        false -> drop(ticket)
    }
}

drain(take list: Bounded<Ticket, 4>) = none {
    var own: Bounded<Ticket, 4> = list
    for _ in 0..4 {
        when length(own) {
            0 -> ret
            _ -> drop(Bounded::take_last(own))
        }
    }

    Linux::exit(4)
}

run(act: () -> none) = none -> act()

maybe(flag: bool, act: () -> none) = none {
    when flag {
        true -> act()
        false -> none
    }
}

")

(defparameter *trial* "trial(flag: bool) = none {
    keep(flag)
")

(defparameter *main* "
}

reactor Main {
    var flag: bool = true

    on start {
        trial(flag)
        flag = false
        trial(flag)
        Linux::exit(0)
    }
}
")

(defparameter *mended-kinds* '("ticket" "maybe" "pile" "couple"))

(defstruct writer
  source
  careless-share
  (ticket-count 0)
  (name-count 0))

(defstruct held
  name
  kind
  is-var
  (is-full t))

(defstruct scope
  (names '()))

(defstruct block-of-code
  lines
  scope)

(defun find-held (scope name)
  (find name (scope-names scope) :key #'held-name :test #'string=))

(defun is-full-in (scope name)
  (held-is-full (find-held scope name)))

(defun add-held (scope held)
  (setf (scope-names scope) (append (scope-names scope) (list held)))

  held)

(defun copy-names (scope)
  (make-scope :names (mapcar #'copy-held (scope-names scope))))

(defun make-name (writer kind)
  (format nil "~a_~d" kind (incf (writer-name-count writer))))

(defun make-ticket (writer)
  (format nil "make(~d)" (incf (writer-ticket-count writer))))

(defun is-careless (writer &optional (part 1d0))
  "Now and then a ticket is used twice or forgotten."
  (is-chosen (writer-source writer) (* (writer-careless-share writer) part)))

(defun fits (writer held kind needs-var is-full)
  (and (string= (held-kind held) kind)
       (or (held-is-var held) (not needs-var))
       (or (eq (held-is-full held) is-full) (is-careless writer))))

(defun choose-held (writer scope kind &key needs-var (is-full t))
  "A name of a kind that is full or empty as asked, or by a slip any name of the kind."
  (let ((fitting (loop for held in (scope-names scope)
                       when (fits writer held kind needs-var is-full)
                         collect held)))
    (when fitting
      (choose (writer-source writer) fitting))))

(defun take-part-of-pair (writer scope)
  (let ((pair (choose-held writer scope "pair")))
    (when pair
      (let* ((part (choose-one-of (writer-source writer) "one" "two"))
             (name (format nil "~a.~a" (held-name pair) part))
             (held (or (find-held scope name)
                       (add-held scope (make-held :name name :kind "part")))))
        (when (or (held-is-full held) (is-careless writer))
          (setf (held-is-full held) nil)

          name)))))

(defun take-ticket (writer scope is-passed)
  (let ((held (choose-held writer scope "ticket")))
    (when held
      (setf (held-is-full held) nil)

      (if is-passed
          (format nil "pass(~a)" (held-name held))
          (held-name held)))))

(defun write-value (writer scope &optional (depth 0))
  "An expression that gives a ticket away."
  (let* ((way (draw-fraction (writer-source writer)))
         (is-shallow (< depth 2)))
    (or (and (< way 0.45d0)
             (take-ticket writer scope (>= way 0.35d0)))
        (and is-shallow
             (< way 0.55d0)
             (format nil "pass(~a)" (write-value writer scope (1+ depth))))
        (and is-shallow
             (< way 0.63d0)
             (let* ((old (write-value writer scope (1+ depth)))
                    (next (write-value writer scope (1+ depth))))
               (format nil "newer(~a, ~a)" old next)))
        (and (< way 0.72d0)
             (take-part-of-pair writer scope))
        (make-ticket writer))))

(defun write-two-values (writer scope)
  (let* ((one (write-value writer scope))
         (two (write-value writer scope)))
    (list one two)))

(defun end-ticket (writer name)
  (list (choose-one-of (writer-source writer)
                       (format nil "drop(~a)" name)
                       (format nil "drop(pass(~a))" name))))

(defun end-maybe (writer name)
  (let ((inner (make-name writer "inner")))
    (choose-one-of (writer-source writer)
                   (list (format nil "when ~a {" name)
                         (format nil "    Some(~a) -> drop(~a)" inner inner)
                         "    Nothing -> none"
                         "}")
                   (list (format nil "empty(~a)" name)))))

(defun end-couple (writer name)
  (let* ((one (make-name writer "inner"))
         (two (make-name writer "inner")))
    (list (format nil "[~a, ~a] = ~a" one two name)
          (format nil "both(~a, ~a)" one two))))

(defun end-pair (scope name)
  (let ((parts-left (loop for part in '("one" "two")
                          for part-name = (format nil "~a.~a" name part)
                          for held = (find-held scope part-name)
                          when (or (null held) (held-is-full held))
                            collect part-name)))
    (if (= (length parts-left) 2)
        (list (format nil "split(~a)" name))
        (loop for part-name in parts-left
              collect (format nil "drop(~a)" part-name)))))

(defun needs-no-end (writer held)
  (or (string= (held-kind held) "part")
      (not (held-is-full held))
      (is-careless writer 0.5d0)))

(defun end-held (writer scope name)
  "The lines that end what a name holds."
  (let ((held (find-held scope name)))
    (when (needs-no-end writer held)
      (return-from end-held '()))

    (setf (held-is-full held) nil)

    (let ((kind (held-kind held)))
      (cond
        ((string= kind "ticket") (end-ticket writer name))
        ((string= kind "maybe") (end-maybe writer name))
        ((string= kind "pile") (list (format nil "drain(~a)" name)))
        ((string= kind "couple") (end-couple writer name))
        (t (end-pair scope name))))))

(defun list-own-names (inner scope)
  "The names of a block that do not stand outside it."
  (loop for held in (scope-names inner)
        unless (find-held scope (held-name held))
          collect (held-name held)))

(defun write-block (writer scope depth)
  "The lines of a block, and the names outside it as the block leaves them."
  (let* ((inner (copy-names scope))
         (lines (loop repeat (draw-range (writer-source writer) 1 4)
                      append (write-statement writer inner depth)))
         (ends (loop for name in (list-own-names inner scope)
                     append (end-held writer inner name))))
    (make-block-of-code :lines (append lines ends) :scope inner)))

(defun end-in-block (writer block name)
  (setf (block-of-code-lines block)
        (append (block-of-code-lines block)
                (end-held writer (block-of-code-scope block) name))))

(defun mend-blocks (writer blocks held)
  "Ends a name in the one of two rows that leaves it full, for most of the names."
  (let* ((name (held-name held))
         (full-blocks (remove-if-not (lambda (block)
                                       (is-full-in (block-of-code-scope block) name))
                                     blocks))
         (is-mended (is-chosen (writer-source writer) 0.65d0)))
    (when (and is-mended
               (= (length full-blocks) 1)
               (member (held-kind held) *mended-kinds* :test #'string=))
      (end-in-block writer (first full-blocks) name))))

(defun keep-taken-parts (scope inner)
  "A part of a pair that a row took is gone behind the rows as well."
  (dolist (name (list-own-names inner scope))
    (when (find #\. name)
      (add-held scope (make-held :name name :kind "part" :is-full nil)))))

(defun print-block (lines depth)
  (indent-lines (or lines '("none")) depth))

(defun write-rows (writer scope depth)
  (let* ((first-block (write-block writer scope (1+ depth)))
         (second-block (write-block writer scope (1+ depth)))
         (blocks (list first-block second-block)))
    (dolist (held (scope-names scope))
      (mend-blocks writer blocks held)
      (setf (held-is-full held)
            (loop for block in blocks
                  always (is-full-in (block-of-code-scope block) (held-name held)))))

    (dolist (block blocks)
      (keep-taken-parts scope (block-of-code-scope block)))

    (list (format nil "when ~a {" (choose-one-of (writer-source writer) "flag" "not flag"))
          "    true -> {"
          (print-block (block-of-code-lines first-block) 2)
          "    }"
          "    false -> {"
          (print-block (block-of-code-lines second-block) 2)
          "    }"
          "}")))

(defun write-loop (writer scope depth)
  (let* ((block (write-block writer scope (1+ depth)))
         (last-round (draw-below (writer-source writer) 3)))
    (dolist (held (scope-names scope))
      (setf (held-is-full held) (is-full-in (block-of-code-scope block) (held-name held))))

    (list (format nil "for _ in 0..~d {" last-round)
          (print-block (block-of-code-lines block) 1)
          "}")))

(defun keep-value (writer scope kind is-var &rest lines)
  "Lines that make a name of a kind. Each ~a in them stands for the name."
  (let ((name (make-name writer kind)))
    (add-held scope (make-held :name name :kind kind :is-var is-var))

    (loop for line in lines
          collect (format nil line name))))

(defun fill-var (writer scope)
  (let ((held (choose-held writer scope "ticket" :needs-var t :is-full nil)))
    (when held
      (let ((given (write-value writer scope)))
        (setf (held-is-full held) t)

        (list (format nil "~a = ~a" (held-name held) given))))))

(defun exchange-var (writer scope)
  (let ((held (choose-held writer scope "ticket" :needs-var t)))
    (when held
      (let ((given (write-value writer scope)))
        (setf (held-is-full held) t)

        (keep-value writer
                    scope
                    "ticket"
                    nil
                    (format nil "~~a = exchange(~a, ~a)" (held-name held) given))))))

(defun end-some-name (writer scope)
  (let* ((kind (choose-one-of (writer-source writer) "ticket" "maybe" "pair"))
         (held (choose-held writer scope kind)))
    (when held
      (end-held writer scope (held-name held)))))

(defun end-two-values (writer scope)
  (list (format nil "both(~{~a~^, ~})" (write-two-values writer scope))))

(defun keep-ticket (writer scope is-var)
  (let ((given (write-value writer scope)))
    (keep-value writer
                scope
                "ticket"
                is-var
                (format nil (if is-var "var ~~a: Ticket = ~a" "~~a = ~a") given))))

(defun keep-pair (writer scope)
  (destructuring-bind (one two) (write-two-values writer scope)
    (keep-value writer
                scope
                "pair"
                nil
                (format nil "~~a = Pair { one = ~a, two = ~a }" one two))))

(defun keep-maybe (writer scope)
  (let ((given (write-value writer scope)))
    (keep-value writer
                scope
                "maybe"
                nil
                (format nil "~~a: Maybe<Ticket> = Some(~a)" given))))

(defun keep-couple (writer scope)
  (destructuring-bind (one two) (write-two-values writer scope)
    (keep-value writer scope "couple" nil (format nil "~~a = [~a, ~a]" one two))))

(defun keep-pile (writer scope)
  (let ((given (write-value writer scope)))
    (keep-value writer
                scope
                "pile"
                t
                "var ~a: Bounded<Ticket, 4> = Bounded()"
                (format nil "Bounded::append(~~a, ~a)" given))))

(defun spend-in-test (writer scope)
  (let* ((asked (choose-one-of (writer-source writer) "flag and" "flag or" "flag =="))
         (answer (make-name writer "answer")))
    (list (format nil "~a = ~a spend(~a)" answer asked (write-value writer scope))
          (format nil "keep(~a)" answer))))

(defun drop-in-lambda (writer scope)
  (let ((given (write-value writer scope)))
    (list (format nil
                  (choose-one-of (writer-source writer)
                                 "run(() -> drop(~a))"
                                 "each(0..0, (_) -> drop(~a))"
                                 "maybe(flag, () -> drop(~a))")
                  given))))

(defun pass-through-reduce (writer scope)
  (let ((given (write-value writer scope)))
    (keep-value writer
                scope
                "ticket"
                nil
                (format nil "~~a = reduce(0..1, ~a, (total, _) -> pass(total))" given))))

(defun write-statement (writer scope depth)
  (let ((way (draw-below (writer-source writer) 23))
        (may-nest (< depth 3)))
    (cond
      ((< way 4) (keep-ticket writer scope nil))
      ((= way 4) (keep-ticket writer scope t))
      ((<= way 6) (fill-var writer scope))
      ((= way 7) (exchange-var writer scope))
      ((= way 8) (end-some-name writer scope))
      ((= way 9) (end-two-values writer scope))
      ((= way 10) (keep-pair writer scope))
      ((= way 11) (keep-maybe writer scope))
      ((= way 12) (keep-couple writer scope))
      ((= way 13) (keep-pile writer scope))
      ((= way 17) (spend-in-test writer scope))
      ((= way 18) (drop-in-lambda writer scope))
      ((and may-nest (= way 16)) (write-loop writer scope depth))
      ((and may-nest (/= way 19)) (write-rows writer scope depth))
      (t (pass-through-reduce writer scope)))))

(defun write-body (writer)
  (let* ((scope (make-scope))
         (lines (loop repeat (draw-range (writer-source writer) 3 11)
                      append (write-statement writer scope 0)))
         (names (mapcar #'held-name (scope-names scope)))
         (ends (loop for name in names
                     append (end-held writer scope name))))
    (print-block (append lines ends) 1)))

(defun count-tickets (lines word)
  "How often each ticket stands behind the word."
  (let ((counts (make-hash-table :test #'equal))
        (start (format nil "~a " word)))
    (dolist (line lines)
      (when (eql (mismatch start line) (length start))
        (incf (gethash (subseq line (length start)) counts 0))))

    counts))

(defun list-surplus (counts others)
  "The tickets that stand more often in the first counts than in the others."
  (sort (loop for ticket being the hash-keys of counts using (hash-value count)
              when (> count (gethash ticket others 0))
                collect ticket)
        #'string<))

(defun judge-lines (lines)
  "Each ticket that was made has to end exactly once. Gives what is wrong, or nothing."
  (let* ((made (count-tickets lines "made"))
         (dropped (count-tickets lines "dropped"))
         (lost (list-surplus made dropped))
         (doubled (list-surplus dropped made)))
    (when (or lost doubled)
      (format nil "never ended: ~{~a~^ ~}, ended twice: ~{~a~^ ~}" lost doubled))))

(defun write-program (seed)
  (let* ((source (make-chance seed))
         (careless-share (choose-one-of source 0d0 0.03d0 0.06d0 0.1d0))
         (writer (make-writer :source source :careless-share careless-share)))
    (make-program :text (concatenate 'string *helpers* *trial* (write-body writer) *main*)
                  :judge #'judge-lines)))
