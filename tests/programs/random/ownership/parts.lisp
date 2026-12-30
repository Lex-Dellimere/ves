;;;; Random programs that take linear values out of slots in parts and fill them again.

(defpackage :parts
  (:use :cl :ves-base/seeded-random :more-random :routines)
  (:export #:write-program))

(in-package :parts)

(defparameter *trial* "end_one(take held: Maybe<Ticket>) = none {
    when held {
        Some(ticket) -> drop(ticket)
        Nothing -> none
    }
}

end_two(take held: Maybe<(Ticket, Ticket)>) = none {
    when held {
        Some((one, two)) -> both(one, two)
        Nothing -> none
    }
}

trial(
    flag: bool,
    change slot: Maybe<Ticket>,
    change duo: Maybe<(Ticket, Ticket)>,
    change pair: Pair,
) = none {
    keep(flag)
")

(defparameter *main* "
}

reactor Main {
    var flag: bool = true
    var slot: Maybe<Ticket> = Nothing
    var duo: Maybe<(Ticket, Ticket)> = Nothing
    var pair: Pair = Pair { one = Ticket { number = 9001 }, two = Ticket { number = 9002 } }

    on start {
        trial(flag, slot, duo, pair)
        flag = false
        trial(flag, slot, duo, pair)
        trial(flag, slot, duo, pair)
        end_one(exchange(slot, Nothing))
        end_two(exchange(duo, Nothing))
        split(exchange(pair, Pair { one = make(9003), two = make(9004) }))
        Linux::exit(0)
    }
}
")

(defparameter *tickets-that-stay* '("9003" "9004"))

(defparameter *tickets-given* '("9001" "9002"))

(defparameter *kinds* '("slot" "duo" "pair"))

(defstruct writer
  source
  careless-share
  (ticket-count 0)
  (name-count 0))

(defun make-name (writer kind)
  (format nil "~a_~d" kind (incf (writer-name-count writer))))

(defun make-ticket (writer)
  (let ((number (incf (writer-ticket-count writer))))
    (format nil
            (choose-one-of (writer-source writer) "make(~d)" "make(~d)" "pass(make(~d))")
            number)))

(defun is-careless (writer)
  (is-chosen (writer-source writer) (writer-careless-share writer)))

(defun make-two-tickets (writer)
  (let* ((one (make-ticket writer))
         (two (make-ticket writer)))
    (list one two)))

(defun fill-kind (writer kind)
  "An expression that fills a slot of the kind."
  (cond
    ((string= kind "slot") (format nil "Some(~a)" (make-ticket writer)))
    ((string= kind "duo") (format nil "Some((~{~a~^, ~}))" (make-two-tickets writer)))
    (t (format nil "Pair { one = ~{~a~^, two = ~} }" (make-two-tickets writer)))))

(defun end-names (writer names)
  "Lines that end the tickets of some names, but for a slip."
  (let* ((source (writer-source writer))
         (kept-names (loop for name in names
                           unless (is-careless writer)
                             collect name))
         (mixed-names (shuffle source kept-names)))
    (if (and (= (length mixed-names) 2) (is-chosen source 0.3d0))
        (list (format nil "both(~{~a~^, ~})" mixed-names))
        (loop for name in mixed-names
              collect (choose-one-of source
                                     (format nil "drop(~a)" name)
                                     (format nil "drop(pass(~a))" name))))))

(defun refill (writer name kind)
  (cond
    ((is-careless writer) '())
    ((and (string/= kind "pair") (is-chosen (writer-source writer) 0.4d0))
     (list (format nil "~a = Nothing" name)))
    (t (list (format nil "~a = ~a" name (fill-kind writer kind))))))

(defun print-row (pattern lines)
  (list (format nil "    ~a -> {" pattern)
        (indent-lines (or lines '("none")) 2)
        "    }"))

(defun print-guarded-rows (pattern lines)
  (append (print-row (format nil "~a if flag" pattern) lines)
          (print-row "Some(_) if not flag" '("none"))))

(defun end-and-refill (writer ended-names name kind)
  (let* ((ends (end-names writer ended-names))
         (filling (refill writer name kind)))
    (append ends filling)))

(defun write-slot-rows (writer name)
  (let* ((one (make-name writer "one"))
         (pattern (format nil "Some(~a)" one)))
    (cond
      ((is-careless writer) (print-row "Some(_)" (refill writer name "slot")))
      ((is-chosen (writer-source writer) 0.3d0)
       (print-guarded-rows pattern (end-and-refill writer (list one) name "slot")))
      (t (print-row pattern (end-and-refill writer (list one) name "slot"))))))

(defun take-slot (writer name)
  (let* ((rows (write-slot-rows writer name))
         (filling (format nil "~a = ~a" name (fill-kind writer "slot")))
         (empty-line (choose-one-of (writer-source writer) "none" filling)))
    (append (list (format nil "when ~a {" name))
            rows
            (print-row "Nothing" (list empty-line))
            (list "}"))))

(defun replace-one-ticket (writer name one two)
  (let ((filling (format nil "~a = Some((~a, ~a))" name two (make-ticket writer))))
    (append (end-names writer (list one)) (list filling))))

(defun end-duo-and-refill (writer name names filling)
  (let ((again (when (is-careless writer)
                 (take-duo writer name))))
    (append (end-names writer names) again filling)))

(defun write-duo-rows (writer name)
  (let* ((one (make-name writer "one"))
         (two (make-name writer "two"))
         (names (list one two))
         (pattern (format nil "Some((~a, ~a))" one two))
         (is-perfect (zerop (writer-careless-share writer)))
         (way (draw-below (writer-source writer) 6))
         (filling (refill writer name "duo")))
    (cond
      ((= way 0)
       (print-row pattern (list (format nil "~a = Some((~a, ~a))" name two one))))
      ((= way 1)
       (print-row pattern (replace-one-ticket writer name one two)))
      ((= way 3)
       (print-guarded-rows pattern (append (end-names writer names) filling)))
      ((or (= way 5) is-perfect)
       (print-row pattern (end-duo-and-refill writer name names filling)))
      (t (print-row (format nil "Some((~a, _))" one)
                    (append (end-names writer (list one)) filling))))))

(defun take-duo (writer name)
  (append (list (format nil "when ~a {" name))
          (write-duo-rows writer name)
          (list "    Nothing -> none" "}")))

(defun fill-part (writer part)
  (list (format nil "~a = ~a" part (make-ticket writer))))

(defun fill-part-unless-careless (writer part)
  (unless (is-careless writer)
    (fill-part writer part)))

(defun print-flag-rows (true-lines false-lines)
  (append (list "when flag {")
          (print-row "true" true-lines)
          (print-row "false" false-lines)
          (list "}")))

(defun fill-part-in-rows (writer part)
  (let* ((true-lines (fill-part writer part))
         (false-lines (fill-part-unless-careless writer part)))
    (print-flag-rows true-lines false-lines)))

(defun open-pair (writer name)
  (let* ((ends (end-names writer '("one" "two")))
         (lines (cons (format nil "Pair { one, two } = ~a" name) ends)))
    (list "when true {"
          "    true -> {"
          (indent-lines lines 2)
          (indent-lines (or (refill writer name "pair") '("none")) 2)
          "    }"
          "    false -> none"
          "}")))

(defun take-pair (writer name)
  (let* ((source (writer-source writer))
         (way (draw-below source 4))
         (part (format nil "~a.~a" name (choose-one-of source "one" "two")))
         (drop-line (format nil "drop(~a)" part)))
    (ecase way
      (0 (cons drop-line (fill-part-unless-careless writer part)))
      (1 (open-pair writer name))
      (2 (list (format nil "split(exchange(~a, ~a))" name (fill-kind writer "pair"))))
      (3 (cons drop-line (fill-part-in-rows writer part))))))

(defun take-kind (writer name kind)
  (cond
    ((string= kind "slot") (take-slot writer name))
    ((string= kind "duo") (take-duo writer name))
    (t (take-pair writer name))))

(defun look-at (name kind)
  (if (string= kind "pair")
      (list (format nil "keep(look(~a.one) == look(~a.two))" name name))
      (list (format nil "when ~a {" name)
            "    Some(_) -> keep(true)"
            "    Nothing -> keep(false)"
            "}")))

(defun swap-kind (writer name kind)
  (if (string= kind "pair")
      (take-pair writer name)
      (let* ((filling (fill-kind writer kind))
             (chosen-filling (choose-one-of (writer-source writer) "Nothing" filling)))
        (list (format nil "end_~a(exchange(~a, ~a))"
                      (if (string= kind "slot") "one" "two")
                      name
                      chosen-filling)))))

(defun change-in-loop (writer name kind depth)
  (let ((body (change-slot writer name kind (1+ depth))))
    (list (format nil "for _ in 0..~d {" (draw-below (writer-source writer) 3))
          (indent-lines body 1)
          "}")))

(defun change-in-rows (writer name kind depth)
  (let* ((true-lines (change-slot writer name kind (1+ depth)))
         (false-lines (when (is-chosen (writer-source writer) 0.6d0)
                        (change-slot writer name kind (1+ depth)))))
    (print-flag-rows true-lines false-lines)))

(defun may-look-at (name kind)
  (or (string= name kind) (string= kind "pair")))

(defun change-slot (writer name kind depth)
  (let ((way (draw-below (writer-source writer) 5))
        (may-nest (< depth 2)))
    (cond
      ((= way 0) (swap-kind writer name kind))
      ((and (= way 1) (may-look-at name kind)) (look-at name kind))
      ((and (= way 2) may-nest) (change-in-loop writer name kind depth))
      ((and (= way 3) may-nest) (change-in-rows writer name kind depth))
      (t (take-kind writer name kind)))))

(defun write-list-on-the-spot (writer)
  (let ((tickets (format nil "[~{~a~^, ~}]" (make-two-tickets writer))))
    (if (is-careless writer)
        (list (format nil "for _ in ~a {" tickets) "    keep(flag)" "}")
        (let* ((one (make-name writer "one"))
               (two (make-name writer "two")))
          (list (format nil "[~a, ~a] = ~a" one two tickets)
                (format nil "both(~a, ~a)" one two))))))

(defparameter *types-and-ends*
  '(("slot" "Maybe<Ticket>" "end_one")
    ("duo" "Maybe<(Ticket, Ticket)>" "end_two")
    ("pair" "Pair" "split")))

(defun write-local (writer depth)
  "A slot of the function itself, some changes, and its end."
  (let* ((source (writer-source writer))
         (kind (choose source *kinds*))
         (name (make-name writer kind)))
    (destructuring-bind (type end) (rest (assoc kind *types-and-ends* :test #'string=))
      (let* ((declaration (format nil "var ~a: ~a = ~a" name type (fill-kind writer kind)))
             (changes (loop repeat (draw-below source 3)
                            append (change-slot writer name kind depth)))
             (last-lines (unless (is-careless writer)
                           (list (format nil "~a(~a)" end name)))))
        (append (list declaration) changes last-lines)))))

(defun write-part (writer)
  (let* ((source (writer-source writer))
         (way (draw-below source 8)))
    (cond
      ((< way 5) (let ((kind (choose source *kinds*)))
                   (change-slot writer kind kind 0)))
      ((< way 7) (write-local writer 1))
      (t (write-list-on-the-spot writer)))))

(defun count-ticket-lines (lines)
  "How many more times each ticket was made than dropped."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (ticket *tickets-given*)
      (setf (gethash ticket counts) 1))

    (dolist (line lines)
      (let* ((blank (position #\Space line))
             (word (subseq line 0 blank))
             (ticket (subseq line (1+ blank))))
        (cond
          ((string= word "made") (incf (gethash ticket counts 0)))
          ((string= word "dropped") (decf (gethash ticket counts 0))))))

    counts))

(defun count-wanted (ticket)
  (if (member ticket *tickets-that-stay* :test #'string=) 1 0))

(defun judge-lines (lines)
  "Each ticket ends once, but for the two that stay in the state."
  (let ((wrong (loop for ticket being the hash-keys of (count-ticket-lines lines)
                       using (hash-value count)
                     unless (= count (count-wanted ticket))
                       collect ticket)))
    (when wrong
      (format nil "not ended once: ~{~a~^ ~}" (sort wrong #'string<)))))

(defun write-program (seed)
  (let* ((source (make-chance seed))
         (careless-share (choose-one-of source 0d0 0.05d0 0.1d0 0.15d0))
         (writer (make-writer :source source :careless-share careless-share))
         (lines (loop repeat (draw-range source 2 7)
                      append (write-part writer))))
    (make-program :text (concatenate 'string
                                     owners:*helpers*
                                     *trial*
                                     (indent-lines lines 1)
                                     *main*)
                  :judge #'judge-lines)))
