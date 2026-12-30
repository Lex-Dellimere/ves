;;;; The random statements of a reaction that sends, as lines in Ves and as work on a model.

(defpackage :sends-body
  (:use :cl :ves-base/seeded-random :more-random :routines)
  (:import-from :steps
                #:make-statement #:statement-lines #:statement-work #:list-lines #:run-statements
                #:choose-weighted)
  (:export #:*turn-count* #:*most-sent* #:cut-word
           #:*port-types* #:find-port-type #:port-type-name #:port-type-received
           #:make-run-state #:run-state-sent #:read-number #:write-number #:end-run #:run-body
           #:make-rules #:writer-source #:place-names #:draw-number #:write-body
           #:print-helpers))

(in-package :sends-body)

(defparameter *turn-count* 9)

(defparameter *most-rounds* 40)

(defparameter *most-sent* 4096)

(defparameter *deepest* 3)

(defparameter *table* #(3 1 4 1 5 9 2 6))

(defparameter *spot-type* "type Spot: record {
    a: u32
    b: u8
}

")

(defparameter *turns-type* "type Turns: u32 $ {
    kept
}

")

(defparameter *above* "above(value: u32, limit: u32) = Maybe<u32> {
    when value > limit {
        true -> Some(value - limit)
        false -> Nothing
    }
}

")

(defstruct port-type
  "A type that a port may take, with how a number is sent as it and how the value gives it back."
  name
  sent
  received
  mask)

(defparameter *port-types*
  (list (make-port-type :name "u32" :sent "~a" :received "value" :mask #xFFFFFFFF)
        (make-port-type :name "u8" :sent "wrap(~a, u8)" :received "(value as u32)" :mask 255)
        (make-port-type :name "u64"
                        :sent "((~a) as u64) << 5"
                        :received "wrap(value >> 5, u32)"
                        :mask #xFFFFFFFF)
        (make-port-type :name "Spot"
                        :sent "Spot { a = ~a, b = 7 }"
                        :received "(value.a ^ (value.b as u32) ^ 7)"
                        :mask #xFFFFFFFF)))

(defstruct run-state
  "The numbers of one run of a reaction by their names, and what it sent, the newest first."
  (numbers (make-hash-table :test #'equal))
  (sent '()))

(defstruct rules
  "What a body may hold. A port is a pair of its name and the name of its type."
  (ports '())
  may-fault
  (most-sent 0)
  (other-makers '())
  (leaving "ret"))

(defstruct writer
  "The state of a body while it is written."
  source
  rules
  (sent 0)
  (made 0))

(defstruct place
  "Where a statement stands, the names that it may read and how often it runs at most."
  depth
  names
  repeats)

(defstruct span
  "The values of a loop, from the first to the one that the work of the last gives."
  text
  first
  last
  rounds)

(defun find-port-type (name)
  (find name *port-types* :key #'port-type-name :test #'string=))

(defun cut-word (number)
  (ldb (byte 32 0) number))

(defun read-number (state name)
  (gethash name (run-state-numbers state)))

(defun write-number (state name number)
  (setf (gethash name (run-state-numbers state)) number))

(defun end-run (ending)
  "Ends the innermost run, with :left for a ret and :faulted for a check that fails."
  (throw 'run-end ending))

(defun run-statement (statement state)
  (funcall (statement-work statement) state))

(defun run-body (body state)
  "Runs the statements of a body. Gives :finished when nothing ends them early."
  (catch 'run-end
    (run-statement body state)
    :finished))

(defun make-read (name)
  (make-expression :text name
                   :work (lambda (state) (read-number state name))))

(defun make-sum (name part)
  (make-expression :text (format nil "(~a +% ~d)" name part)
                   :work (lambda (state) (cut-word (+ (read-number state name) part)))))

(defun make-mix (name part other)
  (make-expression :text (format nil "((~a *% ~d) ^ ~a)" name part other)
                   :work (lambda (state)
                           (logxor (cut-word (* (read-number state name) part))
                                   (read-number state other)))))

(defun make-shift (name distance)
  (make-expression :text (format nil "(~a >> ~d)" name distance)
                   :work (lambda (state) (ash (read-number state name) (- distance)))))

(defun draw-number (source names)
  "A number that reads one or two of the names."
  (let* ((name (choose source names))
         (other (choose source names))
         (part (choose-one-of source 1 3 5 7 16 255)))
    (choose-one-of source
                   (make-read name)
                   (make-read name)
                   (make-sum name part)
                   (make-mix name part other)
                   (make-shift name (logand part 7)))))

(defun draw-row (writer names)
  "The start of a when, the value of its first row and the test whether that row is taken."
  (let* ((source (writer-source writer))
         (mask (choose-one-of source 1 3 3 7))
         (value (draw-below source (1+ mask)))
         (number (draw-number source names)))
    (values (format nil "when (~a) & ~d {" (expression-text number) mask)
            value
            (lambda (state) (= (logand (work-out number state) mask) value)))))

(defun draw-read-span (source names start most)
  "A span whose end reads a number, cut to the most."
  (let ((number (draw-number source names)))
    (make-span :text (format nil "~d..((~a) & ~d)" start (expression-text number) most)
               :first start
               :last (lambda (state) (logand (work-out number state) most))
               :rounds (1+ most))))

(defun draw-span (writer names)
  (let* ((source (writer-source writer))
         (start (choose-one-of source 0 1))
         (most (choose-one-of source 1 2 3 3)))
    (if (is-chosen source 0.5d0)
        (make-span :text (format nil "~d..~d" start most)
                   :first start
                   :last (constantly most)
                   :rounds (1+ most))
        (draw-read-span source names start most))))

(defun enter-block (place &key name (repeats (place-repeats place)))
  "The place inside a block of this one, which may bind one name more."
  (make-place :depth (1+ (place-depth place))
              :names (append (place-names place) (when name (list name)))
              :repeats repeats))

(defun join-statements (statements)
  (make-statement :lines (list-lines statements)
                  :work (lambda (state) (run-statements statements state))))

;; Statements hold blocks of statements.
(declaim (ftype function write-block))

(defun write-addition (writer place)
  (let* ((source (writer-source writer))
         (number (draw-number source (place-names place)))
         (times (choose-one-of source 1 3 31)))
    (make-statement
     :lines (list (format nil "sum = (sum *% ~d) +% ~a" times (expression-text number)))
     :work (lambda (state)
             (let ((product (* (read-number state "sum") times)))
               (write-number state "sum" (cut-word (+ product (work-out number state)))))))))

(defun claim-port (writer repeats)
  "A port for so many values more, which then count as sent, or nothing."
  (let ((rules (writer-rules writer)))
    (when (and (rules-ports rules)
               (<= (+ (writer-sent writer) repeats) (rules-most-sent rules)))
      (incf (writer-sent writer) repeats)

      (choose (writer-source writer) (rules-ports rules)))))

(defun print-send (port number-text)
  (destructuring-bind (name . type-name) port
    (let ((sent (format nil (port-type-sent (find-port-type type-name)) number-text)))
      (format nil "send(~a, ~a)" name sent))))

(defun note-send (state port number)
  "Notes what the port takes of the number."
  (destructuring-bind (name . type-name) port
    (let ((taken (logand number (port-type-mask (find-port-type type-name)))))
      (push (cons name taken) (run-state-sent state)))))

(defun write-send-to (writer place port)
  (let ((number (draw-number (writer-source writer) (place-names place))))
    (make-statement :lines (list (print-send port (expression-text number)))
                    :work (lambda (state) (note-send state port (work-out number state))))))

(defun write-send (writer place)
  (let ((port (claim-port writer (place-repeats place))))
    (if port
        (write-send-to writer place port)
        (write-addition writer place))))

(defun write-leaving (writer place)
  (multiple-value-bind (start value is-taken) (draw-row writer (place-names place))
    (let ((leaving (rules-leaving (writer-rules writer))))
      (make-statement :lines (list start
                                   (format nil "    ~d -> ~a" value leaving)
                                   "    _ -> none"
                                   "}")
                      :work (lambda (state)
                              (when (funcall is-taken state)
                                (end-run :left)))))))

(defun add-entry (state index)
  (when (>= index (length *table*))
    (end-run :faulted))

  (let ((tripled (* (read-number state "sum") 3)))
    (write-number state "sum" (cut-word (+ tripled (aref *table* index))))))

(defun write-look-up (writer place)
  "A read of the table, by a number that may point behind it."
  (let* ((source (writer-source writer))
         (number (draw-number source (place-names place)))
         (size (+ (length *table*) (choose-one-of source 1 1 2))))
    (make-statement
     :lines (list (format nil "sum = (sum *% 3) +% table[(~a) % ~d]" (expression-text number) size))
     :work (lambda (state) (add-entry state (mod (work-out number state) size))))))

(defun print-branch (start value taken other)
  (append (list start
                (format nil "    ~d -> {" value)
                (indent-lines (statement-lines taken) 2)
                "    }")
          (if other
              (list "    _ -> {" (indent-lines (statement-lines other) 2) "    }" "}")
              (list "    _ -> none" "}"))))

(defun write-branch (writer place)
  (multiple-value-bind (start value is-taken) (draw-row writer (place-names place))
    (let* ((source (writer-source writer))
           (inner (enter-block place))
           (taken (write-block writer inner (choose-one-of source 1 1 2)))
           (other (unless (is-chosen source 0.35d0)
                    (write-block writer inner 1))))
      (make-statement :lines (print-branch start value taken other)
                      :work (lambda (state)
                              (cond
                                ((funcall is-taken state) (run-statement taken state))
                                (other (run-statement other state))))))))

(defun print-take (number limit rest-name with-value without-value)
  (list (format nil "when above(~a, ~d) {" (expression-text number) limit)
        (format nil "    Some(~a) -> {" rest-name)
        (indent-lines (append (statement-lines with-value)
                              (list (format nil "_ = ~a" rest-name)))
                      2)
        "    }"
        "    Nothing -> {"
        (indent-lines (statement-lines without-value) 2)
        "    }"
        "}"))

(defun write-take (writer place)
  "A when over a Maybe, whose value the first row reads."
  (let* ((source (writer-source writer))
         (number (draw-number source (place-names place)))
         (limit (choose-one-of source 0 3 100 (ash 1 30)))
         (rest-name (format nil "rest~d" (incf (writer-made writer))))
         (with-value (write-block writer
                                  (enter-block place :name rest-name)
                                  (choose-one-of source 1 2)))
         (without-value (write-block writer (enter-block place) 1)))
    (make-statement
     :lines (print-take number limit rest-name with-value without-value)
     :work (lambda (state)
             (let ((value (work-out number state)))
               (cond
                 ((> value limit)
                  (write-number state rest-name (- value limit))
                  (run-statement with-value state))
                 (t (run-statement without-value state))))))))

(defun print-turns (span at-name turn-name body)
  (list (format nil "for ~a in ~a {" at-name (span-text span))
        (indent-lines (append (list (format nil "~a: u32 = wrap(~a, u32)" turn-name at-name))
                              (statement-lines body)
                              (list (format nil "_ = ~a" turn-name)))
                      1)
        "}"))

(defun write-turns (writer place span repeats)
  (let* ((number (incf (writer-made writer)))
         (at-name (format nil "at~d" number))
         (turn-name (format nil "round~d" number))
         (inner (enter-block place :name turn-name :repeats repeats))
         (body (write-block writer inner (choose-one-of (writer-source writer) 1 2 3))))
    (make-statement
     :lines (print-turns span at-name turn-name body)
     :work (lambda (state)
             (loop for value from (span-first span) to (funcall (span-last span) state)
                   do (write-number state turn-name value)
                      (run-statement body state))))))

(defun write-loop (writer place)
  "A for over a span, or a send when the loop would run too often."
  (let* ((span (draw-span writer (place-names place)))
         (repeats (* (place-repeats place) (span-rounds span))))
    (if (> repeats *most-rounds*)
        (write-send writer place)
        (write-turns writer place span repeats))))

(defun print-each (span send leaves leaving)
  (if leaves
      (list (format nil "each(~a, (at) -> when at {" (span-text span))
            (format nil "    ~d -> ~a" leaves leaving)
            (format nil "    _ -> ~a" send)
            "})")
      (list (format nil "each(~a, (at) -> ~a)" (span-text span) send))))

(defun write-each (writer place span port)
  (let* ((source (writer-source writer))
         (number (draw-number source (place-names place)))
         (leaves (when (is-chosen source 0.6d0)
                   (draw-below source (1+ (span-rounds span)))))
         (added (format nil "(~a +% wrap(at, u32))" (expression-text number)))
         (send (print-send port added)))
    (make-statement
     :lines (print-each span send leaves (rules-leaving (writer-rules writer)))
     :work (lambda (state)
             (loop for value from (span-first span) to (funcall (span-last span) state)
                   do (when (eql value leaves)
                        (end-run :left))

                      (note-send state port (+ (work-out number state) value)))))))

(defun write-send-each (writer place)
  "An each with a lambda that sends, or a sum when no port may take its values."
  (let* ((span (draw-span writer (place-names place)))
         (port (claim-port writer (* (place-repeats place) (span-rounds span)))))
    (if port
        (write-each writer place span port)
        (write-addition writer place))))

(defun list-makers (rules depth)
  (append (list (cons #'write-send 30) (cons #'write-addition 10) (cons #'write-leaving 12))
          (rules-other-makers rules)
          (when (rules-may-fault rules)
            (list (cons #'write-look-up 8)))
          (when (< depth *deepest*)
            (list (cons #'write-branch 12) (cons #'write-take 6) (cons #'write-loop 16)
                  (cons #'write-send-each 12)))))

(defun write-step (writer place)
  (let ((makers (list-makers (writer-rules writer) (place-depth place))))
    (funcall (choose-weighted (writer-source writer) makers) writer place)))

(defun write-block (writer place count)
  (join-statements (loop repeat count
                         collect (write-step writer place))))

(defun write-body (source rules names &optional (counts '(2 3 4 5)))
  "The statements of one reaction. Gives as a second value how many values a run sends at most."
  (let* ((writer (make-writer :source source :rules rules))
         (place (make-place :depth 0 :names names :repeats 1))
         (body (write-block writer place (choose source counts))))
    (values body (writer-sent writer))))

(defun is-word-part (letter)
  (or (alphanumericp letter) (char= letter #\_)))

(defun stands-apart (text start end)
  "Whether no letter, digit or underscore touches the part of the text from start to end."
  (and (or (zerop start) (not (is-word-part (char text (1- start)))))
       (or (= end (length text)) (not (is-word-part (char text end))))))

(defun names-word (text word)
  (loop for start = (search word text) then (search word text :start2 (1+ start))
        while start
        thereis (stands-apart text start (+ start (length word)))))

(defun print-table ()
  (format nil "table: [u32; ~d] = [~{~d~^, ~}]~%~%" (length *table*) (coerce *table* 'list)))

(defun print-helpers (reactors)
  "The types, the list and the function that the text of the reactors names."
  (format nil "~{~a~}"
          (loop for (name . text) in (list (cons "table" (print-table))
                                           (cons "Spot" *spot-type*)
                                           (cons "Turns" *turns-type*)
                                           (cons "above" *above*))
                when (names-word reactors name)
                  collect text)))
