;;;; What the claims of a hunt for false proofs do in the model.

(defpackage :proofs-model
  (:use :cl :expressions-types :expressions-nodes :expressions-model)
  (:export #:base-step #:make-base-step #:make-link #:work-chain #:work-add #:work-length-test
           #:work-shorten #:work-push #:work-read-item #:work-add-to #:work-apply-times
           #:work-keep-result #:act-when #:act-less #:act-sum #:act-guard #:act-both
           #:act-early #:act-copy #:act-record #:claim-kind #:claim-item #:claim-divide
           #:claim-difference #:claim-near #:claim-rule #:work-map-in-place #:work-store
           #:work-poke #:work-near #:work-above #:work-promise #:work-read-copy))

(in-package :proofs-model)

;; A function that only a build time value calls, with the rule that it needs.
(defstruct base-step
  name
  way
  by
  count)

;; A function that calls the one before it with what it got, or a little more or less.
(defstruct link
  inner
  limit
  order
  by)

(defparameter *short-table* #(7 8 9))

(defparameter *table-of-four* #(11 22 33 44))

(defun fail-with (control &rest arguments)
  (fail (apply #'format nil control arguments)))

(defun read-base-item (base one)
  (let ((items (if (string= (base-step-way base) "index") *short-table* *table-of-four*)))
    (unless (< -1 one (length items))
      (fail-with "~a reads item ~d of ~d" (base-step-name base) one (length items)))

    (svref items one)))

(defun run-base-pair (base one two)
  "The rules on two numbers: a gap, a number below another one and a difference."
  (let* ((way (base-step-way base))
         (fails (cond
                  ((string= way "gap") (> one two))
                  ((string= way "below") (>= one two))
                  (t (< one two)))))
    (when fails
      (fail-with "~a gets ~d and ~d" (base-step-name base) one two))

    (if (string= way "minus")
        (- one two)
        (- two one))))

(defun run-base (base given)
  (let ((way (base-step-way base))
        (one (- (first given) (if (= (base-step-count base) 1) (base-step-by base) 0)))
        (two (first (last given))))
    (cond
      ((member way '("index" "static" "near") :test #'string=) (read-base-item base one))
      ((string= way "divide")
       (when (<= one 0)
         (fail-with "~a divides by ~d" (base-step-name base) one))

       (floor 1000 one))
      (t (run-base-pair base one two)))))

(defun run-chain (chain given)
  (cond
    ((base-step-p chain) (run-base chain given))
    ((and (plusp (link-limit chain)) (>= (first given) (link-limit chain))) 5)
    (t (run-chain (link-inner chain)
                  (loop for place in (link-order chain)
                        for more in (link-by chain)
                        collect (max (+ (nth place given) more) 0))))))

(defun work-chain (state chain given)
  (declare (ignore state))

  (run-chain chain given))

(defun work-add (state node amount)
  (+ (run-node node state) amount))

(defun work-above (state node limit)
  (> (run-node node state) limit))

(defun work-length-test (state comparison listed size)
  (funcall comparison (length (run-node listed state)) size))

(defun work-shorten (state target count)
  (multiple-value-bind (way items) (find-place target state)
    (when (> count (length items))
      (fail-with "shorten to ~d of ~d" count (length items)))

    (write-place target state way (subseq items 0 count)))

  nil)

(defun work-push (state target value count)
  (multiple-value-bind (way items) (find-place target state)
    (when (>= (length items) count)
      (fail-with "append to a full list of ~d" (length items)))

    (write-place target
                 state
                 way
                 (concatenate 'simple-vector items (vector (run-node value state)))))

  nil)

(defun work-read-item (state name listed place)
  "Reads one item, at a number, at the last place with :last, or where a node says."
  (let* ((items (run-node listed state))
         (index (cond
                  ((integerp place) place)
                  ((eq place :last) (1- (length (run-node listed state))))
                  (t (run-node place state)))))
    (unless (< -1 index (length items))
      (fail-with "~a: item ~d of ~d" name index (length items)))

    (set-name state name (svref items index)))

  nil)

(defun work-add-to (state target amount kind)
  (multiple-value-bind (way value) (find-place target state)
    (write-place target state way (round-to-kind (+ value (run-node amount state)) kind)))

  nil)

(defun work-apply-times (state target body given times)
  (multiple-value-bind (way value) (find-place target state)
    (loop repeat times
          do (setf value (apply-to state body given value)))

    (write-place target state way value))

  nil)

(defun work-map-in-place (state target body given)
  (multiple-value-bind (way items) (find-place target state)
    (write-place target
                 state
                 way
                 (map 'simple-vector
                      (lambda (value)
                        (run-with state body given (list value)))
                      items)))

  nil)

(defun work-store (state target side kind)
  (let ((way (find-place target state))
        (value (run-node side state)))
    (unless (<= (kind-low kind) value (kind-high kind))
      (fail-with "~d is no ~a" value (kind-name kind)))

    (write-place target state way value))

  nil)

(defun work-poke (state place value is-lent)
  "Writes to a place from inside a written function, and gives the value."
  (when is-lent
    (fail "a written function changes the place that the call passes as change"))

  (let ((way (find-place place state))
        (made (run-node value state)))
    (write-place place state way made)

    made))

(defun read-near (index control &rest arguments)
  (unless (<= 0 index 3)
    (fail (apply #'format nil control arguments)))

  (svref *table-of-four* index))

(defun work-near (state name)
  (let ((index (read-state state name)))
    (read-near index "at_near gets ~d in a written function" index)))

(defun work-promise (state comparison compared)
  "Whether the result keeps the promise against a parameter of this name or against a number."
  (let ((result (read-local state "result"))
        (other (if (stringp compared)
                   (read-local state compared)
                   compared)))
    (funcall comparison result other)))

(defun work-read-copy (state held steps holders)
  "A place that was spoken about reads as before, and nothing writes to it."
  (work-read-place state held steps holders))

(defun work-keep-result (state name action)
  "Gives the name what the action gives, a function and its operands."
  (set-name state name (apply (first action) state (rest action)))

  nil)

(defun run-with (state body names values)
  "What the body gives while the names hold the values."
  (let* ((table (state-names state))
         (before (loop for name in names
                       collect (multiple-value-list (gethash name table)))))
    (loop for name in names
          for value in values
          do (set-name state name value))

    (prog1 (run-node body state)
      (loop for name in names
            for (value was-there) in before
            do (if was-there
                   (set-name state name value)
                   (remhash name (state-names state)))))))

(defun act-when (state source body given)
  (let ((value (run-node source state)))
    (if (< value 3)
        (apply-to state body given (1+ value))
        0)))

(defun act-less (state source other)
  (let* ((one (run-node source state))
         (two (run-node other state)))
    (min one two)))

(defun act-sum (state source other kind)
  (let* ((one (run-node source state))
         (two (run-node other state)))
    (round-to-kind (+ one two) kind)))

(defun act-guard (state source body given limit)
  (let ((value (run-node source state)))
    (if (< value limit)
        (run-with state body given (list value))
        limit)))

(defun act-both (state target second-node body given)
  (multiple-value-bind (way one) (find-place target state)
    (let ((two (run-node second-node state)))
      (setf two (run-with state body given (list one two)))
      (setf one (run-with state body given (list two one)))
      (write-place target state way one)

      two)))

(defun act-early (state target body given)
  (loop for value across (run-node target state)
        when (run-with state body (list given) (list value))
          do (return-from act-early value))

  7)

(defun act-copy (state target body given)
  (let* ((items (copy-seq (run-node target state)))
         (end (1- (length items))))
    (setf (svref items 0) (run-with state body given (list (svref items 0))))
    (setf (svref items end) (run-with state body given (list (svref items 0))))

    (svref items 0)))

(defun act-record (state target place body given is-change)
  (multiple-value-bind (way record) (find-place target state)
    (when (< (svref record place) 4)
      (let ((value (run-with state body given (list (svref record place)))))
        (setf record (copy-seq record))
        (setf (svref record place) value)

        (when is-change
          (write-place target state way record))))

    (svref record place)))

(defun claim-kind (state side kind name)
  (let ((value (run-node side state)))
    (unless (<= (kind-low kind) value (kind-high kind))
      (fail-with "~a: ~d is no ~a" name value (kind-name kind)))

    value))

(defun claim-item (state listed side name)
  (let* ((items (run-node listed state))
         (index (run-node side state)))
    (unless (< -1 index (length items))
      (fail-with "~a: index ~d of ~d" name index (length items)))

    (svref items index)))

(defun claim-divide (state side name)
  (let ((divisor (run-node side state)))
    (when (zerop divisor)
      (fail-with "~a: a division by 0" name))

    (floor 1000 divisor)))

(defun claim-difference (state first-node second-node name)
  (let* ((one (run-node first-node state))
         (two (run-node second-node state))
         (value (- one two)))
    (when (< value 0)
      (fail-with "~a: a difference of ~d" name value))

    value))

(defun claim-near (state side name)
  (let ((index (run-node side state)))
    (read-near index "~a: at_near gets ~d" name index)))

(defun claim-rule (state side other is-gap name)
  "gap needs low <= high, below needs low < high."
  (let* ((low (run-node side state))
         (high (run-node other state)))
    (when (or (> low high) (and (= low high) (not is-gap)))
      (fail-with "~a: a rule gets ~d and ~d" name low high))

    (- high low)))
