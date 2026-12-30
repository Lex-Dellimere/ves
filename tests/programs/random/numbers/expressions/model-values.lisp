;;;; What the expressions of numbers, truths and lists give in the model.

(in-package :expressions-model)

(defun work-constant (state value)
  (declare (ignore state))

  value)

(defun work-read (state name)
  (read-state state name))

(defun work-pass (state node)
  (run-node node state))

(defun work-remainder (state node divisor)
  (mod (run-node node state) divisor))

(defun work-add-one (state node)
  (1+ (run-node node state)))

(defun work-exact (state operator left right)
  (let* ((one (run-node left state))
         (two (run-node right state)))
    (funcall operator one two)))

(defun work-division (state left right gives-rest)
  (let* ((one (run-node left state))
         (two (run-node right state)))
    (when (zerop two)
      (fail 502))

    (if gives-rest
        (- one (* two (divide-toward-zero one two)))
        (divide-toward-zero one two))))

(defun limit-value (value kind)
  (limit-number value (kind-low kind) (kind-high kind)))

(defun work-kept (state operator left right settle kind)
  (let* ((one (run-node left state))
         (two (run-node right state)))
    (funcall settle (funcall operator one two) kind)))

(defun cut-to-base (value base)
  (cut-bits value (kind-bits base) (kind-is-signed base)))

(defun work-bitwise (state operator left right base)
  (let* ((one (run-node left state))
         (two (run-node right state)))
    (cut-to-base (funcall operator one two) base)))

(defun work-shift (state left by goes-left base)
  (let* ((value (run-node left state))
         (distance (run-node by state)))
    (when (>= distance (kind-bits base))
      (fail 503))

    (if goes-left
        (cut-to-base (ash value distance) base)
        (ash value (- distance)))))

(defun work-negate (state node)
  (- (run-node node state)))

(defun work-check-range (state node kind)
  (let ((given (run-node node state)))
    (unless (<= (kind-low kind) given (kind-high kind))
      (fail 508))

    given))

(defun work-cut (state node kind)
  (cut-to-base (run-node node state) kind))

(defun work-wrap (state node kind)
  (round-to-kind (run-node node state) kind))

(defun work-clamp (state node kind)
  (limit-value (run-node node state) kind))

(defun work-compare (state comparison left right)
  (let* ((one (run-node left state))
         (two (run-node right state)))
    (funcall comparison one two)))

(defun work-equality (state left right is-equal)
  (let* ((one (run-node left state))
         (two (run-node right state)))
    (eq (is-equal-value one two) is-equal)))

(defun work-case-test (state found case-name is-equal)
  (eq (string= (picked-case (run-node found state)) case-name) is-equal))

(defun work-not (state node)
  (not (run-node node state)))

(defun work-every (state found test name is-all)
  "Whether all items pass the test, or with is-all NIL whether any does."
  (loop for item across (run-node found state)
        unless (eq (apply-to state test name item) is-all)
          do (return-from work-every (not is-all)))

  is-all)

(defun work-and (state left right)
  (and (run-node left state)
       (run-node right state)))

(defun work-or (state left right)
  (or (run-node left state)
      (run-node right state)))

(defun work-extreme (state picker nodes)
  (reduce picker (run-all nodes state)))

(defun work-length (state found)
  (length (run-node found state)))

(defun work-sum (state found)
  (reduce #'+ (run-node found state)))

(defun work-list-extreme (state picker found)
  (reduce picker (run-node found state)))

(defun work-count (state found test name)
  (count-if (lambda (item)
              (apply-to state test name item))
            (run-node found state)))

(defun work-list (state nodes)
  (coerce (run-all nodes state) 'simple-vector))

(defun work-record (state nodes rule)
  (let ((made (work-list state nodes)))
    (when (and rule (> (svref made (car rule)) (svref made (cdr rule))))
      (fail 417))

    made))

(defun work-map (state source name body)
  (map 'simple-vector
       (lambda (item)
         (apply-to state body name item))
       (run-node source state)))

(defun work-map-range (state count name body)
  (coerce (loop for index below count
                collect (apply-to state body name index))
          'simple-vector))

(defun work-keep (state found test name)
  (coerce (remove-if-not (lambda (item)
                           (apply-to state test name item))
                         (run-node found state))
          'simple-vector))

(defun work-empty (state)
  (declare (ignore state))

  (vector))

(defun work-find (state found test name)
  (loop for item across (run-node found state)
        when (apply-to state test name item)
          do (return-from work-find (make-picked "Some" item)))

  (make-picked "Nothing"))

(defun work-case (state case-name node)
  (make-picked case-name (when node
                           (run-node node state))))

(defun work-largest (state one two three)
  (reduce #'max (run-all (list one two three) state)))

(defun work-larger (state one two)
  (reduce #'max (run-all (list one two) state)))

(defun work-last (state listed one)
  (let* ((items (run-node listed state))
         (other (run-node one state)))
    (if (plusp (length items))
        (svref items (1- (length items)))
        other)))

(defun work-chosen (state test one two)
  (let* ((is-first (run-node test state))
         (first-value (run-node one state))
         (second-value (run-node two state)))
    (if is-first first-value second-value)))
