;;;; What calls, statements and loops of a random program do in the model.

(in-package :expressions-model)

(defun check-promise (state held entry-names result)
  (let ((promise (routine-promise held)))
    (when (and promise (not (node-is-dropped promise)))
      (setf (state-names state) entry-names)
      (set-name state "result" result)

      (unless (run-node promise state)
        (fail (format nil "the promise of ~a" (routine-name held)))))))

(defun make-call-names (held given)
  (let ((names (make-names)))
    (loop for entry in (routine-parameters held)
          for value in given
          do (setf (gethash (parameter-name entry) names) value))

    names))

(defun enter-routine (state held given)
  "What a call gives, and the names at its end, where change parameters stand."
  (let* ((outer (state-names state))
         (inside (make-call-names held given))
         (entry-names (when (routine-promise held)
                        (copy-names inside))))
    (setf (state-names state) inside)
    (when (> (incf (state-depth state)) 60)
      (error 'too-long))

    (let ((result (catch :leave
                    (run-node (routine-body held) state))))
      (decf (state-depth state))

      (let ((at-end (state-names state)))
        (check-promise state held entry-names result)
        (setf (state-names state) outer)

        (values result at-end)))))

(defun run-all (nodes state)
  (loop for node in nodes
        collect (run-node node state)))

(defun work-call (state held arguments)
  (values (enter-routine state held (run-all arguments state))))

(defun work-recurse (state held left inner)
  (let ((count (1- (read-local state left))))
    (values (enter-routine state held (cons count (run-all inner state))))))

(defun work-nothing (state)
  (declare (ignore state))

  nil)

(defun work-block (state lines last-node)
  (dolist (line lines)
    (run-node line state))

  (when last-node
    (run-node last-node state)))

(defun work-declare (state name value)
  (set-name state name (run-node value state))

  nil)

(defun work-assign (state target value)
  (let ((way (find-place target state)))
    (write-place target state way (run-node value state)))

  nil)

(defun work-loop (state items body)
  (dolist (round (run-node items state))
    (bind-names state round)
    (run-node body state))

  nil)

(defun work-leave (state test value)
  (when (run-node test state)
    (throw :leave (run-node value state)))

  nil)

(defun lend-values (state given)
  "The values of the arguments, and for each change argument its node and way."
  (loop for (mode node) in given
        for (way value) = (if (string= mode "change")
                              (multiple-value-list (find-place node state))
                              (list nil (run-node node state)))
        collect value into lent
        collect (when (string= mode "change")
                  (cons node way))
          into places
        finally (return (values lent places))))

(defun work-call-line (state held given name)
  (multiple-value-bind (lent places) (lend-values state given)
    (multiple-value-bind (result at-end) (enter-routine state held lent)
      (loop for place in places
            for entry in (routine-parameters held)
            when place
              do (write-place (car place)
                              state
                              (cdr place)
                              (gethash (parameter-name entry) at-end)))

      (when name
        (set-name state name result))))

  nil)

(defun work-clear (state target)
  (write-place target state (find-place target state) (vector)))

(defun work-append (state target value count)
  (multiple-value-bind (way items) (find-place target state)
    ;; Only append-when runs this, so the list has room.
    (assert (< (length items) count))

    (write-place target
                 state
                 way
                 (concatenate 'simple-vector items (vector (run-node value state))))))

(defun work-append-when (state target line count)
  (when (< (length (run-node target state)) count)
    (run-node line state))

  nil)

(defun work-take-apart (state names found)
  (loop for name in names
        for value across (run-node found state)
        do (set-name state name value))

  nil)

(defun work-wrap-more (state operator first-node more kind)
  (let* ((one (run-node first-node state))
         (two (run-node more state)))
    (round-to-kind (funcall operator one two) kind)))

(defun work-count-down (state count left last-node again)
  (let ((value (read-local state count)))
    (cond
      ((zerop value) (run-node last-node state))
      (t (set-name state left value)
         (run-node again state)))))

(defun work-range-rounds (state low high name)
  (loop for index from (run-node low state) to (run-node high state)
        collect (list (cons name index))))

(defun work-fixed-rounds (state name numbers)
  (declare (ignore state))

  (loop for number in numbers
        collect (list (cons name number))))

(defun work-zip-rounds (state found other item second-item)
  (let* ((ones (run-node found state))
         (twos (run-node other state)))
    (loop for one across ones
          for two across twos
          collect (list (cons item one) (cons second-item two)))))

(defun work-numbered-rounds (state found index-name item)
  (loop for value across (run-node found state)
        for index from 0
        collect (list (cons index-name index) (cons item value))))

(defun work-item-rounds (state found item)
  (loop for value across (run-node found state)
        collect (list (cons item value))))

(defun work-reduce (state items first-node body total)
  (let ((rounds (run-node items state))
        (held (run-node first-node state)))
    (dolist (round rounds)
      (bind-names state round)
      (set-name state total held)
      (setf held (run-node body state)))

    held))

(defun work-collect (state count name body)
  (coerce (loop for index below count
                collect (progn
                          (set-name state name index)
                          (run-node body state)))
          'simple-vector))

(defun work-reduce-range (state count first-node node total name)
  (let ((held (run-node first-node state)))
    (loop for index from 0 to count
          do (set-name state total held)
             (setf held (apply-to state node name index)))

    held))
