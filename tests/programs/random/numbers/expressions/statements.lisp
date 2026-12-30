;;;; Picks statements: declarations, assignments, loops, returns, calls and list changes.

(in-package :expressions-writer)

(defun end-line (line)
  (setf (node-parts line) (append (node-parts line) (list (format nil "~%"))))
  (setf (node-role line) :line)

  line)

(defun write-statements (writer count room depth)
  (let ((mode (writer-mode writer))
        (lines '()))
    (dotimes (turn count)
      (when (plusp (mode-budget mode))
        (decf (mode-budget mode))

        (let ((line (write-statement writer room depth)))
          (when line
            (push (end-line line) lines)))))

    (nreverse lines)))

(defun write-statement (writer room depth)
  (let ((deep-enough (max depth 1))
        (prover (writer-prover writer)))
    (or (and prover
             (is-likely writer 0.6d0)
             (funcall (prover-statement prover) writer room deep-enough))
        (write-plain-statement writer room deep-enough))))

(defun write-plain-statement (writer room depth)
  (let ((roll (draw-roll writer))
        (mode (writer-mode writer)))
    (flet ((or-declare (made)
             (or made (write-declaration writer room depth))))
      (cond
        ((< roll 0.4d0) (write-declaration writer room depth))
        ((< roll 0.62d0) (or-declare (write-assignment writer room depth)))
        ((and (< roll 0.74d0) (> room 0) (< (mode-loops mode) 3)) (write-loop writer room depth))
        ((and (< roll 0.84d0) (> room 0))
         (write-choice writer
                       depth
                       (lambda ()
                         (write-action writer (1- room) (1- depth)))
                       nil))
        ((< roll 0.92d0) (or-declare (write-call-line writer depth)))
        ((< roll 0.945d0) (or-declare (write-list-line writer depth)))
        ((< roll 0.955d0) (or-declare (write-exchange-line writer depth)))
        ((and (< roll 0.97d0)
              (mode-result mode)
              (or (> (mode-loops mode) 0) (is-likely writer 0.5d0)))
         (write-leave writer depth))
        (t (or-declare (write-take-apart writer depth)))))))

(defun write-action (writer room depth)
  (let* ((mark (mark-scope writer))
         (lines (write-statements writer (draw-from writer 1 3) room depth)))
    (forget-names writer mark)

    (if lines
        (write-block lines nil)
        (make-node (list "none") 'work-nothing '()))))

(defun write-declaration (writer room depth)
  (let* ((kind (pick-kind writer))
         (changes (is-likely writer 0.5d0))
         (value (write-whole writer kind depth room))
         (name (new-name writer "v"))
         (line (make-node (list (format nil "~:[~;var ~]~a: ~a = " changes name (kind-name kind))
                                value)
                          'work-declare
                          (list name value)
                          :role :line)))
    (add-name writer (make-scope-name name kind :changes changes))
    (setf (node-binds line) (list name))

    line))

(defun choose-target (writer depth)
  (choose-place writer (lambda (kind) (not (eq (kind-form kind) :view))) depth :changes t))

(defun write-assignment (writer room depth)
  (let ((target (choose-target writer depth)))
    (when target
      (let ((value (write-whole writer
                                (node-kind target)
                                depth
                                (if (> (length (node-parts target)) 1) 0 room))))
        (make-node (list target " = " value) 'work-assign (list target value) :role :line)))))

(defun write-loop (writer room depth)
  (let* ((walked (write-walk writer depth))
         (bound (walked-bound walked))
         (body (write-in-loop writer
                              bound
                              (walked-frozen walked)
                              (lambda ()
                                (write-action writer (1- room) depth)))))
    (when (eq (node-operation body) 'work-nothing)
      (setf body (make-node (list (format nil "{~%") (format nil "none~%}")) 'work-nothing '())))

    (bind-body body bound)

    (make-node (list (format nil "for ~a in " (walked-pattern walked))
                     (walked-items walked)
                     " "
                     body)
               'work-loop
               (list (walked-items walked) body)
               :role :line)))

(defun write-leave (writer depth)
  (let* ((kind (mode-result (writer-mode writer)))
         (test (write-truth writer depth))
         (value (write-value writer kind depth)))
    (make-node (list "when " test (format nil " {~%true -> ret ") value
                     (format nil "~%false -> none~%}"))
               'work-leave
               (list test value)
               :role :line)))

(defun may-lend (kind wanted)
  "Whether a place of the kind may stand for a change parameter of the wanted kind."
  (if (eq (kind-form wanted) :view)
      (and (is-list-kind kind)
           (is-same-kind (kind-item kind) (kind-item wanted))
           (<= (kind-count kind) (kind-count wanted)))
      (is-same-kind kind wanted)))

(defun choose-lent-places (writer held depth)
  "A place for each change parameter, each from a name of its own, or :none."
  (let ((places '()))
    (dolist (entry (routine-parameters held) (nreverse places))
      (when (string= (parameter-mode entry) "change")
        (let ((found (choose-place writer
                                   (lambda (kind)
                                     (may-lend kind (parameter-kind entry)))
                                   depth
                                   :changes t)))
          (when (or (not found)
                    (member (find-held found) places :key #'find-held))
            (return :none))

          (push found places))))))

(defun set-hidden (places is-hidden)
  (dolist (place places)
    (setf (scope-name-is-hidden (find-held place)) is-hidden)))

(defun write-given (writer held places depth)
  "The arguments of a call, each its mode and node. The change ones may not be read by others."
  (let ((waiting places))
    (set-hidden places t)

    (prog1 (loop for entry in (routine-parameters held)
                 collect (list (parameter-mode entry)
                               (if (string= (parameter-mode entry) "change")
                                   (pop waiting)
                                   (write-value writer (parameter-kind entry) (1- depth)))))
      (set-hidden places nil))))

(defun list-call-parts (held given)
  (let ((parts (list (format nil "~a(" (routine-name held)))))
    (when (routine-prints held)
      (setf parts (append parts (list "out"))))

    (loop for (nil node) in given
          do (setf parts (append parts (list (if (rest parts) ", " "") node))))

    (append parts (list ")"))))

(defun write-call-start (writer kind)
  "What takes the result of a call, and the name if it gets one."
  (cond
    ((not kind) (values "" nil))
    ((is-likely writer 0.2d0) (values "_ = " nil))
    (t (let ((name (new-name writer "v")))
         (add-name writer (make-scope-name name kind))

         (values (format nil "~a: ~a = " name (kind-name kind)) name)))))

(defun write-call-of (writer held places depth)
  (let* ((given (write-given writer held places depth))
         (parts (list-call-parts held given)))
    (multiple-value-bind (start name) (write-call-start writer (routine-result held))
      (let ((line (make-node (cons start parts)
                             'work-call-line
                             (list held given name)
                             :role :line)))
        (setf (node-binds line) (if name (list name) '()))

        line))))

(defun write-call-line (writer depth)
  (let* ((prints (mode-prints (writer-mode writer)))
         (usable (remove-if-not (lambda (held)
                                  (or prints (not (routine-prints held))))
                                (declared-functions (writer-declared writer)))))
    (when (has-items usable)
      (let* ((held (pick writer usable))
             (places (choose-lent-places writer held depth)))
        (unless (eq places :none)
          (write-call-of writer held places depth))))))

(defun write-append (writer target depth)
  "An append that runs only while the list has room."
  (let* ((kind (node-kind target))
         (held (find-held target)))
    (setf (scope-name-is-hidden held) t)

    (let ((value (write-value writer (kind-item kind) depth)))
      (setf (scope-name-is-hidden held) nil)

      (let ((line (make-node (list "Bounded::append(" target ", " value ")")
                             'work-append
                             (list target value (kind-count kind)))))
        (make-node (list "when length(" target
                         (format nil ") < ~d {~%true -> " (kind-count kind))
                         line
                         (format nil "~%false -> none~%}"))
                   'work-append-when
                   (list target line (kind-count kind))
                   :role :line)))))

(defun write-list-line (writer depth)
  (let ((target (choose-place writer
                              (lambda (kind) (eq (kind-form kind) :bounded))
                              depth
                              :changes t)))
    (when target
      (if (< (draw-roll writer) 0.15d0)
          (make-node (list "Bounded::clear(" target ")") 'work-clear (list target) :role :line)
          (write-append writer target depth)))))

(defun write-exchange-line (writer depth)
  (let ((one (choose-target writer depth)))
    (when one
      (setf (scope-name-is-hidden (find-held one)) t)

      (let ((two (choose-place writer
                               (lambda (kind) (is-same-kind kind (node-kind one)))
                               depth
                               :changes t)))
        (setf (scope-name-is-hidden (find-held one)) nil)

        (when two
          (make-node (list "exchange_of(" one ", " two ")")
                     'work-exchange
                     (list one two)
                     :role :line))))))

(defun is-taken-apart (kind)
  (and (member (kind-form kind) '(:tuple :record :array))
       (or (not (eq (kind-form kind) :array))
           (< (kind-count kind) 6))))

(defun write-taken-line (writer found names items opening closing)
  (loop for name in names
        for item in items
        do (add-name writer (make-scope-name name item)))

  (let ((line (make-node (list (format nil "~a~{~a~^, ~}~a = "
                                       opening (subseq names 0 (length items)) closing)
                               found)
                         'work-take-apart
                         (list names found)
                         :role :line)))
    (setf (node-binds line) (subseq names 0 (length items)))

    line))

(defun write-take-apart (writer depth)
  (let ((found (choose-place writer #'is-taken-apart depth)))
    (when found
      (let ((kind (node-kind found))
            (names (loop repeat 8
                         collect (new-name writer "part_"))))
        (case (kind-form kind)
          (:tuple (write-taken-line writer found names (kind-items kind) "(" ")"))
          (:record nil)
          (t (write-taken-line writer
                               found
                               names
                               (loop repeat (kind-count kind)
                                     collect (kind-item kind))
                               "["
                               "]")))))))
