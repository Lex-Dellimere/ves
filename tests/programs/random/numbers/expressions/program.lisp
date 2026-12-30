;;;; Writes a whole program into its draft: the declarations, the first reactor and a second one.

(in-package :expressions-writer)

(defun write-argument (writer index)
  "An argument of the program: its name with its kind, and the lines that read it."
  (let* ((kind (pick writer *plain-kinds*))
         (name (new-name writer "a")))
    (add-name writer (make-scope-name name kind))

    (values (cons name kind)
            (format nil "~a: ~a = wrap(Show::argument(given, ~d), ~a)~%_ = ~a~%"
                    name (kind-name kind) (1+ index) (kind-name kind) name))))

(defun write-arguments (writer)
  (let ((arguments '())
        (starts '()))
    (dotimes (index (draw-from writer 2 5))
      (multiple-value-bind (argument start) (write-argument writer index)
        (push argument arguments)
        (push start starts)))

    (setf (draft-arguments (writer-draft writer)) (nreverse arguments))
    (setf (draft-start (writer-draft writer)) (format nil "~{~a~}" (nreverse starts)))))

(defun list-proof-lines (writer part)
  (let ((prover (writer-prover writer)))
    (when prover
      (funcall (funcall part prover) writer))))

(defun list-function-calls (writer)
  "One more line for each function, which calls one of them."
  (loop repeat (length (declared-functions (writer-declared writer)))
        for line = (write-call-line writer 3)
        when line
          collect (end-line line)))

(defun write-main-lines (writer)
  (setf (mode-budget (writer-mode writer)) (size-budget writer 3 14))

  (let* ((first-lines (list-proof-lines writer #'prover-prologue))
         (lines (write-statements writer (draw-from writer 3 10) 3 3))
         (last-lines (list-proof-lines writer #'prover-epilogue))
         (calls (list-function-calls writer)))
    (append first-lines lines last-lines calls)))

(defun is-named (prefix held)
  (eql (search prefix (scope-name-text held)) 0))

(defun write-show-lines (writer names)
  (loop for held in names
        collect (write-show-line writer held)))

(defun list-shown-names (writer mark)
  "The values that the compiler worked out, and the names of the first reactor."
  (let ((scope (coerce (writer-scope writer) 'list)))
    (append (remove-if-not (lambda (held) (is-named "known_" held)) scope)
            (nthcdr mark scope))))

(defun prepare-main (writer)
  (when (writer-prover writer)
    (funcall (prover-hand-on (writer-prover writer)) writer))

  (let ((mode (writer-mode writer)))
    (setf (mode-result mode) nil)
    (setf (mode-prints mode) t)
    (setf (mode-loops mode) 0)))

(defun write-body-of-program (writer)
  (declare-types writer)
  (declare-tables writer)
  (when (is-likely writer 0.25d0)
    (write-secret writer))

  (loop repeat (draw-from writer 1 4)
        do (write-function writer))

  (declare-known writer))

(defun write-draft (writer)
  (write-body-of-program writer)
  (prepare-main writer)
  (write-arguments writer)

  (let* ((mark (mark-scope writer))
         (lines (write-main-lines writer))
         (shows (write-show-lines writer (list-shown-names writer mark))))
    (setf (draft-body (writer-draft writer)) (append lines shows))

    (when (is-likely writer 0.3d0)
      (write-second-reactor writer mark))

    (writer-draft writer)))

(defun write-state (writer)
  (let* ((kind (pick-kind writer))
         (value (write-value writer kind 1)))
    (list (new-name writer "state_") kind value)))

(defun write-states (writer)
  (setf (mode-in-table (writer-mode writer)) t)

  (let ((states (loop repeat (draw-from writer 1 5)
                      collect (write-state writer))))
    (setf (mode-in-table (writer-mode writer)) nil)

    states))

(defun list-outer-names (writer mark)
  "The names before those of the first reactor, without its arguments."
  (let ((names (make-growing)))
    (loop for held across (writer-scope writer)
          repeat mark
          unless (is-named "a" held)
            do (add-item held names))

    names))

(defun write-messages (writer)
  (let* ((kind (pick-kind writer))
         (count (draw-from writer 1 5)))
    (multiple-value-bind (node name)
        (write-function-argument writer (writer-usize writer) kind 2 :low 0 :high count)
      (make-messages :source node :name name :count count :kind kind))))

(defun write-input-lines (writer)
  (let ((inside (mark-scope writer))
        (lines (write-statements writer (draw-from writer 1 5) 3 3)))
    (forget-names writer inside)

    lines))

(defun write-second-reactor (writer mark)
  "A second reactor with state that takes a few messages, sent when the first one ends."
  (let ((outer (writer-scope writer))
        (draft (writer-draft writer)))
    (setf (draft-messages draft) (write-messages writer))
    (setf (writer-scope writer) (list-outer-names writer mark))

    (let ((states (write-states writer))
          (bound (new-name writer "message_")))
      (loop for (name kind) in states
            do (add-name writer (make-scope-name name kind :changes t)))

      (add-name writer (make-scope-name bound (messages-kind (draft-messages draft))))
      (setf (mode-budget (writer-mode writer)) (size-budget writer 2 8))

      (let* ((lines (write-input-lines writer))
             (names (remove-if-not (lambda (held) (is-named "state_" held))
                                   (coerce (writer-scope writer) 'list)))
             (shows (write-show-lines writer names)))
        (setf (draft-second-reactor draft)
              (make-second-reactor :states states :bound bound :lines (append lines shows)))
        (setf (writer-scope writer) outer)))))
