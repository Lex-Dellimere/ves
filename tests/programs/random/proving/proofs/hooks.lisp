;;;; Where the claims join what the writer of expressions writes.

(in-package :proofs-claims)

(defun list-start-kinds (hunt)
  "The arrays, records and lists of which three values start every program."
  (let ((byte-kind (find-plain-kind "u8"))
        (trio (hunt-record hunt)))
    (list (array-of byte-kind 4)
          (array-of (find-plain-kind "i32") 3)
          (array-of (find-plain-kind "u64") 2)
          (array-of (find-plain-kind "u16") 5)
          trio
          trio
          (bounded-of byte-kind 4)
          (bounded-of (find-plain-kind "u32") 3))))

(defun write-start-line (hunt kind)
  (let* ((writer (hunt-writer hunt))
         (name (new-name writer "start_"))
         (value (write-value writer kind 1))
         (line (make-node (list (format nil "var ~a: ~a = " name (kind-name kind))
                                value
                                (format nil "~%"))
                          'work-declare
                          (list name value)
                          :role :line)))
    (setf (node-binds line) (list name))
    (add-name writer (make-scope-name name kind :changes t))

    line))

(defun write-prologue (hunt)
  "A few values made from the arguments that the statements can guard, change and lend."
  (let* ((writer (hunt-writer hunt))
         (source (writer-source writer))
         (numbers (choose-some source '("u8" "u16" "u32" "u64" "i32" "i16") 2))
         (kinds (loop for name in numbers
                      append (list (find-plain-kind name) (find-plain-kind name)))))
    (setf (hunt-pokable hunt) (mapcar #'find-plain-kind numbers))

    (loop for kind in (append kinds (choose-some source (list-start-kinds hunt) 3))
          collect (write-start-line hunt kind))))

(defun write-ending-step (hunt)
  "One line of the last part of the first reactor, or NIL."
  (let* ((writer (hunt-writer hunt))
         (roll (draw-roll writer)))
    (cond
      ((< roll 0.5d0) (write-lending-call hunt 2))
      ((< roll 0.8d0) (write-claim hunt))
      (t (incf (mode-budget (writer-mode writer)) 2)
         (write-guard hunt 2 2)))))

(defun write-epilogue (hunt)
  "Calls with written functions, with guards before them and claims after them."
  (end-lines (loop repeat (draw-from (hunt-writer hunt) 4 9)
                   collect (write-ending-step hunt))))

(defun write-proof-statement (hunt room depth)
  "A statement with a guard, a claim or a change in it, or NIL."
  (let ((roll (draw-roll (hunt-writer hunt))))
    (cond
      ((and (< roll 0.08d0) (> room 0))
       (or (write-length-guard hunt room depth) (write-claim hunt)))
      ((< roll 0.4d0) (write-claim hunt))
      ((and (< roll 0.6d0) (> room 0)) (write-guard hunt room depth))
      ((< roll 0.7d0) (write-leave hunt))
      ((< roll 0.75d0) (write-change hunt))
      ((< roll 0.95d0)
       (or (write-lending-call hunt depth)
           (write-lending-call hunt depth)
           (write-claim hunt)))
      (t (write-narrow-name hunt)))))

(defun make-proof-hooks (hunt)
  (make-prover
   :statement (lambda (writer room depth)
                (declare (ignore writer))
                (write-proof-statement hunt room depth))
   :promise (lambda (writer result parameters body)
              (declare (ignore writer body))
              (write-promise hunt result parameters))
   :hand-on (lambda (writer)
              (declare (ignore writer))
              (write-chains hunt))
   :prologue (lambda (writer)
               (declare (ignore writer))
               (write-prologue hunt))
   :epilogue (lambda (writer)
               (declare (ignore writer))
               (write-epilogue hunt))))
