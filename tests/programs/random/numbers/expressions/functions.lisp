;;;; Writes the functions of a program: plain ones, ones on secrets and ones that call themselves.

(in-package :expressions-writer)

(defun add-function-parameter (writer)
  (let ((mode (pick writer '("" "" "" "" "copy" "change")))
        (kind (pick-kind writer)))
    (when (and (member (kind-form kind) '(:array :bounded)) (is-likely writer 0.4d0))
      (setf mode (pick writer '("" "" "change")))
      (setf kind (view-of (kind-item kind) (+ (kind-count kind) (pick writer '(0 0 3 30))))))

    (let ((name (new-name writer "p")))
      (add-name writer (make-scope-name name kind :changes (string/= mode "")))

      (make-parameter mode name kind))))

(defun pick-parameters (writer)
  (loop repeat (pick writer '(1 2 2 3 3 4 5 7 9))
        collect (add-function-parameter writer)))

(defun print-parameters (held)
  (append (when (routine-prints held)
            (list "change out: Stdout"))
          (loop for entry in (routine-parameters held)
                collect (string-trim " " (format nil "~a ~a: ~a"
                                                 (parameter-mode entry)
                                                 (parameter-name entry)
                                                 (kind-name (parameter-kind entry)))))))

(defun print-head (held)
  (let ((result (routine-result held)))
    (format nil "~a(~{~a~^, ~}) = ~a "
            (routine-name held)
            (print-parameters held)
            (if result (kind-name result) "none"))))

(defun size-budget (writer low high)
  "How many statements may come, as the size of the programs asks."
  (truncate (* (draw-from writer low high) (writer-size writer))))

(defun set-function-mode (writer result)
  (let ((mode (writer-mode writer)))
    (setf (mode-result mode) result)
    (setf (mode-prints mode) (is-likely writer 0.25d0))
    (setf (mode-budget mode) (size-budget writer 1 9))))

(defun make-promise (writer held body)
  (let ((prover (writer-prover writer))
        (result (routine-result held)))
    (when (and prover result)
      (funcall (prover-promise prover) writer result (routine-parameters held) body))))

(defun finish-function (writer held lines last-node)
  (let* ((body (write-block lines last-node (routine-result held)))
         (promise (make-promise writer held body)))
    (setf (routine-body held) body)
    (setf (routine-promise held) promise)

    (add-declaration writer (append (list (print-head held))
                                    (when promise
                                      (list promise))
                                    (list body (format nil "~%~%"))))))

(defun end-function (writer held outer)
  (setf (writer-scope writer) outer)
  (add-item held (declared-functions (writer-declared writer))))

(defun is-to-recurse (writer held)
  (and (routine-result held)
       (is-likely writer 0.25d0)
       (notany (lambda (entry) (string= (parameter-mode entry) "change"))
               (routine-parameters held))))

(defun write-function (writer)
  (setf (mode-in-table (writer-mode writer)) nil)

  (let* ((name (new-name writer "function_"))
         (outer (writer-scope writer))
         (parameters (progn (setf (writer-scope writer) (copy-growing outer))
                            (pick-parameters writer)))
         (result (when (is-likely writer 0.85d0)
                   (pick-kind writer))))
    (set-function-mode writer result)

    (let* ((lines (write-statements writer (draw-from writer 0 5) 3 3))
           (last-node (when result
                        (write-whole writer result 3 2)))
           (held (make-routine :name name
                               :parameters parameters
                               :result result
                               :prints (mode-prints (writer-mode writer)))))
      (when (and (not result) (not lines))
        (setf last-node (make-node (list "none") 'work-nothing '())))

      (if (is-to-recurse writer held)
          (write-recursion writer held lines last-node)
          (finish-function writer held lines last-node))

      (end-function writer held outer))))

(defun add-secret-parameter (writer index)
  "The parameter and its text, which says whether it is secret."
  (let* ((kind (pick writer *plain-kinds*))
         (name (new-name writer "p"))
         (is-secret (or (= index 0) (is-likely writer 0.6d0))))
    (add-name writer (make-scope-name name kind))

    (values (make-parameter "" name kind)
            (format nil "~a: ~:[~;secret ~]~a" name is-secret (kind-name kind)))))

(defun write-secret-line (writer)
  (let* ((kind (pick writer *plain-kinds*))
         (value (write-fitting writer kind 3))
         (name (new-name writer "hidden_"))
         (line (make-node (list (format nil "~a: secret ~a = " name (kind-name kind))
                                value
                                (format nil "~%"))
                          'work-declare
                          (list name value)
                          :role :line)))
    (setf (node-binds line) (list name))
    (add-name writer (make-scope-name name kind))

    line))

(defun write-secret-ending (writer kind)
  (let* ((name (new-name writer "hidden_"))
         (value (write-fitting writer kind 3)))
    (make-node (list (format nil "~a: secret ~a = " name (kind-name kind))
                     value
                     (format nil "~%declassify(~a)" name))
               'work-pass
               (list value)
               :kind kind)))

(defun write-secret-body (writer)
  "The lines, the last value and the result of a function on secrets."
  (setf (mode-in-secret (writer-mode writer)) t)

  (let* ((lines (loop repeat (draw-from writer 1 5)
                      collect (write-secret-line writer)))
         (result (pick writer *plain-kinds*))
         (ending (write-secret-ending writer result)))
    (setf (mode-in-secret (writer-mode writer)) nil)

    (values lines ending result)))

(defun write-secret (writer)
  "A function on secret numbers: no branch, index or fault in it depends on them."
  (let ((name (new-name writer "function_"))
        (outer (writer-scope writer))
        (parameters '())
        (written '()))
    (setf (writer-scope writer) (make-growing))

    (dotimes (index (draw-from writer 1 4))
      (multiple-value-bind (entry text) (add-secret-parameter writer index)
        (push entry parameters)
        (push text written)))

    (multiple-value-bind (lines ending result) (write-secret-body writer)
      (let* ((body (write-block lines ending result))
             (held (make-routine :name name
                                 :parameters (reverse parameters)
                                 :result result
                                 :body body)))
        (add-declaration writer (list (format nil "~a(~{~a~^, ~}) = ~a "
                                              name (reverse written) (kind-name result))
                                      body
                                      (format nil "~%~%")))

        (end-function writer held outer)))))

(defun write-recursion-call (writer held left)
  "The call of the function by itself with a count one smaller."
  (let ((inner (loop for entry in (rest (routine-parameters held))
                     collect (write-value writer (parameter-kind entry) 2))))
    (make-node (append (list (format nil "~a(~:[~;out, ~]" (routine-name held)
                                     (routine-prints held))
                             (format nil "~a - 1" left))
                       (loop for node in inner
                             append (list ", " node))
                       (list ")"))
               'work-recurse
               (list held left inner)
               :kind (routine-result held))))

(defun write-added (writer call kind)
  "The call with a number on it, so it is no tail call."
  (let* ((more (write-fitting writer kind 1 (lambda (node)
                                              (is-like-signed node kind))))
         (sign (pick writer #("+%" "-%" "*%"))))
    (make-node (write-operation call sign more)
               'work-wrap-more
               (list (find-operator sign) call more kind)
               :kind kind)))

(defun write-countdown (writer held last-node left)
  "The last value of a function that calls itself, and whether it is a tail call."
  (let* ((again (write-recursion-call writer held left))
         (result (routine-result held))
         (is-tail (not (and (is-number-kind result)
                            (not (kind-base result))
                            (is-likely writer 0.5d0))))
         (count (parameter-name (first (routine-parameters held)))))
    (unless is-tail
      (setf again (write-added writer again result)))

    (values (make-node (list (format nil "when ~a {~%0 -> " count)
                             last-node
                             (format nil "~%~a -> " left)
                             again
                             (format nil "~%}"))
                       'work-count-down
                       (list count left last-node again)
                       :kind result)
            is-tail)))

(defun write-recursion (writer held lines last-node)
  "A function that calls itself with a count that falls."
  (let ((count (new-name writer "count_"))
        (small (find-plain-kind "u8")))
    (push (make-parameter "" count small) (routine-parameters held))

    (let ((left (new-name writer "left_")))
      (add-name writer (make-scope-name left small :low 1 :high 255))

      (multiple-value-bind (ending is-tail) (write-countdown writer held last-node left)
        (setf (routine-body held) (write-block lines ending (routine-result held)))
        (add-declaration writer (list (print-head held)
                                      (routine-body held)
                                      (format nil " $ {~%~a~%}~%~%"
                                              (if is-tail
                                                  (format nil "decreases ~a" count)
                                                  "depth 30"))))
        ;; A caller passes a small count.
        (setf (first (routine-parameters held))
              (make-parameter "" count (writer-count-kind writer)))))))
