;;;; Calls with written functions on numbers, and the values those functions write.

(in-package :proofs-claims)

(defun choose-poked (hunt kind)
  (let ((place (choose-plain-place hunt t)))
    (if (and place (eq (node-kind place) kind))
        place
        (choose-place (hunt-writer hunt) (lambda (other) (eq other kind)) 1 :changes t))))

(defun write-poke (hunt kind value &optional lent)
  "Writes the value to a place from inside a written function, and gives the value. The place lent
is the one that the call itself passes as change, and a write to it must be refused."
  (let ((place (or lent (choose-poked hunt kind))))
    (if (not place)
        value
        (let ((name (format nil "poke_~a" (kind-name kind))))
          (add-helper hunt name (print-poke-helper name (kind-name kind)))

          (make-node (list (format nil "~a(" name) place ", " value ")")
                     'work-poke
                     (list place value (and lent t))
                     :kind kind
                     :low (node-low value)
                     :high (node-high value))))))

(defun write-part-of (place part)
  (make-node (list place part) 'work-nothing '()))

(defun write-pure-body (hunt kind count)
  "An expression on the parameters of a written function, and the names of those."
  (let* ((writer (hunt-writer hunt))
         (mark (mark-scope writer))
         (given (loop repeat count
                      collect (new-name writer "each_"))))
    (dolist (name given)
      (add-name writer (make-scope-name name kind)))

    (let ((body (if (and (is-likely writer 0.4d0) (>= (kind-high kind) 44))
                    (let ((name (first given)))
                      (make-node (list (format nil "at_near(table_of_four, ~a)" name))
                                 'work-near
                                 (list name)
                                 :kind kind
                                 :low 11
                                 :high 44))
                    (write-fitting writer kind 1))))
      (forget-names writer mark)

      (values body given))))

(defun write-body (hunt kind count &optional lent)
  "The body of a written function, which may hold a claim about what it is given."
  (multiple-value-bind (body given) (write-pure-body hunt kind count)
    (let* ((writer (hunt-writer hunt))
           (roll (draw-roll writer)))
      (cond
        ((and lent (< roll 0.08d0)) (values (write-poke hunt kind body lent) given))
        ((< roll 0.45d0)
         (let ((mark (mark-scope writer)))
           (setf body (write-poke hunt kind body))
           (forget-names writer mark)

           (values body given)))
        (t (values body given))))))

(defun write-name-result (hunt made kind parts action)
  (let ((line (make-node (cons (format nil "~a: ~a = " made (kind-name kind)) parts)
                         'work-keep-result
                         (list made action)
                         :role :line))
        (held (make-scope-name made kind)))
    (setf (node-binds line) (list made))
    (add-name (hunt-writer hunt) held)
    (focus-name hunt held)

    line))

(defun write-guard-call (hunt kind made)
  "A helper that calls the function only below a limit."
  (let* ((writer (hunt-writer hunt))
         (plain (kind-name kind))
         (limit (pick writer '(3 4 5 16)))
         (name (format nil "guard_~d_~a" limit plain)))
    (add-helper hunt name (print-guard-helper name plain limit))

    (let ((source (choose-place writer (lambda (other) (eq other kind)) 1)))
      (when source
        (multiple-value-bind (body given) (write-body hunt kind 1)
          (write-name-result
           hunt
           made
           kind
           (list (format nil "~a(" name) source (format nil ", (~a) -> " (first given)) body ")")
           (list 'act-guard source body given limit)))))))

(defun write-both-call (hunt kind made)
  "A helper that passes two numbers to the function, one of them as change."
  (let* ((writer (hunt-writer hunt))
         (plain (kind-name kind))
         (name (format nil "both_~a" plain)))
    (add-helper hunt name (print-both-helper name plain))

    (let ((target (choose-place writer (lambda (other) (eq other kind)) 1 :changes t)))
      (when target
        (set-place-hidden target t)

        (let ((second-node (write-fitting writer kind 1)))
          (multiple-value-bind (body given) (write-body hunt kind 2 target)
            (set-place-hidden target nil)

            (write-name-result
             hunt
             made
             kind
             (list (format nil "~a(" name) target ", " second-node
                   (format nil ", (~a, ~a) -> " (first given) (second given)) body ")")
             (list 'act-both target second-node body given))))))))

(defun write-number-call (hunt way)
  (let* ((writer (hunt-writer hunt))
         (kind (pick writer (remove-if-not (lambda (plain) (>= (kind-high plain) 127))
                                           *plain-kinds*))))
    (when (and (hunt-pokable hunt) (is-likely writer 0.8d0))
      (setf kind (pick writer (hunt-pokable hunt))))

    (let ((made (new-name writer "made_")))
      (if (string= way "guard")
          (write-guard-call hunt kind made)
          (write-both-call hunt kind made)))))

(defun write-lending-call (hunt depth)
  "A call with a written function, on numbers, a list or a record, or NIL."
  (declare (ignore depth))

  (let ((way (pick (hunt-writer hunt) '("guard" "both" "list" "copy" "early" "record"))))
    (cond
      ((member way '("list" "copy" "early") :test #'string=) (write-list-call hunt way))
      ((string= way "record") (write-record-call hunt))
      (t (write-number-call hunt way)))))
