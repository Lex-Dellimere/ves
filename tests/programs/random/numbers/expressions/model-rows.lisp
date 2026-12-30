;;;; The rows of a when with the patterns they match, and the values that a program shows.

(in-package :expressions-model)

;; A pattern is a function and its operands. It gives the names that a row binds, or :no.
(defun match (pattern value state)
  (apply (first pattern) value state (rest pattern)))

(defun match-when (is-matched)
  (if is-matched '() :no))

(defun work-rows (state subject rows)
  (let* ((value (run-node subject state))
         (found (loop for (nil pattern body) in rows
                      for bindings = (match pattern value state)
                      unless (eq bindings :no)
                        collect (cons bindings body))))
    (unless found
      (fail (format nil "no row for ~a" value)))

    (assert (null (rest found)) () "~d rows match ~a" (length found) value)

    (destructuring-bind (bindings . body) (first found)
      (bind-names state bindings)

      (run-node body state))))

(defun match-anything (value state)
  (declare (ignore value state))

  '())

(defun match-binding (value state name)
  (declare (ignore state))

  (list (cons name value)))

(defun match-truth (value state wanted)
  (declare (ignore state))

  (match-when (eq value wanted)))

(defun match-range (value state low high)
  (declare (ignore state))

  (match-when (<= low value high)))

(defun match-case (value state case-name inner)
  (cond
    ((string/= (picked-case value) case-name) :no)
    (inner (match inner (picked-held value) state))
    (t '())))

(defun match-tuple (value state patterns)
  (loop with bindings = '()
        for item across value
        for pattern in patterns
        for found = (match pattern item state)
        when (eq found :no)
          return :no
        do (setf bindings (append bindings found))
        finally (return bindings)))

(defun match-list (value state size is-last rest-name names is-at-end)
  "The items at one end of a list get the names, and the others the name for the rest."
  (declare (ignore state))

  (let ((count (length value)))
    (if (or (< count size) (and (not is-last) (/= count size)))
        :no
        (let ((items (if is-at-end
                         (subseq value (- count size))
                         (subseq value 0 size))))
          (append (loop for name in names
                        for item across items
                        collect (cons name item))
                  (when rest-name
                    (list (cons rest-name (if is-at-end
                                              (subseq value 0 (- count size))
                                              (subseq value size))))))))))

(defun match-outside (value state ranges name)
  (declare (ignore state))

  (cond
    ((some (lambda (range)
             (<= (car range) value (cdr range)))
           ranges)
     :no)
    (name (list (cons name value)))
    (t '())))

(defun match-equal (value state node)
  (match-when (is-equal-value value (run-node node state))))

(defun match-unequal (value state node)
  (match-when (not (is-equal-value value (run-node node state)))))

(defun match-cases (value state case-names)
  (declare (ignore state))

  (match-when (member (picked-case value) case-names :test #'string=)))

(defun match-case-bound (value state case-name name)
  (declare (ignore state))

  (if (string= (picked-case value) case-name)
      (list (cons name (picked-held value)))
      :no))

(defun match-guard (value state name guard memo)
  "Keeps in the memo what the guard said, for the row without one behind it."
  (set-name state name value)
  (setf (car memo) (run-node guard state))

  (match-when (car memo)))

(defun match-unguarded (value state memo)
  (declare (ignore value state))

  (match-when (not (car memo))))

(defun match-pair (value state low high inner)
  (if (<= low (svref value 0) high)
      (match inner (svref value 1) state)
      :no))

(defun match-above (value state low)
  (declare (ignore state))

  (match-when (> (svref value 0) low)))

(defun show (printer value stream)
  (apply (first printer) value stream (rest printer)))

(defun show-number (value stream)
  (format stream "~d " value))

(defun show-truth (value stream)
  (write-string (if value "true " "false ") stream))

(defun show-fields (value stream printers)
  (loop for printer in printers
        for item across value
        do (show printer item stream)))

(defun show-items (value stream printer)
  (loop for item across value
        do (show printer item stream)))

(defun show-case (value stream table)
  "The table holds for each case its name, its number and the printer of what it holds."
  (destructuring-bind (number printer)
      (rest (assoc (picked-case value) table :test #'string=))
    (format stream "~d " number)

    (when printer
      (show printer (picked-held value) stream))))

(defun work-show-line (state printer name)
  (show printer (read-state state name) (state-printed state))
  (terpri (state-printed state))

  nil)
