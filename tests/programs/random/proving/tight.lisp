;;;; Ranges that leave out a value which an expression reaches, so the compiler has to refuse them.

(defpackage :tight
  (:use :cl :ves-base/seeded-random :routines :steps :tight-parts)
  (:export #:write-program))

(in-package :tight)

(defparameter *most* 1000000)

(defparameter *function-count* 8)

(defparameter *largest-asked* 1000000000)

;; A function that has to be refused, its lines and a value that its result type leaves out.
(defstruct asked
  name
  first-line
  last-line
  value)

;; A body is a statement whose work gives the value of the function.

(defun make-value-body (maker)
  (let ((part (make-tight-expression maker (draw-range (maker-source maker) 1 4))))
    (make-statement :lines (list (expression-text part))
                    :work (expression-work part))))

(defun indent-body (body)
  (loop for line in (statement-lines body)
        collect (concatenate 'string "        " line)))

(defun print-two-rows (value first-row second-row one two)
  (append (list (format nil "when ~a {" value) (format nil "    ~a -> {" first-row))
          (indent-body one)
          (list "    }" (format nil "    ~a -> {" second-row))
          (indent-body two)
          (list "    }" "}")))

(defun work-out-body (body given)
  (funcall (statement-work body) given))

(defun make-tested-body (maker depth)
  (let* ((test (make-test maker 2))
         (one (make-body maker (1- depth)))
         (two (make-body maker (1- depth))))
    (make-statement
     :lines (print-two-rows (expression-text test) "true" "false" one two)
     :work (lambda (given) (work-out-body (if (work-out test given) one two) given)))))

(defun make-rows-of-name (maker depth name low middle)
  (let* ((one (make-body maker (1- depth)))
         (two (make-body maker (1- depth)))
         (row (if (< low middle)
                  (format nil "~d..~d" low middle)
                  (princ-to-string low))))
    (make-statement
     :lines (print-two-rows name row "_" one two)
     :work (lambda (given)
             (let ((number (rest (assoc name given :test #'string=))))
               (work-out-body (if (<= number middle) one two) given))))))

(defun make-row-body (maker depth)
  "A when over one of the three numbers, when its range starts at 0 or above."
  (let* ((source (maker-source maker))
         (name (string-downcase (ranged-name (choose source (maker-types maker)))))
         (bounds (find name (maker-names maker) :key #'ranged-name :test #'string=))
         (low (ranged-low bounds))
         (middle (draw-range source low (ranged-high bounds))))
    (if (minusp low)
        (make-body maker (1- depth))
        (make-rows-of-name maker depth name low middle))))

(defun make-body-with-name (maker name depth)
  "A body which may read one name more."
  (let ((outer-names (maker-names maker)))
    (setf (maker-names maker)
          (append outer-names (list (make-ranged :name name :low (- *most*) :high *most*))))

    (let ((body (make-body maker depth)))
      (setf (maker-names maker) outer-names)

      body)))

(defun make-set-work (test one two name body)
  (lambda (given)
    (let ((number (work-out (if (work-out test given) one two) given)))
      (when (> (abs number) *most*)
        (give-up))

      (work-out-body body (acons name number given)))))

(defun make-set-body (maker depth)
  "A name that two rows set, and a body that may read it."
  (let* ((name (format nil "set_~d" (incf (maker-set-count maker))))
         (test (make-test maker 1))
         (one (make-tight-expression maker 1))
         (two (make-tight-expression maker 1))
         (body (make-body-with-name maker name (1- depth))))
    (make-statement
     :lines (append (list (format nil "~a: Wide = when ~a {" name (expression-text test))
                          (format nil "    true -> ~a" (expression-text one))
                          (format nil "    false -> ~a" (expression-text two))
                          "}")
                    (statement-lines body))
     :work (make-set-work test one two name body))))

(defun make-body (maker depth)
  "The lines of a body that end in its value."
  (let ((way (draw-fraction (maker-source maker))))
    (cond
      ((or (zerop depth) (< way 0.25d0)) (make-value-body maker))
      ((< way 0.65d0) (make-tested-body maker depth))
      ((< way 0.8d0) (make-row-body maker depth))
      (t (make-set-body maker depth)))))

(defun list-numbers (bounds)
  (loop for number from (ranged-low bounds) to (ranged-high bounds)
        collect number))

(defun collect-values (maker work)
  (destructuring-bind (one two three) (maker-types maker)
    (let ((found (make-hash-table)))
      (dolist (first-number (list-numbers one))
        (dolist (second-number (list-numbers two))
          (dolist (third-number (list-numbers three))
            (let ((given (list (cons "one" first-number)
                               (cons "two" second-number)
                               (cons "three" third-number))))
              (setf (gethash (funcall work given) found) t)))))

      (loop for number being the hash-keys of found
            collect number))))

(defun find-reached (maker work)
  "Every value the function gives, or nil when it has none for some numbers."
  (call-while-defined (lambda () (collect-values maker work))))

(defun is-askable (reached)
  (and (rest reached)
       (<= (reduce #'max reached :key #'abs) *largest-asked*)))

(defun add-function (lines name result body)
  "Adds the function to the vector of lines and gives its first and last line."
  (let ((first-line (1+ (length lines))))
    (vector-push-extend (format nil "~a(one: One, two: Two, three: Three) = ~a {" name result)
                        lines)

    (dolist (line (statement-lines body))
      (vector-push-extend (concatenate 'string "    " line) lines))

    (vector-push-extend "}" lines)

    (values first-line (length lines))))

(defun ask-for-end (lines number end least most left-out body)
  (let ((name (format nil "~a_~d" end number))
        (result (format nil "Result~d~:(~a~)" number end)))
    (vector-push-extend "" lines)
    (vector-push-extend (format nil "type ~a: i32 ? ~d..~d" result least most) lines)
    (vector-push-extend "" lines)

    (multiple-value-bind (first-line last-line) (add-function lines name result body)
      (make-asked :name name :first-line first-line :last-line last-line :value left-out))))

(defun ask-for-ends (lines number body reached)
  "The function twice, without its lowest value and without its highest one."
  (let* ((low (reduce #'min reached))
         (high (reduce #'max reached))
         (without-low (ask-for-end lines number "lowest" (1+ low) high low body))
         (without-high (ask-for-end lines number "highest" low (1- high) high body)))
    (list without-low without-high)))

(defun print-types (maker)
  (let ((lines (loop for bounds in (maker-types maker)
                     collect (format nil "type ~a: i32 ? ~d..~d"
                                     (ranged-name bounds)
                                     (ranged-low bounds)
                                     (ranged-high bounds)))))
    (append lines (list (format nil "type Wide: i32 ? -~d..~d" *most* *most*)))))

(defun write-functions (maker)
  "The lines of the program above its reactor, and what has to be refused."
  (let* ((head (print-types maker))
         (lines (make-array (length head) :adjustable t :fill-pointer t :initial-contents head))
         (asked '()))
    (dotimes (number *function-count*)
      (let* ((body (make-body maker (draw-below (maker-source maker) 4)))
             (reached (find-reached maker (statement-work body))))
        (when (is-askable reached)
          (setf asked (append asked (ask-for-ends lines number body reached))))))

    (values (coerce lines 'list) asked)))

(defun draw-bounds (source name)
  (let* ((far (draw-range source -20 20))
         (low (choose source (list 0 0 1 -5 -12 3 far))))
    (make-ranged :name name :low low :high (+ low (choose source '(1 2 5 7 11 13))))))

(defun rename-for-type (bounds)
  (make-ranged :name (string-capitalize (ranged-name bounds))
               :low (ranged-low bounds)
               :high (ranged-high bounds)))

(defun start-maker (source)
  (let ((names (loop for name in '("one" "two" "three")
                     collect (draw-bounds source name))))
    (make-maker :source source
                :names names
                :types (mapcar #'rename-for-type names))))

(defun is-refused (asked refusals)
  "Whether one of the refusals, each a line and a code, stands in the function."
  (loop for (line . nil) in refusals
        thereis (<= (asked-first-line asked) line (asked-last-line asked))))

(defun judge-refusals (asked-functions refusals)
  (loop for asked in asked-functions
        unless (is-refused asked refusals)
          return (format nil "~a builds, and it gives ~d too"
                         (asked-name asked) (asked-value asked))))

(defun write-program (seed)
  "A program that the compiler only checks. Its judge takes what the compiler refuses."
  (multiple-value-bind (lines asked) (write-functions (start-maker (make-chance seed)))
    (make-program :text (format nil "~a~%~%~a" (join-lines lines) (print-reactor '()))
                  :judge (lambda (refusals) (judge-refusals asked refusals)))))
