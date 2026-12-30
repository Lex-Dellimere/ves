;;;; Random numbers and tests made out of names, each as its text and as work on a model.

(defpackage :floats-numbers
  (:use :cl :ves-base/seeded-random :routines :steps :floats-model)
  (:export #:*literals* #:maker #:make-maker #:maker-source #:maker-lists
           #:draw-index #:draw-number #:draw-test #:draw-item))

(in-package :floats-numbers)

(defparameter *literals*
  '("0.5" "1.0" "2.0" "3.0" "0.1" "0.7" "10.0" "1000.0" "16777216.0" "0.001" "1.5"
    "(-1.0)" "(-0.3)" "(-2.5)" "123456.79" "4294967296.0" "0.00001"))

(defparameter *signs*
  (list (cons "+" #'+)
        (cons "-" #'-)
        (cons "*" #'*)))

(defparameter *comparisons*
  (list (cons "<" #'<)
        (cons "<=" #'<=)
        (cons ">" #'>)
        (cons ">=" #'>=)
        (cons "==" #'=)
        (cons "!=" #'/=)))

;; The types of the arguments of many.
(defparameter *many-types*
  '("f32" "u32" "f64" "f32" "f32" "i32" "f64" "f32" "f32" "f32" "f64"))

(defparameter *number-makers*
  '((draw-read . 6) (draw-calculation . 38) (draw-quotient . 8) (draw-limit . 6)
    (draw-negation . 16) (draw-from-other . 14) (draw-from-whole . 10)))

(defparameter *single-makers*
  '((draw-call-of-many . 4) (draw-call-of-chain . 4)))

;; Names are an alist from each name to its type, and "at" is the type of a counter.
;; The lists of a maker are an alist from the name of a list to the type of its items.
(defstruct maker
  source
  lists)

(defun pick-name (source names is-fitting)
  (choose source (loop for (name . type) in names
                       when (funcall is-fitting type)
                         collect name)))

(defun read-binding (name)
  (read-value (make-value :name name)))

(defun draw-name (maker type names)
  (read-binding (pick-name (maker-source maker)
                           names
                           (lambda (held) (string= held type)))))

(defun draw-literal (maker type &optional is-positive)
  (let* ((fitting (if is-positive
                      (remove #\( *literals* :key (lambda (text) (char text 0)))
                      *literals*))
         (text (choose (maker-source maker) fitting))
         (value (written-value text type)))
    (make-expression :text text
                     :work (constantly value))))

(defun draw-index (maker names)
  "An index into a list of four."
  (let* ((source (maker-source maker))
         (counters (loop for (name . type) in names
                         when (string= type "at")
                           collect name))
         (more (draw-below source 4)))
    (if (and counters (< (draw-fraction source) 0.7d0))
        (let ((name (choose source counters)))
          (make-expression :text (format nil "(~a +% ~d) & 3" name more)
                           :work (lambda (given) (logand (+ (read-name given name) more) 3))))
        (make-expression :text (princ-to-string more)
                         :work (constantly more)))))

(defun draw-read-of-list (maker names fitting)
  (let* ((name (choose (maker-source maker) fitting))
         (index (draw-index maker names)))
    (make-expression :text (format nil "~a[~a]" name (expression-text index))
                     :work (lambda (given)
                             (aref (read-name given name) (work-out index given))))))

(defun draw-read (maker type names depth)
  "A name of the type, or an item of a list of the type."
  (declare (ignore depth))

  (let ((fitting (loop for (name . held) in (maker-lists maker)
                       when (string= held type)
                         collect name)))
    (if (or (null fitting) (> (draw-fraction (maker-source maker)) 0.3d0))
        (draw-name maker type names)
        (draw-read-of-list maker names fitting))))

(defun list-makers (type)
  (if (string= type "f32")
      (append *number-makers* *single-makers*)
      *number-makers*))

(defun draw-number (maker type names depth)
  (if (<= depth 0)
      (draw-read maker type names depth)
      (funcall (choose-weighted (maker-source maker) (list-makers type)) maker type names depth)))

(defun make-converted (text type work)
  (make-expression :text text
                   :work (lambda (given) (convert-number (funcall work given) type))))

(defun draw-second (maker type names depth)
  "A literal or another number."
  (if (< (draw-fraction (maker-source maker)) 0.4d0)
      (draw-literal maker type)
      (draw-number maker type names depth)))

(defun draw-calculation (maker type names depth)
  (let* ((sign (choose (maker-source maker) (mapcar #'car *signs*)))
         (act (rest (assoc sign *signs* :test #'string=)))
         (one (draw-number maker type names (1- depth)))
         (two (draw-second maker type names (1- depth))))
    (make-converted (format nil "clamp(~a ~a ~a, ~a)"
                            (expression-text one) sign (expression-text two) type)
                    type
                    (lambda (given) (funcall act (work-out one given) (work-out two given))))))

(defun draw-greater (maker type names depth least)
  "The greater of another number and the least one."
  (let ((other (draw-number maker type names depth)))
    (make-expression :text (format nil "max([~a, ~a])"
                                   (expression-text other) (expression-text least))
                     :work (lambda (given)
                             (python-max (work-out other given) (work-out least given))))))

(defun draw-quotient (maker type names depth)
  (let ((one (draw-number maker type names (1- depth)))
        (two (draw-literal maker type t)))
    (when (< (draw-fraction (maker-source maker)) 0.5d0)
      (setf two (draw-greater maker type names (1- depth) two)))

    (make-converted (format nil "clamp(~a / ~a, ~a)"
                            (expression-text one) (expression-text two) type)
                    type
                    (lambda (given) (/ (work-out one given) (work-out two given))))))

(defun draw-limit (maker type names depth)
  (destructuring-bind (word act)
      (choose (maker-source maker) (list (list "min" #'python-min) (list "max" #'python-max)))
    (let ((one (draw-number maker type names (1- depth)))
          (two (draw-literal maker type)))
      (make-expression :text (format nil "~a([~a, ~a])"
                                     word (expression-text one) (expression-text two))
                       :work (lambda (given)
                               (funcall act (work-out one given) (work-out two given)))))))

(defun draw-negation (maker type names depth)
  "The other sign, which takes one step without a call, also beside the result of a call."
  (declare (ignore depth))

  (let ((one (draw-name maker type names)))
    (make-expression :text (format nil "(-~a)" (expression-text one))
                     :work (lambda (given) (- (work-out one given))))))

(defun draw-from-other (maker type names depth)
  (if (string= type "f64")
      (let ((one (draw-number maker "f32" names (1- depth))))
        (make-expression :text (format nil "(~a as f64)" (expression-text one))
                         :work (expression-work one)))
      (let ((one (draw-number maker "f64" names (1- depth))))
        (make-converted (format nil "clamp(~a, f32)" (expression-text one))
                        "f32"
                        (expression-work one)))))

(defun draw-from-whole (maker type names depth)
  (declare (ignore depth))

  (let* ((source (maker-source maker))
         (held (choose source (remove-if-not #'is-whole-type (mapcar #'cdr names))))
         (one (draw-name maker held names)))
    (make-converted (format nil "(~a as ~a)" (expression-text one) type)
                    type
                    (expression-work one))))

(defun work-out-all (parts given)
  (loop for part in parts
        collect (work-out part given)))

(defun draw-argument (maker type names)
  (if (is-whole-type type)
      (draw-name maker type names)
      (draw-number maker type names 0)))

(defun draw-call-of-many (maker type names depth)
  (declare (ignore type depth))

  (let ((parts (loop for held in *many-types*
                     collect (draw-argument maker held names))))
    (make-expression :text (format nil "many(~{~a~^, ~})" (mapcar #'expression-text parts))
                     :work (lambda (given)
                             (apply #'work-out-many (work-out-all parts given))))))

(defun hold-near (number)
  (python-max -100d0 (python-min 100d0 number)))

(defun draw-call-of-chain (maker type names depth)
  (declare (ignore type depth))

  (let ((parts (loop repeat 3
                     collect (draw-number maker "f32" names 0))))
    (make-expression :text (format nil "chain(~{clamp(~a, Near)~^, ~})"
                                   (mapcar #'expression-text parts))
                     :work (lambda (given)
                             (apply #'work-out-chain
                                    (mapcar #'hold-near (work-out-all parts given)))))))

(defun draw-test (maker names)
  (let* ((source (maker-source maker))
         (type (choose source '("f32" "f64")))
         (sign (choose source (mapcar #'car *comparisons*)))
         (act (rest (assoc sign *comparisons* :test #'string=)))
         (one (draw-number maker type names 1))
         (two (draw-second maker type names 0)))
    (make-expression :text (format nil "~a ~a ~a" (expression-text one) sign (expression-text two))
                     :work (lambda (given)
                             (funcall act (work-out one given) (work-out two given))))))

(defun make-reading (near far)
  (make-expression :text (format nil "Reading { near = ~a, number = wrap(n, u16), far = ~a }"
                                 (expression-text near) (expression-text far))
                   :work (lambda (given)
                           (list (work-out near given)
                                 (logand (read-name given "n") #xFFFF)
                                 (work-out far given)))))

(defun make-case-of (name number)
  "A case of a choice that holds the number."
  (make-expression :text (format nil "~a(~a)" name (expression-text number))
                   :work (lambda (given) (cons name (work-out number given)))))

(defun list-maybe-forms (near)
  (let ((some-form (make-expression :text (format nil "Some(~a)" (expression-text near))
                                    :work (expression-work near))))
    (list some-form
          some-form
          (make-expression :text "Nothing" :work (constantly nil)))))

(defun list-held-forms (near far)
  (list (make-case-of "Cold" near)
        (make-case-of "Far" far)
        (make-expression :text "Empty" :work (constantly (cons "Empty" 0)))))

(defun draw-item (maker type names)
  "A value for one place of a list."
  (if (is-float-type type)
      (draw-number maker type names 1)
      (let ((near (draw-number maker "f32" names 1))
            (far (draw-number maker "f64" names 1)))
        (cond
          ((string= type "Reading") (make-reading near far))
          ((string= type "Maybe<f32>")
           (choose (maker-source maker) (list-maybe-forms near)))
          (t (choose (maker-source maker) (list-held-forms near far)))))))
