;;;; Random functions with many small rows of a when, against a model.

(defpackage :choices
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :shared-choices
        :choices-rows)
  (:export #:*targets* #:write-program))

(in-package :choices)

(defparameter *targets*
  #("LinuxRISCV32" "LinuxRISCV64" "LinuxThumb" "LinuxX86_64" "LinuxArm64"))

(defparameter *function-count* 4)

(defparameter *call-count* 6)

(defparameter *list-size* 40)

(defparameter *list-type*
  (format nil "[u32; ~d]" *list-size*))

(defparameter *samples*
  (list 0 1 2 7 31 32 39 40 100 127 128 255 256 #x7FFF #x8000 #xFFFF #x7FFFFFFF #x80000000
        #xFFFFFFFF (ash 1 63) (find-most "u64")))

(defstruct body
  (lines (make-growing-vector))
  (works (make-growing-vector))
  values)

(defstruct writer
  source
  items
  namer
  parameters
  rows
  body
  (changing (make-growing-vector)))

(defstruct row-function
  name
  parameters
  body)

(defstruct secret-function
  name
  (secrets (make-growing-vector "first" "second"))
  (lines (make-growing-vector))
  (works (make-growing-vector)))

(defun run-works (works state)
  (loop for work across works
        do (funcall work state)))

(defun new-value (writer word type)
  (make-value :name (funcall (writer-namer writer) word) :type type))

(defun add-statement (body line name expression)
  (vector-push-extend line (body-lines body))
  (vector-push-extend (store-work name expression) (body-works body)))

(defun add-declaration (body value expression)
  (add-statement body
                 (format nil "~a: ~a = ~a"
                         (value-name value) (value-type value) (expression-text expression))
                 (value-name value)
                 expression)
  (vector-push-extend value (body-values body)))

(defun add-changing-value (writer)
  "The var starts as a parameter, and rows and the loop may change it."
  (let* ((origin (choose (writer-source writer) (writer-parameters writer)))
         (value (new-value writer "held" (value-type origin)))
         (body (writer-body writer)))
    (add-statement body
                   (format nil "var ~a: ~a = ~a"
                           (value-name value) (value-type value) (value-name origin))
                   (value-name value)
                   (read-value origin))
    (vector-push-extend value (body-values body))
    (vector-push-extend value (writer-changing writer))))

(defun draw-unsigned-name (writer)
  (let ((unsigned (remove-if (lambda (value) (is-signed (value-type value)))
                             (writer-parameters writer))))
    (value-name (choose (writer-source writer) unsigned))))

(defun print-bounded-when (name yes no)
  (print-when (format nil "~a < ~d" name *list-size*) yes no))

(defun draw-item-place (writer)
  "Only the row keeps the place inside of the list."
  (let ((name (draw-unsigned-name writer))
        (other (draw-below (writer-source writer) *list-size*)))
    (make-expression
     :text (print-bounded-when name (format nil "~a as usize" name) other)
     :work (lambda (state)
             (let ((place (read-name state name)))
               (if (< place *list-size*)
                   place
                   other))))))

(defun draw-guarded-item (writer)
  "Only the row may load the item, as any other number is outside of the list."
  (let ((name (draw-unsigned-name writer))
        (items (writer-items writer)))
    (make-expression
     :text (print-bounded-when name (format nil "list[~a]" name) "77")
     :work (lambda (state)
             (let ((place (read-name state name)))
               (if (< place *list-size*)
                   (aref items place)
                   77))))))

(defun add-assignment (writer body)
  (let* ((value (choose (writer-source writer) (writer-changing writer)))
         (name (value-name value))
         (expression (draw-row-choice (writer-rows writer) (value-type value)
                                      (body-values body) 0)))
    (add-statement body
                   (format nil "~a = ~a" name (expression-text expression))
                   name
                   expression)))

(defun add-guarded-item (writer body)
  (let* ((value (new-value writer "item" "u32"))
         (expression (draw-guarded-item writer)))
    (add-declaration body value expression)))

(defun make-item-load (items place)
  (make-expression :work (lambda (state) (aref items (work-out place state)))))

(defun add-placed-item (writer body)
  "The place comes from a row and stands on a line of its own."
  (let* ((place (draw-item-place writer))
         (value (new-value writer "item" "u32"))
         (name (value-name value))
         (place-name (format nil "place~a" (subseq name (length "item")))))
    (vector-push-extend (format nil "~a = ~a" place-name (expression-text place))
                        (body-lines body))
    (add-statement body
                   (format nil "~a: u32 = list[~a]" name place-name)
                   name
                   (make-item-load (writer-items writer) place))
    (vector-push-extend value (body-values body))))

(defun add-made-value (writer body)
  (let* ((source (writer-source writer))
         (type (value-type (choose source (body-values body))))
         (value (new-value writer "made" type))
         (expression (draw-row-choice (writer-rows writer) type (body-values body) 0)))
    (add-declaration body value expression)))

(defun add-random-step (writer body)
  (let ((way (draw-fraction (writer-source writer))))
    (cond ((< way 0.3d0) (add-assignment writer body))
          ((< way 0.37d0) (add-guarded-item writer body))
          ((< way 0.47d0) (add-placed-item writer body))
          (t (add-made-value writer body)))))

(defun make-mix (target value)
  (let ((name (value-name target))
        (type (value-type target))
        (other-name (value-name value)))
    (make-expression
     :work (lambda (state)
             (let ((turned (cut-number (* (read-name state name) 3) type)))
               (logxor turned (cut-number (read-name state other-name) type)))))))

(defun add-mix (writer body value)
  (let* ((target (choose (writer-source writer) (writer-changing writer)))
         (name (value-name target))
         (type (value-type target)))
    (add-statement body
                   (format nil "~a = ((~a *% 3) as ~a) ^ wrap(~a, ~a)"
                           name name type (value-name value) type)
                   name
                   (make-mix target value))))

(defun make-loop-body (writer item)
  "The item stands three times among the values, so that draws often pick it."
  (let* ((outer (coerce (body-values (writer-body writer)) 'list))
         (values (apply #'make-growing-vector (append outer (list item item item))))
         (body (make-body :values values))
         (load-place (read-value (make-value :name "at"))))
    (add-statement body
                   (format nil "~a = list[at]" (value-name item))
                   (value-name item)
                   (make-item-load (writer-items writer) load-place))

    body))

(defun fill-loop-body (writer body item)
  (let ((before (length (body-values body))))
    (loop repeat (choose-one-of (writer-source writer) 1 2 3 4)
          do (add-random-step writer body))

    (loop for value in (cons item (coerce (subseq (body-values body) before) 'list))
          do (add-mix writer body value))))

(defun make-loop-work (rounds works)
  (lambda (state)
    (loop for at from 0 to rounds
          do (setf (gethash "at" state) at)
             (run-works works state))))

(defun add-loop (writer)
  (let* ((rounds (choose-one-of (writer-source writer) 3 11 (1- *list-size*)))
         (item (new-value writer "item" "u32"))
         (body (make-loop-body writer item))
         (outer (writer-body writer)))
    (fill-loop-body writer body item)

    (vector-push-extend (format nil "for at in 0..~d {~%~a~%}"
                                rounds (indent-lines (coerce (body-lines body) 'list) 1))
                        (body-lines outer))
    (vector-push-extend (make-loop-work rounds (body-works body)) (body-works outer))))

(defun draw-parameters (source namer)
  (loop for type in (append (choose-some source *type-names* 4)
                            (choose-many source '("u32" "u64") 2))
        collect (make-value :name (funcall namer "given") :type type)))

(defun start-writer (source items)
  (let* ((namer (make-namer))
         (parameters (draw-parameters source namer)))
    (make-writer :source source
                 :items items
                 :namer namer
                 :parameters parameters
                 :rows (make-row-maker :source source :parameters parameters)
                 :body (make-body :values (apply #'make-growing-vector parameters)))))

(defun write-row-function (source items name)
  (let* ((writer (start-writer source items))
         (body (writer-body writer)))
    (loop repeat (choose-one-of source 2 3)
          do (add-changing-value writer))

    (loop repeat (choose-one-of source 3 6 9)
          do (add-random-step writer body))

    (add-loop writer)

    (loop repeat (choose-one-of source 1 3)
          do (add-random-step writer body))

    (make-row-function :name name :parameters (writer-parameters writer) :body body)))

(defun print-row-function (row-function)
  (let ((body (row-function-body row-function))
        (given (loop for value in (row-function-parameters row-function)
                     collect (format nil "~a: ~a" (value-name value) (value-type value)))))
    (print-block (format nil "~a(list: ~a, ~{~a~^, ~}) = u64"
                         (row-function-name row-function) *list-type* given)
                 (append (coerce (body-lines body) 'list)
                         (list "var total: u64 = 7")
                         (loop for value across (body-values body)
                               collect (format nil "total = (total *% 31) +% wrap(~a, u64)"
                                               (value-name value)))
                         (list "total")))))

(defun work-out-row-function (row-function numbers)
  (let ((state (make-hash-table :test #'equal))
        (body (row-function-body row-function))
        (total 7))
    (loop for value in (row-function-parameters row-function)
          for number in numbers
          do (setf (gethash (value-name value) state) (cut-number number (value-type value))))

    (run-works (body-works body) state)

    (loop for value across (body-values body)
          do (setf total (cut-number (+ (* total 31) (read-name state (value-name value))) "u64")))

    total))

(defun make-mixed-secrets (sign one two)
  (make-expression
   :text (format nil "(~a ~a ~a)" one sign two)
   :work (lambda (state)
           (cut-number (apply-operator sign (read-name state one) (read-name state two)) "u32"))))

(defun draw-secret-side (source secrets)
  (destructuring-bind (one two) (choose-many source secrets 2)
    (let ((sign (choose-one-of source "+%" "-%" "^" "&" "|")))
      (if (is-chosen source 0.3d0)
          (read-value (make-value :name one))
          (make-mixed-secrets sign one two)))))

(defun make-secret-choice (sign more yes no)
  "The test reads two numbers that are no secrets."
  (make-expression
   :text (print-when (format nil "left ~a ((right +% ~d) as u32)" sign more)
                     (expression-text yes)
                     (expression-text no))
   :work (lambda (state)
           (let ((is-so (compare-numbers sign
                                         (read-name state "left")
                                         (cut-number (+ (read-name state "right") more) "u32"))))
             (work-out (if is-so yes no) state)))))

(defun add-secret-choice (secret source name)
  (let* ((secrets (secret-function-secrets secret))
         (yes (draw-secret-side source secrets))
         (no (draw-secret-side source secrets))
         (sign (choose source *ordering-signs*))
         (more (choose-one-of source 0 1 100))
         (expression (make-secret-choice sign more yes no)))
    (vector-push-extend (format nil "~a: secret u32 = ~a" name (expression-text expression))
                        (secret-function-lines secret))
    (vector-push-extend (store-work name expression) (secret-function-works secret))
    (vector-push-extend name secrets)))

(defun write-secret-function (source name)
  (let ((secret (make-secret-function :name name)))
    (loop for index below (choose-one-of source 2 4 6)
          do (add-secret-choice secret source (format nil "part~d" index)))

    secret))

(defun print-secret-function (secret)
  (print-block
   (format nil "~a(first: secret u32, second: secret u32, left: u32, right: u32) = secret u32"
           (secret-function-name secret))
   (append (coerce (secret-function-lines secret) 'list)
           (list (format nil "~{~a~^ ^ ~}" (coerce (secret-function-secrets secret) 'list))))))

(defun work-out-secret-function (secret numbers)
  (let ((state (make-hash-table :test #'equal))
        (total 0))
    (loop for name in '("first" "second" "left" "right")
          for number in numbers
          do (setf (gethash name state) (cut-number number "u32")))

    (run-works (secret-function-works secret) state)

    (loop for name across (secret-function-secrets secret)
          do (setf total (logxor total (read-name state name))))

    total))

(defun draw-items (source)
  (coerce (loop for place below *list-size*
                for samples = (append *samples* (list place (* place 7)))
                collect (logand (choose source samples) #xFFFFFFFF))
          'vector))

(defun draw-sample (source)
  (let* ((small (draw-below source 50))
         (wide (draw-bits source 64)))
    (choose source (append *samples* (list small wide)))))

(defun draw-samples (source count)
  (loop repeat count
        collect (draw-sample source)))

(defun draw-calls (source functions)
  "Each call is a cons of a function and the numbers for its parameters."
  (loop for row-function in functions
        append (loop repeat *call-count*
                     for count = (length (row-function-parameters row-function))
                     collect (cons row-function (draw-samples source count)))))

(defun print-arguments (numbers types)
  (format nil "~{~a~^, ~}"
          (loop for number in numbers
                for type in types
                collect (format nil "wrap(z +% ~d, ~a)" number type))))

(defun print-call-lines (call index)
  (destructuring-bind (row-function . numbers) call
    (let ((types (mapcar #'value-type (row-function-parameters row-function))))
      (print-logged-call index
                         (format nil "~a(list, ~a)"
                                 (row-function-name row-function)
                                 (print-arguments numbers types))))))

(defun print-secret-lines (numbers index)
  (let ((given (print-arguments numbers (make-list (length numbers) :initial-element "u32"))))
    (list (format nil "open~d = declassify(choose_secret(~a))" index given)
          (format nil "Log::info(\"secret ~d {open~d}\")" index index))))

(defun print-items (items)
  (format nil "items: ~a = [~%~{~a~^~%~}~%]~%~%"
          *list-type*
          (loop for start from 0 below *list-size* by 8
                collect (format nil "    ~{~d~^, ~},"
                                (coerce (subseq items start (+ start 8)) 'list)))))

(defun print-reactor-lines (calls secret-calls)
  (append (list "z: u64 = Atomic::read(zero)"
                (format nil "list: ~a = map(items, (item) -> item +% wrap(z, u32))" *list-type*))
          (loop for call in calls
                for index from 0
                append (print-call-lines call index))
          (loop for numbers in secret-calls
                for index from 0
                append (print-secret-lines numbers index))))

(defun list-wanted (calls secret secret-calls)
  (append (loop for (row-function . numbers) in calls
                for index from 0
                collect (format nil "~d ~d"
                                index (work-out-row-function row-function numbers)))
          (loop for numbers in secret-calls
                for index from 0
                collect (format nil "secret ~d ~d"
                                index (work-out-secret-function secret numbers)))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "choices ~d" seed)))
         (proof (choose-one-of source "Errors" "Errors" "Flow"))
         (items (draw-items source))
         (functions (loop for index below *function-count*
                          for name = (format nil "choose~d" index)
                          collect (write-row-function source items name)))
         (secret (write-secret-function source "choose_secret"))
         (calls (draw-calls source functions))
         (secret-calls (loop repeat *call-count*
                             collect (draw-samples source 4))))
    (make-program
     :text (print-program-text (append (mapcar #'print-row-function functions)
                                       (list (print-secret-function secret) (print-items items)))
                               (print-reactor-lines calls secret-calls))
     :wanted (list-wanted calls secret secret-calls)
     :proof proof)))
