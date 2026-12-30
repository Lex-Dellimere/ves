;;;; Random functions that go out of range at a known line, where a false proof loses the fault.

(defpackage :out-of-range
  (:use :cl :ves-base/seeded-random :more-random :out-of-range-model :out-of-range-writer
        :out-of-range-draft :out-of-range-judge)
  (:import-from :steps #:statement-lines)
  (:import-from :out-of-range-declarations #:print-declarations)
  (:import-from :out-of-range-statements #:write-statement)
  (:export #:*targets* #:write-program #:start-judge #:print-judged #:take-out-refused
           #:list-call-words #:judge-call #:find-complaint #:summarize-findings))

(in-package :out-of-range)

(defparameter *targets* #("LinuxX86_64" "LinuxThumb"))

(defparameter *function-count* 4)

(defparameter *numbers*
  '(0 1 3 7 8 9 31 32 100 255 256 65535 #x7FFFFFFF #x80000000 #xFFFFFFFF))

(defun draw-variables (source)
  (loop for place below (choose source '(1 2 3))
        collect (cons (format nil "v~d" place)
                      (choose source (mapcar #'first *types*)))))

(defun start-writer (source)
  "Draws the lists and the variables that one function has."
  (let* ((is-growing (is-chosen source 0.6d0))
         (is-maybe (is-chosen source 0.4d0))
         (variables (draw-variables source))
         (has-record (is-chosen source 0.4d0)))
    (make-writer
     :source source
     :is-growing is-growing
     :is-maybe is-maybe
     :changing-lists (if is-growing '("some" "la" "lb") '("some"))
     :sizes (append '(("table" . 8) ("list" . 4) ("some" . 8))
                    (when is-growing '(("la" . 6) ("lb" . 6))))
     :variables (append variables
                        (when has-record '(("r.a" . "u32") ("r.b" . "u8") ("r.c" . "i32"))))
     :step #'write-statement)))

(defun has-record (writer)
  (find-variable-type writer "r.a"))

(defun write-header (index)
  (list (margin-line 0 "f~d(n: u32, some: [u32; ..8]) = u32 {" index)
        (margin-line 1 "var sum: u32 = n")
        (margin-line 1 "var list: [u8; 4] = [1, 2, 3, 4]")
        (margin-line 1 "var ev: Even = 4")
        (margin-line 1 "var sp: Span = Span { low = 3, high = 1000 }")))

(defun write-growing-lists (writer)
  (when (writer-is-growing writer)
    (note-changed writer "lb")

    (list (margin-line 1 "var la: Bounded<u8, 6> = Bounded()")
          (margin-line 1 "var lb: Bounded<u8, 6> = Bounded()")
          (margin-line 1 "Bounded::append(lb, 4)")
          (margin-line 1 "Bounded::append(lb, 5)"))))

(defun declare-variable (writer name type)
  "The line that declares a variable, and as a second value its name with its first value."
  (let* ((drawn (choose (writer-source writer) '(nil nil 0 1 7)))
         (fixed (and drawn (clamp-to drawn type))))
    (values (margin-line 1 "var ~a: ~a = ~a"
                         name type (or fixed (format nil "wrap(n, ~a)" type)))
            (cons name (lambda (number) (or fixed (wrap-to number type)))))))

(defun declare-variables (writer)
  "The lines and the first values of the variables, the record and the Maybe."
  (let ((lines '())
        (first-values '()))
    (loop for (name . type) in (writer-variables writer)
          unless (find #\. name)
            do (multiple-value-bind (line first-value) (declare-variable writer name type)
                 (push line lines)
                 (push first-value first-values)))

    (when (has-record writer)
      (push (margin-line 1 "var r: Spot = Spot { a = n, b = wrap(n, u8), c = 5 }") lines)
      (push (cons "r.a" #'identity) first-values)
      (push (cons "r.b" (lambda (number) (logand number 255))) first-values)
      (push (cons "r.c" (constantly 5)) first-values))

    (when (writer-is-maybe writer)
      (push (margin-line 1 "var m: Maybe<u16> = Nothing") lines)
      (push (cons "m" (constantly :nothing)) first-values))

    (values (reverse lines) (reverse first-values))))

(defun make-type-bound (name type)
  (make-bound :name name :low (find-type-low type) :high (find-type-high type)))

(defun start-scope (writer)
  "The names that the statements of a function may read."
  (append
   (loop for (name . type) in (writer-variables writer)
         collect (make-type-bound name type))
   (list (make-bound :name "length(some)" :low 0 :high 8))
   (when (is-chosen (writer-source writer) 0.7d0)
     (list (make-bound :name "ev" :low 0 :high 65534)
           (make-type-bound "sp.low" "u32")
           (make-type-bound "sp.high" "u32")))
   (when (writer-is-growing writer)
     (list (make-bound :name "length(la)" :low 0 :high 6)
           (make-bound :name "length(lb)" :low 0 :high 6)))))

(defun write-ending (writer)
  "The lines that read every name and give the sum."
  (append
   (loop for (name) in (writer-variables writer)
         unless (find #\. name)
           collect (margin-line 1 "_ = ~a" name))
   (when (has-record writer)
     (list (margin-line 1 "_ = r")))
   (when (writer-is-maybe writer)
     (list (margin-line 1 "_ = m")))
   (loop for name in (if (writer-is-growing writer) '("list" "la" "lb") '("list"))
         collect (margin-line 1 "sum = reduce(~a, sum, (total, item) -> (total *% 31) +% item)"
                              name))
   (list (margin-line 1 "_ = length(some)")
         (margin-line 1 "_ = ev")
         (margin-line 1 "_ = sp")
         (margin-line 1 "sum")
         (margin-line 0 "}"))))

(defun drop-needless-var (writer line)
  "A name of the function that nothing changes is declared without var."
  (let ((text (line-text line))
        (start "    var "))
    (when (eql 0 (search start text))
      (let ((name (subseq text (length start) (position #\: text))))
        (unless (or (string= name "sum")
                    (member name (writer-changed writer) :test #'string=))
          (setf (line-text line)
                (concatenate 'string "    " (subseq text (length start)))))))))

(defun draw-calls (source)
  "Four calls, each with a number and the items of its list."
  (loop for number in (choose-some source *numbers* 4)
        collect (list number
                      (loop repeat (draw-range source 1 9)
                            collect (draw-below source 9)))))

(defun write-function (source index)
  (let* ((writer (start-writer source))
         (head (append (write-header index) (write-growing-lists writer))))
    (multiple-value-bind (declared first-values) (declare-variables writer)
      (let* ((scope (start-scope writer))
             (body (write-block writer scope 1 0 (choose source '(2 3 4 5))))
             (lines (append head declared (statement-lines body) (write-ending writer))))
        (dolist (line lines)
          (drop-needless-var writer line))

        (make-random-function :lines lines
                              :body body
                              :first-values first-values
                              :is-growing (writer-is-growing writer)
                              :calls (draw-calls source))))))

(defun write-draft (seed)
  (let ((source (make-chance (format nil "faults~d" seed))))
    (make-draft :declarations (print-declarations)
                :functions (loop for index below *function-count*
                                 collect (write-function source index)))))

(defun write-program (seed)
  "The program with every line in it."
  (print-draft (write-draft seed)))

(defun start-judge (seed)
  (make-judge :draft (write-draft seed)))

(defun print-judged (judge)
  "The program without the lines that are taken out."
  (print-draft (judge-draft judge)))
