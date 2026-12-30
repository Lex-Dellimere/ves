;;;; Parts of lists that are read, changed, matched and walked.

(defpackage :out-of-range-parts
  (:use :cl :ves-base/seeded-random :out-of-range-model :out-of-range-writer
        :out-of-range-expressions)
  (:import-from :out-of-range-checks #:replace-item)
  (:import-from :routines #:make-expression #:expression-text #:work-out)
  (:export #:write-part))

(in-package :out-of-range-parts)

;; What the functions of declarations.lisp give for a part of a list.

(defun add-up (items)
  "total in Ves."
  (let ((total (* (length items) 1000)))
    (dolist (item items (cut-word total))
      (setf total (cut-word (+ (* total 31) item))))))

(defun add-up-peeled (items)
  "peeled in Ves."
  (cond
    ((rest items)
     (cut-word (+ (* (add-up (cddr items)) 7) (first items) (* (second items) 3))))
    (items (cut-word (+ (add-up (rest items)) (first items) 5)))
    (t 9)))

(defun add-up-inner (items)
  "inner in Ves."
  (if (< (length items) 2)
      4
      (add-up (butlast (rest items)))))

(defun add-up-halves (items)
  "halves in Ves."
  (let ((half (floor (length items) 2)))
    (cut-word (+ (* (add-up (subseq items 0 half)) 3) (add-up (subseq items half))))))

(defstruct part
  "A part of a list from a place to a last one, each an expression."
  list-name
  first-place
  last-place)

(defun print-part (part)
  (format nil "~a[~a..~a]"
          (part-list-name part)
          (expression-text (part-first-place part))
          (expression-text (part-last-place part))))

(defun find-part-places (environment part line)
  "Where the part starts and ends in its list. A part outside of the list is a fault."
  (let ((start (work-out (part-first-place part) environment))
        (last-place (work-out (part-last-place part) environment))
        (size (length (read-variable environment (part-list-name part)))))
    (when (or (< start 0) (>= last-place size) (> start (1+ last-place)))
      (fail-check line "V0504"))

    (values start (1+ last-place))))

(defun read-part (environment part line)
  (multiple-value-bind (start end) (find-part-places environment part line)
    (subseq (read-variable environment (part-list-name part)) start end)))

(defun make-read (name)
  (make-expression :text name
                   :work (lambda (environment) (read-variable environment name))))

(defun make-fixed-place (number)
  (make-expression :text (format nil "~d" number)
                   :work (constantly number)))

(defun make-moved (place distance)
  "The place so far before the given one, or behind it when the distance is below zero."
  (if (zerop distance)
      place
      (make-expression
       :text (format nil "(~a ~a ~d)"
                     (expression-text place) (if (plusp distance) "-" "+") (abs distance))
       :work (lambda (environment) (- (work-out place environment) distance)))))

(defun make-held-place (scope name list-name length-text)
  "The value of the name, held at the length of the list, or 0 for a name that may be below it."
  (if (>= (bound-low (find-bound scope name)) 0)
      (make-expression
       :text (format nil "min([~a, ~a])" name length-text)
       :work (lambda (environment)
               (min (read-variable environment name)
                    (length (read-variable environment list-name)))))
      (make-fixed-place 0)))

(defun draw-length-text (writer list-name)
  (if (or (is-changing writer list-name) (< (draw-fraction (writer-source writer)) 0.5d0))
      (format nil "length(~a)" list-name)
      (format nil "~d" (find-size writer list-name))))

(defun choose-places (writer scope list-name name length-text)
  "A first and a last place, by the name, another one and the length of the list."
  (let* ((source (writer-source writer))
         (names (remove-if (lambda (other) (eql 0 (search "len" other))) (list-names scope)))
         (given (or name (choose source names)))
         (other (choose source names))
         (first-distance (choose source '(0 1 1 2 3)))
         (last-distance (choose source '(1 1 1 2 3 4)))
         (value (make-read given))
         (other-value (make-read other))
         (size (make-expression
                :text length-text
                :work (lambda (environment)
                        (length (read-variable environment list-name)))))
         (fixed (make-fixed-place first-distance))
         (zero (make-fixed-place 0)))
    (case (draw-below source 14)
      (0 (values zero (make-moved size last-distance)))
      (1 (values fixed (make-moved size 1)))
      (2 (values value (make-moved size 1)))
      (3 (values zero value))
      (4 (values zero (make-moved value 1)))
      (5 (values value (make-moved value (- first-distance))))
      (6 (values value other-value))
      (7 (values (make-moved value 1) (make-moved size 1)))
      (8 (values (make-moved size last-distance) (make-moved size 1)))
      (9 (values value (make-moved size last-distance)))
      (10 (values fixed (make-moved value -1)))
      (11 (values fixed (make-moved size last-distance)))
      (12 (values (make-moved value -1) (make-moved size 1)))
      (t (values (make-held-place scope given list-name length-text) (make-moved size 1))))))

(defun draw-part (writer scope name list-name)
  "A part of the list, or of a drawn one."
  (let* ((source (writer-source writer))
         (chosen (or list-name
                     (choose source (append (writer-changing-lists writer) '("list" "table")))))
         (length-text (draw-length-text writer chosen)))
    (multiple-value-bind (first-place last-place)
        (choose-places writer scope chosen name length-text)
      (make-part :list-name chosen :first-place first-place :last-place last-place))))

(defun make-part-check (indent texts part work)
  "A statement over the items of a part. The texts are the lines, the work gets those items."
  (let ((lines (loop for text in texts
                     collect (margin-line indent "~a" text))))
    (make-checked-statement
     lines
     (lambda (environment)
       (funcall work environment (read-part environment part (first lines)))))))

(defun make-sum-check (indent text part add-up-items)
  "A statement of one line that puts a number of the part into the sum."
  (make-part-check indent
                   (list text)
                   part
                   (lambda (environment items)
                     (let ((added (funcall add-up-items items)))
                       (change-sum environment (lambda (sum) (+ (* sum 31) added)))))))

(defun write-call-over (indent function-name add-up-items part)
  (make-sum-check indent
                  (format nil "sum = (sum *% 31) +% ~a(~a)" function-name (print-part part))
                  part
                  add-up-items))

(defun write-reduce (indent part)
  (make-part-check
   indent
   (list (format nil "sum = reduce(~a, sum, (total, item) -> (total *% 5) +% item)"
                 (print-part part)))
   part
   (lambda (environment items)
     (dolist (item items)
       (change-sum environment (lambda (sum) (+ (* sum 5) item)))))))

(defun raise-places (environment part line)
  "raise_items in Ves."
  (multiple-value-bind (start end) (find-part-places environment part line)
    (change-variable environment
                     (part-list-name part)
                     (lambda (items)
                       (loop for item in items
                             for place from 0
                             collect (if (and (<= start place) (< place end))
                                         (logand (+ item 3) 255)
                                         item))))))

(defun write-raise-items (writer indent part)
  (note-changed writer (part-list-name part))

  (let ((line (margin-line indent "raise_items(~a)" (print-part part))))
    (make-checked-statement
     (list line)
     (lambda (environment)
       (raise-places environment part line)))))

(defun write-enumerate (writer indent part)
  (let ((number (take-number writer)))
    (make-part-check
     indent
     (list (format nil "for (d~d, item~d) in enumerate(~a) {" number number (print-part part))
           (format nil "    sum = (sum *% 3) +% (wrap(d~d, u32) ^ item~d)" number number)
           "}")
     part
     (lambda (environment items)
       (loop for item in items
             for place from 0
             do (change-sum environment (lambda (sum) (+ (* sum 3) (logxor place item)))))))))

(defun write-two-items (writer indent part)
  "Binds the two items from the first place on."
  (let* ((number (take-number writer))
         (start (part-first-place part))
         (pair (make-part
                :list-name (part-list-name part)
                :first-place start
                :last-place (make-expression
                             :text (format nil "(~a + 1)" (expression-text start))
                             :work (lambda (environment) (1+ (work-out start environment)))))))
    (make-part-check
     indent
     (list (format nil "[low~d, high~d] = ~a" number number (print-part pair))
           (format nil "sum = (sum *% 3) +% (wrap(low~d, u32) +% (wrap(high~d, u32) *% 5))"
                   number number))
     pair
     (lambda (environment items)
       (change-sum environment
                   (lambda (sum) (+ (* sum 3) (first items) (* (second items) 5))))))))

(defun write-over-part (writer indent part way)
  "One of twelve statements over a part. A list of the constants or of a caller is not changed."
  (cond
    ((< way 2) (write-call-over indent "total" #'add-up part))
    ((= way 2)
     (make-sum-check indent
                     (format nil "sum = (sum *% 31) +% wrap(length(~a), u32)" (print-part part))
                     part
                     #'length))
    ((= way 3) (write-call-over indent "peeled" #'add-up-peeled part))
    ((= way 4) (write-call-over indent "inner" #'add-up-inner part))
    ((= way 5) (write-call-over indent "halves" #'add-up-halves part))
    ((= way 6) (write-reduce indent part))
    ((and (<= way 8) (not (member (part-list-name part) '("some" "table") :test #'string=)))
     (write-raise-items writer indent part))
    ((= way 9) (write-enumerate writer indent part))
    ((= way 10) (write-two-items writer indent part))
    (t (write-call-over indent "total" #'add-up part))))

(defun write-part (writer scope indent &optional name list-name)
  "A statement over a part of a list. A name and a list that are given are used for it."
  (let ((part (draw-part writer scope name list-name)))
    (write-over-part writer indent part (draw-below (writer-source writer) 12))))
