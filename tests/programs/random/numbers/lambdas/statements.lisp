;;;; The statements of lambdas.lisp, which hand lambdas to map, reduce, find and others.

(defpackage :lambdas-statements
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :steps
        :lambdas-helpers :lambdas-numbers)
  (:import-from :shared-choices #:make-namer)
  (:export #:make-draft #:draft-first-lists #:draft-lists #:draft-changed
           #:draw-statement #:read-list #:fold-into-sum))

(in-package :lambdas-statements)

;; What a function has drawn so far, which its next statement builds on.
(defstruct draft
  source
  first-lists
  lists
  (changed '())
  (namer (make-namer)))

(defun new-name (draft word)
  (funcall (draft-namer draft) word))

(defun choose-list (draft)
  "A list, and a name for its items in a lambda."
  (let* ((list-name (choose (draft-source draft) (draft-lists draft)))
         (item (new-name draft "item")))
    (values list-name item)))

(defun bind-name (given name value)
  "A copy of the names in which name holds value. The record stays shared."
  (let ((inner (make-hash-table :test #'equal)))
    (maphash (lambda (key held)
               (setf (gethash key inner) held))
             given)
    (setf (gethash name inner) value)

    inner))

(defun work-with (expression given name value)
  (work-out expression (bind-name given name value)))

(defun map-items (expression given item items)
  (map 'vector
       (lambda (value)
         (work-with expression given item value))
       items))

(defun fold-into-sum (given factor value)
  "Sets sum to sum *% factor +% value."
  (setf (gethash "sum" given)
        (cut-number (+ (* (gethash "sum" given) factor) value) "u32")))

(defun add-to-sum (draft number)
  (let ((times (choose-one-of (draft-source draft) 1 3 31)))
    (make-statement
     :lines (list (format nil "sum = (sum *% ~d) +% ~a" times (expression-text number)))
     :work (lambda (given)
             (fold-into-sum given times (work-out number given))))))

(defun make-plain-addition (draft names)
  (add-to-sum draft (draw-number (draft-source draft) names)))

(defun read-list (draft name)
  "A statement that adds the last item of the list to the sum."
  (add-to-sum draft
              (make-expression :text (format nil "~a[7]" name)
                               :work (lambda (given)
                                       (aref (gethash name given) 7)))))

(defun make-list-map (draft names)
  (multiple-value-bind (list-name item) (choose-list draft)
    (let* ((target (new-name draft "map"))
           (number (draw-changing (draft-source draft) (append names (list item)))))
      (setf (draft-lists draft) (append (draft-lists draft) (list target)))

      (make-statement
       :lines (list (format nil "~a: [u32; 8] = map(~a, (~a) -> ~a)"
                            target list-name item (expression-text number)))
       :work (lambda (given)
               (setf (gethash target given)
                     (map-items number given item (gethash list-name given))))))))

(defun make-reduction (list-name item total start number)
  (make-expression
   :text (format nil "reduce(~a, ~a, (~a, ~a) -> ~a)"
                 list-name (expression-text start) total item (expression-text number))
   :work (lambda (given)
           (let ((result (work-out start given)))
             (loop for value across (gethash list-name given)
                   for inner = (bind-name given item value)
                   do (setf result (work-with number inner total result)))

             result))))

(defun make-list-reduction (draft names)
  (multiple-value-bind (list-name item) (choose-list draft)
    (let* ((source (draft-source draft))
           (total (new-name draft "total"))
           (start (draw-number source names))
           (number (draw-changing source (append names (list item total)))))
      (add-to-sum draft (make-reduction list-name item total start number)))))

(defun make-truth (asked list-name item test)
  "Whether any or all items pass, which stops at the first item that settles it."
  (let ((settle (if (string= asked "any") #'some #'every)))
    (make-expression
     :text (format nil "truth(~a(~a, (~a) -> ~a))" asked list-name item (expression-text test))
     :work (lambda (given)
             (if (funcall settle
                          (lambda (value)
                            (work-with test given item value))
                          (gethash list-name given))
                 1
                 0)))))

(defun make-question (draft names)
  (multiple-value-bind (list-name item) (choose-list draft)
    (let* ((source (draft-source draft))
           (asked (choose-one-of source "any" "all"))
           (test (draw-test source (append names (list item)))))
      (add-to-sum draft (make-truth asked list-name item test)))))

(defun make-counting (list-name item test)
  (make-expression
   :text (format nil "wrap(count(~a, (~a) -> ~a), u32)" list-name item (expression-text test))
   :work (lambda (given)
           (loop for value across (gethash list-name given)
                 count (work-with test given item value)))))

(defun make-list-count (draft names)
  (multiple-value-bind (list-name item) (choose-list draft)
    (let ((test (draw-test (draft-source draft) (append names (list item)))))
      (add-to-sum draft (make-counting list-name item test)))))

(defun find-first-item (test given item items)
  (loop for value across items
        when (work-with test given item value)
          return value))

(defun make-search (draft names)
  (multiple-value-bind (list-name item) (choose-list draft)
    (let* ((source (draft-source draft))
           (found (new-name draft "found"))
           (test (draw-test source (append names (list item))))
           (hit (add-to-sum draft (draw-number source (append names (list found))))))
      (make-statement
       :lines (list (format nil "when find(~a, (~a) -> ~a) {"
                            list-name item (expression-text test))
                    (format nil "    Some(~a) -> ~a" found (first (statement-lines hit)))
                    "    Nothing -> sum = sum +% 13"
                    "}")
       :work (lambda (given)
               (let ((value (find-first-item test given item (gethash list-name given))))
                 (if value
                     (progn
                       (setf (gethash found given) value)
                       (funcall (statement-work hit) given))
                     (fold-into-sum given 1 13))))))))

(defun keep-items (test given item items)
  (loop for value across items
        when (work-with test given item value)
          collect value))

(defun make-keeping (draft names)
  (multiple-value-bind (list-name item) (choose-list draft)
    (let ((kept (new-name draft "kept"))
          (test (draw-test (draft-source draft) (append names (list item)))))
      (make-statement
       :lines (list (format nil "~a: Bounded<u32, 8> = keep(~a, (~a) -> ~a)"
                            kept list-name item (expression-text test))
                    (format nil "sum = reduce(~a, sum, (total, each_item) -> ~a)"
                            kept "(total *% 5) +% each_item")
                    (format nil "sum = sum ^ wrap(length(~a), u32)" kept))
       :work (lambda (given)
               (let ((held (keep-items test given item (gethash list-name given))))
                 (dolist (value held)
                   (fold-into-sum given 5 value))

                 (setf (gethash "sum" given) (logxor (gethash "sum" given) (length held)))))))))

(defun make-application (draft names)
  (multiple-value-bind (list-name item) (choose-list draft)
    (let ((number (draw-changing (draft-source draft) (append names (list item)))))
      (add-to-sum
       draft
       (make-expression
        :text (format nil "apply(~a, (~a) -> ~a)" list-name item (expression-text number))
        :work (lambda (given)
                (let ((total 0))
                  (loop for value across (gethash list-name given)
                        for made = (work-with number given item value)
                        do (setf total (cut-number (+ (* total 3) made) "u32")))

                  total)))))))

(defun make-touch (draft names)
  (let* ((source (draft-source draft))
         (target (choose source (draft-first-lists draft)))
         (item (new-name draft "item"))
         (number (draw-changing source (append names (list item)))))
    (pushnew target (draft-changed draft) :test #'string=)

    (make-statement
     :lines (list (format nil "touch(~a, (~a) -> ~a)" target item (expression-text number)))
     :work (lambda (given)
             (setf (gethash target given)
                   (map-items number given item (gethash target given)))))))

(defun make-sorted-join (low high)
  (make-expression :text (format nil "(~a ^ (~a *% 3))" low high)
                   :work (lambda (given)
                           (logxor (gethash low given)
                                   (cut-number (* (gethash high given) 3) "u32")))))

(defun make-sorting (draft names)
  (let* ((source (draft-source draft))
         (low (new-name draft "low"))
         (high (new-name draft "high"))
         (one (draw-number source names))
         (two (draw-number source names))
         (joined (add-to-sum draft (make-sorted-join low high))))
    (make-statement
     :lines (cons (format nil "(~a, ~a) = sorted(~a, ~a)"
                          low high (expression-text one) (expression-text two))
                  (statement-lines joined))
     :work (lambda (given)
             (let ((left (work-out one given))
                   (right (work-out two given)))
               (setf (gethash low given) (min left right))
               (setf (gethash high given) (max left right))
               (funcall (statement-work joined) given))))))

(defun make-part-taking (draft names)
  (let* ((source (draft-source draft))
         (part (new-name draft "rest"))
         (one (draw-number source names))
         (two (draw-number source names))
         (hit (add-to-sum draft (read-given part))))
    (make-statement
     :lines (list (format nil "when part_of(~a, ~a) {" (expression-text one) (expression-text two))
                  (format nil "    Some(~a) -> ~a" part (first (statement-lines hit)))
                  "    Nothing -> sum = sum +% 17"
                  "}")
     :work (lambda (given)
             (let ((found (find-rest (work-out one given) (work-out two given))))
               (setf (gethash part given) found)

               (if (plusp found)
                   (funcall (statement-work hit) given)
                   (fold-into-sum given 1 17)))))))

(defun walk-pairs (number given left right one two)
  "Adds what the lambda gives for each pair of items of two lists to the sum."
  (loop for first-item across (gethash one given)
        for second-item across (gethash two given)
        for inner = (bind-name given left first-item)
        do (fold-into-sum given 3 (work-with number inner right second-item))))

(defun make-walk (draft names)
  (let* ((source (draft-source draft))
         (one (choose source (draft-lists draft)))
         (two (choose source (draft-lists draft)))
         (left (new-name draft "item"))
         (right (new-name draft "item"))
         ;; The call lends sum, so its other argument may not read it.
         (readable (remove "sum" names :test #'string=))
         (number (draw-number source (append readable (list left right)))))
    (make-statement
     :lines (list (format nil "each(zip(~a, ~a), ((~a, ~a)) -> add_to(sum, ~a))"
                          one two left right (expression-text number)))
     :work (lambda (given)
             (walk-pairs number given left right one two)))))

(defparameter *makers*
  '(make-list-map make-list-reduction make-question make-question make-list-count make-search
    make-keeping make-application make-touch make-sorting make-part-taking make-walk
    make-plain-addition))

(defun draw-statement (draft names)
  (funcall (choose (draft-source draft) *makers*) draft names))
