;;;; Draws the loops of a program for the vector lanes.

(defpackage :lanes-writer
  (:use :cl :ves-base :word-model :lanes-nodes :lanes-values)
  (:import-from :numbers-model #:list-open-marks)
  (:export #:draw-lane-program #:*far-start*))

(in-package :lanes-writer)

(defparameter *fills* '("any bits" "ends" "small" "any bits"))

(defparameter *starts* '(0 0 1 5 7 120 250 1000 32760 65530))

(defparameter *far-start* 2147483600)

(defparameter *totals*
  '("sum" "sum" "sum" "sum beside" "two sums" "difference" "products" "products"
    "least" "most" "and" "or" "xor" "count" "sum when" "sum when"))

(defparameter *plain-totals*
  '(("least" . "min") ("most" . "max") ("and" . "&") ("or" . "|") ("xor" . "^")))

(defun draw-sum (writer kind total way)
  (let ((augend (cond
                  ((string= way "sum beside")
                   (new-node "+%" kind total (draw-constant writer kind)))
                  ((string= way "two sums")
                   (new-node (pick writer "+%" "-%") kind total (draw-given writer kind)))
                  (t total))))
    (new-node "+%" kind augend (draw-given writer kind))))

(defun draw-wide-step (writer kind total way)
  "The test, or NIL, and the new value for one round of a total of this way."
  (let ((plain (cdr (assoc way *plain-totals* :test #'string=))))
    (cond
      (plain (values nil (new-node plain kind total (draw-given writer kind))))
      ((string= way "count")
       (values (draw-test writer) (new-node "+%" kind total (new-node "number" kind 1))))
      ((string= way "sum when")
       (values (draw-test writer)
               (new-node (pick writer "+%" "-%") kind total (draw-given writer kind))))
      ((string= way "products")
       (values nil
               (new-node (pick writer "+%" "+%" "-%") kind total (draw-product writer kind))))
      ((string= way "difference")
       (values nil (new-node "-%" kind total (draw-given writer kind))))
      (t (values nil (draw-sum writer kind total way))))))

(defun draw-step (writer total is-narrow)
  (let ((kind (node-kind total)))
    (if is-narrow
        (values nil (new-node (pick writer "+%" "-%")
                              kind
                              total
                              (as-type (draw-meeting writer) kind)))
        (draw-wide-step writer kind total (choose (writer-chance writer) *totals*)))))

(defun pick-rounds (chance)
  (let ((way (draw-below chance 20)))
    (cond
      ((< way 13) (draw-range chance 1 71))
      ((< way 18)
       (let* ((size (choose chance '(4 8 16 32 64)))
              (offset (draw-range chance -1 2)))
         (max 1 (+ size offset))))
      (t (draw-range chance 255 301)))))

(defun draw-start (chance)
  (if (plusp (draw-below chance 25))
      (choose chance (append *starts* (list (draw-below chance 300))))
      *far-start*))

(defun draw-bounds (chance is-long)
  "A loop with its start, its rounds and where its parts of lists begin."
  (let* ((start (draw-start chance))
         (part-from (when (and (not is-long) (zerop (draw-below chance 4)))
                      (draw-below chance 9)))
         (is-given (and (not is-long) (zerop (draw-below chance 2))))
         (rounds (loop repeat (if is-given 3 1)
                       collect (pick-rounds chance))))
    (when is-long
      (setf rounds (list (draw-range chance 65500 65700))))

    (make-lane-loop :start start :part-from part-from :is-given is-given :rounds rounds)))

(defun add-local (loop-made name made)
  (setf (lane-loop-locals loop-made)
        (append (lane-loop-locals loop-made)
                (list (make-lane-local :name name :made made)))))

(defun draw-locals (writer loop-made)
  "Values that a round works out before the totals. Those that need no counter are left out."
  (let ((chance (writer-chance writer)))
    (dotimes (index (draw-below chance 3))
      (let* ((kind (choose chance *type-names*))
             (made (draw-value writer kind 2)))
        (when (reads-counter made)
          (let ((name (new-node "name" kind (format nil "v~d" index))))
            (add-local loop-made name made)
            (add-name writer name)))))))

(defun hold-value (loop-made new index)
  "Gives the value of a step a name of its own, which the new value then reads."
  (destructuring-bind (total value) (node-parts new)
    (let ((held (new-node "name" (node-kind new) (format nil "w~d" index))))
      (add-local loop-made held value)

      (new-node (node-word new) (node-kind new) total held))))

(defun draw-total (writer loop-made given index is-narrow)
  (let* ((chance (writer-chance writer))
         (name (new-node "name" (choose chance *type-names*) (format nil "s~d" index)))
         (start (if (plusp (draw-below chance 3))
                    (draw-constant writer (node-kind name))
                    (new-node "wrap" (node-kind name) given))))
    (multiple-value-bind (test new) (draw-step writer name is-narrow)
      (when (and test (reads-counter new) (plusp (draw-below chance 6)))
        (setf new (hold-value loop-made new index)))

      (make-lane-total :name name :first start :test test :new new))))

(defun draw-store (writer)
  (let* ((chance (writer-chance writer))
         (kind (choose chance *type-names*))
         (distance (draw-below chance *margin*)))
    (make-lane-store :kind kind :distance distance :made (draw-value writer kind 2))))

(defun draw-search (writer)
  (let* ((chance (writer-chance writer))
         (kind (choose chance (writer-kinds writer)))
         (word (pick writer "any" "all" "count" "count"))
         (first-place (below writer 9))
         (last-place (+ first-place (pick-rounds chance) -1))
         (value (first (node-parts (draw-constant writer kind))))
         (marks (list-open-marks (find-least kind) (find-most kind) value)))
    (make-lane-search :word word
                      :kind kind
                      :mark (choose chance marks)
                      :value value
                      :first first-place
                      :last last-place)))

(defun draw-loop (chance &key is-long is-narrow)
  (let* ((writer (make-loop-writer chance (not is-long)))
         (loop-made (draw-bounds chance is-long))
         (given (new-node "name" (choose chance *type-names*) "x")))
    (add-name writer given)
    (setf (lane-loop-x-kind loop-made) (node-kind given))
    (draw-locals writer loop-made)

    (dotimes (index (choose chance '(1 1 2 2 3)))
      (let ((total (draw-total writer loop-made given index is-narrow)))
        (setf (lane-loop-totals loop-made)
              (append (lane-loop-totals loop-made) (list total)))))

    (when (and (not is-long) (zerop (draw-below chance 4)))
      (setf (lane-loop-store loop-made) (draw-store writer)))

    (when (and (writer-kinds writer) (zerop (draw-below chance 4)))
      (setf (lane-loop-search loop-made) (draw-search writer)))

    (tidy-loop loop-made)))

(defun draw-wide-item (writer chance kind old wider)
  "A value of a wider type, held back into the kind of the item."
  (let* ((wide (choose chance wider))
         (value (let ((word (choose chance '("+%" "*%"))))
                  (new-node word wide (new-node "wrap" wide old) (draw-value writer wide 0))))
         (by (new-node "number" "u8" (draw-below chance (find-width wide)))))
    (new-node "clamp" kind (if (plusp (draw-below chance 3))
                               (new-node ">>" wide value by)
                               value))))

(defun draw-new-item (writer chance kind given)
  "What becomes of an item that is read and written: a sum, a shift or a value that is held."
  (let ((old (new-node "name" kind "old"))
        (way (draw-below chance 5)))
    (if (zerop way)
        (new-node "moved by" kind old (choose chance '("<<" ">>")) given (1- (find-width kind)))
        (let ((wider (remove-if-not (lambda (one) (> (find-width one) (find-width kind)))
                                    *type-names*)))
          (if (and (= way 1) wider)
              (draw-wide-item writer chance kind old wider)
              (let ((word (choose chance '("+%" "-%" "^" "*%" "max" "+|"))))
                (new-node word kind old (draw-value writer kind 1))))))))

(defun draw-moved (chance x-kind)
  (let* ((writer (make-loop-writer chance nil))
         (kind (choose chance *type-names*))
         (given (new-node "name" x-kind "x")))
    (add-name writer (new-node "name" kind "old"))
    (add-name writer given)

    (let* ((made (draw-new-item writer chance kind given))
           (before (draw-below chance *margin*))
           (after (draw-below chance *margin*)))
      (make-lane-move :kind kind :before before :after after :made made))))

(defun add-more (loop-made chance)
  "Adds a list that is read and written, and values that live through the loop."
  (let ((changed (copy-lane-loop loop-made)))
    (setf (lane-loop-kept changed) (choose chance '(0 0 0 0 9 20 30)))

    (when (and (/= (lane-loop-start loop-made) *far-start*)
               (< (count-most-rounds loop-made) 1000)
               (zerop (draw-below chance 4)))
      (setf (lane-loop-moved changed) (draw-moved chance (lane-loop-x-kind loop-made))))

    changed))

(defun draw-loops (chance seed)
  (let ((loops (loop for index below 8
                     collect (draw-loop chance :is-narrow (zerop index)))))
    (if (zerop (mod seed 10))
        (append loops (list (draw-loop chance :is-long t)))
        loops)))

(defun draw-lane-program (seed)
  (let* ((chance (make-chance seed))
         (plain-loops (draw-loops chance seed))
         (more (make-chance (format nil "more ~d" seed)))
         (loops (mapcar (lambda (loop-made) (add-more loop-made more)) plain-loops)))
    (make-lane-program :loops loops
                       :fills (loop for kind in *type-names*
                                    collect (cons kind (choose chance *fills*))))))
