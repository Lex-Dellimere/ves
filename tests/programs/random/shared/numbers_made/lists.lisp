;;;; Lists of numbers: their items and ends, map, reduce and operators on whole lists.

(in-package :numbers-made)

;; A list in sight is its name, the kind of its items and their count. Its value is a vector.
(defun find-python-extreme (is-better numbers)
  "The first of the largest or smallest, as max and min of Python give it."
  (reduce (lambda (best value)
            (if (funcall is-better value best) value best))
          numbers))

(defun find-extreme (word numbers)
  (find-python-extreme (if (string= word "max") '> '<) numbers))

(defun make-item-part (maker name item count)
  (let* ((index (draw-below (maker-source maker) count))
         (made (make-part (format nil "~a[~d]" name index)
                          (lambda (names)
                            (aref (look-up name names) index))
                          (number-kind-low item)
                          (number-kind-high item)
                          :kind item)))
    (setf (part-float-bits made) (number-kind-bits item))

    made))

(defun make-list-end (maker name item)
  (let ((word (car (pick maker '(("max" . max) ("min" . min))))))
    (make-part (format nil "~a(~a)" word name)
               (lambda (names)
                 (find-extreme word (look-up name names)))
               (number-kind-low item)
               (number-kind-high item)
               :kind item)))

(defun sum-floats (numbers item)
  (let ((total 0d0))
    (loop for value across numbers
          do (setf total (calculate-float "+" total value (number-kind-bits item))))

    (limit-float total item)))

(defun is-sum-finite (item count)
  "Whether a sum of so many floats of the kind stays far below the largest one."
  (sb-int:with-float-traps-masked (:overflow :inexact)
    (< (* (max (abs (number-kind-low item)) (abs (number-kind-high item))) count)
       (/ (number-kind-high (find-base-kind item)) 4))))

(defun find-float-end (word numbers)
  "max or min of floats, which the reference leaves open for zeros of both signs."
  (let ((made (find-extreme word numbers)))
    (when (and (zerop made)
               (some (lambda (value)
                       (and (zerop value) (not (eq (is-minus value) (is-minus made)))))
                     numbers))
      (error 'unclear))

    made))

(defun make-end-of-floats (maker name item count)
  "The sum of a list of floats from left to right, or its largest or smallest."
  (if (and (is-sum-finite item count) (is-likely maker 0.6d0))
      (make-float-part (format nil "clamp(sum(~a), ~a)" name (number-kind-name item))
                       (lambda (names)
                         (sum-floats (look-up name names) item))
                       item)
      (let ((word (car (pick maker '(("max" . max) ("min" . min))))))
        (make-float-part (format nil "~a(~a)" word name)
                         (lambda (names)
                           (find-float-end word (look-up name names)))
                         item))))

(defun make-list-sum (maker name item count)
  (let ((low (min (* (number-kind-low item) count) 0))
        (high (max (* (number-kind-high item) count) 0)))
    (if (not (fits-word low high))
        (write-item-of-list maker item)
        (let ((whole (make-part (format nil "sum(~a)" name)
                                (lambda (names)
                                  (reduce #'+ (look-up name names)))
                                low
                                high
                                :scale (number-kind-scale item))))
          (convert-part maker whole (find-whole-kind (pick maker '("i64" "u32" "i16"))))))))

(defun write-item-of-list (maker kind)
  "An item of a list, or the largest, the smallest or the sum of all, or NIL."
  (let ((usable (remove-if-not (lambda (entry)
                                 (or (not kind) (eq (second entry) kind)))
                               (maker-lists maker))))
    (when usable
      (destructuring-bind (name item count) (pick maker usable)
        (let ((roll (draw-roll maker)))
          (cond
            ((and (is-float-kind item) (< roll 0.4d0))
             (make-end-of-floats maker name item count))
            ((or (is-float-kind item) (< roll 0.6d0)) (make-item-part maker name item count))
            ((or (< roll 0.8d0) kind) (make-list-end maker name item))
            (t (make-list-sum maker name item count))))))))

(defun make-with-name (maker name kind make &optional low high)
  "What make gives while a name of the kind is in view."
  (let ((mark (mark-names maker)))
    (name-part maker name kind low high)

    (let ((made (funcall make)))
      (forget-names maker mark)

      made)))

;; A list step is the list in sight that it makes, its text and what it gives.
(defun make-list-step (name kind count text work)
  (values (list name kind count) text work))

(defun map-values (body names inner sources)
  (map 'simple-vector
       (lambda (value)
         (run-part body (acons inner value names)))
       sources))

(defun write-mapped-list (maker name kind inner)
  (destructuring-bind (source item count) (pick maker (maker-lists maker))
    (let ((body (make-with-name maker inner item (lambda () (settle-part maker kind 2)))))
      (make-list-step name
                      kind
                      count
                      (format nil "map(~a, (~a) -> ~a)" source inner (part-text body))
                      (lambda (names)
                        (map-values body names inner (look-up source names)))))))

(defun write-mapped-range (maker name kind inner)
  (let* ((first-index (pick maker '(0 0 1 7)))
         (count (pick maker '(1 3 8 16 20)))
         (end (+ first-index count -1))
         (body (make-with-name maker
                               inner
                               (find-whole-kind "usize")
                               (lambda () (settle-part maker kind 2))
                               first-index
                               end)))
    (make-list-step name
                    kind
                    count
                    (format nil "map(~d..~d, (~a) -> ~a)" first-index end inner (part-text body))
                    (lambda (names)
                      (map-values body names inner
                                  (loop for value from first-index to end
                                        collect value))))))

(defun write-mapped (maker name)
  "A list made by map from a list or from a range."
  (let ((kind (any-kind maker))
        (inner (new-name maker "each_")))
    (if (and (maker-lists maker) (is-likely maker 0.7d0))
        (write-mapped-list maker name kind inner)
        (write-mapped-range maker name kind inner))))

(defun make-reduced (source kind start body total each)
  (make-part (format nil "reduce(~a, (~a as ~a), (~a, ~a) -> ~a)"
                     source
                     (part-text start)
                     (number-kind-name kind)
                     total
                     each
                     (part-text body))
             (lambda (names)
               (let ((value (run-part start names)))
                 (loop for one across (look-up source names)
                       do (setf value (run-part body
                                                (acons total value (acons each one names)))))

                 value))
             (number-kind-low kind)
             (number-kind-high kind)
             :kind kind))

(defun write-reduced (maker kind)
  "A reduce over a list, whose function sees the total and an item, or NIL."
  (when (maker-lists maker)
    (destructuring-bind (source item count) (pick maker (maker-lists maker))
      (declare (ignore count))

      (let* ((start (settle-part maker kind 0))
             (total (new-name maker "total_"))
             (each (new-name maker "each_"))
             (body (make-with-name
                    maker
                    total
                    kind
                    (lambda ()
                      (make-with-name maker each item (lambda ()
                                                        (settle-part maker kind 2)))))))
        (when (or (search total (part-text body)) (search each (part-text body)))
          (make-reduced source kind start body total each))))))

(defun write-written-list (maker name)
  "A list written item by item."
  (let* ((kind (any-kind maker))
         (count (pick maker '(1 2 3 4 8 9)))
         (items (loop repeat count
                      collect (settle-part maker kind (pick maker '(0 0 1))))))
    (make-list-step name
                    kind
                    count
                    (format nil "[~{~a~^, ~}]" (mapcar #'part-text items))
                    (lambda (names)
                      (map 'simple-vector
                           (lambda (item)
                             (run-part item names))
                           items)))))

;; The right side of an operator on lists: its text, the kind of its items and what it gives.
(defstruct side
  text
  kind
  work)

(defun list-kinds-of-base (maker base)
  (remove-if-not (lambda (kind)
                   (eq (find-base-kind kind) base))
                 (declared-floats (maker-declared maker))))

(defun make-repeated-side (maker item count)
  "One number that stands for each item of the other side."
  (let ((two (if (is-float-kind item)
                 (write-float maker 0 (pick maker (list-kinds-of-base maker
                                                                      (find-base-kind item))))
                 (make-typed maker
                             (if (is-likely maker 0.6d0)
                                 item
                                 (pick maker (append *whole-kinds* *scaled-kinds*)))
                             0))))
    (make-side :text (part-text two)
               :kind (part-kind two)
               :work (lambda (names)
                       (make-array count :initial-element (run-part two names))))))

(defun is-pairing (entry item count)
  "Whether the list may stand on the other side of one with these items."
  (destructuring-bind (name kind size) entry
    (declare (ignore name))

    (and (= size count)
         (eq (is-float-kind kind) (is-float-kind item))
         (or (not (is-float-kind item))
             (eq (find-base-kind kind) (find-base-kind item))))))

(defun make-list-side (maker item count)
  (let ((usable (remove-if-not (lambda (entry)
                                 (is-pairing entry item count))
                               (maker-lists maker))))
    (destructuring-bind (name kind size) (pick maker usable)
      (declare (ignore size))

      (make-side :text name
                 :kind kind
                 :work (lambda (names)
                         (look-up name names))))))

(defun join-items (names one-name two combine)
  (map 'simple-vector combine (look-up one-name names) (funcall (side-work two) names)))

(defun write-float-lists (maker name one-name item count two sign)
  (let ((result (pick maker (list-kinds-of-base maker (find-base-kind item)))))
    (make-list-step name
                    result
                    count
                    (format nil "clamp(~a ~a ~a, ~a)"
                            one-name sign (side-text two) (number-kind-name result))
                    (lambda (names)
                      (join-items names
                                  one-name
                                  two
                                  (lambda (left right)
                                    (limit-float (calculate-float sign left right
                                                                  (number-kind-bits item))
                                                 result)))))))

(defun is-kept-side (item two)
  "Whether the operator may wrap or stop in the kind of the left list."
  (let ((kind (side-kind two)))
    (and (eq (number-kind-is-signed (find-base-kind kind)) (number-kind-is-signed item))
         (<= (number-kind-bits kind) (number-kind-bits item))
         (= (number-kind-scale kind) (number-kind-scale item)))))

(defun write-kept-lists (maker name one-name item count two sign)
  (let ((way (pick maker '("%" "|"))))
    (when (and (string= way "%") (string= sign "*") (is-cut-kind item))
      (setf sign "+"))

    (let ((operator (find-operator sign))
          (lost (if (string= sign "*") (number-kind-scale item) 0))
          (settle (if (string= way "%") #'wrap-to-kind #'limit-to-kind)))
      (make-list-step name
                      item
                      count
                      (format nil "~a ~a~a ~a" one-name sign way (side-text two))
                      (lambda (names)
                        (join-items names
                                    one-name
                                    two
                                    (lambda (left right)
                                      (let ((value (funcall operator left right)))
                                        (funcall settle
                                                 (shift-to-nearest value lost)
                                                 item)))))))))

;; Both sides of an operator on whole lists, brought to one scale.
(defstruct spread
  scale
  up-one
  up-two
  low
  high
  is-good)

(defun raise-sides (item two-kind sign)
  (let* ((is-product (string= sign "*"))
         (scale (if is-product
                    (+ (number-kind-scale item) (number-kind-scale two-kind))
                    (max (number-kind-scale item) (number-kind-scale two-kind))))
         (up-one (if is-product 0 (- scale (number-kind-scale item))))
         (up-two (if is-product 0 (- scale (number-kind-scale two-kind))))
         (lefts (list (ash (number-kind-low item) up-one) (ash (number-kind-high item) up-one)))
         (rights (list (ash (number-kind-low two-kind) up-two)
                       (ash (number-kind-high two-kind) up-two)))
         (ends (loop for left in lefts
                     append (loop for right in rights
                                  collect (funcall (find-operator sign) left right)))))
    (make-spread :scale scale
                 :up-one up-one
                 :up-two up-two
                 :low (reduce #'min ends)
                 :high (reduce #'max ends)
                 :is-good (and (apply #'fits-word lefts) (apply #'fits-word rights)))))

(defun is-spread-good (spread lost)
  (let ((low (spread-low spread))
        (high (spread-high spread)))
    (and (spread-is-good spread)
         (fits-word low high)
         (or (>= lost 0) (fits-word (ash low (- lost)) (ash high (- lost)))))))

(defun join-raised (spread operator settle result)
  "What the operator makes of two items, brought to the kind of the result."
  (let ((lost (- (spread-scale spread) (number-kind-scale result)))
        (up-one (spread-up-one spread))
        (up-two (spread-up-two spread)))
    (lambda (left right)
      (let ((value (funcall operator (ash left up-one) (ash right up-two))))
        (funcall settle (shift-to-nearest value lost) result)))))

(defun write-raised-lists (maker name one-name item count two sign)
  (let* ((spread (raise-sides item (side-kind two) sign))
         (result (pick maker (list-ruled-and-plain maker)))
         (lost (- (spread-scale spread) (number-kind-scale result))))
    (when (is-spread-good spread lost)
      (destructuring-bind (word . settle)
          (pick maker (list (cons "wrap" #'wrap-to-kind) (cons "clamp" #'limit-to-kind)))
        (let ((combine (join-raised spread (find-operator sign) settle result)))
          (make-list-step name
                          result
                          count
                          (format nil "~a(~a ~a ~a, ~a)"
                                  word one-name sign (side-text two) (number-kind-name result))
                          (lambda (names)
                            (join-items names one-name two combine))))))))

(defun write-operated-list (maker name roll)
  "A list made by one operator from lists, or NIL."
  (destructuring-bind (one-name item count) (pick maker (maker-lists maker))
    (let* ((two (if (is-likely maker 0.5d0)
                    (make-repeated-side maker item count)
                    (make-list-side maker item count)))
           (sign (pick maker '("+" "-" "*"))))
      (cond
        ((is-float-kind item) (write-float-lists maker name one-name item count two sign))
        ((and (< roll 0.7d0) (is-kept-side item two))
         (write-kept-lists maker name one-name item count two sign))
        (t (write-raised-lists maker name one-name item count two sign))))))

(defun write-list-step (maker)
  "A list written item by item, or made by one operator from lists."
  (let ((name (new-name maker "list_")))
    (if (is-likely maker 0.25d0)
        (write-mapped maker name)
        (let ((roll (draw-roll maker)))
          (if (or (not (maker-lists maker)) (< roll 0.4d0))
              (write-written-list maker name)
              (write-operated-list maker name roll))))))
