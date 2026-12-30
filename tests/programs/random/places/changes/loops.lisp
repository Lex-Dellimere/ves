;;;; Statements with loops and rows, whose bodies change what was read before them.

(defpackage :changes-loops
  (:use :cl :ves-base/seeded-random :routines :changes-model :changes-operations
        :changes-statements :changes-places)
  (:export #:write-loop #:write-item-loop #:write-total-loop #:write-rows))

(in-package :changes-loops)

(defun follow-loop (state name most shelf)
  (dotimes (at (1+ most))
    (hold-value state name at)
    (run-shelf shelf state)))

(defun write-loop (writer depth)
  (let* ((name (make-name writer "at"))
         (most (pick writer '(1 2 2 3 5)))
         (shelf (write-under-loop writer name most 1 3 depth)))
    (make-statement
     :parts (list (format nil "for ~a in 0..~d {~%    _ = ~a" name most name)
                  (make-nested :depth 1 :shelf shelf)
                  "}")
     :work (lambda (state) (follow-loop state name most shelf)))))

(defstruct item-loop
  "A loop over one list of a group. The body changes an item of it through touch, and the total
reads the item as it was before."
  name
  fixed
  which
  touch
  read
  list-items
  keep
  change
  weigh)

(defun follow-item-loop (loop-of-items state at shelf)
  (dotimes (index 3)
    (let* ((group (svref (world-groups (state-world state)) (item-loop-fixed loop-of-items)))
           (items (funcall (item-loop-list-items loop-of-items) group))
           (held (funcall (item-loop-keep loop-of-items) (svref items index))))
      (funcall (item-loop-change loop-of-items) group (work-out at state))
      (run-shelf shelf state)
      (add-to-total state (funcall (item-loop-weigh loop-of-items) held)))))

(defun make-window-items (name fixed at)
  (make-item-loop
   :name name
   :fixed fixed
   :which "windows"
   :touch (format nil "grow(world.groups[~d].windows[~a], 3)" fixed (expression-text at))
   :read (format nil "weigh(~a)" name)
   :list-items #'group-windows
   :keep #'clone-window
   :change (lambda (group index) (grow-window (svref (group-windows group) index) 3))
   :weigh #'weigh-window))

(defun make-slot-items (name fixed at)
  (make-item-loop
   :name name
   :fixed fixed
   :which "slots"
   :touch (format nil "_ = turn(world.groups[~d].slots[~a])" fixed (expression-text at))
   :read (format nil "weigh_slot(~a)" name)
   :list-items #'group-slots
   :keep #'identity
   :change (lambda (group index) (turn-variant (group-slots group) index))
   :weigh #'weigh-variant))

(defun list-item-parts (loop-of-items shelf)
  (list (format nil "for ~a in world.groups[~d].~a {~%    ~a"
                (item-loop-name loop-of-items)
                (item-loop-fixed loop-of-items)
                (item-loop-which loop-of-items)
                (item-loop-touch loop-of-items))
        (make-nested :depth 1 :shelf shelf)
        (format nil "    world.total = world.total +% ~a~%}" (item-loop-read loop-of-items))))

(defun write-item-loop (writer depth)
  "A loop over items of a list that its body changes."
  (let* ((source (writer-source writer))
         (name (make-name writer "item"))
         (fixed (draw-below source 2))
         (which (pick writer '("windows" "slots")))
         (shelf (write-shelf writer (draw-inclusive source 1 3) (1- depth)))
         (at (write-index writer 3))
         (loop-of-items (if (string= which "windows")
                            (make-window-items name fixed at)
                            (make-slot-items name fixed at))))
    (make-statement
     :parts (list-item-parts loop-of-items shelf)
     :work (lambda (state) (follow-item-loop loop-of-items state at shelf)))))

(defstruct total-loop
  "A total carried through a loop whose body changes what it was read from."
  name
  sum
  out
  window
  most
  shelf)

(defun follow-total-loop (loop-of-totals state)
  (let ((window (total-loop-window loop-of-totals))
        (carried (world-total (state-world state))))
    (dotimes (at (1+ (total-loop-most loop-of-totals)))
      (hold-value state (total-loop-name loop-of-totals) at)
      (run-shelf (total-loop-shelf loop-of-totals) state)
      (grow-window (work-out window state) at)
      (setf carried (mod (+ carried (window-high (work-out window state))) *wide*))
      (add-to-total state carried))

    (add-to-total state carried)))

(defun print-total-head (loop-of-totals)
  (format nil "~a = for ~a in 0..~d, reduce ~a: u64 = world.total {"
          (total-loop-out loop-of-totals)
          (total-loop-name loop-of-totals)
          (total-loop-most loop-of-totals)
          (total-loop-sum loop-of-totals)))

(defun print-total-tail (loop-of-totals)
  (let ((shown (expression-text (total-loop-window loop-of-totals)))
        (name (total-loop-name loop-of-totals))
        (sum (total-loop-sum loop-of-totals))
        (out (total-loop-out loop-of-totals)))
    (format nil "    grow(~a, ~a as u64)~%    next~a = ~a +% ~a.high as u64~%    ~
                 world.total = world.total +% next~a~%    next~a~%}~%~
                 world.total = world.total +% ~a"
            shown name out sum shown out out out)))

(defun draw-total-loop (writer depth)
  (let* ((name (make-name writer "at"))
         (sum (make-name writer "sum"))
         (out (make-name writer "total"))
         (window (write-window writer))
         (most (pick writer '(1 3 4)))
         (shelf (write-under-loop writer name most 1 2 depth)))
    (make-total-loop :name name :sum sum :out out :window window :most most :shelf shelf)))

(defun write-total-loop (writer depth)
  (let ((loop-of-totals (draw-total-loop writer depth)))
    (make-statement
     :parts (list (print-total-head loop-of-totals)
                  (make-nested :depth 1 :shelf (total-loop-shelf loop-of-totals))
                  (print-total-tail loop-of-totals))
     :work (lambda (state) (follow-total-loop loop-of-totals state)))))

(defstruct rows
  "A field changed in one row and read after it."
  window
  by
  yes
  no
  parts
  high)

(defun follow-rows (rows state)
  (let* ((window (rows-window rows))
         (before (window-high (work-out window state))))
    (if (zerop (mod (work-out (rows-by rows) state) (rows-parts rows)))
        (progn
          (grow-window (work-out window state) 41)
          (run-shelf (rows-yes rows) state))
        (run-shelf (rows-no rows) state))

    (add-to-total state (+ before (* (window-high (work-out window state)) 2)))))

(defun list-row-parts (rows)
  (let ((shown (expression-text (rows-window rows)))
        (high (rows-high rows)))
    (list (format nil "~a = ~a.high~%when ~a % ~d {~%    0 -> {~%        grow(~a, 41)"
                  high shown (expression-text (rows-by rows)) (rows-parts rows) shown)
          (make-nested :depth 2 :shelf (rows-yes rows))
          (format nil "    }~%    _ -> {")
          (make-nested :depth 2 :shelf (rows-no rows))
          (format nil "    }~%}~%world.total = world.total +% ~a as u64 +% ~a.high as u64 *% 2"
                  high shown))))

(defun draw-rows (writer depth)
  (let* ((source (writer-source writer))
         (window (write-window writer))
         (by (write-number writer))
         (yes (write-shelf writer (draw-inclusive source 0 2) (1- depth)))
         (no (write-shelf writer (draw-inclusive source 0 2) (1- depth)))
         (parts (pick writer '(2 3)))
         (high (make-name writer "high")))
    (make-rows :window window :by by :yes yes :no no :parts parts :high high)))

(defun write-rows (writer depth)
  (let ((rows (draw-rows writer depth)))
    (make-statement :parts (list-row-parts rows)
                    :work (lambda (state) (follow-rows rows state)))))
