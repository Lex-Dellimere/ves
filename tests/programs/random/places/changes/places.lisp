;;;; The random places of the World that statements name, and the numbers read from it.

(defpackage :changes-places
  (:use :cl :ves-base/seeded-random :more-random :routines :changes-model :changes-operations
        :changes-statements)
  (:export #:writer #:make-writer #:writer-source #:writer-loops #:pick #:make-name
           #:write-shelf #:write-under-loop
           #:write-index #:write-group #:write-window #:write-slot #:read-slot #:store-slot
           #:write-number))

(in-package :changes-places)

(defstruct writer
  source
  (count 0)
  ;; The loops around the statement that is written, each as its name and its last number.
  (loops (make-array 4 :adjustable t :fill-pointer 0))
  ;; Writes a list of statements inside a statement, which takes all the makers.
  shelf-writer)

(defun pick (writer items)
  (choose (writer-source writer) items))

(defun make-name (writer stem)
  (format nil "~a~d" stem (incf (writer-count writer))))

(defun write-shelf (writer count depth)
  (funcall (writer-shelf-writer writer) writer count depth))

(defun write-under-loop (writer name most first-count last-count depth)
  "Writes a list of statements that may read the loop of this name."
  (vector-push-extend (cons name most) (writer-loops writer))

  (let ((shelf (write-shelf writer
                            (draw-inclusive (writer-source writer) first-count last-count)
                            (1- depth))))
    (vector-pop (writer-loops writer))

    shelf))

(defun is-in-loop (writer)
  (plusp (length (writer-loops writer))))

(defun write-loop-index (writer count)
  (destructuring-bind (name . most) (pick writer (writer-loops writer))
    (if (and (< most count) (is-chosen (writer-source writer) 0.7d0))
        (make-expression :text name
                         :work (lambda (state) (read-held state name)))
        (make-expression :text (format nil "~a % ~d" name count)
                         :work (lambda (state) (mod (read-held state name) count))))))

(defun write-pick-index (count)
  (make-expression :text (format nil "world.pick % ~d" count)
                   :work (lambda (state) (mod (world-pick (state-world state)) count))))

(defun write-fixed-index (writer count)
  (let ((at (draw-below (writer-source writer) count)))
    (make-expression :text (format nil "~d" at)
                     :work (constantly at))))

(defun write-index (writer count)
  "An index below the count: a loop around the statement, world.pick or a number."
  (cond
    ((and (is-in-loop writer) (is-chosen (writer-source writer) 0.6d0))
     (write-loop-index writer count))
    ((is-chosen (writer-source writer) 0.25d0) (write-pick-index count))
    (t (write-fixed-index writer count))))

(defun write-group (writer)
  (let ((at (write-index writer 2)))
    (make-expression
     :text (format nil "world.groups[~a]" (expression-text at))
     :work (lambda (state) (svref (world-groups (state-world state)) (work-out at state))))))

(defun write-open-window (group)
  (make-expression :text (format nil "~a.open" (expression-text group))
                   :work (lambda (state) (group-open (work-out group state)))))

(defun write-listed-window (writer group)
  (let ((at (write-index writer 3)))
    (make-expression
     :text (format nil "~a.windows[~a]" (expression-text group) (expression-text at))
     :work (lambda (state)
             (svref (group-windows (work-out group state)) (work-out at state))))))

(defun write-window (writer)
  (let ((roll (draw-fraction (writer-source writer))))
    (if (< roll 0.25d0)
        (make-expression :text "world.main"
                         :work (lambda (state) (world-main (state-world state))))
        (let ((group (write-group writer)))
          (if (< roll 0.4d0)
              (write-open-window group)
              (write-listed-window writer group))))))

(defun write-group-slot (writer)
  (let* ((group (write-group writer))
         (at (write-index writer 3)))
    (make-expression
     :text (format nil "~a.slots[~a]" (expression-text group) (expression-text at))
     :work (lambda (state)
             (values (group-slots (work-out group state)) (work-out at state))))))

(defun write-slot (writer)
  "A slot, whose work gives the vector that holds it and its place there."
  (if (is-chosen (writer-source writer) 0.2d0)
      (make-expression :text "world.spare"
                       :work (lambda (state) (values (world-spare (state-world state)) 0)))
      (write-group-slot writer)))

(defun read-slot (slot state)
  (multiple-value-bind (slots index) (work-out slot state)
    (svref slots index)))

(defun store-slot (slot state variant)
  (multiple-value-bind (slots index) (work-out slot state)
    (setf (svref slots index) variant)))

(defun write-fixed-number (writer)
  (let ((value (pick writer '(0 1 3 7 99 1000 123456))))
    (make-expression :text (format nil "(~d as u64)" value)
                     :work (constantly value))))

(defun write-window-side (writer)
  (let* ((window (write-window writer))
         (part (pick writer '("low" "high")))
         (read-part (if (string= part "low") #'window-low #'window-high)))
    (make-expression
     :text (format nil "(~a.~a as u64)" (expression-text window) part)
     :work (lambda (state) (funcall read-part (work-out window state))))))

(defun write-mark (writer)
  (let* ((window (write-window writer))
         (at (write-index writer 4)))
    (make-expression
     :text (format nil "(~a.marks[~a] as u64)" (expression-text window) (expression-text at))
     :work (lambda (state)
             (svref (window-marks (work-out window state)) (work-out at state))))))

(defun write-buffer-number (writer)
  (let* ((part (pick writer '("used" "first" "last")))
         (read-part (cond
                      ((string= part "used") #'buffer-used)
                      ((string= part "first") #'buffer-first)
                      (t #'buffer-last))))
    (make-expression
     :text (format nil "(world.buffer.~a as u64)" part)
     :work (lambda (state) (funcall read-part (world-buffer (state-world state)))))))

(defun write-loop-number (writer)
  (let ((name (car (pick writer (writer-loops writer)))))
    (make-expression :text (format nil "(~a as u64)" name)
                     :work (lambda (state) (read-held state name)))))

(defun write-group-weight (writer)
  (let ((group (write-group writer)))
    (make-expression :text (format nil "weigh_group(~a)" (expression-text group))
                     :work (lambda (state) (weigh-group (work-out group state))))))

(defun write-slot-weight (writer)
  (let ((slot (write-slot writer)))
    (make-expression :text (format nil "weigh_slot(~a)" (expression-text slot))
                     :work (lambda (state) (weigh-variant (read-slot slot state))))))

(defun write-number (writer)
  "A u64 read from the world."
  (let ((roll (draw-below (writer-source writer) 9)))
    (cond
      ((= roll 0) (write-fixed-number writer))
      ((= roll 1) (make-expression
                   :text "world.total"
                   :work (lambda (state) (world-total (state-world state)))))
      ((= roll 2) (make-expression
                   :text "(world.pick as u64)"
                   :work (lambda (state) (world-pick (state-world state)))))
      ((= roll 3) (write-window-side writer))
      ((= roll 4) (write-mark writer))
      ((= roll 5) (write-buffer-number writer))
      ((and (= roll 6) (is-in-loop writer)) (write-loop-number writer))
      ((= roll 7) (write-group-weight writer))
      (t (write-slot-weight writer)))))
