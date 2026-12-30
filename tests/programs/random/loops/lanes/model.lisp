;;;; What each call of each loop for the vector lanes gives, worked out here.

(defpackage :lanes-model
  (:use :cl :word-model :lanes-nodes)
  (:import-from :numbers-model #:cut-bits)
  (:export #:work-out-program))

(in-package :lanes-model)

(defstruct names
  "The places of the names of a loop among its values, and where its rounds start."
  places
  start)

(defstruct frame
  "What a round reads and changes. The lists are whole, and first is where their part begins."
  values
  lists
  first
  made
  held
  (i 0))

(defun shift-right (number distance)
  (ash number (- distance)))

(defparameter *signs*
  (list (cons "+%" #'+) (cons "-%" #'-) (cons "*%" #'*)
        (cons "&" #'logand) (cons "|" #'logior) (cons "^" #'logxor)
        (cons "+|" #'+) (cons "-|" #'-)
        (cons "<<" #'ash) (cons ">>" #'shift-right)
        (cons "min" #'min) (cons "max" #'max) (cons "product" #'*)))

(defun find-sign (word)
  (cdr (assoc word *signs* :test #'string=)))

(defun make-cutter (kind)
  "The function that wraps a number into the kind."
  (let ((width (find-width kind))
        (signed (is-signed kind)))
    (lambda (number)
      (cut-bits number width signed))))

(defun find-place (names name-node)
  (gethash (first (node-parts name-node)) (names-places names)))

(defun compile-list-item (node names)
  (let ((list-place (position (node-kind node) *type-names* :test #'string=))
        (offset (- (first (node-parts node)) (names-start names))))
    (lambda (frame)
      (aref (svref (frame-lists frame) list-place)
            (+ (frame-i frame) offset (frame-first frame))))))

(defun compile-leaf (node names)
  "The function for a node without parts that are nodes, or NIL."
  (cond
    ((is-word node "name")
     (let ((place (find-place names node)))
       (lambda (frame) (svref (frame-values frame) place))))
    ((is-word node "number")
     (let ((value (first (node-parts node))))
       (lambda (frame) (declare (ignore frame)) value)))
    ((is-word node "item") (compile-list-item node names))
    ((is-word node "counter")
     (let ((cut (make-cutter (node-kind node))))
       (lambda (frame) (funcall cut (frame-i frame)))))))

(defun compile-test (node names)
  (destructuring-bind (mark one two) (node-parts node)
    (let ((left (compile-node one names))
          (right (compile-node two names)))
      (lambda (frame)
        (compare-numbers mark (funcall left frame) (funcall right frame))))))

(defun compile-moved (node names)
  "The old item, moved by as many bits as the mask leaves of x."
  (destructuring-bind (old direction given mask) (node-parts node)
    (let ((number (compile-node old names))
          (distance (compile-node given names))
          (sign (find-sign direction))
          (cut (make-cutter (node-kind node))))
      (lambda (frame)
        (funcall cut (funcall sign
                              (funcall number frame)
                              (logand (funcall distance frame) mask)))))))

(defun compile-single (node names)
  (let ((inner (compile-node (first (node-parts node)) names))
        (low (find-least (node-kind node)))
        (high (find-most (node-kind node)))
        (cut (make-cutter (node-kind node))))
    (if (is-word node "wrap")
        (lambda (frame) (funcall cut (funcall inner frame)))
        (lambda (frame) (max low (min high (funcall inner frame)))))))

(defun compile-pair (node names)
  (destructuring-bind (one two) (node-parts node)
    (let ((left (compile-node one names))
          (right (compile-node two names))
          (sign (find-sign (node-word node)))
          (low (find-least (node-kind node)))
          (high (find-most (node-kind node)))
          (cut (make-cutter (node-kind node))))
      (cond
        ((or (is-word node "min") (is-word node "max"))
         (lambda (frame) (funcall sign (funcall left frame) (funcall right frame))))
        ((or (is-word node "+|") (is-word node "-|"))
         (lambda (frame)
           (max low (min high (funcall sign (funcall left frame) (funcall right frame))))))
        (t (lambda (frame)
             (funcall cut (funcall sign (funcall left frame) (funcall right frame)))))))))

(defun compile-node (node names)
  "A function of the frame that gives the value of the node."
  (or (compile-leaf node names)
      (cond
        ((is-word node "test") (compile-test node names))
        ((is-word node "moved by") (compile-moved node names))
        ((or (is-word node "wrap") (is-word node "clamp")) (compile-single node names))
        (t (compile-pair node names)))))

(defun make-loop-names (loop-made)
  (let ((places (make-hash-table :test #'equal)))
    (loop for name in (append '("x" "old")
                              (loop for total in (lane-loop-totals loop-made)
                                    collect (first (node-parts (total-name total))))
                              (loop for local in (lane-loop-locals loop-made)
                                    collect (first (node-parts (local-name local)))))
          do (unless (gethash name places)
               (setf (gethash name places) (hash-table-count places))))

    (make-names :places places :start (lane-loop-start loop-made))))

(defun compile-set (name-node made names)
  "A step that gives a name the value of a node."
  (let ((place (find-place names name-node))
        (work (compile-node made names)))
    (lambda (frame)
      (setf (svref (frame-values frame) place) (funcall work frame)))))

(defun compile-total (total names)
  (let ((step (compile-set (total-name total) (total-new total) names)))
    (if (total-test total)
        (let ((test (compile-node (total-test total) names)))
          (lambda (frame)
            (when (funcall test frame)
              (funcall step frame))))
        step)))

(defun compile-store (store names)
  (let ((offset (- (store-distance store) (names-start names)))
        (work (compile-node (store-made store) names)))
    (lambda (frame)
      (setf (aref (frame-made frame) (+ (frame-i frame) offset))
            (funcall work frame)))))

(defun compile-move (moved names)
  (let ((before (- (move-before moved) (names-start names)))
        (after (- (move-after moved) (names-start names)))
        (old-place (gethash "old" (names-places names)))
        (work (compile-node (move-made moved) names)))
    (lambda (frame)
      (setf (svref (frame-values frame) old-place)
            (aref (frame-held frame) (+ (frame-i frame) before)))
      (setf (aref (frame-held frame) (+ (frame-i frame) after))
            (funcall work frame)))))

(defun compile-round (loop-made names)
  "The steps of one round, in their order."
  (append (loop for local in (lane-loop-locals loop-made)
                collect (compile-set (local-name local) (local-made local) names))
          (loop for total in (lane-loop-totals loop-made)
                collect (compile-total total names))
          (when (lane-loop-store loop-made)
            (list (compile-store (lane-loop-store loop-made) names)))
          (when (lane-loop-moved loop-made)
            (list (compile-move (lane-loop-moved loop-made) names)))))

(defun mix (result value)
  (ldb (byte 64 0) (+ (* result 31) value)))

(defun count-found (search frame)
  "The count of the items that pass the test, or 1 and 0 for any and all."
  (let* ((items (svref (frame-lists frame)
                       (position (search-kind search) *type-names* :test #'string=)))
         (start (+ (frame-first frame) (search-first search)))
         (end (min (length items) (+ (frame-first frame) (search-last search) 1)))
         (passes (lambda (item)
                   (compare-numbers (search-mark search) item (search-value search))))
         (word (search-word search)))
    (cond
      ((string= word "count") (count-if passes items :start start :end end))
      ((string= word "any") (if (find-if passes items :start start :end end) 1 0))
      (t (if (find-if-not passes items :start start :end end) 0 1)))))

(defun fold-loop (loop-made names frame)
  "The one number that a loop returns after its rounds."
  (let ((result 7))
    (dolist (total (lane-loop-totals loop-made))
      (setf result (ldb (byte 64 0)
                        (+ (* result *factor*)
                           (ldb (byte 64 0)
                                (svref (frame-values frame)
                                       (find-place names (total-name total))))))))

    (loop for items in (list (when (lane-loop-store loop-made) (frame-made frame))
                             (when (lane-loop-moved loop-made) (frame-held frame)))
          when items
            do (loop for item across items
                     do (setf result (mix result (ldb (byte 64 0) item)))))

    (dotimes (index (lane-loop-kept loop-made))
      (setf result (mix result (1+ index))))

    (when (lane-loop-search loop-made)
      (setf result (ldb (byte 64 0)
                        (+ (* result *factor*)
                           (count-found (lane-loop-search loop-made) frame)))))

    result))

(defun run-loop (loop-made names frame rounds)
  (dolist (total (lane-loop-totals loop-made))
    (funcall (compile-set (total-name total) (total-first total) names) frame))

  (let ((steps (compile-round loop-made names))
        (start (lane-loop-start loop-made)))
    (loop for i from start below (+ start rounds)
          do (setf (frame-i frame) i)
             (dolist (step steps)
               (funcall step frame))))

  (fold-loop loop-made names frame))

(defun fill-list (kind fill seed)
  (let ((items (make-array *list-size*)))
    (dotimes (index *list-size* items)
      (let* ((scrambled (ldb (byte 64 0) (* (+ seed index) *step*)))
             (mixed (logxor scrambled (ash scrambled -29))))
        (cond
          ((string= fill "small") (setf mixed (logand mixed 3)))
          ((string= fill "ends")
           (setf mixed (nth (logand (ash mixed -40) 3) (list-edge-values kind)))))

        (setf (aref items index) (cut-number mixed kind))))))

(defun make-loop-frame (loop-made names fills lists seed)
  "The frame of one call: x, and the fresh lists that the call may change."
  (let ((values (make-array (hash-table-count (names-places names)) :initial-element 0))
        (store (lane-loop-store loop-made))
        (moved (lane-loop-moved loop-made)))
    (setf (svref values (gethash "x" (names-places names)))
          (cut-number (find-given-x seed) (lane-loop-x-kind loop-made)))

    (make-frame :values values
                :lists lists
                :first (or (lane-loop-part-from loop-made) 0)
                :made (when store
                        (fill-list (store-kind store) (find-fill fills (store-kind store)) seed))
                :held (when moved
                        (fill-list (move-kind moved)
                                   (find-fill fills (move-kind moved))
                                   (+ seed 5))))))

(defun work-out-program (program)
  "A cons of the index of the loop and the value of each call, in the order of the calls."
  (let* ((fills (lane-program-fills program))
         (lists (coerce (loop for kind in *type-names*
                              collect (fill-list kind (find-fill fills kind) 1))
                        'simple-vector)))
    (loop for loop-made in (lane-program-loops program)
          for index from 0
          for names = (make-loop-names loop-made)
          append (loop for (rounds . seed) in (list-calls loop-made)
                       for frame = (make-loop-frame loop-made names fills lists seed)
                       collect (cons index (run-loop loop-made names frame rounds))))))
