;;;; The nodes and the loops of random programs for the vector lanes, and what they read.

(defpackage :lanes-nodes
  (:use :cl)
  (:import-from :word-model #:*type-names*)
  (:export #:node #:node-p #:new-node #:node-word #:node-kind #:node-parts #:is-word
           #:lane-loop #:make-lane-loop #:copy-lane-loop #:lane-loop-start #:lane-loop-x-kind
           #:lane-loop-part-from #:lane-loop-is-given #:lane-loop-rounds #:lane-loop-locals
           #:lane-loop-totals #:lane-loop-kept #:lane-loop-moved #:lane-loop-store
           #:lane-loop-search
           #:lane-local #:make-lane-local #:local-name #:local-made
           #:lane-total #:make-lane-total #:total-name #:total-first #:total-test #:total-new
           #:lane-store #:make-lane-store #:store-kind #:store-distance #:store-made
           #:lane-move #:make-lane-move #:move-kind #:move-before #:move-after #:move-made
           #:lane-search #:make-lane-search #:search-word #:search-kind #:search-mark
           #:search-value #:search-first #:search-last
           #:lane-program #:make-lane-program #:lane-program-loops #:lane-program-fills
           #:*list-size* #:*margin* #:*factor* #:*step* #:*word-most*
           #:list-read-names #:list-loop-nodes #:reads-counter #:list-loop-lists
           #:count-most-rounds #:list-calls
           #:tidy-loop #:find-given-x #:find-fill #:list-edge-values))

(in-package :lanes-nodes)

(defparameter *list-size* 320)

(defparameter *margin* 6
  "The distances at which a list is read and written.")

(defparameter *factor* 1000003)

(defparameter *step* #x9E3779B97F4A7C15)

(defparameter *word-most* (1- (ash 1 64)))

(defstruct (node (:constructor new-node (word kind &rest parts)))
  "The word says what the parts are: nodes, numbers, names or signs."
  word
  kind
  parts)

(defstruct (lane-local (:conc-name local-))
  name
  made)

(defstruct (lane-total (:conc-name total-))
  "Without a test, the new value replaces the total in each round."
  name
  first
  test
  new)

(defstruct (lane-store (:conc-name store-))
  kind
  distance
  made)

(defstruct (lane-move (:conc-name move-))
  "A list that is read at one place and written at another."
  kind
  before
  after
  made)

(defstruct (lane-search (:conc-name search-))
  word
  kind
  mark
  value
  first
  last)

(defstruct lane-loop
  "All that the text of one loop needs, so that a part of it can be changed."
  start
  x-kind
  part-from
  is-given
  rounds
  (locals '())
  (totals '())
  (kept 0)
  moved
  store
  search)

(defstruct lane-program
  "The fills are a cons of each type and the way in which its lists are filled."
  loops
  fills)

(defun is-word (node word)
  (string= (node-word node) word))

(defun list-child-nodes (node)
  (remove-if-not #'node-p (node-parts node)))

(defun list-read-names (node)
  (if (is-word node "name")
      (list (first (node-parts node)))
      (loop for child in (list-child-nodes node)
            append (list-read-names child))))

(defun list-node-lists (node)
  "The types of the lists that a node reads."
  (append (when (is-word node "item")
            (list (node-kind node)))
          (loop for child in (list-child-nodes node)
                append (list-node-lists child))))

(defun reads-counter (node)
  (or (is-word node "counter")
      (is-word node "item")
      (some #'reads-counter (list-child-nodes node))))

(defun list-total-nodes (total)
  (append (list (total-first total) (total-new total))
          (when (total-test total)
            (list (total-test total)))))

(defun list-loop-nodes (loop-made)
  (append (mapcar #'local-made (lane-loop-locals loop-made))
          (loop for total in (lane-loop-totals loop-made)
                append (list-total-nodes total))
          (when (lane-loop-store loop-made)
            (list (store-made (lane-loop-store loop-made))))
          (when (lane-loop-moved loop-made)
            (list (move-made (lane-loop-moved loop-made))))))

(defun list-loop-lists (loop-made)
  "The types of the lists that the loop is given, in the order of the types."
  (let ((found (loop for node in (list-loop-nodes loop-made)
                     append (list-node-lists node)))
        (search (lane-loop-search loop-made)))
    (when search
      (push (search-kind search) found))

    (remove-if-not (lambda (kind) (member kind found :test #'string=)) *type-names*)))

(defun count-most-rounds (loop-made)
  (reduce #'max (lane-loop-rounds loop-made)))

(defun list-used-locals (loop-made)
  (let ((used (loop for node in (list-loop-nodes loop-made)
                    append (list-read-names node))))
    (remove-if-not (lambda (local)
                     (member (first (node-parts (local-name local))) used :test #'string=))
                   (lane-loop-locals loop-made))))

(defun tidy-loop (loop-made)
  "The loop without the values that nothing reads."
  (let ((kept (list-used-locals loop-made)))
    (if (= (length kept) (length (lane-loop-locals loop-made)))
        loop-made
        (let ((smaller (copy-lane-loop loop-made)))
          (setf (lane-loop-locals smaller) kept)

          (tidy-loop smaller)))))

(defun list-calls (loop-made)
  "A cons of the rounds and the seed for each of the calls of a loop, four at most."
  (let ((twice (append (lane-loop-rounds loop-made) (lane-loop-rounds loop-made))))
    (loop for rounds in twice
          for turn below 4
          collect (cons rounds (+ 3 (* 11 turn))))))

(defun find-given-x (seed)
  "The number that the call with this seed hands on, before it is cut to the type of x."
  (ldb (byte 64 0) (ash (* seed *step*) -7)))

(defun find-fill (fills kind)
  (cdr (assoc kind fills :test #'string=)))

(defun list-edge-values (kind)
  (let ((half (ash 1 (1- (word-model:find-width kind)))))
    (list 0 (1- (* 2 half)) half (1- half))))
