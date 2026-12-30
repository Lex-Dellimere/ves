;;;; What the writer of random expressions knows as it writes: its draws, names, types and literals.

;; The files that write share one package, since they call each other in both directions.
(defpackage :expressions-writer
  (:use :cl :ves-base/seeded-random :more-random :expressions-types :expressions-nodes
        :expressions-model)
  (:import-from :numbers-model #:fits-word #:list-open-marks #:has-remainder
                #:divide-toward-zero #:*signed-word-end* #:*word-most*)
  (:import-from :numbers-text #:print-whole)
  (:export #:writer #:make-program-writer #:writer-source #:writer-count #:writer-scope
           #:writer-declared #:writer-mode #:writer-draft #:writer-count-kind #:writer-prover
           #:declared-functions #:mode-budget #:mode-result #:mode-prints
           #:prover #:make-prover
           #:write-draft #:declare-types #:declare-tables #:write-secret #:write-function
           #:write-literal-in #:write-shown
           ;; What the claims of the kind proofs write with.
           #:writer-usize #:declared-ruled #:declared-records #:choose-place #:find-held
           #:write-value #:write-statements #:write-block #:write-rows #:write-literal
           #:write-fitting #:write-truth #:write-function-argument #:print-range #:list-parts
           #:pick #:is-likely #:draw-roll #:draw-from #:new-name #:add-name #:mark-scope
           #:forget-names #:add-declaration #:add-table #:end-line))

(in-package :expressions-writer)

;; Defined in files that load later.
(declaim (ftype function write-any-rows write-case-rows write-collect write-fitting
                write-list-rows write-number write-pair-rows write-reduce write-reduce-call
                write-statements write-truth write-value))

(defstruct declared
  "The types and functions that the program declares."
  (records (make-growing))
  (choices (make-growing))
  (ruled (make-growing))
  (named-arrays (make-growing))
  (functions (make-growing)))

(defstruct mode
  "Where the writer stands, and what it may write there."
  (loops 0)
  (budget 0)
  result
  (prints t)
  in-secret
  in-table)

;; What proofs add to a program. Each is a function.
(defstruct prover
  statement
  promise
  hand-on
  prologue
  epilogue)

(defstruct writer
  source
  size
  (count 0)
  ;; The names in sight.
  (scope (make-growing))
  (declared (make-declared))
  (mode (make-mode))
  (draft (make-draft))
  usize
  ;; The kind of the count of a function that calls itself.
  count-kind
  prover)

(defun make-program-writer (seed &optional (size 1d0))
  (make-writer :source (make-chance seed)
               :size size
               :usize (make-number-kind "usize" *address-bits* nil)
               :count-kind (make-number-kind "u8" 8 nil :low 0 :high 12)))

(defun new-name (writer letter)
  (format nil "~a~d" letter (incf (writer-count writer))))

(defun is-likely (writer share)
  (is-chosen (writer-source writer) share))

(defun pick (writer items)
  (choose (writer-source writer) items))

(defun draw-roll (writer)
  (draw-fraction (writer-source writer)))

(defun draw-from (writer low high)
  (draw-inclusive (writer-source writer) low high))

(defun add-name (writer held)
  (add-item held (writer-scope writer)))

(defun mark-scope (writer)
  (length (writer-scope writer)))

(defun forget-names (writer mark)
  (setf (fill-pointer (writer-scope writer)) mark))

(defun has-items (growing)
  (plusp (length growing)))

(defun pick-number-kind (writer)
  (let ((ruled (declared-ruled (writer-declared writer))))
    (if (and (has-items ruled) (is-likely writer 0.2d0))
        (pick writer ruled)
        (pick writer *plain-kinds*))))

(defun pick-array-kind (writer depth)
  (let ((count (if (> depth 1)
                   (pick writer '(1 2 3 4 5 7 8 16 33))
                   (pick writer '(1 2 3 4)))))
    (array-of (pick-kind writer (if (< count 9) (1- depth) 0)) count)))

(defun pick-tuple-kind (writer depth)
  (tuple-of (loop repeat (pick writer '(2 2 3))
                  collect (pick-kind writer (1- depth)))))

(defun pick-bounded-kind (writer depth)
  (let ((item (pick-kind writer (1- depth))))
    (bounded-of item (pick writer '(1 3 4 8 20)))))

(defun pick-kind (writer &optional (depth 2))
  (let ((roll (draw-roll writer))
        (declared (writer-declared writer)))
    (cond
      ((or (<= depth 0) (< roll 0.5d0)) (pick-number-kind writer))
      ((< roll 0.6d0) *bool-kind*)
      ((and (< roll 0.7d0) (has-items (declared-records declared)))
       (pick writer (declared-records declared)))
      ((and (< roll 0.8d0) (has-items (declared-choices declared)))
       (pick writer (declared-choices declared)))
      ((and (< roll 0.83d0) (has-items (declared-named-arrays declared)))
       (pick writer (declared-named-arrays declared)))
      ((< roll 0.9d0) (pick-array-kind writer depth))
      ((< roll 0.95d0) (pick-tuple-kind writer depth))
      (t (pick-bounded-kind writer depth)))))

(defparameter *round-numbers*
  (list 0 1 -1 2 3 7 8 10 100 127 128 255 256 -128 1000 65535 65536 #x7FFFFFFF #x80000000
        #xFFFFFFFF (ash 1 32) (- (ash 1 31)) (1- *signed-word-end*) *signed-word-end*
        *word-most*))

(defun write-literal (writer value)
  (let ((text (print-whole value)))
    (when (and (> value 9) (is-likely writer 0.2d0))
      (setf text (format nil "0x~x" value)))

    (make-node (list text) 'work-constant (list value) :low value :high value :is-literal t)))

(defun write-literal-in (writer low high)
  "A literal from low to high, often one at an end or a power of two."
  (let* ((round-ones (remove-if-not (lambda (number)
                                      (<= low number high))
                                    (append (list low high (1+ low) (1- high)) *round-numbers*)))
         (is-picked (and round-ones (is-likely writer 0.6d0)))
         (value (if is-picked
                    (pick writer round-ones)
                    (draw-from writer low high))))
    (when (and (is-likely writer 0.4d0) (<= low (mod value 16) high))
      (setf value (mod value 16)))

    (write-literal writer value)))

(defun write-truth-literal (value)
  (make-node (list (if value "true" "false")) 'work-constant (list value) :kind *bool-kind*))
