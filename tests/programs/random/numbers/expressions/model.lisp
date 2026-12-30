;;;; The model of random expressions: its state and the walk over the nodes of a program.

(defpackage :expressions-model
  (:use :cl :ves-base/seeded-random :expressions-types :expressions-nodes)
  (:import-from :numbers-model #:cut-bits #:limit-number #:divide-toward-zero)
  (:export #:state #:make-state #:state-fixed #:state-names #:state-printed #:run-node
           #:model-fault #:fault-reason #:too-long #:missing-name #:missing-name-text
           #:work-constant #:work-read #:work-pass #:work-remainder #:work-add-one #:work-exact
           #:work-division #:work-kept #:limit-value #:work-bitwise #:work-shift #:work-negate
           #:work-check-range #:work-cut #:work-wrap #:work-clamp #:work-compare
           #:work-equality #:work-case-test #:work-not #:work-every #:work-and #:work-or
           #:work-call #:work-extreme #:work-length #:work-sum #:work-list-extreme #:work-count
           #:work-list #:work-record #:work-map #:work-map-range #:work-keep #:work-empty
           #:work-find #:work-case #:work-largest #:work-larger #:work-last #:work-chosen
           #:work-read-place #:work-exchange
           #:work-block #:work-declare #:work-assign #:work-loop #:work-leave #:work-call-line
           #:work-clear #:work-append #:work-append-when #:work-take-apart #:work-recurse
           #:work-wrap-more #:work-count-down #:work-nothing
           #:work-range-rounds #:work-fixed-rounds #:work-zip-rounds #:work-numbered-rounds
           #:work-item-rounds #:work-reduce #:work-collect #:work-reduce-range
           #:work-rows #:match-anything #:match-binding #:match-truth #:match-range
           #:match-case #:match-tuple #:match-list #:match-outside #:match-equal
           #:match-unequal #:match-cases #:match-case-bound #:match-guard #:match-unguarded
           #:match-pair #:match-above
           #:work-show-line #:show-number #:show-truth #:show-fields #:show-items #:show-case
           #:model-run #:model-run-arguments #:model-run-output #:model-run-code
           #:model-run-faults #:model-run-fault #:sample-arguments #:run-draft #:*fault-limit*
           #:*step-limit* #:fail #:set-name #:read-state #:read-local #:apply-to #:run-all
           #:find-place #:write-place))

(in-package :expressions-model)

(defparameter *step-limit* 60000)

(defparameter *fault-limit* 2)

(define-condition model-fault (error)
  ((reason :initarg :reason :reader fault-reason))
  (:report (lambda (fault stream)
             (format stream "Fault(~:[~a~;'~a'~])"
                     (stringp (fault-reason fault))
                     (fault-reason fault)))))

(define-condition too-long (error)
  ()
  (:report "too long"))

(define-condition missing-name (error)
  ((text :initarg :text :reader missing-name-text))
  (:report (lambda (fault stream)
             (format stream "KeyError('~a')" (missing-name-text fault)))))

(defun fail (reason)
  (error 'model-fault :reason reason))

(defstruct (state (:constructor build-state))
  ;; The values outside every function.
  fixed
  names
  printed
  (steps 0)
  (depth 0))

(defun make-names ()
  (make-hash-table :test #'equal))

(defun copy-names (names)
  (let ((copy (make-names)))
    (maphash (lambda (name value)
               (setf (gethash name copy) value))
             names)

    copy))

(defun make-state (fixed &optional (printed (make-string-output-stream)))
  (build-state :fixed fixed :names (make-names) :printed printed))

(defun set-name (state name value)
  (setf (gethash name (state-names state)) value))

(defun read-local (state name)
  (multiple-value-bind (value is-there) (gethash name (state-names state))
    (unless is-there
      (error 'missing-name :text name))

    value))

(defun read-state (state name)
  (multiple-value-bind (value is-there) (gethash name (state-names state))
    (if is-there
        value
        (multiple-value-bind (fixed is-fixed) (gethash name (state-fixed state))
          (unless is-fixed
            (error 'missing-name :text name))

          fixed))))

(defun run-node (node state)
  (cond
    ((node-is-dropped node) nil)
    ((node-other node) (run-node (node-other node) state))
    (t
     (when (> (incf (state-steps state)) *step-limit*)
       (error 'too-long))

     (apply (node-operation node) state (node-operands node)))))

(defun bind-names (state bindings)
  (loop for (name . value) in bindings
        do (set-name state name value)))

(defun apply-to (state node name item)
  "What the node gives while the name holds the item."
  (multiple-value-bind (before had-name) (gethash name (state-names state))
    (set-name state name item)

    (prog1 (run-node node state)
      (if had-name
          (set-name state name before)
          (remhash name (state-names state))))))

;; The value of a case of a choice. A truth is T or NIL, and every list of values a vector.
(defstruct (picked (:constructor make-picked (case &optional held)))
  case
  held)

(defun is-equal-value (one two)
  (cond
    ((numberp one) (and (numberp two) (= one two)))
    ((simple-vector-p one)
     (and (= (length one) (length two))
          (every #'is-equal-value one two)))
    ((picked-p one)
     (and (string= (picked-case one) (picked-case two))
          (is-equal-value (picked-held one) (picked-held two))))
    (t (eq one two))))
