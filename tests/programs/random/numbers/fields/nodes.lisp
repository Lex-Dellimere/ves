;;;; What a function of fields.lisp is made of: nodes, steps, results and places of arguments.

(defpackage :fields-nodes
  (:use :cl)
  (:export #:node-form #:node-type #:node-parts #:find-node-name #:find-number
           #:make-name #:make-number #:make-wrap #:make-exact #:make-test #:make-extreme
           #:make-clamp #:make-range #:make-turn #:make-divide #:make-operation #:make-choose
           #:make-assignment #:assignment-target #:assignment-value
           #:make-returned #:returned-node #:returned-narrow
           #:make-random-function #:random-function-parameters #:random-function-steps
           #:random-function-results
           #:list-used-names #:join-parts
           #:*place-rows* #:place-row-texts #:place-row-find-numbers #:*samples* #:*factor*))

(in-package :fields-nodes)

(defstruct node
  "A number or a test. The form says what the parts are."
  form
  type
  parts)

(defstruct assignment
  target
  value)

(defstruct returned
  node
  narrow)

(defstruct random-function
  parameters
  steps
  results)

(defstruct place-row
  texts
  find-numbers)

(defparameter *place-rows*
  (list (make-place-row :texts '("i" "(i * 7 + 3)" "(i * 13 + 5)")
                        :find-numbers (lambda (index)
                                        (list index (+ (* index 7) 3) (+ (* index 13) 5))))
        (make-place-row :texts '("i" "(31 - i)" "(i * 5)")
                        :find-numbers (lambda (index)
                                        (list index (- 31 index) (* index 5))))))

(defparameter *samples*
  (vector 0 1 2 #x7F #x80 #xFF #x100 #x7FFF #x8000 #xFFFF #x10000 #x7FFFFFFF #x80000000
          #xFFFFFFFF #x100000000 #x7FFFFFFFFFFFFFFF #x8000000000000000 #xFFFFFFFFFFFFFFFF
          #xFFFFFFFFFFFFFFFE #x123456789ABCDEF0 #xFEDCBA9876543210 #xA5A5A5A5A5A5A5A5
          #x5A5A5A5A5A5A5A5A #x0123456789ABCDEF #xFFFFFFFF00000000 #xDEADBEEFCAFEF00D
          #x8080808080808080 #x00FF00FF00FF00FF #xFFFFFFFFFFFF8000 #xFFFFFFFFFFFFFF80
          #x9E3779B97F4A7C15 #xC2B2AE3D27D4EB4F))

(defparameter *factor* 1000003)

(defun make-name (type name)
  (make-node :form :name :type type :parts (list name)))

(defun make-number (type value)
  (make-node :form :number :type type :parts (list value)))

(defun make-wrap (type inner)
  (make-node :form :wrap :type type :parts (list inner)))

(defun make-exact (type sign left right)
  (make-node :form :exact :type type :parts (list sign left right)))

(defun make-test (sign left right)
  (make-node :form :test :type "bool" :parts (list sign left right)))

(defun make-extreme (type word left right)
  "The smaller or the larger of two, as the word min or max says."
  (make-node :form :extreme :type type :parts (list word left right)))

(defun make-clamp (type inner)
  (make-node :form :clamp :type type :parts (list inner)))

(defun make-range (type low high inner)
  (make-node :form :range :type type :parts (list low high inner)))

(defun make-turn (type value by first-sign second-sign)
  (make-node :form :turn :type type :parts (list value by first-sign second-sign)))

(defun make-divide (type sign left right)
  (make-node :form :divide :type type :parts (list sign left right)))

(defun make-operation (type sign left right)
  (make-node :form :operation :type type :parts (list sign left right)))

(defun make-choose (type join tests yes no)
  (make-node :form :choose :type type :parts (list join tests yes no)))

(defun find-node-name (node)
  "The name that a node of the form :name reads."
  (first (node-parts node)))

(defun find-number (node)
  "The value of a node of the form :number."
  (first (node-parts node)))

(defun list-child-nodes (node)
  (loop for part in (node-parts node)
        append (cond
                 ((node-p part) (list part))
                 ((listp part) (remove-if-not #'node-p part)))))

(defun list-read-names (node)
  (if (eq (node-form node) :name)
      (list (find-node-name node))
      (loop for child in (list-child-nodes node)
            append (list-read-names child))))

(defun list-used-names (steps results)
  "The names that a step reads or that the results return."
  (append (loop for returned in results
                collect (find-node-name (returned-node returned)))
          (loop for assignment in steps
                append (list-read-names (assignment-value assignment)))))

(defun join-parts (join parts both either)
  "Puts the parts of a test together in the way of join, such as \"or in and\"."
  (let ((first-two (subseq parts 0 (min 2 (length parts))))
        (others (nthcdr 2 parts)))
    (cond
      ((string= join "and") (funcall both parts))
      ((string= join "or") (funcall either parts))
      ((string= join "or in and") (funcall both (cons (funcall either first-two) others)))
      (t (funcall either (cons (funcall both first-two) others))))))
