;;;; Picks numbers: literals, places and the operators on them.

(in-package :expressions-writer)

(defun write-number (writer depth &optional (good (constantly t)))
  "Any number whose range passes good, or NIL."
  (loop repeat 6
        for made = (write-one-number writer depth)
        when (and made
                  (fits-word (node-low made) (node-high made))
                  (funcall good (node-low made) (node-high made)))
          return made))

(defun write-annotated (value kind)
  "The value with the kind written behind it."
  (make-node (list "(" value (format nil " as ~a)" (kind-name kind)))
             'work-pass
             (list value)
             :kind kind
             :low (kind-low kind)
             :high (kind-high kind)))

(defun write-typed-number (writer depth)
  (or (loop repeat 6
            for made = (write-one-number writer depth)
            when (and made (node-kind made) (not (node-is-vague made)))
              return made)
      (let ((kind (pick-number-kind writer)))
        (write-annotated (write-fitting writer kind (1- depth)) kind))))

(defun write-leaf-number (writer)
  (or (and (is-likely writer 0.75d0) (choose-number-place writer 0))
      (if (is-likely writer 0.9d0)
          (let* ((low (if (is-likely writer 0.3d0) (- *signed-word-end*) 0))
                 (high (if (is-likely writer 0.2d0) *word-most* 1000)))
            (write-literal-in writer low high))
          (write-literal writer 0))))

(defparameter *secret-makers*
  '(choose-number-place write-exact write-exact write-kept write-kept write-bitwise
    write-bitwise write-shift write-negated write-converted write-ends))

(defparameter *number-makers*
  '(choose-number-place choose-number-place write-exact write-exact write-exact write-division
    write-division write-kept write-kept write-bitwise write-bitwise write-shift write-shift
    write-negated write-converted write-converted write-called-number write-called-number
    write-ends write-folded))

(defun write-one-number (writer depth)
  (if (<= depth 0)
      (write-leaf-number writer)
      (funcall (pick writer (if (mode-in-secret (writer-mode writer))
                                *secret-makers*
                                *number-makers*))
               writer
               depth)))

(defun write-two (writer depth)
  "Two numbers, of which at most one is a literal, or NIL."
  (let* ((left (write-number writer (1- depth)))
         (right (write-number writer (1- depth))))
    (when (and left right (not (and (node-is-literal left) (node-is-literal right))))
      (list left right))))

(defun list-ends (operator left right)
  "What the operator gives at all ends of the two ranges."
  (loop for one in (list (node-low left) (node-high left))
        append (loop for two in (list (node-low right) (node-high right))
                     collect (funcall operator one two))))

(defun find-operator (sign)
  (cond
    ((char= (char sign 0) #\+) '+)
    ((char= (char sign 0) #\-) '-)
    (t '*)))

(defun write-operation (left sign right)
  (list "(" left (format nil " ~a " sign) right ")"))

(defun write-exact (writer depth)
  (let ((pair (write-two writer depth)))
    (when pair
      (destructuring-bind (left right) pair
        (let* ((sign (pick writer #("+" "-" "*")))
               (operator (find-operator sign))
               (ends (list-ends operator left right))
               (low (reduce #'min ends))
               (high (reduce #'max ends)))
          (when (fits-word low high)
            (make-node (write-operation left sign right)
                       'work-exact
                       (list operator left right)
                       :low low
                       :high high)))))))

(defun write-nonzero (writer right)
  "The divisor, one added when its range holds 0, or NIL."
  (cond
    ((not (and (<= (node-low right) 0 (node-high right))
               (or (writer-prover writer) (is-likely writer 0.9d0))))
     right)
    ((or (< (node-low right) 0) (> (1+ (node-high right)) *word-most*)) nil)
    (t (make-node (list "(" right " + 1)")
                  'work-add-one
                  (list right)
                  :low 1
                  :high (1+ (node-high right))))))

(defun find-remainder-ends (left right)
  (let ((most (1- (max (abs (node-low right)) (abs (node-high right))))))
    (values (if (< (node-low left) 0) (max (node-low left) (- most)) 0)
            (if (< (node-high left) 0) 0 (min (node-high left) most)))))

(defun find-quotient-ends (left divisors)
  (let ((ends (loop for one in (list (node-low left) (node-high left))
                    append (loop for two in divisors
                                 collect (divide-toward-zero one two)))))
    (values (reduce #'min ends) (reduce #'max ends))))

(defun is-empty-remainder (left right)
  "Whether a remainder by the literal would change nothing, which is refused (V0501)."
  (and (node-is-literal right)
       (node-kind left)
       (not (has-remainder (kind-low (node-kind left))
                           (kind-high (node-kind left))
                           (node-low right)))))

(defun finish-division (writer left right)
  (let ((divisors (remove-if-not (lambda (value)
                                   (and (/= value 0) (<= (node-low right) value (node-high right))))
                                 (list (node-low right) (node-high right) 1 -1))))
    (when divisors
      (let ((gives-rest (is-likely writer 0.5d0)))
        (when (is-empty-remainder left right)
          (setf gives-rest nil))

        (multiple-value-bind (low high)
            (if gives-rest
                (find-remainder-ends left right)
                (find-quotient-ends left divisors))
          (when (fits-word low high)
            (make-node (write-operation left (if gives-rest "%" "/") right)
                       'work-division
                       (list left right gives-rest)
                       :low low
                       :high high)))))))

(defun write-division (writer depth)
  (let ((pair (write-two writer depth)))
    (when pair
      (destructuring-bind (left right) pair
        (unless (and (node-is-literal right) (zerop (node-low right)))
          (let ((divisor (write-nonzero writer right)))
            (when divisor
              (finish-division writer left divisor))))))))

(defun is-like-signed (node kind)
  (or (not (node-kind node))
      (and (not (node-is-vague node))
           (eq (kind-is-signed (node-kind node)) (kind-is-signed kind)))))

(defun write-kept (writer depth)
  "The operators that wrap around the kind or stop at its ends."
  (let* ((left (write-typed-number writer (1- depth)))
         (kind (node-kind left))
         (right (write-fitting writer kind (1- depth) (lambda (node)
                                                        (is-like-signed node kind))))
         (sign (pick writer #("+%" "-%" "*%" "+|" "-|" "*|"))))
    (when (and (string= sign "*%") (kind-base kind) (> (kind-bits kind) 32))
      (setf sign "*|"))

    (let ((wraps (char= (char sign 1) #\%))
          (words (write-operation left sign right)))
      ;; A result that wraps goes into a wider type only through as (V0507).
      (when (and wraps (< (kind-bits kind) 64))
        (setf words (append (list "(") words (list (format nil " as ~a)" (kind-name kind))))))

      (make-node words
                 'work-kept
                 (list (find-operator sign) left right (if wraps 'round-to-kind 'limit-value) kind)
                 :kind kind
                 :low (kind-low kind)
                 :high (kind-high kind)))))

(defun find-logical (sign)
  (cond
    ((string= sign "&") 'logand)
    ((string= sign "|") 'logior)
    (t 'logxor)))

(defun find-bitwise-ends (sign left right base)
  (cond
    ((or (< (node-low left) 0)
         (< (node-low right) 0)
         (notevery (lambda (node)
                     (<= (kind-low base) (node-low node) (node-high node) (kind-high base)))
                   (list left right)))
     (values (kind-low base) (kind-high base)))
    ((string= sign "&") (values 0 (min (node-high left) (node-high right))))
    (t (values 0 (bits-above (max (node-high left) (node-high right)))))))

(defun find-bitwise-base (kind right)
  "The type that two sides of a bit operator give, or NIL when the right one does not fit."
  (let ((base (find-base kind)))
    (cond
      ((not (node-kind right))
       (when (and (<= (kind-low base) (node-low right))
                  (<= (node-high right) (kind-high base)))
         base))
      ((> (kind-bits (node-kind right)) (kind-bits kind)) (find-base (node-kind right)))
      (t base))))

(defun write-bitwise (writer depth)
  (let* ((left (write-typed-number writer (1- depth)))
         (right (write-number writer (1- depth))))
    (when (and right (not (node-is-vague right)))
      (let ((base (find-bitwise-base (node-kind left) right)))
        (when base
          (let ((sign (pick writer #("&" "|" "^"))))
            (multiple-value-bind (low high) (find-bitwise-ends sign left right base)
              (make-node (write-operation left sign right)
                         'work-bitwise
                         (list (find-logical sign) left right base)
                         :kind base
                         :low low
                         :high high))))))))

(defun write-shift-distance (writer depth bits roll)
  "A literal or a number that is mostly below the width, or NIL."
  (if (< roll 0.4d0)
      (write-literal writer (draw-below (writer-source writer) bits))
      (let ((inner (write-number writer (1- depth) (lambda (low high)
                                                     (declare (ignore high))
                                                     (>= low 0)))))
        (when (and inner (not (node-is-literal inner)))
          (if (and (or (< roll 0.97d0) (writer-prover writer)) (>= (node-high inner) bits))
              (make-node (list "(" inner (format nil " % ~d)" bits))
                         'work-remainder
                         (list inner bits)
                         :low 0
                         :high (1- bits))
              inner)))))

(defun find-left-shift-ends (left most-distance base)
  (let ((high (ash (node-high left) most-distance)))
    (if (and (>= (node-low left) 0) (<= high (kind-high base)))
        (values 0 high)
        (values (kind-low base) (kind-high base)))))

(defun find-right-shift-ends (left distance most-distance)
  (let ((least-distance (node-low distance)))
    (values (ash (node-low left)
                 (- (if (< (node-low left) 0) least-distance most-distance)))
            (ash (node-high left)
                 (- (if (< (node-high left) 0) most-distance least-distance))))))

(defun finish-shift (writer left distance base)
  (let* ((goes-left (is-likely writer 0.5d0))
         (most-distance (min (node-high distance) (1- (kind-bits base)))))
    (multiple-value-bind (low high)
        (if goes-left
            (find-left-shift-ends left most-distance base)
            (find-right-shift-ends left distance most-distance))
      (make-node (write-operation left (if goes-left "<<" ">>") distance)
                 'work-shift
                 (list left distance goes-left base)
                 :kind base
                 :low low
                 :high high))))

(defun write-shift (writer depth)
  (let* ((left (write-typed-number writer (1- depth)))
         (base (find-base (node-kind left)))
         (roll (if (mode-in-secret (writer-mode writer)) 0 (draw-roll writer)))
         (distance (write-shift-distance writer depth (kind-bits base) roll)))
    (when distance
      (finish-shift writer left distance base))))

(defun write-negated (writer depth)
  (let ((value (write-number writer (1- depth) (lambda (low high)
                                                  (fits-word (- high) (- low))))))
    (when (and value (not (node-is-literal value)))
      (make-node (list "(-" value ")")
                 'work-negate
                 (list value)
                 :low (- (node-high value))
                 :high (- (node-low value))))))
