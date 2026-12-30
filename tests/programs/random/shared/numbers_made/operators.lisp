;;;; The operators on whole and scaled numbers, each with its range.

(in-package :numbers-made)

(defun as-scaled (value scale)
  "A literal beside a number with a scale, which it takes over, or NIL."
  (let ((held (ash value scale)))
    (when (fits-word (min held 0) (max held 0))
      (make-part (print-literal value (find-whole-kind "i64"))
                 (constantly held)
                 held
                 held
                 :scale scale
                 :is-bare t))))

(defun make-two (maker depth)
  "Two operands of one operator, of which at most one is a literal, or NIL."
  (let ((one (make-value maker (1- depth))))
    (unless (part-is-bare one)
      (let ((two (if (is-likely maker 0.4d0)
                     (let* ((room (ash 1 (pick maker '(1 4 8 16 32 40))))
                            (value (edge maker (if (< (part-low one) 0) (- room) 0) room)))
                       (as-scaled value (part-scale one)))
                     (make-value maker (1- depth)))))
        (when two
          (if (and (part-is-bare two) (is-likely maker 0.3d0))
              (list two one)
              (list one two)))))))

;; Two operands brought to one scale, with what they give there and their ends.
(defstruct raised
  scale
  left
  right
  low
  high
  least
  most)

(defun raise-pair (pair)
  (destructuring-bind (one two) pair
    (let* ((scale (max (part-scale one) (part-scale two)))
           (up-one (- scale (part-scale one)))
           (up-two (- scale (part-scale two)))
           (low (ash (part-low one) up-one))
           (high (ash (part-high one) up-one))
           (least (ash (part-low two) up-two))
           (most (ash (part-high two) up-two)))
      (when (and (fits-word low high) (fits-word least most))
        (make-raised :scale scale
                     :left (lambda (names) (ash (run-part one names) up-one))
                     :right (lambda (names) (ash (run-part two names) up-two))
                     :low low
                     :high high
                     :least least
                     :most most)))))

(defun print-operation (one sign two)
  (format nil "(~a ~a ~a)" (part-text one) sign (part-text two)))

(defun join-runs (operator left right)
  "What the operator makes of what two functions of the names give."
  (lambda (names)
    (let* ((one (funcall left names))
           (two (funcall right names)))
      (funcall operator one two))))

(defun make-sum (maker depth)
  (let* ((pair (make-two maker depth))
         (both (and pair (raise-pair pair))))
    (when both
      (let* ((takes-away (is-likely maker 0.5d0))
             (low (if takes-away
                      (- (raised-low both) (raised-most both))
                      (+ (raised-low both) (raised-least both))))
             (high (if takes-away
                       (- (raised-high both) (raised-least both))
                       (+ (raised-high both) (raised-most both)))))
        (when (fits-word low high)
          (make-part (print-operation (first pair) (if takes-away "-" "+") (second pair))
                     (join-runs (if takes-away '- '+) (raised-left both) (raised-right both))
                     low
                     high
                     :scale (raised-scale both)))))))

(defun list-products (one two)
  (loop for left in (list (part-low one) (part-high one))
        append (loop for right in (list (part-low two) (part-high two))
                     collect (* left right))))

(defun make-product (maker depth)
  (let ((pair (make-two maker depth)))
    (when pair
      (destructuring-bind (one two) pair
        (let* ((ends (list-products one two))
               (low (reduce #'min ends))
               (high (reduce #'max ends)))
          (when (fits-word low high)
            (make-part (print-operation one "*" two)
                       (join-runs '* (part-work one) (part-work two))
                       low
                       high
                       :scale (+ (part-scale one) (part-scale two)))))))))

(defun is-wide-kind (kind)
  (and (= (number-kind-scale kind) 0)
       (>= (number-kind-bits kind) 32)))

(defun choose-distance (maker low high)
  "A shift that brings the product of these ends into one word, or NIL."
  (loop repeat 8
        for distance = (pick maker '(1 31 32 33 62 63 64 65 66 80 96 100 126 127))
        when (and (fits-word (ash low (- distance)) (ash high (- distance)))
                  (or (< distance 64) (is-likely maker 0.08d0)))
          return distance))

(defun make-wide-of (one two distance low high)
  (make-part (format nil "((~a * ~a) >> ~d)" (part-text one) (part-text two) distance)
             (lambda (names)
               (ash (funcall (join-runs '* (part-work one) (part-work two)) names)
                    (- distance)))
             (ash low (- distance))
             (ash high (- distance))
             :kind (find-whole-kind (if (< low 0) "i64" "u64"))))

(defun make-wide (maker depth)
  "A product of up to 128 bits with a shift to the right behind it."
  (let* ((one (make-with-type maker (1- depth) #'is-wide-kind))
         (two (make-with-type maker (1- depth) #'is-wide-kind)))
    (when (is-likely maker 0.3d0)
      (setf two (make-number-part (edge maker 0 *word-most*))))

    (let* ((ends (list-products one two))
           (low (reduce #'min ends))
           (high (reduce #'max ends)))
      (unless (fits-word low high)
        (let ((distance (choose-distance maker low high)))
          (when distance
            (make-wide-of one two distance low high)))))))

(defun make-limited (inner roll)
  "A divisor from a number by max, min or a bit that is set, or NIL."
  (let ((kind (part-kind inner)))
    (flet ((print-limit (value fallback)
             (if (> (number-kind-scale kind) 0)
                 (format nil "(~a as ~a)" (print-literal value kind) (number-kind-name kind))
                 fallback)))
      (cond
        ((< roll 0.75d0)
         (make-part (format nil "max([~a, ~a])" (part-text inner) (print-limit 1 "1"))
                    (lambda (names) (max (run-part inner names) 1))
                    1
                    (max (part-high inner) 1)
                    :kind kind))
        ((< (number-kind-low kind) 0)
         (make-part (format nil "min([~a, ~a])" (part-text inner) (print-limit -1 "(-1)"))
                    (lambda (names) (min (run-part inner names) -1))
                    (min (part-low inner) -1)
                    -1
                    :kind kind))
        ((> (number-kind-scale kind) 0) nil)
        (t (make-part (format nil "(~a | 1)" (part-text inner))
                      (lambda (names) (logior (run-part inner names) 1))
                      1
                      (number-kind-high kind)
                      :kind kind))))))

(defun is-divisor-kind (kind)
  (or (< (number-kind-low kind) 0)
      (< (number-kind-bits kind) 64)))

(defun make-divisor (maker one depth)
  "A number that is never 0, or NIL."
  (let ((roll (draw-roll maker)))
    (if (< roll 0.55d0)
        (let ((value (edge maker 1 (ash 1 (pick maker '(2 4 8 16 32 63))))))
          (when (is-likely maker 0.4d0)
            (setf value (ash 1 (draw-below (maker-source maker) 12))))

          (when (and (< (part-low one) 0) (is-likely maker 0.4d0))
            (setf value (- value)))

          (as-scaled value (part-scale one)))
        (let ((kinds (remove-if-not #'is-divisor-kind
                                    (append *whole-kinds* *scaled-kinds*))))
          (make-limited (make-typed maker (pick maker kinds) (1- depth)) roll)))))

(defun make-rest (one two)
  (let ((both (raise-pair (list one two))))
    (when both
      (let ((size (1- (max (abs (raised-least both)) (abs (raised-most both))))))
        (make-part (print-operation one "%" two)
                   (join-runs 'find-remainder (raised-left both) (raised-right both))
                   (if (< (raised-low both) 0) (max (raised-low both) (- size)) 0)
                   (if (> (raised-high both) 0) (min (raised-high both) size) 0)
                   :scale (raised-scale both))))))

(defun make-quotient (one two)
  (let ((low (ash (part-low one) (part-scale two)))
        (high (ash (part-high one) (part-scale two))))
    (when (fits-word low high)
      (let* ((sides (loop for left in (list low high)
                          append (loop for right in (list (part-low two) (part-high two))
                                       collect (divide-toward-zero left right))))
             (least (reduce #'min sides))
             (most (reduce #'max sides)))
        (when (< low 0 high)
          (setf least (min least 0))
          (setf most (max most 0)))

        (when (fits-word least most)
          (make-part (print-operation one "/" two)
                     (join-runs 'divide-toward-zero
                                (lambda (names)
                                  (ash (run-part one names) (part-scale two)))
                                (part-work two))
                     least
                     most
                     :scale (part-scale one)))))))

(defun is-empty-rest (one two)
  "Whether a remainder by the literal would change nothing, which is refused (V0501)."
  (let ((kind (part-kind one)))
    (and (part-is-bare two)
         kind
         (not (has-remainder (number-kind-low kind) (number-kind-high kind) (part-low two))))))

(defun make-divide (maker depth)
  (let ((one (make-value maker (1- depth))))
    (unless (part-is-bare one)
      (let ((two (make-divisor maker one depth)))
        (when two
          (if (is-likely maker 0.45d0)
              (unless (is-empty-rest one two)
                (make-rest one two))
              (make-quotient one two)))))))
