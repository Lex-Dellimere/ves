;;;; Floats of one kind: values at their edges, one operator on two of them and the way back.

(in-package :numbers-made)

(defun find-tiny (bits)
  "The smallest number above zero of a float of so many bits."
  (round-to-float (expt 2 (float-shape-least-power (find-float-shape bits))) 64))

(defun list-edge-floats (base)
  (let ((tiny (find-tiny (number-kind-bits base))))
    (list 0d0 -0d0 1d0 -1d0 0.5d0 1.5d0 2.5d0 -2.5d0 0.1d0 3d0 tiny (- tiny) (* tiny 3) 1d9
          (number-kind-high base) (number-kind-low base) 2147483648d0 4294967296d0 2147483520d0
          16777217d0 255.5d0 256.5d0 127.5d0 -128.5d0 65535.5d0 9.3d18 1.9d19 -9.3d18 1d-3 1d30
          1d-30 9223372036854775808d0 -9223372036854775808d0 18446744073709551616d0
          9223372036854774784d0 18446744073709549568d0 9223371487098961920d0 4294967040d0
          4503599627370497.5d0 8388607.5d0 0.49999999999999994d0 32767.5d0 32767.99d0)))

(defun draw-float (maker base)
  (let ((bits (number-kind-bits base)))
    (cond
      ((is-likely maker 0.6d0) (pick maker (list-edge-floats base)))
      ((is-likely maker 0.5d0)
       (let ((top (draw-from maker -3000 3000)))
         (round-to-float (/ top (pick maker '(1 2 4 8 1000))) 64)))
      (t (make-float-of-bits (draw-bits (maker-source maker) bits) bits)))))

(defun edge-float (maker base)
  "A finite float of the base kind, mostly one where rounding is hard."
  (let ((value (draw-float maker base)))
    (when (or (is-not-a-number value) (is-infinite value))
      (setf value 1d0))

    (if (zerop value)
        value
        (round-to-float (rational value) (number-kind-bits base)))))

(defun make-float-part (text work kind &optional bits)
  (let ((made (make-part text work 0 0 :kind kind)))
    (setf (part-float-bits made) (or bits (number-kind-bits kind)))

    made))

(defun make-constant-float (value text kind &optional bits)
  (make-float-part text (constantly value) kind bits))

(defun hold-float (maker inner kind)
  "The float in the kind: rounded to its width and held between its ends."
  (let ((work (lambda (names)
                (let ((value (run-part inner names)))
                  (when (and (> (part-float-bits inner) (number-kind-bits kind))
                             (not (is-infinite value))
                             (not (zerop value)))
                    (setf value (round-to-float (rational value) (number-kind-bits kind))))

                  (limit-float value kind)))))
    (if (and (< (part-float-bits inner) (number-kind-bits kind))
             (eq kind *f64*)
             (part-kind inner)
             (is-likely maker 0.5d0))
        (make-float-part (format nil "(~a as f64)" (part-text inner)) (part-work inner) kind)
        (make-float-part (format nil "clamp(~a, ~a)" (part-text inner) (number-kind-name kind))
                         work
                         kind))))

(defun make-float-from-whole (maker depth kind)
  (let* ((inner (make-value maker (1- depth)))
         (base (find-base-kind kind))
         (work (lambda (names)
                 (let ((exact (/ (run-part inner names) (ash 1 (part-scale inner)))))
                   (limit-float (round-to-float exact (number-kind-bits base)) kind)))))
    (cond
      ((part-is-bare inner) (write-float maker 0 kind))
      ((and (eq kind base) (is-likely maker 0.6d0))
       (make-float-part (format nil "(~a as ~a)" (part-text inner) (number-kind-name kind))
                        work
                        kind))
      (t (make-float-part (format nil "clamp(~a, ~a)" (part-text inner) (number-kind-name kind))
                          work
                          kind)))))

(defun list-floats-of-base (maker base)
  (remove-if-not (lambda (kind)
                   (eq (find-base-kind kind) base))
                 (declared-floats (maker-declared maker))))

(defun make-written-float (maker sign base)
  "A literal for the right side of an operator, often a whole number past the last bit."
  (let* ((drawn (edge-float maker base))
         (value (if (zerop drawn) 2d0 drawn))
         (text nil))
    (when (and (string= sign "/") (zerop value))
      (setf value 2d0))

    (setf text (print-float value))

    (when (is-likely maker 0.4d0)
      (let ((whole (pick maker (list 1 2 3 7 10 16777217 33554435 9007199254740993 *word-most*))))
        (setf text (format nil "~d" whole))
        (setf value (round-to-float whole (number-kind-bits base)))))

    (make-constant-float value text nil (number-kind-bits base))))

(defun make-second-float (maker sign depth base)
  (let* ((kinds (list-floats-of-base maker base))
         (apart (remove-if-not (lambda (kind)
                                 (or (> (number-kind-low kind) 0) (< (number-kind-high kind) 0)))
                               kinds))
         (divides (string= sign "/")))
    (cond
      ((and divides apart (is-likely maker 0.6d0))
       (write-float maker (1- depth) (pick maker apart)))
      ((or divides (is-likely maker 0.4d0)) (make-written-float maker sign base))
      (t (write-float maker (1- depth) (pick maker kinds))))))

(defun make-float-step (maker depth base)
  "One operator on two floats, whose result may lie past the largest float."
  (let* ((sign (pick maker '("+" "-" "*" "/" "+" "-" "*")))
         (one (write-float maker (1- depth) (pick maker (list-floats-of-base maker base))))
         (bits (number-kind-bits base)))
    (if (is-likely maker 0.1d0)
        (make-float-part (format nil "(-~a)" (part-text one))
                         (lambda (names) (- (run-part one names)))
                         nil
                         bits)
        (let ((two (make-second-float maker sign depth base)))
          (make-float-part (print-operation one sign two)
                           (lambda (names)
                             (let* ((left (run-part one names))
                                    (right (run-part two names)))
                               (calculate-float sign left right bits)))
                           nil
                           bits)))))

(defun make-float-of-pattern (maker depth kind)
  "bits of a whole number that is held below the largest float."
  (let* ((bits (number-kind-bits kind))
         (base (find-base-kind kind))
         (pattern (make-typed maker (find-whole-kind (format nil "u~d" bits)) (1- depth)))
         (most (find-float-bits (number-kind-high base) bits))
         (below-sign (1- (ash 1 (1- bits)))))
    (make-float-part (format nil "bits(min([~a & ~d, ~d]), ~a)"
                             (part-text pattern) below-sign most (number-kind-name base))
                     (lambda (names)
                       (let ((held (logand (run-part pattern names) below-sign)))
                         (make-float-of-bits (min held most) bits)))
                     base)))

(defun make-new-float (maker depth kind)
  (let ((roll (draw-roll maker)))
    (cond
      ((< roll 0.6d0)
       (hold-float maker (make-float-step maker depth (find-base-kind kind)) kind))
      ((< roll 0.8d0) (make-float-from-whole maker depth kind))
      ((< roll 0.9d0) (hold-float maker (make-float-of-pattern maker depth kind) kind))
      (t (let ((other (pick maker (declared-floats (maker-declared maker)))))
           (hold-float maker (write-float maker (1- depth) other) kind))))))

(defun write-float (maker depth &optional kind)
  "A float of one kind, or the bare result of one operator."
  (let ((kind (or kind (pick maker (declared-floats (maker-declared maker))))))
    (or (when (and (maker-lists maker) (is-likely maker 0.3d0))
          (write-item-of-list maker kind))
        (let ((found (find-named maker (lambda (part)
                                         (and (is-float-kind (part-kind part))
                                              (eq (part-kind part) kind))))))
          (when (and found (or (<= depth 0) (is-likely maker 0.3d0)))
            found))
        (if (<= depth 0)
            (let ((value (sample-value maker kind)))
              (make-constant-float value
                                   (format nil "(~a as ~a)"
                                           (print-float value) (number-kind-name kind))
                                   kind))
            (make-new-float maker depth kind)))))

(defun scale-float-value (one names scale)
  "The float times 2 to the scale, rounded as the float rounds."
  (let ((value (run-part one names)))
    (if (or (= scale 0) (zerop value) (is-infinite value))
        value
        (round-to-float (* (rational value) (ash 1 scale)) (part-float-bits one)))))

(defun make-pattern-of-float (maker one)
  (let ((kind (find-whole-kind (format nil "~a~d"
                                       (pick maker '("u" "i"))
                                       (number-kind-bits (part-kind one))))))
    (make-part (format nil "bits(~a, ~a)" (part-text one) (number-kind-name kind))
               (lambda (names)
                 (cut-bits (find-float-bits (run-part one names) (number-kind-bits kind))
                           (number-kind-bits kind)
                           (number-kind-is-signed kind)))
               (number-kind-low kind)
               (number-kind-high kind)
               :kind kind)))

(defun make-from-float (maker depth)
  (let* ((one (write-float maker (1- depth)))
         (kind (pick maker (list-ruled-and-plain maker))))
    (if (and (part-kind one) (is-likely maker 0.3d0))
        (make-pattern-of-float maker one)
        (make-part (format nil "clamp(~a, ~a)" (part-text one) (number-kind-name kind))
                   (lambda (names)
                     (let ((scaled (scale-float-value one names (number-kind-scale kind))))
                       (limit-whole (scale-to-whole scaled 0) kind)))
                   (number-kind-low kind)
                   (number-kind-high kind)
                   :kind kind))))
