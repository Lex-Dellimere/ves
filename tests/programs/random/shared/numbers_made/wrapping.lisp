;;;; Operators that wrap or stop at the ends, bit operators, shifts, extremes and choices.

(in-package :numbers-made)

(defun find-operator (sign)
  (case (char sign 0)
    (#\+ '+)
    (#\- '-)
    (#\* '*)
    (#\& 'logand)
    (#\| 'logior)
    (t 'logxor)))

(defun is-cut-kind (kind)
  "Whether a rule keeps the kind from all of its base."
  (let ((base (find-base-kind kind)))
    (or (/= (number-kind-low kind) (number-kind-low base))
        (/= (number-kind-high kind) (number-kind-high base)))))

(defun make-kept (one sign two)
  (let* ((kind (part-kind one))
         (wraps (char= (char sign 1) #\%))
         (lost (if (char= (char sign 0) #\*) (number-kind-scale kind) 0))
         (made (join-runs (find-operator sign) (part-work one) (part-work two)))
         (text (print-operation one sign two)))
    (make-part (if wraps (keep-wrap text kind) text)
               (lambda (names)
                 (let ((value (shift-to-nearest (funcall made names) lost)))
                   (if wraps
                       (wrap-to-kind value kind)
                       (limit-to-kind value kind))))
               (number-kind-low kind)
               (number-kind-high kind)
               :kind kind)))

(defun make-keep (maker depth)
  "The operators that wrap around the kind or stop at its ends."
  (let* ((one (make-with-type maker (1- depth)))
         (kind (part-kind one))
         (two (make-beside maker (find-base-kind kind) depth))
         (sign (pick maker '("+%" "-%" "*%" "+|" "-|" "*|" "+%" "-%"))))
    (unless (and (string= sign "*%")
                 (is-cut-kind kind)
                 (let ((ends (list-products one two)))
                   (not (fits-word (reduce #'min ends) (reduce #'max ends)))))
      (make-kept one sign two))))

(defun is-whole-form (kind)
  (eq (number-kind-form kind) :whole))

(defun make-bitwise (maker depth)
  (let* ((one (make-with-type maker (1- depth) #'is-whole-form))
         (two (if (is-likely maker 0.5d0)
                  (make-beside maker (find-base-kind (part-kind one)) depth)
                  (make-with-type maker (1- depth) #'is-whole-form)))
         (base (find-base-kind (part-kind one))))
    (when (and (part-kind two) (> (number-kind-bits (part-kind two)) (number-kind-bits base)))
      (setf base (find-base-kind (part-kind two))))

    (let* ((sign (pick maker '("&" "|" "^")))
           (made (join-runs (find-operator sign) (part-work one) (part-work two))))
      (make-part (print-operation one sign two)
                 (lambda (names)
                   (cut-bits (funcall made names)
                             (number-kind-bits base)
                             (number-kind-is-signed base)))
                 (number-kind-low base)
                 (number-kind-high base)
                 :kind base))))

(defun is-distance-kind (kind)
  (and (is-whole-form kind)
       (>= (number-kind-low kind) 0)))

(defun make-distance (maker depth bits)
  "A literal or a number held below the width."
  (if (is-likely maker 0.6d0)
      (let ((any (draw-below (maker-source maker) bits)))
        (make-number-part (pick maker (list 0 1 (floor bits 2) (1- bits) any))))
      (let* ((inner (make-with-type maker (1- depth) #'is-distance-kind))
             (kind (part-kind inner))
             ;; A remainder that changes nothing is refused (V0501).
             (rests (when (has-remainder (number-kind-low kind) (number-kind-high kind) bits)
                      (list (format nil "% ~d" bits))))
             (sign (pick maker (append rests (list (format nil "& ~d" (1- bits)))))))
        (make-part (format nil "(~a ~a)" (part-text inner) sign)
                   (lambda (names)
                     (mod (run-part inner names) bits))
                   0
                   (1- bits)))))

(defun make-shift (maker depth)
  (let* ((one (make-with-type maker (1- depth) #'is-whole-form))
         (base (find-base-kind (part-kind one)))
         (distance (make-distance maker depth (number-kind-bits base))))
    (if (is-likely maker 0.5d0)
        (make-part (print-operation one "<<" distance)
                   (lambda (names)
                     (cut-bits (ash (run-part one names) (run-part distance names))
                               (number-kind-bits base)
                               (number-kind-is-signed base)))
                   (number-kind-low base)
                   (number-kind-high base)
                   :kind base)
        (make-part (print-operation one ">>" distance)
                   (lambda (names)
                     (let ((value (run-part one names)))
                       (ash value (- (run-part distance names)))))
                   (min (part-low one) 0)
                   (max (part-high one) 0)
                   :kind base))))

(defun pick-extreme (maker)
  (pick maker '(("max" . max) ("min" . min))))

(defun make-end-item (maker kind depth)
  (if (and (= (number-kind-scale kind) 0) (is-likely maker 0.4d0))
      (make-number-part (sample-value maker kind) kind)
      (make-typed maker kind (1- depth))))

(defun make-end (maker depth)
  (let* ((kind (pick maker (list-ruled-and-plain maker)))
         (first-item (make-typed maker kind (1- depth)))
         (items (cons first-item
                      (loop repeat (pick maker '(1 1 2))
                            collect (make-end-item maker kind depth)))))
    (destructuring-bind (word . picker) (pick-extreme maker)
      (make-part (format nil "~a([~{~a~^, ~}])" word (mapcar #'part-text items))
                 (lambda (names)
                   (reduce picker (mapcar (lambda (item) (run-part item names)) items)))
                 (reduce picker (mapcar #'part-low items))
                 (reduce picker (mapcar #'part-high items))
                 :kind kind))))

(defun make-mixed-end (maker depth)
  "The larger or the smaller of two numbers that may differ in type and scale."
  (let* ((pair (make-two maker depth))
         (both (and pair (raise-pair pair))))
    (when both
      (destructuring-bind (word . picker) (pick-extreme maker)
        (make-part (format nil "~a([~a, ~a])"
                           word (part-text (first pair)) (part-text (second pair)))
                   (join-runs picker (raised-left both) (raised-right both))
                   (funcall picker (raised-low both) (raised-least both))
                   (funcall picker (raised-high both) (raised-most both))
                   :scale (raised-scale both))))))

(defun make-negative (maker depth)
  (let ((one (make-value maker (1- depth))))
    (unless (or (part-is-bare one) (not (fits-word (- (part-high one)) (- (part-low one)))))
      (make-part (format nil "(-~a)" (part-text one))
                 (lambda (names)
                   (- (run-part one names)))
                 (- (part-high one))
                 (- (part-low one))
                 :scale (part-scale one)))))

(defun apply-same (sign value kind)
  "What an operator gives whose two sides are the value."
  (cond
    ((string= sign "-%") (wrap-to-kind 0 kind))
    ((string= sign "+%") (wrap-to-kind (+ value value) kind))
    ((string= sign "-") 0)
    ((string= sign "+") (+ value value))
    ((string= sign "+|") (limit-to-kind (+ value value) kind))
    ((string= sign "-|") (limit-to-kind 0 kind))
    ((string= sign "^") 0)
    ((string= sign "*%") (wrap-to-kind (* value value) kind))
    (t value)))

(defun make-same-part (one sign text low high &key kind (scale 0))
  (let ((own-kind (part-kind one)))
    (make-part text
               (lambda (names)
                 (apply-same sign (run-part one names) own-kind))
               low
               high
               :kind kind
               :scale scale)))

(defun make-exact-same (one sign)
  (let ((low (if (string= sign "-") (- (part-low one) (part-high one)) (* 2 (part-low one))))
        (high (if (string= sign "-") (- (part-high one) (part-low one)) (* 2 (part-high one)))))
    (when (fits-word low high)
      (make-same-part one sign (print-operation one sign one) low high :scale (part-scale one)))))

(defun make-kept-same (one sign)
  (let* ((kind (part-kind one))
         (result (if (member sign '("^" "&" "|") :test #'string=) (find-base-kind kind) kind))
         (text (print-operation one sign one)))
    (when (char= (char sign (1- (length sign))) #\%)
      (setf text (keep-wrap text kind)))

    (make-same-part one
                    sign
                    text
                    (number-kind-low result)
                    (number-kind-high result)
                    :kind result)))

(defun make-same (maker depth)
  "An operator whose two sides are the same number."
  (let* ((one (make-with-type maker (1- depth)))
         (kind (part-kind one))
         (signs (append '("-%" "+%" "-" "+" "+|" "-|")
                        (when (is-whole-form kind)
                          '("^" "&" "|" "*%"))))
         (sign (pick maker signs)))
    (cond
      ((member sign '("+" "-") :test #'string=) (make-exact-same one sign))
      ((and (string= sign "*%") (not (eq (find-base-kind kind) kind))) nil)
      (t (make-kept-same one sign)))))

(defun make-chosen (maker depth)
  "A when inside an expression."
  (let* ((kind (pick maker (list-ruled-and-plain maker)))
         (test (make-truth maker 1))
         (one (make-typed maker kind (1- depth)))
         (two (make-typed maker kind (1- depth))))
    (make-part (format nil "((when ~a {~%        true -> ~a~%        false -> ~a~%    }) as ~a)"
                       (part-text test) (part-text one) (part-text two) (number-kind-name kind))
               (lambda (names)
                 (run-part (if (run-part test names) one two) names))
               (min (part-low one) (part-low two))
               (max (part-high one) (part-high two))
               :kind kind)))
