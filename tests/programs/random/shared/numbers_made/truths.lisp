;;;; Truths, values that fit a kind as they are, and the rows of a when.

(in-package :numbers-made)

(defun find-comparison (sign)
  (cond
    ((string= sign "==") '=)
    ((string= sign "!=") '/=)
    ((string= sign "<") '<)
    ((string= sign "<=") '<=)
    ((string= sign ">") '>)
    (t '>=)))

(defun make-float-sides (maker depth)
  (let* ((base (pick maker (list *f32* *f64*)))
         (kinds (list-floats-of-base maker base))
         (one (write-float maker (1- depth) (pick maker kinds)))
         (two (write-float maker (1- depth) (pick maker kinds))))
    (values one two (part-work one) (part-work two))))

(defun make-whole-sides (maker depth)
  "Both sides of a comparison, and what they give at one scale."
  (let* ((pair (make-two maker depth))
         (both (and pair (raise-pair pair))))
    (if (or (not both) (part-is-bare (first pair)) (part-is-bare (second pair)))
        (let* ((one (make-with-type maker (1- depth)))
               (two (make-number-part (sample-value maker (part-kind one)) (part-kind one))))
          (values one two (part-work one) (part-work two)))
        (values (first pair) (second pair) (raised-left both) (raised-right both)))))

(defun list-comparisons (one two)
  "The signs, and beside a literal only those that the type leaves open."
  (let ((kind (part-kind one)))
    (or (when (and (part-is-bare two) kind (= (part-scale one) (part-scale two)))
          (list-open-marks (number-kind-low kind) (number-kind-high kind) (part-low two)))
        '("<" "<=" ">" ">=" "==" "!="))))

(defun make-comparison (maker one two left right)
  (let* ((sign (pick maker (list-comparisons one two)))
         (made (join-runs (find-comparison sign) left right)))
    (make-part (format nil "~a ~a ~a" (part-text one) sign (part-text two)) made 0 1)))

(defun make-joined-truth (maker test depth)
  (let* ((other (make-truth maker (1- depth)))
         (word (pick maker '("and" "or"))))
    (make-part (format nil "((~a) ~a (~a))" (part-text test) word (part-text other))
               (lambda (names)
                 (let* ((one (run-part test names))
                        (two (run-part other names)))
                   (if (string= word "and")
                       (and one two t)
                       (and (or one two) t))))
               0
               1)))

(defun make-truth (maker depth)
  (multiple-value-bind (one two left right)
      (if (is-likely maker 0.2d0)
          (make-float-sides maker depth)
          (make-whole-sides maker depth))
    (let ((test (make-comparison maker one two left right)))
      (if (and (> depth 1) (is-likely maker 0.25d0))
          (make-joined-truth maker test depth)
          test))))

(defun make-shifted (part up low high kind)
  (make-part (part-text part)
             (lambda (names)
               (ash (run-part part names) up))
             low
             high
             :kind kind))

(defun settle-part (maker kind depth)
  "A value that goes into a name of the kind as it is."
  (if (is-float-kind kind)
      (write-float maker depth kind)
      (let ((made nil))
        (loop repeat 3
              do (setf made (make-value maker depth))
                 (let ((up (- (number-kind-scale kind) (part-scale made))))
                   (unless (or (part-is-bare made) (< up 0))
                     (let ((low (ash (part-low made) up))
                           (high (ash (part-high made) up)))
                       (when (and (fits-word low high)
                                  (<= (number-kind-low kind) low high (number-kind-high kind)))
                         (return-from settle-part (make-shifted made up low high kind)))))))

        (if (part-is-bare made)
            (make-typed maker kind 1)
            (convert-part maker made kind)))))

(defun make-gap (left right low)
  "The difference of two names, which is at least low where it is asked for."
  (make-part (format nil "(~a - ~a)" (part-text left) (part-text right))
             (join-runs '- (part-work left) (part-work right))
             low
             (max (- (part-high left) (part-low right)) low)))

(defun fit-into (maker part kind)
  "The part where a value of the kind goes, as it is when it fits."
  (let ((up (- (number-kind-scale kind) (part-scale part))))
    (cond
      ((and (not (is-float-kind kind))
            (= up 0)
            (<= (number-kind-low kind) (part-low part))
            (<= (part-high part) (number-kind-high kind)))
       (make-part (part-text part) (part-work part) (part-low part) (part-high part) :kind kind))
      ((is-float-kind kind)
       (make-float-part (format nil "clamp(~a, ~a)" (part-text part) (number-kind-name kind))
                        (lambda (names)
                          (let ((exact (/ (run-part part names) (ash 1 (part-scale part)))))
                            (limit-float (round-to-float exact (number-kind-bits kind)) kind)))
                        kind))
      (t (convert-part maker part kind)))))

(defun is-narrow-name (part)
  (let ((kind (part-kind part)))
    (and (eq (number-kind-form kind) :whole)
         (< (number-kind-bits kind) 64))))

(defun make-two-way (test-text is-first first-part second-part kind)
  "A when on a truth, with the first part for true."
  (make-part (format nil "when ~a {~%        true -> ~a~%        false -> ~a~%    }"
                     test-text (part-text first-part) (part-text second-part))
             (lambda (names)
               (run-part (if (funcall is-first names) first-part second-part) names))
             (number-kind-low kind)
             (number-kind-high kind)
             :kind kind))

(defun remember-gap (maker one two)
  "The difference may come again outside the rows, where no order is known."
  (when (is-all-first maker)
    (let ((gap (make-gap one two (- (part-low one) (part-high two)))))
      (loop repeat 3
            do (vector-push-extend gap (maker-past maker))))))

(defun make-ordered (maker kind)
  "A when on two numbers, whose rows subtract the smaller one from the larger one, or NIL."
  (let* ((one (find-named maker #'is-narrow-name))
         (two (find-named maker #'is-narrow-name)))
    (unless (or (not one) (eq one two))
      (remember-gap maker one two)

      (let* ((sign (pick maker '(">=" ">")))
             (first-part (fit-into maker (make-gap one two 0) kind))
             (second-part (fit-into maker (make-gap two one 0) kind))
             (test (format nil "~a ~a ~a" (part-text one) sign (part-text two)))
             (holds (join-runs (find-comparison sign) (part-work one) (part-work two))))
        (make-two-way test holds first-part second-part kind)))))

(defun is-ranged-subject (part)
  (let ((kind (part-kind part)))
    (or (is-float-kind kind)
        (> (number-kind-scale kind) 0))))

(defun is-plain-word (text)
  (every (lambda (letter)
           (or (alphanumericp letter) (char= letter #\_)))
         text))

(defun print-end (value kind)
  (string-trim "()" (print-literal value kind)))

(defun write-under-range (maker subject low high make)
  "What make gives while the subject is known to lie from low to high."
  (let* ((names (maker-names maker))
         (place (position subject names))
         (held (part-kind subject)))
    (unless (is-float-kind held)
      (setf (aref names place)
            (make-part (part-text subject) (part-work subject) low high :kind held)))

    (let ((made (funcall make)))
      (setf (aref names place) subject)

      made)))

(defun make-range-rows (subject low high one two kind)
  (make-part (format nil "when ~a {~%        ~a..~a -> ~a~%        _ -> ~a~%    }"
                     (part-text subject)
                     (print-end low (part-kind subject))
                     (print-end high (part-kind subject))
                     (part-text one)
                     (part-text two))
             (lambda (names)
               (run-part (if (<= low (run-part subject names) high) one two) names))
             (number-kind-low kind)
             (number-kind-high kind)
             :kind kind))

(defun make-one-range (maker kind depth)
  "A when on a fraction, a fixed number or a float, with one range and a last row, or NIL."
  (let ((subject (find-named maker #'is-ranged-subject)))
    (when (and subject (is-plain-word (part-text subject)))
      (let* ((held (part-kind subject))
             (low (sample-value maker held))
             (high (sample-value maker held)))
        (when (< high low)
          (rotatef low high))

        (unless (or (= low high)
                    (and (= low (number-kind-low held)) (= high (number-kind-high held))))
          (let* ((one (write-under-range maker
                                         subject
                                         low
                                         high
                                         (lambda () (settle-part maker kind depth))))
                 (two (settle-part maker kind depth)))
            (make-range-rows subject low high one two kind)))))))

(defun make-truth-rows (maker kind depth)
  (let* ((test (make-truth maker 2))
         (one (settle-part maker kind depth))
         (two (settle-part maker kind depth)))
    (make-two-way (part-text test) (part-work test) one two kind)))

(defun list-row-ends (maker kind)
  "Ranges that cover the kind once, at cuts that later numbers may come near."
  (let* ((low (number-kind-low kind))
         (high (number-kind-high kind))
         (drawn (loop repeat (draw-from maker 1 3)
                      collect (edge maker low high)))
         (cuts (sort (remove high (remove-duplicates drawn)) #'<)))
    (dolist (cut-at cuts)
      (vector-push-extend cut-at (maker-recent maker)))

    (loop for (start next) on (cons low (mapcar #'1+ cuts))
          for end in (append cuts (list high))
          collect (cons start end))))

(defun make-number-row (maker subject range is-last-range kind depth)
  "The line of one range, and its body."
  (destructuring-bind (low . high) range
    (let* ((names (maker-names maker))
           (subject-kind (part-kind subject))
           (place (position subject names))
           (body nil))
      (setf (aref names place)
            (make-part (part-text subject) (part-work subject) low high :kind subject-kind))
      (setf body (settle-part maker kind depth))
      (setf (aref names place) subject)

      (let* ((start (print-end low subject-kind))
             (end (print-end high subject-kind))
             (head (cond
                     ((and is-last-range (is-likely maker 0.5d0)) "_")
                     ((= low high) start)
                     (t (format nil "~a..~a" start end)))))
        (values (format nil "        ~a -> ~a~%" head (part-text body)) body)))))

(defun run-ranges (subject rows names)
  "The body of the first range that holds the subject."
  (let ((value (run-part subject names)))
    (loop for (range . body) in rows
          when (<= (car range) value (cdr range))
            do (return-from run-ranges (run-part body names)))

    (error "no range of ~a holds ~a" (part-text subject) value)))

(defun make-number-rows (maker subject kind depth)
  (let ((lines '())
        (rows '()))
    (loop for (range . later) on (list-row-ends maker (part-kind subject))
          do (multiple-value-bind (line body)
                 (make-number-row maker subject range (not later) kind depth)
               (push line lines)
               (push (cons range body) rows)))

    (setf rows (nreverse rows))

    (make-part (format nil "when ~a {~%~{~a~}    }" (part-text subject) (reverse lines))
               (lambda (names)
                 (run-ranges subject rows names))
               (number-kind-low kind)
               (number-kind-high kind)
               :kind kind)))

(defun is-whole-name (part)
  (let ((kind (part-kind part)))
    (and (not (is-float-kind kind))
         (= (number-kind-scale kind) 0))))

(defun write-rows (maker kind depth)
  "A when on a number or a truth, whose rows know more about the number."
  (let ((roll (draw-roll maker)))
    (or (cond
          ((< roll 0.25d0) (make-one-range maker kind depth))
          ((< roll 0.4d0) (make-ordered maker kind)))
        (let ((subject (find-named maker #'is-whole-name)))
          (if (or (not subject) (is-likely maker 0.4d0))
              (make-truth-rows maker kind depth)
              (make-number-rows maker subject kind depth))))))
