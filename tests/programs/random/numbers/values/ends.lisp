;;;; Names outside functions, and what a type rule and a list length read from them.

(defpackage :values-ends
  (:use :cl :ves-base/seeded-random :numbers-model :numbers-made :values-draft)
  (:import-from :numbers-text #:print-literal)
  (:export #:write-named-ends))

(in-package :values-ends)

(defun print-end (number kind)
  (string-trim "()" (print-literal number kind)))

(defun is-number-part (part)
  (not (is-float-kind (part-kind part))))

(defun is-word-character (character)
  (or (alphanumericp character) (char= character #\_)))

(defun has-word (word text)
  "Whether the word stands in the text between two ends of words."
  (loop with size = (length word)
        for place = (search word text) then (search word text :start2 (1+ place))
        while place
        thereis (not (or (and (> place 0) (is-word-character (char text (1- place))))
                         (and (< (+ place size) (length text))
                              (is-word-character (char text (+ place size))))))))

(defun has-barred-word (text)
  "Whether the text has an operator that a length and a rule do not take."
  (or (find #\% text)
      (find #\| text)
      (some (lambda (word) (has-word word text))
            '("min" "max" "wrap" "clamp" "bits" "as"))))

(defun shift-fixed (source one)
  (let* ((base (find-base-kind (part-kind one)))
         (distance (draw-below source (number-kind-bits base))))
    (make-part (format nil "(~a << ~d)" (part-text one) distance)
               (lambda (names)
                 (cut-bits (ash (run-part one names) distance)
                           (number-kind-bits base)
                           (number-kind-is-signed base)))
               (number-kind-low base)
               (number-kind-high base)
               :kind base)))

(defun write-from-fixed (maker source depth)
  "A sum, a product or a division whose numbers are fixed parts too."
  (let ((outer (maker-override maker)))
    (setf (maker-override maker)
          (lambda (maker depth)
            (fixed-part maker source depth)))

    (unwind-protect
         (funcall (pick maker '(make-sum make-sum make-product make-divide)) maker depth)
      (setf (maker-override maker) outer))))

(defun fixed-part (maker source depth)
  "An expression of numbers and names with the operators that a length and a rule take."
  (let ((roll (draw-fraction source)))
    (cond
      ((or (<= depth 0) (< roll 0.25d0))
       (or (find-named maker #'is-number-part)
           (aref (maker-names maker) 0)))
      ((< roll 0.45d0)
       (let ((one (fixed-part maker source (1- depth))))
         (if (and (part-kind one) (eq (number-kind-form (part-kind one)) :whole))
             (shift-fixed source one)
             one)))
      (t
       (let ((made (write-from-fixed maker source depth)))
         (if (and made (not (has-barred-word (part-text made))))
             made
             (fixed-part maker source (1- depth))))))))

(defun add-fixed-name (maker name value kind)
  (vector-push-extend (make-part name (constantly value) value value :kind kind)
                      (maker-names maker)))

(defun list-scaled-up (scale)
  "The whole and scaled kinds that hold at least so many digits behind the point."
  (remove-if (lambda (kind) (< (number-kind-scale kind) scale))
             (append *whole-kinds* *scaled-kinds*)))

(defun choose-named-value (maker source kind)
  "The value of a new name and its text, or nil when the drawn expression does not fit."
  (let ((value (sample-value maker kind)))
    (if (and (plusp (length (maker-names maker))) (is-likely maker 0.6d0))
        (let* ((part (fixed-part maker source (pick maker '(1 2 3))))
               (worked (run-part part '()))
               (up (- (number-kind-scale kind) (part-scale part))))
          (when (and (>= up 0)
                     (<= (number-kind-low kind) (ash worked up) (number-kind-high kind)))
            (values (ash worked up) (part-text part))))
        (values value (print-literal value kind)))))

(defun add-rule (draft maker wide end)
  (let ((rule (new-name maker "Ended"))
        (low (print-end (number-kind-low wide) wide)))
    (add-item draft (format nil "type ~a: ~a ? ~a..~a~%~%" rule (number-kind-name wide) low end))

    rule))

(defun read-rule-from-name (draft maker name value kind)
  "A rule of a wider type whose end is the name."
  (let ((base (find-base-kind kind)))
    (when (and (> value (number-kind-low base)) (is-likely maker 0.7d0))
      (let* ((wide (pick maker (list-scaled-up (number-kind-scale base))))
             (end (ash value (- (number-kind-scale wide) (number-kind-scale base)))))
        (when (and (< (number-kind-low wide) end) (<= end (number-kind-high wide)))
          (let ((rule (add-rule draft maker wide name))
                (high (format nil "high_~a" name)))
            (add-body-line draft (format nil "~a: ~a = ~a::high~%"
                                         high (number-kind-name wide) rule))
            (show-value draft high wide end (format nil "~a::high from ~a" rule name))))))))

(defun read-length-from-name (draft name value kind)
  (when (and (zerop (number-kind-scale (find-base-kind kind))) (< 0 value 3000))
    (add-item draft (format nil "items_~a: [u8; ~a] = map(1..~d, (_) -> 1)~%~%" name name value))
    (show-value draft (format nil "length(items_~a)" name) (find-whole-kind "usize") value
                (format nil "a length from ~a" name))))

(defun add-named-value (draft maker source)
  (let ((kind (pick maker (append *whole-kinds* *scaled-kinds* (maker-ruled-kinds maker))))
        (name (new-name maker "named_")))
    (multiple-value-bind (value text) (choose-named-value maker source kind)
      (when value
        (add-item draft (format nil "~a: ~a = ~a~%~%" name (number-kind-name kind) text))
        (show-value draft name kind value (format nil "~a itself" name))
        (add-fixed-name maker name value kind)
        (read-rule-from-name draft maker name value kind)
        (read-length-from-name draft name value kind)))))

(defun add-worked-rule (draft maker source)
  "A rule whose end is an expression."
  (let* ((part (fixed-part maker source 3))
         (value (run-part part '()))
         (wide (pick maker (or (list-scaled-up (part-scale part)) (list nil)))))
    (when wide
      (let ((end (ash value (- (number-kind-scale wide) (part-scale part)))))
        (when (and (< (number-kind-low wide) end)
                   (<= end (number-kind-high wide))
                   (not (and (plusp (number-kind-scale wide)) (find #\/ (part-text part)))))
          (let ((rule (add-rule draft maker wide (part-text part)))
                (name (new-draft-name draft "high")))
            (add-body-line draft (format nil "~a: ~a = ~a::high~%"
                                         name (number-kind-name wide) rule))
            (show-value draft name wide end (format nil "~a::high" rule))))))))

(defun write-named-ends (draft maker source)
  "Adds the names to the draft. The source is that of the maker."
  (setf (fill-pointer (maker-names maker)) 0)
  (setf (maker-lists maker) '())

  (loop repeat (pick maker '(0 2 4))
        do (add-named-value draft maker source))

  (loop repeat (if (plusp (length (maker-names maker))) (pick maker '(0 1 2)) 0)
        do (add-worked-rule draft maker source)))
