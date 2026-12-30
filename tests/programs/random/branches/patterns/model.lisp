;;;; Small types, patterns that take their values, and the row that each value takes.

(defpackage :patterns-model
  (:use :cl :ves-base/seeded-random :more-random)
  (:export #:*small-count*
           #:make-flag-type #:make-small-type #:make-choice-type #:choice-type-name
           #:choice-type-cases #:make-several-type
           #:print-type-name #:count-values #:list-values #:print-value
           #:split-type #:split-or-keep #:make-any-pattern #:print-pattern #:judge-rows))

(in-package :patterns-model)

(defparameter *small-count* 4)

;; A value of a bool is 0 or 1, of a number itself, and of a tuple or a list its parts.

(defstruct flag-type)

(defstruct small-type)

;; A Maybe or a choice with names of its own. Each case is a cons of a name and its type or nil.
(defstruct choice-type
  name
  cases)

;; A tuple of types, or a list of small numbers.
(defstruct several-type
  parts
  is-list)

(defstruct held
  name
  value)

(defstruct any-pattern)

(defstruct span-pattern
  first-number
  last-number
  text)

(defstruct tagged-pattern
  name
  inner)

(defstruct group-pattern
  parts
  is-list)

(defun print-type-name (type)
  (etypecase type
    (flag-type "bool")
    (small-type "Small")
    (choice-type (choice-type-name type))
    (several-type
     (if (several-type-is-list type)
         (format nil "[Small; ~d]" (length (several-type-parts type)))
         (format nil "(~{~a~^, ~})" (mapcar #'print-type-name (several-type-parts type)))))))

(defun count-values (type)
  "The length of list-values, which may be too long to make."
  (etypecase type
    (flag-type 2)
    (small-type *small-count*)
    (choice-type (loop for (nil . inner) in (choice-type-cases type)
                       sum (if inner (count-values inner) 1)))
    (several-type (reduce #'* (several-type-parts type) :key #'count-values))))

(defun list-held-values (type)
  (loop for (name . inner) in (choice-type-cases type)
        append (loop for value in (if inner (list-values inner) (list nil))
                     collect (make-held :name name :value value))))

(defun list-products (lists)
  "Every list with one item of each list, where the last item changes first."
  (if (null lists)
      (list '())
      (let ((tails (list-products (rest lists))))
        (loop for item in (first lists)
              append (loop for tail in tails
                           collect (cons item tail))))))

(defun list-values (type)
  (etypecase type
    (flag-type (list 0 1))
    (small-type (loop for number below *small-count* collect number))
    (choice-type (list-held-values type))
    (several-type (list-products (mapcar #'list-values (several-type-parts type))))))

(defun print-held-value (type value)
  (let ((inner (rest (assoc (held-name value) (choice-type-cases type) :test #'string=))))
    (if inner
        (format nil "~a(~a)" (held-name value) (print-value inner (held-value value)))
        (held-name value))))

(defun print-value (type value)
  (etypecase type
    (flag-type (if (zerop value) "false" "true"))
    (small-type (princ-to-string value))
    (choice-type (print-held-value type value))
    (several-type
     (format nil (if (several-type-is-list type) "[~{~a~^, ~}]" "(~{~a~^, ~})")
             (mapcar #'print-value (several-type-parts type) value)))))

(defun split-numbers (source)
  (let* ((ends (sort (choose-some source '(1 2 3) (draw-below source *small-count*)) #'<)))
    (loop for first-number in (cons 0 ends)
          for end in (append ends (list *small-count*))
          collect (make-span-pattern
                   :first-number first-number
                   :last-number (1- end)
                   :text (if (= first-number (1- end))
                             (princ-to-string first-number)
                             (format nil "~d..~d" first-number (1- end)))))))

(defun split-truths ()
  (list (make-span-pattern :first-number 0 :last-number 0 :text "false")
        (make-span-pattern :first-number 1 :last-number 1 :text "true")))

(defun split-cases (type source)
  (loop for (name . inner) in (choice-type-cases type)
        append (loop for pattern in (if inner (split-or-keep inner source 0.25d0) (list nil))
                     collect (make-tagged-pattern :name name :inner pattern))))

(defun replace-item (items place item)
  (let ((changed (copy-list items)))
    (setf (nth place changed) item)

    changed))

(defun split-place (rows place type source)
  "Each row once for each pattern of the type, which is drawn again for every row."
  (loop for row in rows
        append (loop for pattern in (split-or-keep type source 0.4d0)
                     collect (replace-item row place pattern))))

(defun split-parts (type source)
  (let* ((parts (several-type-parts type))
         (order (shuffle source (loop for place below (length parts) collect place)))
         (rows (list (make-list (length parts)))))
    (dolist (place order)
      (setf rows (split-place rows place (nth place parts) source)))

    (loop for row in rows
          collect (make-group-pattern :parts row :is-list (several-type-is-list type)))))

(defun split-type (type source)
  "Patterns that take each value of the type exactly once."
  (etypecase type
    (flag-type (split-truths))
    (small-type (split-numbers source))
    (choice-type (split-cases type source))
    (several-type (split-parts type source))))

(defun split-or-keep (type source share)
  "One pattern _ for this share of the draws."
  (if (is-chosen source share)
      (list (make-any-pattern))
      (split-type type source)))

(defun is-bare (pattern)
  "Whether it is _ or a tuple of bare names, which takes what the other rows leave."
  (etypecase pattern
    (any-pattern t)
    ((or span-pattern tagged-pattern) nil)
    (group-pattern (and (not (group-pattern-is-list pattern))
                        (every #'is-bare (group-pattern-parts pattern))))))

(defun matches (pattern value)
  (etypecase pattern
    (any-pattern t)
    (span-pattern
     (<= (span-pattern-first-number pattern) value (span-pattern-last-number pattern)))
    (tagged-pattern
     (and (string= (tagged-pattern-name pattern) (held-name value))
          (or (null (tagged-pattern-inner pattern))
              (matches (tagged-pattern-inner pattern) (held-value value)))))
    (group-pattern (every #'matches (group-pattern-parts pattern) value))))

(defun shorten-parts (parts)
  "Writes .. in place of the bare names at the end."
  (let ((kept (length parts)))
    (loop while (and (> kept 1) (string= (nth (1- kept) parts) "_"))
          do (decf kept))

    (if (= kept (length parts))
        parts
        (append (subseq parts 0 kept) (list "..")))))

(defun print-list-pattern (source parts)
  "Half of the lists are shortened, at their end or at their start."
  (when (< (draw-fraction source) 0.5d0)
    (setf parts (if (is-chosen source 0.5d0)
                    (reverse (shorten-parts (reverse parts)))
                    (shorten-parts parts))))

  (format nil "[~{~a~^, ~}]" parts))

(defun print-group (pattern source)
  (let ((parts (loop for part in (group-pattern-parts pattern)
                     collect (print-pattern part source))))
    (if (group-pattern-is-list pattern)
        (print-list-pattern source parts)
        (format nil "(~{~a~^, ~})" parts))))

(defun print-pattern (pattern source)
  "The text of a pattern. The source chooses how a list is written."
  (etypecase pattern
    (any-pattern "_")
    (span-pattern (span-pattern-text pattern))
    (tagged-pattern
     (if (tagged-pattern-inner pattern)
         (format nil "~a(~a)"
                 (tagged-pattern-name pattern)
                 (print-pattern (tagged-pattern-inner pattern) source))
         (tagged-pattern-name pattern)))
    (group-pattern (print-group pattern source))))

(defun list-hits (rows places type)
  "For each value of the type the places of the rows that take it."
  (loop for value in (list-values type)
        collect (loop for place in places
                      when (matches (nth place rows) value)
                        collect place)))

(defun judge-hits (bare-place hits)
  (cond
    ((some #'rest hits)
     (values "V0301" '()))
    ((and (null bare-place) (some #'null hits))
     (values "V0302" '()))
    (t
     (let ((taken (loop for found in hits
                        collect (if found (first found) bare-place))))
       (values (if (and bare-place (not (member bare-place taken))) "idle" "right")
               taken)))))

(defun judge-rows (rows type)
  "What the build has to say of the rows, and the row that each value takes.
A bare row may stand behind rows that leave it nothing. The build may refuse that or not."
  (let ((bare-places (loop for row in rows
                           for place from 0
                           when (is-bare row)
                             collect place))
        (other-places (loop for row in rows
                            for place from 0
                            unless (is-bare row)
                              collect place)))
    (if (rest bare-places)
        (values "V0301" '())
        (judge-hits (first bare-places) (list-hits rows other-places type)))))
