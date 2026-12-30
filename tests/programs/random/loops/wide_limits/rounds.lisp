;;;; What one round of a loop does with a number that a limit holds.

(defpackage :wide-limits-rounds
  (:use :cl :ves-base/seeded-random :more-random :word-model :wide-limits-values)
  (:import-from :routines #:expression-text #:work-out #:read-name)
  (:import-from :loop-steps #:make-statement)
  (:export #:*lists* #:list-type #:setting #:make-setting #:setting-type #:setting-sum-type
           #:setting-held-least #:setting-held-most #:setting-counter
           #:setting-origin #:setting-is-secret #:mark-secret
           #:draw-statement #:draw-open-statement))

(in-package :wide-limits-rounds)

(defparameter *lists*
  '(("words" . "u32") ("shorts" . "i16") ("bytes" . "u8") ("signs" . "i8") ("longs" . "u64")))

(defstruct setting
  "The type of the held numbers in a function, that of its sum, and the ends of its type Held. The
items of the lists and the sum may be secret. Places and limits are public."
  type
  sum-type
  held-least
  held-most
  ;; The type of AT. With a sign the loop may start below 0.
  counter
  ;; What the counter counts from: 0, or a number that lets it end at the largest one of its type.
  (origin 0)
  is-secret)

(defun mark-secret (setting type)
  (if (setting-is-secret setting)
      (format nil "secret ~a" type)
      type))

(defun list-type (name)
  (cdr (assoc name *lists* :test #'string=)))

(defun add-to-sum (state setting number)
  (setf (gethash "sum" state)
        (cut-number (+ (* (read-name state "sum") 31) number) (setting-sum-type setting))))

(defun print-addition (setting text)
  (format nil "sum = (sum *% 31) +% wrap(~a, ~a)" text (setting-sum-type setting)))

(defun take-item (state list-name index)
  (aref (read-name state list-name) index))

(defun set-name (state name number)
  (setf (gethash name state) number))

;;; The held number itself

(defun draw-number-statement (source setting index)
  "The number goes into the sum, and sometimes the last one is read behind the loop."
  (let* ((type (setting-type setting))
         (value-name (format nil "value~d" index))
         (held-name (format nil "held~d" index))
         (moving (draw-moving source type (setting-origin setting)))
         (named (routines:make-expression :text value-name
                                          :work (lambda (state) (work-out moving state))))
         (held (draw-held source named (setting-held-least setting) (setting-held-most setting)))
         (is-seen (is-chosen source 0.3d0)))
    (make-statement
     :lines (append (list (format nil "~a: ~a = ~a" value-name type (expression-text moving))
                          (format nil "~a: ~a = ~a" held-name type (expression-text held))
                          (print-addition setting held-name))
                    (when is-seen
                      (list (format nil "seen = ~a" held-name))))
     :work (lambda (state)
             (let ((number (work-out held state)))
               (add-to-sum state setting number)

               (when is-seen
                 (set-name state "seen" number)))))))

;;; Items at a held place

(defun draw-place (source setting)
  (let ((moving (if (is-chosen source 0.7d0)
                    (draw-index (setting-type setting) (setting-origin setting))
                    (draw-moving source (setting-type setting) (setting-origin setting)))))
    (routines:make-expression
     :text (format nil "clamp(~a, Place)" (expression-text moving))
     :work (lambda (state) (hold-between (work-out moving state) 0 (1- *list-length*))))))

(defun draw-reading (source)
  "The text of what a round reads at PLACE, and what that gives for a state and a place."
  (let ((list-name (car (choose source *lists*))))
    (flet ((cut (form type)
             (values (format nil form list-name type)
                     (lambda (state place) (cut-number (take-item state list-name place) type)))))
      (cond
        ((and (string= list-name "shorts") (is-chosen source 0.7d0))
         (cut "wrap(~a[PLACE], ~a)" "u16"))
        ((and (string= list-name "signs") (is-chosen source 0.7d0))
         (cut "wrap(~a[PLACE], ~a)" "u8"))
        ((and (string= list-name "bytes") (is-chosen source 0.5d0))
         (cut "bits(~a[PLACE], ~a)" "i8"))
        (t (cut "~a[PLACE]" (list-type list-name)))))))

(defun put-name (text name)
  (ves-base/texts:replace-text text "PLACE" name))

(defun draw-reading-statement (source setting index)
  "One place serves up to three lists."
  (let ((name (format nil "place~d" index))
        (place (draw-place source setting)))
    (loop repeat (draw-inclusive source 1 3)
          for (text work) = (multiple-value-list (draw-reading source))
          collect (print-addition setting (put-name text name)) into lines
          collect work into works
          finally (return
                    (make-statement
                     :lines (cons (format nil "~a = ~a" name (expression-text place)) lines)
                     :work (lambda (state)
                             (let ((number (work-out place state)))
                               (dolist (work works)
                                 (add-to-sum state
                                             setting
                                             (funcall work state number))))))))))

(defun draw-storing-statement (source setting index)
  (let* ((name (format nil "place~d" index))
         (place (draw-place source setting))
         (has-level (is-chosen source 0.4d0)))
    (make-statement
     :lines (append (list (format nil "~a = ~a" name (expression-text place))
                          (format nil "kept[~a] = kept[~a] ^ (wrap(at, u32) *% 77)" name name))
                    (when has-level
                      (list (format nil "level = clamp(level + (~a as f32), f32)" name))))
     :work (lambda (state)
             (let ((number (work-out place state))
                   (kept (read-name state "kept")))
               (setf (aref kept number)
                     (logxor (aref kept number)
                             (cut-number (* (read-name state "at") 77) "u32")))

               (when has-level
                 (incf (gethash "level" state) number)))))))

;;; Bits of two items

(defun draw-bits-form (source type)
  "The text for ONE and TWO, and what it gives for both and the mask."
  (let* ((whole (find-most type))
         (turn (if (is-chosen source 0.8d0) whole (ash whole -1))))
    (ecase (draw-below source 6)
      (0 (values "(ONE & mask) ^ (TWO & mask)"
                 (lambda (one two mask by)
                   (declare (ignore by))
                   (logxor (logand one mask) (logand two mask)))))
      (1 (values "(mask & ONE) | (TWO & mask)"
                 (lambda (one two mask by)
                   (declare (ignore by))
                   (logior (logand one mask) (logand two mask)))))
      (2 (values (format nil "(mask & ONE) ^ ((mask ^ ~d) & TWO)" turn)
                 (lambda (one two mask by)
                   (declare (ignore by))
                   (logxor (logand one mask) (logand two (logxor mask turn))))))
      (3 (values (format nil "(TWO & (mask ^ ~d)) | (ONE & mask)" turn)
                 (lambda (one two mask by)
                   (declare (ignore by))
                   (logior (logand one mask) (logand two (logxor mask turn))))))
      (4 (values "(ONE << by) ^ (TWO >> by)"
                 (lambda (one two mask by)
                   (declare (ignore mask))
                   (logxor (cut-number (ash one by) type) (ash two (- by))))))
      (5 (values "((ONE >> by) & mask) ^ ((TWO << by) & mask)"
                 (lambda (one two mask by)
                   (logxor (logand (ash one (- by)) mask)
                           (logand (cut-number (ash two by) type) mask))))))))

(defun draw-bits-statement (source setting index)
  "The mask is a u32, so the items are words."
  (let ((name (format nil "place~d" index))
        (place (draw-place source setting)))
    (multiple-value-bind (form work) (draw-bits-form source "u32")
      (make-statement
       :lines (list (format nil "~a = ~a" name (expression-text place))
                    (format nil "one~d: ~a = words[~a]"
                            index (mark-secret setting "u32") name)
                    (format nil "two~d: ~a = words[39 - ~a]"
                            index (mark-secret setting "u32") name)
                    (print-addition setting
                                    (ves-base/texts:replace-text
                                     (ves-base/texts:replace-text form
                                                                  "ONE"
                                                                  (format nil "one~d" index))
                                     "TWO"
                                     (format nil "two~d" index))))
       :work (lambda (state)
               (let ((number (work-out place state)))
                 (add-to-sum state
                             setting
                             (funcall work
                                      (take-item state "words" number)
                                      (take-item state "words" (- 39 number))
                                      (read-name state "mask")
                                      (read-name state "by")))))))))

(defun draw-counter-statement (source setting index)
  "The counter itself meets a limit near one of its last rounds."
  (let* ((name (format nil "near~d" index))
         (limit (+ (setting-origin setting) (draw-inclusive source 0 *most-rounds*)))
         (is-upper (is-chosen source 0.6d0)))
    (make-statement
     :lines (list (format nil "~a: ~a = ~a([at, ~d])"
                          name (setting-counter setting) (if is-upper "min" "max") limit)
                  (print-addition setting name))
     :work (lambda (state)
             (let ((number (read-name state "at")))
               (add-to-sum state
                           setting
                           (if is-upper (min number limit) (max number limit))))))))

(defun draw-statement (source setting index)
  (ecase (draw-below source 8)
    ((0 1 2) (draw-number-statement source setting index))
    ((3 4) (draw-reading-statement source setting index))
    (7 (draw-counter-statement source setting index))
    (5 (draw-storing-statement source setting index))
    (6 (draw-bits-statement source setting index))))

(defun draw-open-statement (setting index)
  "The place may lie behind the list, and then the round faults."
  (let ((name (format nil "open~d" index))
        (moving (draw-index (setting-type setting) (setting-origin setting))))
    (make-statement
     :lines (list (format nil "~a: ~a = ~a"
                          name (setting-type setting) (expression-text moving))
                  (print-addition setting (format nil "words[wrap(~a, usize)]" name)))
     :work (lambda (state)
             (let ((number (work-out moving state)))
               (if (< -1 number *list-length*)
                   (add-to-sum state setting (take-item state "words" number))
                   (throw :fault :fault)))))))
