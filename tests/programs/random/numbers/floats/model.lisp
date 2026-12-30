;;;; What the conversions and the helper functions of the programs with floats give.

(defpackage :floats-model
  (:use :cl :word-model :exact-numbers)
  (:export #:is-float-type #:is-whole-type #:convert-number #:written-value
           #:python-min #:python-max #:mix-wide #:raw-4 #:raw-8
           #:work-out-many #:work-out-chain
           #:find-shape #:*shape-names* #:shape-text #:shape-value #:shape-helper #:shape-mix))

(in-package :floats-model)

(defparameter *largest-single* (single-from-bits #x7F7FFFFF))

(defun is-float-type (type)
  (and (member type '("f32" "f64") :test #'string=) t))

(defun is-whole-type (type)
  (and (member type '("u32" "i32" "u64" "i64") :test #'string=) t))

;; The order of the two arguments decides what min and max of Python give for equal ones.

(defun python-min (one two)
  (if (< two one) two one))

(defun python-max (one two)
  (if (> two one) two one))

(defun shorten (number)
  "A whole number as a float of 53 bits. Its last bit keeps what was cut off, so that a second
rounding is right."
  (let* ((size (abs number))
         (lost (max 0 (- (integer-length size) 53)))
         (kept (logior (ash size (- lost))
                       (if (zerop (ldb (byte lost 0) size)) 0 1))))
    (* (if (minusp number) -1 1)
       (scale-float (coerce kept 'double-float) lost))))

(defun convert-to-single (number)
  (let ((wide (if (floatp number)
                  number
                  (shorten number))))
    (cond
      ((< (abs wide) *largest-single*) (narrow-number wide))
      ((plusp wide) *largest-single*)
      (t (- *largest-single*)))))

(defun convert-to-double (number)
  (python-max (- most-positive-double-float)
              (python-min most-positive-double-float
                          (if (floatp number)
                              number
                              (round-to-double number)))))

(defun convert-number (number type)
  "What clamp(number, type) gives."
  (cond
    ((string= type "f32") (convert-to-single number))
    ((string= type "f64") (convert-to-double number))
    (t (python-max (find-least type)
                   (python-min (find-most type) (values (round number)))))))

(defun written-value (text type)
  "The value of a literal."
  (convert-number (decimal-to-double (read-decimal (string-trim "()" text))) type))

(defun mix-wide (number)
  (logand (logxor number (ash number -32)) #xFFFFFFFF))

(defun raw-4 (number)
  (single-bits number))

(defun raw-8 (number)
  (mix-wide (double-bits number)))

;; A Reading is a list of near, number and far.
(defun raw-reading (reading)
  (destructuring-bind (near number far) reading
    (logand (+ (* (raw-4 near) 7) (logxor (raw-8 far) number)) #xFFFFFFFF)))

;; A Held is a cons of the name of its case and its number.
(defun raw-held (held)
  (destructuring-bind (name . number) held
    (cond
      ((string= name "Cold") (raw-4 number))
      ((string= name "Far") (logand (1+ (raw-8 number)) #xFFFFFFFF))
      (t 7))))

;; A Maybe<f32> is its number, or nil for Nothing.
(defun raw-maybe (held)
  (if held
      (raw-4 held)
      11))

(defun step-held (held limit more less added)
  (let ((moved (convert-to-single (if (< held limit)
                                      (+ held more)
                                      (- held less)))))
    (convert-to-single (+ (convert-to-single (* moved 0.5d0)) added))))

(defun work-out-many (
    first-number
    rounds
    wide
    limit
    more
    whole-number
    taken
    less
    added
    last-number
    joined
  )
  "What many in the helpers gives."
  (let ((held first-number))
    (loop repeat (1+ (logand rounds 3))
          do (setf held (step-held held limit more less added)))

    (let* ((far (convert-to-double (+ (convert-to-double (- wide taken)) joined)))
           (near (convert-to-single (+ (convert-to-single far) last-number))))
      (convert-to-single (+ (convert-to-single (+ held near))
                            (convert-to-single whole-number))))))

(defun work-out-chain (one two three)
  "What chain in the helpers gives."
  (let ((total (convert-to-single (+ (convert-to-single (* one two)) three))))
    (convert-to-single (- total (convert-to-single (* two 0.75d0))))))

;; A type that a list may hold: how it starts, and the helper that gives its bits.
(defstruct shape
  text
  value
  helper
  mix)

(defparameter *shapes*
  (list (cons "f32" (make-shape :text "0.0" :value 0d0 :helper "raw_4" :mix #'raw-4))
        (cons "f64" (make-shape :text "1.5" :value 1.5d0 :helper "raw_8" :mix #'raw-8))
        (cons "Reading"
              (make-shape :text "Reading { near = 1.0, number = 3, far = -2.0 }"
                          :value (list 1d0 3 -2d0)
                          :helper "raw_reading"
                          :mix #'raw-reading))
        (cons "Held"
              (make-shape :text "Empty" :value (cons "Empty" 0) :helper "raw_held" :mix #'raw-held))
        (cons "Maybe<f32>"
              (make-shape :text "Nothing" :value nil :helper "raw_maybe" :mix #'raw-maybe))))

(defparameter *shape-names* (mapcar #'car *shapes*))

(defun find-shape (type)
  (rest (assoc type *shapes* :test #'string=)))
